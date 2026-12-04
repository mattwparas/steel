use crate::throw;
use crate::{parser::interner::InternedString, rvals::Result};
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use std::collections::HashSet;

/// At the REPL or within an application, a script might be repeatedly
/// loaded. In this situation, the behavior that Steel picks is that
/// values that are shadowed are still there. Right now - we just leave
/// those values around, and they are unable to be reclaimed.
///
/// Instead what we should do is if a script is executed, we should
/// check if any values are shadowed directly. If they are shadowed,
/// we should add them to a candidate list of indices that we could
/// potentially mark as unreachable, freeing them for future use.
///
/// In order to mark things as reachable, we will need to run a GC
/// pass explicitly to check for the values that might be unreachable.
///
/// Since these are known to potentially be unreachable, this is our
/// candidate set to drop. Reachability in this case, is just checking
/// if the global variable is referenced by any instructions. That offset
/// into the global namespace is the only way that globals get referenced.
#[derive(Default, Debug, PartialEq, Eq, Serialize, Deserialize, Clone)]
pub struct FreeList {
    // Slots which are potentially unreachable.
    pub(crate) shadowed_slots: Vec<usize>,

    // Slots which represent lambda lifted functions.
    pub(crate) lambda_lifted: Vec<usize>,

    // Candidates a collection found still in use, looked at again by the next
    #[serde(default)]
    pub(crate) survivors: Vec<usize>,

    // Once the above slots have been deemed definitely unreachable,
    // we put them here. This is now the candidate set of variables
    // to fill in from. We don't have to slot at the back, we can
    // slot in over the things that have filled up otherwise.
    pub(crate) free_list: Vec<usize>,

    pub(crate) threshold: usize,

    pub(crate) multiplier: usize,

    pub(crate) epoch: usize,

    pub(crate) recently_freed: HashSet<usize>,
}

impl FreeList {
    pub fn add_shadowed(&mut self, val: usize) {
        self.shadowed_slots.push(val);
    }

    pub fn pop_next_free(&mut self) -> Option<usize> {
        self.free_list.pop().map(|x| {
            self.recently_freed.insert(x);
            x
        })
    }

    pub fn clear_recently_freed(&mut self) {
        self.recently_freed.clear();
    }

    pub fn shadowed_count(&self) -> usize {
        self.shadowed_slots.len()
    }

    // Counts the candidates made since the last collection
    pub fn should_collect(&self) -> bool {
        self.shadowed_count() + self.lambda_lifted.len() > self.threshold
    }

    pub fn increment_generation(&mut self) {
        if self.epoch == 4 {
            self.threshold = 100;
            self.epoch = 1;
        } else {
            self.threshold *= self.multiplier;
            self.epoch += 1;
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SymbolMap {
    values: Vec<InternedString>,
    map: FxHashMap<InternedString, usize>,
    // TODO:
    // This definitely does not need to be this way, and also it
    // can be locked during the entire duration of the compilation
    // process
    pub(crate) free_list: FreeList,

    // Names the last compile never `set!`.
    pub(crate) non_mutable: Vec<InternedString>,
    // Indices of those that no later compile can `set!` either, see `is_closed_global`.
    pub(crate) closed_globals: HashSet<usize>,
    // Indices compiled code defined
    #[serde(default)]
    defined_by_code: HashSet<usize>,
    // Names given a new slot, with the slot they had, for rolling back a failed compile
    #[serde(skip)]
    replaced: Vec<(usize, InternedString, usize)>,
}

// A name the program chose, not a builtin or one the compiler made
pub(crate) fn redefinable(ident: &InternedString) -> bool {
    let name = ident.resolve();

    // Phase 1 variables are the program's too
    if name.starts_with("#%phase1-var:") {
        return true;
    }

    !(name.starts_with("#%")
        || name.starts_with("##")
        || name.starts_with("__module-")
        || name.starts_with("%-builtin-module")
        || crate::steel_vm::primitives::PRELUDE_INTERNED_STRINGS.with(|x| x.contains(ident)))
}

impl Default for SymbolMap {
    fn default() -> Self {
        Self::new()
    }
}

impl SymbolMap {
    pub fn new() -> Self {
        SymbolMap {
            values: Vec::new(),
            map: FxHashMap::default(),
            free_list: FreeList {
                threshold: 100,
                multiplier: 2,
                epoch: 1,
                ..Default::default()
            },
            non_mutable: Vec::new(),
            closed_globals: HashSet::new(),
            defined_by_code: HashSet::new(),
            replaced: Vec::new(),
        }
    }

    pub fn values(&self) -> &Vec<InternedString> {
        &self.values
    }

    pub fn map(&self) -> &FxHashMap<InternedString, usize> {
        &self.map
    }

    pub fn set_non_mutable(&mut self, value: Vec<InternedString>) {
        self.non_mutable = value;
    }

    pub fn len(&self) -> usize {
        self.values.len()
    }

    pub fn is_empty(&self) -> bool {
        self.values.is_empty()
    }

    /// A compile succeeded: nothing it replaced is rolled back
    pub(crate) fn clear_replaced(&mut self) {
        self.replaced.clear();
    }

    pub fn roll_back(&mut self, index: usize) {
        for value in self.values.drain(index..) {
            self.map.remove(&value);
        }
        self.free_list.lambda_lifted.retain(|x| *x < index);
        self.free_list.shadowed_slots.retain(|x| *x < index);

        // A name the failed compile defined again means what it meant before
        while let Some((idx, name, prev)) = self.replaced.last().copied() {
            if idx < index {
                break;
            }

            self.replaced.pop();

            if prev < index {
                self.map.insert(name, prev);
                self.free_list.shadowed_slots.retain(|x| *x != prev);
            }
        }
    }

    // A freed slot's name, if it still names it, is no longer defined
    pub(crate) fn forget_slot(&mut self, slot: usize) {
        if let Some(name) = self.values.get(slot) {
            if self.map.get(name) == Some(&slot) {
                self.map.remove(name);
            }
        }
    }

    pub fn contains(&mut self, ident: InternedString) -> bool {
        self.map.contains_key(&ident)
    }

    // A definition in compiled code. Defining a global again, like at the repl, assigns
    // its slot, so code compiled before refers to the new value. A registered value
    // keeps getting a slot of its own.
    pub fn define(&mut self, ident: &InternedString) -> usize {
        if let Some(idx) = self.map.get(ident).copied() {
            if self.defined_by_code.contains(&idx) && redefinable(ident) {
                self.closed_globals.remove(&idx);
                return idx;
            }
        }

        let idx = self.add(ident);
        self.defined_by_code.insert(idx);
        idx
    }

    pub fn add(&mut self, ident: &InternedString) -> usize {
        // Check the free list for the next value. If the free list has an open slot
        // then we should take that. Otherwise, just insert it at the end.
        let idx = self
            .free_list
            .pop_next_free()
            .unwrap_or_else(|| self.values.len());

        // `closed_globals` holds indices and accumulates across compilation
        // units, but indices are recycled through the free list. Clear the mark
        // on (re)binding so it only describes the symbol now in the slot, since
        // callers bake the values of closed globals into generated code. The
        // reify pass adds it back if the new symbol qualifies.
        self.closed_globals.remove(&idx);
        self.defined_by_code.remove(&idx);

        // Only the compile that made it names one, so it can go once nothing
        // that compile made can run
        if crate::compiler::program::is_lifted_name(ident.resolve()) {
            self.free_list.lambda_lifted.push(idx);
        }

        let prev = self.map.insert(*ident, idx);

        // There was something there previously.
        // And now that we're overriding it, go ahead and put
        // it in the shadowed_slots.
        if let Some(prev) = prev {
            self.free_list.add_shadowed(prev);
            self.replaced.push((idx, *ident, prev));
        }

        // If this is going in at the end, then we just slot it in there.
        // Otherwise, we need to overwrite the existing global slot.
        if idx == self.values.len() {
            // Add the values so we can do a backwards resolution
            self.values.push(*ident);
        } else {
            self.values[idx] = *ident;
        }

        idx
    }

    // fallible
    pub fn get(&self, ident: &InternedString) -> Result<usize> {
        self.map
            .get(ident)
            .copied()
            .ok_or_else(throw!(FreeIdentifier => "Cannot reference an identifier before its definition: {}", ident.resolve()))
    }
}

#[cfg(test)]
impl SymbolMap {
    /// What isn't saved with it: a compile's rollback, empty between compiles
    pub(crate) fn unsaved_state(&self) -> Vec<(&'static str, String)> {
        vec![("replaced", self.replaced.len().to_string())]
    }
}
