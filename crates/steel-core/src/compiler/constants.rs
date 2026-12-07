use crate::gc::shared::MutContainer;

// #[cfg(not(feature = "triomphe"))]
// use crate::gc::shared::ShareableMut;

#[cfg(not(feature = "sync"))]
use crate::gc::shared::ShareableMut;

use crate::gc::{Shared, SharedMut};
use crate::parser::tryfrom_visitor::TryFromExprKindForSteelVal;
use crate::rvals::{
    into_serializable_value, Result, SerializableSteelVal, SerializationContext, SteelVal,
};

use crate::parser::{
    ast::ExprKind,
    parser::{ParseError, Parser},
};

use alloc::sync::Arc;

use arc_swap::ArcSwap;
use rustc_hash::FxHashMap;
// TODO add the serializing and deserializing for constants
use serde::{Deserialize, Serialize};
use steel_parser::parser::{lower_entire_ast, SourceId};

// Shared constant map - for repeated in memory execution of a program, this is going to share the same
// underlying representation.
#[derive(Debug)]
pub struct ConstantMap {
    map: SharedMut<FxHashMap<SteelVal, usize>>,
    values: SharedMut<Vec<SteelVal>>,
    // TODO: Flush to these values after a compilation. - maybe have two of them to
    reified_values: Arc<ArcSwap<Vec<SteelVal>>>,
}

#[derive(Serialize, Deserialize)]
pub struct SerializableConstantMap(Vec<u8>);

impl Default for ConstantMap {
    fn default() -> Self {
        Self::new()
    }
}

impl Clone for ConstantMap {
    fn clone(&self) -> Self {
        Self {
            values: Shared::clone(&self.values),
            map: Shared::clone(&self.map),
            reified_values: Arc::clone(&self.reified_values),
        }
    }
}

impl ConstantMap {
    /// Its values, for a heap snapshot
    pub(crate) fn values(&self) -> Vec<SteelVal> {
        self.values.read().clone()
    }

    // Its tables, counting each value as one slot: the values are heap data
    pub(crate) fn report_bytes(&self) -> usize {
        let slot = core::mem::size_of::<SteelVal>();
        let values = self.values.read().capacity() * slot;
        let reified = self.reified_values.load().capacity() * slot;
        let map = self.map.read().capacity() * (slot + core::mem::size_of::<usize>() + 1);
        values + reified + map
    }
}

impl ConstantMap {
    pub fn new() -> ConstantMap {
        ConstantMap {
            values: Shared::new(MutContainer::new(Vec::new())),
            map: Shared::new(MutContainer::new(FxHashMap::default())),
            // Does this help at all?
            reified_values: Arc::new(ArcSwap::from_pointee(Vec::new())),
        }
    }

    pub fn flush(&self) {
        let values = self.values.read();
        if values.len() != self.reified_values.load().len() {
            self.reified_values.store(Arc::new(values.clone()));
        }
    }

    pub fn deep_clone(&self) -> ConstantMap {
        Self {
            map: Shared::new(MutContainer::new(
                self.map
                    .read()
                    .iter()
                    .map(|x| (x.0.clone(), x.1.clone()))
                    .collect(),
            )),
            values: Shared::new(MutContainer::new(
                self.values.read().iter().cloned().collect(),
            )),
            reified_values: Arc::new(ArcSwap::from_pointee(
                self.values.read().iter().cloned().collect(),
            )),
        }
    }

    pub(crate) fn into_serializable_map(self) -> SerializableConstantMap {
        SerializableConstantMap(self.to_bytes().unwrap())
    }

    pub fn to_serializable_vec(
        &self,
        ctx: &mut SerializationContext,
    ) -> Vec<crate::rvals::SerializedId> {
        self.values
            .read()
            .iter()
            .cloned()
            .map(|x| into_serializable_value(x, ctx))
            .collect::<Result<_>>()
            .unwrap()
    }

    pub fn from_vec(vec: Vec<SteelVal>) -> ConstantMap {
        ConstantMap {
            map: Shared::new(MutContainer::new(
                vec.clone()
                    .into_iter()
                    .enumerate()
                    .map(|x| (x.1, x.0))
                    .collect(),
            )),
            values: Shared::new(MutContainer::new(vec.clone())),
            reified_values: Arc::new(ArcSwap::from_pointee(vec)),
        }
    }

    fn to_constant_expr_map(&self) -> Vec<String> {
        self.values
            .read()
            .iter()
            .map(|x| match x {
                SteelVal::StringV(s) => {
                    format!("{:?}", s)
                }
                SteelVal::CharV(c) => {
                    format!("#\\{c}")
                }
                _ => x.to_string(),
            })
            .collect()
    }

    pub fn to_bytes(&self) -> Result<Vec<u8>> {
        let str_vector = self.to_constant_expr_map();
        // println!("{:?}", str_vector);
        let result = crate::values::serde::bincode_to_vec(&str_vector);

        Ok(result.unwrap())
    }

    pub fn from_serialized(map: SerializableConstantMap) -> Result<Self> {
        Self::from_bytes(&map.0)
    }

    pub fn from_bytes(encoded: &[u8]) -> Result<ConstantMap> {
        let str_vector: Vec<String> = bincode::deserialize(encoded).unwrap();

        str_vector
            .into_iter()
            .map(|x| {
                // Parse the input
                let parsed: core::result::Result<Vec<ExprKind>, ParseError> =
                    Parser::new_flat(&x, SourceId::none()).collect();
                let mut parsed = parsed?;

                lower_entire_ast(&mut parsed[0])?;

                // println!("{}", &parsed[0]);

                TryFromExprKindForSteelVal::try_from_expr_kind(parsed[0].clone())

                // Ok(SteelVal::try_from(parsed[0].clone()).unwrap())
            })
            .collect::<Result<Vec<_>>>()
            .map(Self::from_vec)
    }

    // pub fn from_bytes(encoded: &[u8]) -> ConstantMap {
    //     bincode::deserialize(encoded).unwrap()
    // }
}

impl ConstantMap {
    pub fn add(&mut self, val: SteelVal) -> usize {
        let idx = self.len();
        self.values.write().push(val.clone());

        // TODO: Consider just storing the hash code, not the actual value.
        self.map.write().insert(val, idx);

        idx
    }

    // Fallible
    #[inline(always)]
    pub fn get(&self, idx: usize) -> SteelVal {
        // Just check if the values are the same. Otherwise, push down to the proper one?

        // if let Some(value) = self.local_values.get(idx) {
        //     return value.clone();
        // } else {
        //     self.local_values = self.reified_values.load().to_vec();
        //     self.local_values[idx].clone()
        // }

        self.values.read()[idx].clone()
    }

    pub fn get_value(&self, idx: usize) -> SteelVal {
        self.reified_values.load()[idx].clone()
        // self.values.read()[idx].clone()
    }

    pub fn get_map<T>(&self, idx: usize, func: impl FnOnce(&SteelVal) -> T) -> T {
        // let value = &self.values.read()[idx];
        let value = &self.reified_values.load()[idx];
        func(value)
    }

    pub fn try_get(&self, idx: usize) -> Option<SteelVal> {
        self.values.read().get(idx).cloned()
    }

    /// Puts `value` at `idx` instead of what is there, which `add` put there.
    pub(crate) fn replace(&mut self, idx: usize, value: SteelVal) {
        let old = core::mem::replace(&mut self.values.write()[idx], value.clone());
        let mut map = self.map.write();
        if map.get(&old) == Some(&idx) {
            map.remove(&old);
        }
        map.insert(value, idx);
        drop(map);
        self.reified_values
            .store(Arc::new(self.values.read().iter().cloned().collect()));
    }

    // Replace with existing constants if they already exist
    fn walk_constants(&mut self, val: &SteelVal) -> Option<SteelVal> {
        match val {
            SteelVal::ListV(l) => Some(SteelVal::ListV(
                l.iter()
                    .map(|value| {
                        let idx = self.add_or_get(value.clone());

                        self.get(idx)
                    })
                    .collect(),
            )),
            SteelVal::VectorV(v) => Some(SteelVal::VectorV(
                v.iter()
                    .map(|value| {
                        let idx = self.add_or_get(value.clone());
                        self.get(idx)
                    })
                    .collect(),
            )),
            // A dotted list's elements and its tail, so a symbol in it is the interned one.
            // The pairs in between aren't constants of their own.
            SteelVal::Pair(_) => {
                let mut elements = Vec::new();
                let mut rest = val.clone();

                while let SteelVal::Pair(pair) = &rest {
                    let idx = self.add_or_get(pair.car());
                    elements.push(self.get(idx));
                    let cdr = pair.cdr();
                    rest = cdr;
                }

                let idx = self.add_or_get(rest);
                let tail = self.get(idx);

                Some(elements.into_iter().rev().fold(tail, |cdr, car| {
                    crate::values::lists::Pair::cons(car, cdr).into()
                }))
            }
            _ => None,
        }
    }

    // This is certainly not what we want. This time complexity is
    // questionable
    pub fn add_or_get(&mut self, val: SteelVal) -> usize {
        // Deeply nested data is kept whole, as sharing each part of it would take time
        // quadratic in how deep it is
        if nested_deeper_than(&val, 512) {
            let val = self.intern_symbols(val);
            let idx = self.map.write().get(&val).copied();
            return idx.unwrap_or_else(|| self.add(val));
        }

        self.add_or_get_value(val)
    }

    fn add_or_get_value(&mut self, mut val: SteelVal) -> usize {
        if let SteelVal::ListV(_) | SteelVal::VectorV(_) | SteelVal::Pair(_) = &val {
            if let Some(new_list) = self.walk_constants(&val) {
                val = new_list;
            };
        }

        let idx = self.map.write().get(&val).copied();

        if let Some(idx) = idx {
            idx
        } else {
            self.add(val)
        }
    }

    /// A datum from syntax, with each symbol the interned one under the name the code
    /// gave it, without a module's prefix. `None` when nothing changes.
    pub(crate) fn written_symbols(&mut self, value: &SteelVal) -> Option<SteelVal> {
        use crate::compiler::modules::{MANGLER_PREFIX, MANGLER_SEPARATOR};
        use crate::gc::Gc;

        match value {
            SteelVal::SymbolV(name) => {
                let written = match name.as_str().find(MANGLER_SEPARATOR) {
                    Some(i) if name.starts_with(MANGLER_PREFIX) => {
                        &name.as_str()[i + MANGLER_SEPARATOR.len()..]
                    }
                    _ => name.as_str(),
                };

                let index = self.add_or_get(SteelVal::SymbolV(written.into()));
                let interned = self.get(index);

                (!interned.ptr_eq(value)).then_some(interned)
            }
            SteelVal::ListV(l) => {
                let changed: Vec<Option<SteelVal>> =
                    l.iter().map(|x| self.written_symbols(x)).collect();

                changed.iter().any(Option::is_some).then(|| {
                    SteelVal::ListV(
                        l.iter()
                            .zip(changed)
                            .map(|(old, new)| new.unwrap_or_else(|| old.clone()))
                            .collect(),
                    )
                })
            }
            // Along the cdrs in a loop, which is as long as the list
            SteelVal::Pair(_) => {
                let mut changed = false;
                let mut elements = Vec::new();
                let mut rest = value.clone();

                while let SteelVal::Pair(pair) = &rest {
                    let car = self.written_symbols(pair.car_ref());
                    changed |= car.is_some();
                    elements.push(car.unwrap_or_else(|| pair.car()));
                    let cdr = pair.cdr();
                    rest = cdr;
                }

                let tail = match self.written_symbols(&rest) {
                    Some(tail) => {
                        changed = true;
                        tail
                    }
                    None => rest,
                };

                changed.then(|| {
                    elements.into_iter().rev().fold(tail, |cdr, car| {
                        crate::values::lists::Pair::cons(car, cdr).into()
                    })
                })
            }
            SteelVal::VectorV(v) => {
                let changed: Vec<Option<SteelVal>> =
                    v.iter().map(|x| self.written_symbols(x)).collect();

                changed.iter().any(Option::is_some).then(|| {
                    SteelVal::VectorV(
                        Gc::new(
                            v.iter()
                                .zip(changed)
                                .map(|(old, new)| new.unwrap_or_else(|| old.clone()))
                                .collect::<crate::values::Vector<_>>(),
                        )
                        .into(),
                    )
                })
            }
            _ => None,
        }
    }

    /// `value` with each symbol in it, including in lists, vectors and hash
    /// maps, replaced by the interned one. Symbols are `eq?` only when they are
    /// the same object, so a symbol made at runtime has to come from here to be
    /// `eq?` to the same symbol written in the program.
    pub fn intern_symbols(&mut self, value: SteelVal) -> SteelVal {
        use crate::gc::Gc;

        // What's left to do, last first, and what's done: the values interned so far, the
        // last of them a container's when it's built
        enum Task {
            Visit(SteelVal),
            List(usize),
            // The cars, then the tail
            Pairs(usize),
            Vector(usize),
            // The keys and values, each key before its value
            HashMap(usize),
        }

        let mut tasks = vec![Task::Visit(value)];
        let mut done: Vec<SteelVal> = Vec::new();

        while let Some(task) = tasks.pop() {
            match task {
                Task::Visit(value) => match value {
                    SteelVal::SymbolV(_) => {
                        let idx = self.add_or_get(value);
                        done.push(self.get(idx));
                    }
                    SteelVal::ListV(l) => {
                        tasks.push(Task::List(l.len()));
                        let items = l.iter().cloned().collect::<Vec<_>>();
                        tasks.extend(items.into_iter().rev().map(Task::Visit));
                    }
                    SteelVal::Pair(_) => {
                        let mut cars = Vec::new();
                        let mut rest = value;

                        while let SteelVal::Pair(pair) = &rest {
                            cars.push(pair.car());
                            let cdr = pair.cdr();
                            rest = cdr;
                        }

                        tasks.push(Task::Pairs(cars.len()));
                        tasks.push(Task::Visit(rest));
                        tasks.extend(cars.into_iter().rev().map(Task::Visit));
                    }
                    SteelVal::VectorV(v) => {
                        tasks.push(Task::Vector(v.len()));
                        tasks.extend(v.iter().rev().cloned().map(Task::Visit));
                    }
                    SteelVal::HashMapV(m) => {
                        tasks.push(Task::HashMap(m.len()));
                        let entries = m.iter().collect::<Vec<_>>();
                        for (k, v) in entries.into_iter().rev() {
                            tasks.push(Task::Visit(v.clone()));
                            tasks.push(Task::Visit(k.clone()));
                        }
                    }
                    other => done.push(other),
                },
                Task::List(n) => {
                    let items = done.split_off(done.len() - n);
                    done.push(SteelVal::ListV(items.into_iter().collect()));
                }
                Task::Pairs(n) => {
                    let tail = done.pop().unwrap();
                    let cars = done.split_off(done.len() - n);
                    done.push(cars.into_iter().rev().fold(tail, |cdr, car| {
                        crate::values::lists::Pair::cons(car, cdr).into()
                    }));
                }
                Task::Vector(n) => {
                    let items = done.split_off(done.len() - n);
                    done.push(SteelVal::VectorV(
                        Gc::new(items.into_iter().collect::<crate::values::Vector<_>>()).into(),
                    ));
                }
                Task::HashMap(n) => {
                    let items = done.split_off(done.len() - 2 * n);
                    let mut items = items.into_iter();
                    let mut map = crate::values::HashMap::new();
                    while let (Some(k), Some(v)) = (items.next(), items.next()) {
                        map.insert(k, v);
                    }
                    done.push(SteelVal::HashMapV(Gc::new(map).into()));
                }
            }
        }

        done.pop().unwrap()
    }

    pub fn len(&self) -> usize {
        self.values.read().len()
    }

    pub fn is_empty(&self) -> bool {
        self.values.read().is_empty()
    }

    pub fn roll_back(&mut self, idx: usize) {
        self.values.write().truncate(idx);
    }

    #[cfg(test)]
    pub fn clear(&mut self) {
        self.values.write().clear()
    }
}

#[cfg(test)]
pub mod constant_table_tests {
    use super::*;

    #[test]
    fn run_tests_constant_map() {
        let mut instance = ConstantMap::new();
        test_add(&mut instance);

        let mut instance = ConstantMap::new();
        test_get(&mut instance);
    }

    fn test_add(instance: &mut ConstantMap) {
        assert_eq!(instance.len(), 0);
        let val1 = SteelVal::BoolV(true);
        let val2 = SteelVal::BoolV(false);
        assert_eq!(instance.add(val1), 0);
        assert_eq!(instance.add(val2), 1);
    }

    fn test_get(instance: &mut ConstantMap) {
        assert_eq!(instance.len(), 0);
        let val1 = SteelVal::BoolV(true);
        let val2 = SteelVal::BoolV(false);
        assert_eq!(instance.add(val1), 0);
        assert_eq!(instance.add(val2), 1);

        assert_eq!(instance.get(0), SteelVal::BoolV(true));
        assert_eq!(instance.get(1), SteelVal::BoolV(false));
    }
}

// Whether lists and vectors nest more than `limit` deep, found without recursing
fn nested_deeper_than(value: &SteelVal, limit: usize) -> bool {
    let mut pending = vec![(value, 0)];

    while let Some((value, depth)) = pending.pop() {
        if depth > limit {
            return true;
        }

        match value {
            SteelVal::ListV(l) => pending.extend(l.iter().map(|x| (x, depth + 1))),
            SteelVal::VectorV(v) => pending.extend(v.iter().map(|x| (x, depth + 1))),
            SteelVal::Pair(p) => {
                pending.extend([(p.car_ref(), depth + 1), (p.cdr_ref(), depth + 1)])
            }
            _ => {}
        }
    }

    false
}
