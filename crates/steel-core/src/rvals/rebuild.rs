// Rebuilding a value part by part, without recursion

use super::{Result, SteelVal};
use crate::gc::Gc;
use crate::values::lists::Pair;
use rustc_hash::FxHashMap;

/// What `rebuild` does with a value it meets
pub(crate) enum Part {
    /// Keeps it
    Keep,
    /// Puts this in its place
    Replace(SteelVal),
    /// Rebuilds a list, pair, vector or hash map from its rebuilt elements
    Elements,
    /// Puts this in its place, rebuilt
    Rebuild(SteelVal),
}

enum Step {
    Visit(SteelVal),
    // A container, once its elements are done
    Build(SteelVal),
    // What `Part::Rebuild` put in place of the first, once it's done
    Finish(SteelVal, SteelVal),
}

// Containers met again are rebuilt once past this many values, so small data doesn't pay
// for the table
const SHARING_PAST: usize = 4096;

fn identity(value: &SteelVal) -> Option<(u8, usize, usize)> {
    match value {
        SteelVal::ListV(l) if !l.is_empty() => {
            let (run, count) = l.identity_tuple();
            Some((0, run, count))
        }
        SteelVal::VectorV(v) => Some((1, v.0.as_ptr() as usize, 0)),
        SteelVal::Pair(p) => Some((2, Gc::as_ptr(p) as usize, 0)),
        SteelVal::HashMapV(m) => Some((3, m.0.as_ptr() as usize, 0)),
        SteelVal::SyntaxObject(s) => Some((4, Gc::as_ptr(s) as usize, 0)),
        _ => None,
    }
}

// A container's elements, a hash map's as each key then its value
fn elements(value: &SteelVal) -> Option<Vec<SteelVal>> {
    Some(match value {
        SteelVal::ListV(l) => l.iter().cloned().collect(),
        SteelVal::VectorV(v) => v.iter().cloned().collect(),
        SteelVal::Pair(p) => vec![p.car(), p.cdr()],
        SteelVal::HashMapV(m) => m.iter().flat_map(|(k, v)| [k.clone(), v.clone()]).collect(),
        _ => return None,
    })
}

/// `value` rebuilt from the bottom up, with `part` deciding what happens to each value
/// met, and `built` given each container once its elements are done, along with the new
/// one, or `None` when none of its elements changed. `None` when nothing changes.
///
/// Without recursion, as data can be deeper than the stack. A part met again is rebuilt
/// once, so data that shares parts stays as small as it was. With `doing`, the limits are
/// checked as it goes.
pub(crate) fn rebuild(
    value: &SteelVal,
    doing: Option<&str>,
    mut part: impl FnMut(&SteelVal) -> Result<Part>,
    mut built: impl FnMut(&SteelVal, Option<SteelVal>) -> Option<SteelVal>,
) -> Result<Option<SteelVal>> {
    let mut steps = vec![Step::Visit(value.clone())];
    let mut done: Vec<Option<SteelVal>> = Vec::new();
    let mut rebuilt = FxHashMap::<(u8, usize, usize), Option<SteelVal>>::default();
    let mut seen = 0usize;

    let remember =
        |rebuilt: &mut FxHashMap<_, _>, seen: usize, value: &SteelVal, new: &Option<SteelVal>| {
            if seen > SHARING_PAST {
                if let Some(key) = identity(value) {
                    rebuilt.insert(key, new.clone());
                }
            }
        };

    while let Some(step) = steps.pop() {
        if let Some(doing) = doing {
            crate::limits::check_now_and_then(doing)?;
        }

        match step {
            Step::Visit(value) => {
                seen += 1;
                if seen > SHARING_PAST {
                    if let Some(new) = identity(&value).and_then(|key| rebuilt.get(&key)) {
                        done.push(new.clone());
                        continue;
                    }
                }

                match part(&value)? {
                    Part::Keep => done.push(None),
                    Part::Replace(new) => done.push(Some(new)),
                    Part::Rebuild(inner) => {
                        steps.push(Step::Finish(value, inner.clone()));
                        steps.push(Step::Visit(inner));
                    }
                    Part::Elements => {
                        let Some(elements) = elements(&value) else {
                            done.push(None);
                            continue;
                        };
                        steps.push(Step::Build(value));
                        steps.extend(elements.into_iter().rev().map(Step::Visit));
                    }
                }
            }
            Step::Finish(value, inner) => {
                let new = Some(done.pop().flatten().unwrap_or(inner));
                remember(&mut rebuilt, seen, &value, &new);
                done.push(new);
            }
            Step::Build(value) => {
                let elements = elements(&value).expect("only containers are built");
                let parts = done.split_off(done.len() - elements.len());
                let new = if parts.iter().any(Option::is_some) {
                    let mut items = elements
                        .into_iter()
                        .zip(parts)
                        .map(|(old, new)| new.unwrap_or(old));
                    Some(match &value {
                        SteelVal::ListV(_) => SteelVal::ListV(items.collect()),
                        SteelVal::VectorV(_) => SteelVal::VectorV(
                            Gc::new(items.collect::<crate::values::Vector<_>>()).into(),
                        ),
                        SteelVal::Pair(_) => {
                            let car = items.next().unwrap();
                            Pair::cons(car, items.next().unwrap()).into()
                        }
                        _ => {
                            let mut map = crate::values::HashMap::new();
                            while let (Some(k), Some(v)) = (items.next(), items.next()) {
                                map.insert(k, v);
                            }
                            SteelVal::HashMapV(Gc::new(map).into())
                        }
                    })
                } else {
                    None
                };
                let new = built(&value, new);
                remember(&mut rebuilt, seen, &value, &new);
                done.push(new);
            }
        }
    }

    Ok(done.pop().flatten())
}
