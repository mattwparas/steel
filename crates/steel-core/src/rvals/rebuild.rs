use super::{Result, SteelVal};
use crate::gc::Gc;
use crate::values::lists::Pair;
use rustc_hash::FxHashMap;

pub(crate) enum Part {
    Keep,
    Replace(SteelVal),
    // Rebuild a list, pair, vector or hash map from its rebuilt elements
    Elements,
    // Replace it with this value, rebuilt
    Rebuild(SteelVal),
}

enum Step {
    Visit(SteelVal),
    Build(SteelVal),
    Finish(SteelVal, SteelVal),
}

// Shared containers are only remembered past this many values, so small data skips the table
const SHARING_PAST: usize = 4096;

fn container_identity(value: &SteelVal) -> Option<(u8, usize, usize)> {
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

// A hash map's elements are each key followed by its value
fn container_elements(value: &SteelVal) -> Option<Vec<SteelVal>> {
    Some(match value {
        SteelVal::ListV(l) => l.iter().cloned().collect(),
        SteelVal::VectorV(v) => v.iter().cloned().collect(),
        SteelVal::Pair(p) => vec![p.car(), p.cdr()],
        SteelVal::HashMapV(m) => m.iter().flat_map(|(k, v)| [k.clone(), v.clone()]).collect(),
        _ => return None,
    })
}

// Returns `None` when nothing changes. Iterative, since data can be deeper than the stack,
// and each shared part is rebuilt once so shared data stays small. With `doing`, checks the
// limits as it goes.
pub(crate) fn rebuild_value(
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
                if let Some(key) = container_identity(value) {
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
                    if let Some(new) = container_identity(&value).and_then(|key| rebuilt.get(&key)) {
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
                        let Some(elements) = container_elements(&value) else {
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
                let elements = container_elements(&value).expect("only containers are built");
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
