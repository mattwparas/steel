use crate::gc::shared::{MutableContainer, ShareableMut};
use crate::steel_vm::builtin::{get_builtin_function_name, get_mutable_function_name};
use crate::steel_vm::{builtin::get_function_name, vm::Continuation, vm::ContinuationMark};
use crate::values::lists::Pair;
use num_bigint::BigInt;
use std::{cell::Cell, collections::VecDeque};
use steel_parser::bignum::int_to_string;

use rustc_hash::{FxHashMap, FxHashSet};

use super::*;

#[derive(Default)]
// Keep track of any reference counted values that are visited, in a pointer
pub(super) struct CycleDetector {
    // Recording things that have already been seen
    cycles: FxHashMap<(usize, usize), usize>,

    // Values captured in cycles
    values: Vec<SteelVal>,

    depth: usize,

    external: bool,

    // Values printed so far, and whether printing stopped because the memory
    // budget went over or an interrupt came: a value that shares its parts prints
    // them each time, so a small one can print as something huge
    printed: usize,
    stopped: bool,

    // How many hash maps the one being printed is inside, for its indentation
    indent: usize,
}

/// Specifies how to format for the `format_with_cycles` function.
#[derive(PartialEq)]
enum FormatType {
    Normal,
    TopLevel,
}

impl CycleDetector {
    pub(super) fn detect_and_display_cycles(
        val: &SteelVal,
        f: &mut fmt::Formatter,
        external: bool,
    ) -> fmt::Result {
        // Consider using one shared queue here
        let mut queue = Vec::new();

        let mut bfs_detector = CycleCollector {
            visited: FxHashSet::default(),
            cycles: FxHashMap::default(),
            values: Vec::new(),
            queue: &mut queue,
            found_mutable: false,
            seen: 0,
            shared: FxHashSet::default(),
        };

        bfs_detector.push_back(val.clone());

        bfs_detector.visit();

        CycleDetector {
            cycles: bfs_detector.cycles,
            values: bfs_detector.values,
            depth: 0,
            external,
            printed: 0,
            stopped: false,
            indent: 0,
        }
        .start_format(val, f)
    }

    fn start_format(mut self, val: &SteelVal, f: &mut fmt::Formatter) -> fmt::Result {
        for node in core::mem::take(&mut self.values) {
            let id = match &node {
                SteelVal::CustomStruct(c) => {
                    let ptr_addr = c.as_ptr() as usize;
                    self.cycles.get(&(ptr_addr, 0)).unwrap()
                }
                SteelVal::MutableStruct(c) => {
                    let ptr_addr = c.as_ptr() as usize;
                    self.cycles.get(&(ptr_addr, 0)).unwrap()
                }
                SteelVal::HeapAllocated(b) => {
                    let ptr_addr = b.as_ptr_usize();
                    self.cycles.get(&(ptr_addr, 0)).unwrap()
                }
                SteelVal::ListV(l) => {
                    let ptr_addr = l.identity_tuple();
                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::VectorV(l) => {
                    let ptr_addr = (l.0.as_ptr() as usize, 0);

                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::HashMapV(l) => {
                    let ptr_addr = (l.0.as_ptr() as usize, 0);

                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::HashSetV(l) => {
                    let ptr_addr = (l.0.as_ptr() as usize, 0);

                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::Custom(l) => {
                    let ptr_addr = (l.as_ptr() as usize, 0);

                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::Boxed(b) => {
                    let ptr_addr = (b.as_ptr() as usize, 0);

                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::SyntaxObject(s) => {
                    let ptr_addr = (s.as_ptr() as usize, 0);

                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::MutableVector(v) => {
                    let ptr_addr = (v.as_ptr_usize(), 0);

                    self.cycles.get(&ptr_addr).unwrap()
                }
                SteelVal::Pair(p) => {
                    let ptr_addr = (p.as_ptr() as usize, 0);
                    self.cycles.get(&ptr_addr).unwrap()
                }
                _ => {
                    unreachable!()
                }
            };

            write!(f, "#{id}=")?;
            self.format_with_cycles(&node, f, FormatType::TopLevel)?;
            writeln!(f)?;
        }

        if !self.values.contains(val) {
            self.format_with_cycles(val, f, FormatType::Normal)?;
        }

        Ok(())
    }

    fn format_with_cycles(
        &mut self,
        val: &SteelVal,
        f: &mut fmt::Formatter,
        format_type: FormatType,
    ) -> fmt::Result {
        if self.stopped {
            return Ok(());
        }
        self.printed += 1;
        // Stops with what it has printed, rather than an error, which
        // `to_string` would panic on. `to-string` raises the error after.
        // An interrupt is left for the run to raise. Memory is checked each value, as one
        // can be a large string printed again and again
        if crate::limits::check_memory("printing").is_err()
            || (self.printed.is_multiple_of(1024) && crate::limits::interrupt_pending())
        {
            self.stopped = true;
            return write!(f, "...");
        }

        self.depth += 1;

        if self.depth > 128 {
            self.depth -= 1;
            return write!(f, "...");
        }

        let res = match val {
            BoolV(b) => write!(f, "#{b}"),
            NumV(x) => write!(f, "{}", RealLiteral::Float((*x).into())),
            IntV(x) => write!(f, "{x}"),
            BigNum(b) => f.write_str(&int_to_string(b, 10)),
            Rational(x) => write!(f, "{n}/{d}", n = x.numer(), d = x.denom()),
            BigRational(x) => write!(
                f,
                "{n}/{d}",
                n = int_to_string(x.numer(), 10),
                d = int_to_string(x.denom(), 10)
            ),
            Complex(x) => write!(f, "{}", x.as_ref()),
            StringV(s) if self.external => write!(f, "{s:?}"),
            StringV(s) => write!(f, "{s}"),
            ByteVector(b) => {
                write!(f, "#u8(")?;

                let bytes = b.vec.read();
                let mut iter = bytes.iter();

                if let Some(last) = iter.next_back() {
                    for byte in iter {
                        write!(f, "#x{byte:02X} ")?;
                    }

                    write!(f, "#x{last:02X}")?;
                }

                write!(f, ")")
            }
            CharV(c) if self.external => match c {
                ' ' => write!(f, "#\\space"),
                '\0' => write!(f, "#\\null"),
                '\t' => write!(f, "#\\tab"),
                '\n' => write!(f, "#\\newline"),
                '\r' => write!(f, "#\\return"),
                _ => {
                    let escape = c.escape_debug();
                    if escape.len() <= 2 {
                        // char does not need escaping
                        write!(f, "#\\{}", c)
                    } else {
                        // escape char as #\uNNNN
                        write!(f, "#\\u{:04x}", *c as u32)
                    }
                }
            },
            CharV(c) => write!(f, "{c}"),
            Pair(p) => {
                if let Some(value) = self.cycles.get(&(p.as_ptr() as usize, 0)) {
                    write!(f, "#{}#", value)
                } else {
                    write!(f, "(")?;
                    self.format_with_cycles(&p.car, f, FormatType::Normal)?;
                    write!(f, " . ")?;
                    self.format_with_cycles(&p.cdr, f, FormatType::Normal)?;
                    write!(f, ")")
                }
            }
            FuncV(func) => {
                if let Some(name) = get_function_name(*func) {
                    write!(f, "#<function:{}>", name.name)
                } else {
                    write!(f, "#<function>")
                }
            }
            MutFunc(func) => {
                if let Some(name) = get_mutable_function_name(*func) {
                    write!(f, "#<function:{}>", name.name)
                } else {
                    write!(f, "#<function>")
                }
            }

            BuiltIn(func) => {
                if let Some(name) = get_builtin_function_name(*func) {
                    write!(f, "#<function:{}>", name.name)
                } else {
                    write!(f, "#<function>")
                }
            }
            Void => write!(f, "#<void>"),
            SymbolV(s) => match crate::rvals::keyword_argument_symbol(s) {
                // A keyword argument prints as its keyword
                Some(keyword) => write!(f, "{keyword}"),
                // Written so it reads back as the symbol, as Racket writes it
                None if self.external && needs_bars(s) => {
                    write!(f, "|{}|", s.replace('\\', "\\\\").replace('|', "\\|"))
                }
                None => write!(f, "{s}"),
            },
            KeywordV(name) => write!(f, "#:{name}"),
            VectorV(lst) => {
                let mut iter = lst.iter();
                write!(f, "#(")?;

                if let Some(last) = iter.next_back() {
                    for item in iter {
                        self.format_with_cycles(item, f, FormatType::Normal)?;
                        write!(f, " ")?;
                    }
                    self.format_with_cycles(last, f, FormatType::Normal)?;
                }
                write!(f, ")")
            }
            FlatVector(lst) => {
                let mut iter = lst.iter();
                write!(f, "#(")?;

                if let Some(last) = iter.next_back() {
                    for item in iter {
                        self.format_with_cycles(item, f, FormatType::Normal)?;
                        write!(f, " ")?;
                    }
                    self.format_with_cycles(last, f, FormatType::Normal)?;
                }
                write!(f, ")")
            }
            // TODO: Somehow getting an already borrowed error here on 208
            Custom(x) => match format_type {
                FormatType::Normal => write!(
                    f,
                    "{}",
                    x.try_read()
                        .map(|x| x.display())
                        .unwrap_or(Ok(format!("#<{:p}>", x)))?
                ),
                FormatType::TopLevel => write!(f, "#<{}>", x.read().display()?),
            },
            CustomStruct(s) => match format_type {
                FormatType::Normal => {
                    if let Some(id) = self.cycles.get(&(s.as_ptr() as usize, 0)) {
                        write!(f, "#{id}#")
                    } else {
                        let guard = s;

                        {
                            if s.get(&SteelVal::KeywordV(SteelString::from("transparent")))
                                .and_then(|x| x.as_bool())
                                .unwrap_or_default()
                            {
                                write!(f, "({}", guard.name())?;

                                for i in guard.fields().iter() {
                                    write!(f, " ")?;
                                    self.format_with_cycles(i, f, FormatType::Normal)?;
                                }

                                write!(f, ")")
                            } else {
                                write!(f, "({})", guard.name())
                            }
                        }
                    }
                }
                FormatType::TopLevel => {
                    let guard = s;
                    {
                        if guard
                            .get(&SteelVal::KeywordV(SteelString::from("transparent")))
                            .and_then(|x| x.as_bool())
                            .unwrap_or_default()
                        {
                            write!(f, "({}", guard.name())?;

                            for i in guard.fields().iter() {
                                write!(f, " ")?;
                                self.format_with_cycles(i, f, FormatType::Normal)?;
                            }

                            write!(f, ")")
                        } else {
                            write!(f, "({})", guard.name())
                        }
                    }
                }
            },
            MutableStruct(s) => {
                if let (FormatType::Normal, Some(id)) =
                    (&format_type, self.cycles.get(&(s.as_ptr() as usize, 0)))
                {
                    write!(f, "#{id}#")
                } else if s.is_transparent() {
                    write!(f, "({}", s.name())?;

                    for i in s.fields().iter() {
                        write!(f, " ")?;
                        self.format_with_cycles(i, f, FormatType::Normal)?;
                    }

                    write!(f, ")")
                } else {
                    write!(f, "({})", s.name())
                }
            }
            PortV(port) => write!(f, "{}", port),
            Closure(_) => write!(f, "#<bytecode-closure>"),
            HashMapV(hm) => match self.cycles.get(&(hm.0.as_ptr() as usize, 0)) {
                Some(id) if format_type == FormatType::Normal => write!(f, "#{id}#"),
                _ => {
                    // Like `{:#?}` of the map, but in this printer, so its limits and
                    // what it knows is shared hold for what is inside
                    write!(f, "#<hashmap {{")?;
                    if !hm.is_empty() {
                        self.indent += 1;
                        for (key, value) in hm.iter() {
                            writeln!(f)?;
                            for _ in 0..self.indent {
                                write!(f, "    ")?;
                            }
                            self.format_debug(key, f)?;
                            write!(f, ": ")?;
                            self.format_debug(value, f)?;
                            write!(f, ",")?;
                        }
                        self.indent -= 1;
                        writeln!(f)?;
                        for _ in 0..self.indent {
                            write!(f, "    ")?;
                        }
                    }
                    write!(f, "}}>")
                }
            },
            IterV(_) => write!(f, "#<iterator>"),
            HashSetV(hs) => match self.cycles.get(&(hs.0.as_ptr() as usize, 0)) {
                Some(id) if format_type == FormatType::Normal => write!(f, "#{id}#"),
                _ => {
                    write!(f, "#<hashset {{")?;
                    let mut iter = hs.iter().peekable();
                    while let Some(item) = iter.next() {
                        self.format_debug(item, f)?;
                        if iter.peek().is_some() {
                            write!(f, ", ")?
                        }
                    }
                    write!(f, "}}>")
                }
            },
            FutureFunc(_) => write!(f, "#<future-func>"),
            FutureV(_) => write!(f, "#<future>"),
            BoxedFunction(b) => {
                if let Some(name) = b.name() {
                    write!(f, "#<function:{}>", name)
                } else {
                    write!(f, "#<function>")
                }
            }
            ContinuationFunction(_) => write!(f, "#<continuation>"),
            // #[cfg(feature = "jit")]
            // CompiledFunction(_) => write!(f, "#<compiled-function>"),
            ListV(l) => match format_type {
                FormatType::Normal => {
                    if let Some(value) = self.cycles.get(&l.identity_tuple()) {
                        write!(f, "#{}#", value)
                    } else {
                        write!(f, "(")?;

                        let mut iter = l.iter().peekable();

                        while let Some(item) = iter.next() {
                            self.format_with_cycles(item, f, FormatType::Normal)?;
                            if iter.peek().is_some() {
                                write!(f, " ")?
                            }
                        }
                        write!(f, ")")
                    }
                }
                FormatType::TopLevel => {
                    write!(f, "(")?;

                    let mut iter = l.iter().peekable();

                    while let Some(item) = iter.next() {
                        self.format_with_cycles(item, f, FormatType::Normal)?;
                        if iter.peek().is_some() {
                            write!(f, " ")?
                        }
                    }
                    write!(f, ")")
                }
            },
            // write!(f, "#<list {:?}>", l),
            ReducerV(_) => write!(f, "#<reducer>"),
            MutableVector(v) => match format_type {
                FormatType::Normal => {
                    if let Some(value) = self.cycles.get(&(v.as_ptr_usize(), 0)) {
                        write!(f, "#{}#", value)
                    } else {
                        write!(f, "#(")?;
                        let guard = v.inner.upgrade().unwrap();
                        let guard = guard.lock();

                        let mut iter = guard.value.iter().peekable();

                        while let Some(item) = iter.next() {
                            self.format_with_cycles(item, f, FormatType::Normal)?;
                            if iter.peek().is_some() {
                                write!(f, " ")?
                            }
                        }
                        write!(f, ")")
                    }
                }
                FormatType::TopLevel => {
                    write!(f, "#(")?;
                    let guard = v.inner.upgrade().unwrap();
                    let guard = guard.lock();

                    let mut iter = guard.value.iter().peekable();

                    while let Some(item) = iter.next() {
                        self.format_with_cycles(item, f, FormatType::Normal)?;
                        if iter.peek().is_some() {
                            write!(f, " ")?
                        }
                    }
                    write!(f, ")")
                }
            },
            SyntaxObject(s) => {
                write!(f, "#<syntax:{:?} ", s.span)?;
                self.format_debug(s.raw.as_ref().unwrap_or(&s.syntax), f)?;
                write!(f, ">")
            }
            BoxedIterator(_) => write!(f, "#<iterator>"),
            Boxed(b) => {
                let value = b.read().clone();
                write!(f, "'#&")?;
                self.format_with_cycles(&value, f, FormatType::Normal)
            }
            Reference(x) => write!(f, "{}", x.format()?),
            HeapAllocated(b) => {
                let maybe_id = self.cycles.get(&(b.as_ptr_usize(), 0));
                match (maybe_id, format_type) {
                    (Some(id), FormatType::Normal) => {
                        write!(f, "#{id}#")
                    }
                    _ => {
                        write!(f, "'#&")?;
                        self.format_with_cycles(&b.get(), f, FormatType::Normal)
                    }
                }
            }
        };

        self.depth -= 1;

        res
    }

    // As `{:?}` prints it, in this printer
    fn format_debug(&mut self, val: &SteelVal, f: &mut fmt::Formatter) -> fmt::Result {
        if let SymbolV(_) | ListV(_) | VectorV(_) = val {
            write!(f, "'")?;
        }
        let external = core::mem::replace(&mut self.external, true);
        let res = self.format_with_cycles(val, f, FormatType::Normal);
        self.external = external;
        res
    }
}

pub(crate) struct SteelCycleCollector {
    cycles: FxHashMap<(usize, usize), usize>,
    values: List<SteelVal>,
}

impl Custom for SteelCycleCollector {}

impl SteelCycleCollector {
    pub fn from_root(value: SteelVal) -> Self {
        let mut queue = Vec::new();

        let mut collector = CycleCollector {
            visited: FxHashSet::default(),
            cycles: FxHashMap::default(),
            values: Vec::new(),
            queue: &mut queue,
            found_mutable: false,
            seen: 0,
            shared: FxHashSet::default(),
        };

        collector.push_back(value);

        collector.visit();

        if collector.found_mutable {
            SteelCycleCollector {
                cycles: collector.cycles,
                values: collector.values.into(),
            }
        } else {
            SteelCycleCollector {
                cycles: FxHashMap::default(),
                values: List::new(),
            }
        }
    }

    // Get the value
    pub fn get(&self, node: SteelVal) -> Option<usize> {
        match node {
            SteelVal::CustomStruct(c) => {
                let ptr_addr = (c.as_ptr() as usize, 0);
                self.cycles.get(&ptr_addr)
            }
            SteelVal::MutableStruct(c) => {
                let ptr_addr = (c.as_ptr() as usize, 0);
                self.cycles.get(&ptr_addr)
            }
            SteelVal::HeapAllocated(b) => {
                let ptr_addr = (b.as_ptr_usize(), 0);
                self.cycles.get(&ptr_addr)
            }
            SteelVal::MutableVector(v) => {
                let ptr_addr = (v.as_ptr_usize(), 0);
                self.cycles.get(&ptr_addr)
            }
            SteelVal::Pair(p) => {
                let ptr_addr = (p.as_ptr() as usize, 0);
                self.cycles.get(&ptr_addr)
            }
            SteelVal::ListV(l) => {
                let ptr_addr = l.identity_tuple();

                self.cycles.get(&ptr_addr)
            }
            SteelVal::VectorV(l) => {
                let ptr_addr = (l.0.as_ptr() as usize, 0);

                self.cycles.get(&ptr_addr)
            }
            SteelVal::HashMapV(l) => {
                let ptr_addr = (l.0.as_ptr() as usize, 0);

                self.cycles.get(&ptr_addr)
            }
            SteelVal::HashSetV(l) => {
                let ptr_addr = (l.0.as_ptr() as usize, 0);

                self.cycles.get(&ptr_addr)
            }
            SteelVal::Custom(l) => {
                let ptr_addr = (l.as_ptr() as usize, 0);

                self.cycles.get(&ptr_addr)
            }
            SteelVal::Boxed(b) => {
                let ptr_addr = (b.as_ptr() as usize, 0);

                self.cycles.get(&ptr_addr)
            }
            SteelVal::SyntaxObject(s) => {
                let ptr_addr = (s.as_ptr() as usize, 0);

                self.cycles.get(&ptr_addr)
            }
            _ => None,
        }
        .copied()
    }

    pub fn values(&self) -> List<SteelVal> {
        self.values.clone()
    }
}

struct CycleCollector<'a> {
    // Keep a mapping of the pointer -> gensym
    visited: FxHashSet<(usize, usize)>,

    // Recording things that have already been seen
    cycles: FxHashMap<(usize, usize), usize>,

    // Values captured in cycles
    values: Vec<SteelVal>,

    // Queue of items to check
    queue: &'a mut Vec<SteelVal>,

    // Whether we found something mutable - if we haven't, then a cycle
    // isn't even possible
    found_mutable: bool,

    // Values looked at while nothing mutable was found. Past a few
    // thousand, shared parts are only looked at once, so a value that shares
    // its parts isn't walked in full (2^n nodes for n levels).
    seen: usize,
    shared: FxHashSet<(usize, usize)>,
}

impl<'a> CycleCollector<'a> {
    fn add(&mut self, val: (usize, usize), steelval: &SteelVal) -> bool {
        if !self.found_mutable {
            self.seen += 1;
            // Seen before means its parts were looked at already. Not a
            // cycle, so it isn't labelled.
            return self.seen > 4096 && !self.shared.insert(val);
        }

        if self.visited.contains(&val) {
            let id = self.cycles.len();

            // If we've already seen this, its fine, we can just move on
            if let std::collections::hash_map::Entry::Vacant(e) = self.cycles.entry(val) {
                e.insert(id);
                // Keep track of the actual values that are being captured
                self.values.push(steelval.clone());
            } else {
                return true;
            }

            return true;
        }

        self.visited.insert(val);
        false
    }
}

impl<'a> BreadthFirstSearchSteelValVisitor for CycleCollector<'a> {
    type Output = ();

    fn default_output(&mut self) -> Self::Output {}

    fn pop_front(&mut self) -> Option<SteelVal> {
        self.queue.pop()
    }

    fn push_back(&mut self, value: SteelVal) {
        self.queue.push(value)
    }

    fn visit_bytevector(&mut self, _bytevector: SteelByteVector) -> Self::Output {}
    fn visit_closure(&mut self, _closure: Gc<ByteCodeLambda>) -> Self::Output {}
    fn visit_bool(&mut self, _boolean: bool) -> Self::Output {}
    fn visit_float(&mut self, _float: f64) -> Self::Output {}
    fn visit_int(&mut self, _int: isize) -> Self::Output {}
    fn visit_rational(&mut self, _: Rational32) -> Self::Output {}
    fn visit_bigrational(&mut self, _: Gc<BigRational>) -> Self::Output {}
    fn visit_bignum(&mut self, _: Gc<BigInt>) -> Self::Output {}
    fn visit_complex(&mut self, _: Gc<SteelComplex>) -> Self::Output {}
    fn visit_char(&mut self, _c: char) -> Self::Output {}

    fn visit_immutable_vector(&mut self, vector: SteelVector) -> Self::Output {
        if !self.add(
            (vector.0.as_ptr() as usize, 0),
            &SteelVal::VectorV(vector.clone()),
        ) {
            for value in vector.0.iter() {
                self.push_back(value.clone());
            }
        }
    }

    fn visit_void(&mut self) -> Self::Output {}
    fn visit_string(&mut self, _string: SteelString) -> Self::Output {}
    fn visit_function_pointer(&mut self, _ptr: FunctionSignature) -> Self::Output {}
    fn visit_symbol(&mut self, _symbol: SteelString) -> Self::Output {}

    // If we have cycles here, it is game over - we probably don't want to be
    // able to render to these easily?
    fn visit_custom_type(&mut self, _custom_type: GcMut<Box<dyn CustomType>>) -> Self::Output {}

    fn visit_hash_map(&mut self, hashmap: SteelHashMap) -> Self::Output {
        if !self.add(
            (hashmap.0.as_ptr() as usize, 0),
            &SteelVal::HashMapV(hashmap.clone()),
        ) {
            for (key, value) in hashmap.0.iter() {
                self.push_back(key.clone());
                self.push_back(value.clone());
            }
        }
    }

    fn visit_hash_set(&mut self, hashset: SteelHashSet) -> Self::Output {
        if !self.add(
            (hashset.0.as_ptr() as usize, 0),
            &SteelVal::HashSetV(hashset.clone()),
        ) {
            for key in hashset.0.iter() {
                self.push_back(key.clone())
            }
        }
    }

    fn visit_steel_struct(&mut self, steel_struct: StructRef) -> Self::Output {
        if !self.add(
            (steel_struct.as_ptr() as usize, 0),
            &SteelVal::CustomStruct(steel_struct.clone()),
        ) {
            for value in steel_struct.fields().iter() {
                self.push_back(value.clone())
            }
        }
    }

    fn visit_mutable_struct(
        &mut self,
        steel_struct: crate::values::structs::MutableStructRef,
    ) -> Self::Output {
        self.found_mutable = true;

        if !self.add(
            (steel_struct.as_ptr() as usize, 0),
            &SteelVal::MutableStruct(steel_struct.clone()),
        ) {
            for value in steel_struct.fields() {
                self.push_back(value)
            }
        }
    }

    fn visit_port(&mut self, _port: SteelPort) -> Self::Output {}
    fn visit_transducer(&mut self, _transducer: Gc<Transducer>) -> Self::Output {}
    fn visit_reducer(&mut self, _reducer: Gc<Reducer>) -> Self::Output {}
    fn visit_future_function(&mut self, _function: BoxedAsyncFunctionSignature) -> Self::Output {}
    fn visit_future(&mut self, _future: Gc<FutureResult>) -> Self::Output {}
    fn visit_boxed_function(&mut self, _function: Gc<BoxedDynFunction>) -> Self::Output {}
    fn visit_continuation(&mut self, _continuation: Continuation) -> Self::Output {}

    fn visit_list(&mut self, list: List<SteelVal>) -> Self::Output {
        if !self.add(list.identity_tuple(), &SteelVal::ListV(list.clone())) {
            for value in list {
                self.push_back(value);
            }
        }
    }

    fn visit_mutable_function(&mut self, _function: MutFunctionSignature) -> Self::Output {}

    // TODO: Figure out the mutable vector first
    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) -> Self::Output {
        self.found_mutable = true;

        if !self.add(
            (vector.as_ptr_usize(), 0),
            &SteelVal::MutableVector(vector.clone()),
        ) {
            for value in vector.get().iter() {
                self.push_back(value.clone());
            }
        }
    }

    fn visit_builtin_function(&mut self, _function: BuiltInSignature) -> Self::Output {}

    fn visit_boxed_iterator(&mut self, _iterator: GcMut<OpaqueIterator>) -> Self::Output {}

    fn visit_syntax_object(&mut self, syntax_object: Gc<Syntax>) -> Self::Output {
        if !self.add(
            (syntax_object.as_ptr() as usize, 0),
            &SteelVal::SyntaxObject(syntax_object.clone()),
        ) {
            if let Some(raw) = syntax_object.raw.clone() {
                self.push_back(raw);
            }

            self.push_back(syntax_object.syntax.clone());
        }
    }

    fn visit_boxed_value(&mut self, boxed_value: crate::rvals::StrongBox) -> Self::Output {
        if !self.add(
            (boxed_value.as_ptr() as usize, 0),
            &SteelVal::Boxed(boxed_value.clone()),
        ) {
            self.push_back(boxed_value.read().clone());
        }
    }

    fn visit_reference_value(&mut self, _reference: Gc<OpaqueReference<'static>>) -> Self::Output {}

    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) -> Self::Output {
        self.found_mutable = true;

        if !self.add(
            (heap_ref.as_ptr_usize(), 0),
            &SteelVal::HeapAllocated(heap_ref.clone()),
        ) {
            self.push_back(heap_ref.get());
        }
    }

    // TODO: Revisit this!
    fn visit_pair(&mut self, pair: Gc<Pair>) -> Self::Output {
        if !self.add((pair.as_ptr() as usize, 0), &SteelVal::Pair(pair.clone())) {
            self.push_back(pair.car());
            self.push_back(pair.cdr());
        }
    }
}

/// Whether dropping `value` can reach other values, and so has to go through
/// the iterative drop queue instead of recursing. Values that can't (immediates,
/// strings, symbols, native functions, bytevectors, bignums) are dropped in
/// place, since queueing them costs a push, a pop and a visit for nothing.
fn needs_iterative_drop(value: &SteelVal) -> bool {
    !matches!(
        value,
        SteelVal::BoolV(_)
            | SteelVal::NumV(_)
            | SteelVal::IntV(_)
            | SteelVal::CharV(_)
            | SteelVal::Void
            | SteelVal::StringV(_)
            | SteelVal::FuncV(_)
            | SteelVal::SymbolV(_)
            | SteelVal::KeywordV(_)
            | SteelVal::FutureFunc(_)
            | SteelVal::FutureV(_)
            | SteelVal::BoxedFunction(_)
            | SteelVal::MutFunc(_)
            | SteelVal::BuiltIn(_)
            | SteelVal::ByteVector(_)
            | SteelVal::BigNum(_)
    )
}

/// Feeds a struct's fields into the shared drop work list.
///
/// Returns Err when the list is unavailable, in which case the caller drops
/// them itself.
#[cfg(feature = "without-drop-protection")]
pub fn drop_fields_iteratively(
    _fields: impl Iterator<Item = SteelVal>,
) -> core::result::Result<(), ()> {
    Err(())
}

/// Feeds a struct's fields into the shared drop work list.
///
/// Returns Err when the list is unavailable, in which case the caller drops
/// them itself.
#[cfg(not(feature = "without-drop-protection"))]
pub fn drop_fields_iteratively(
    fields: impl Iterator<Item = SteelVal>,
) -> core::result::Result<(), ()> {
    drop_impls::DROP_BUFFER
        .try_with(|drop_buffer| {
            if let Ok(mut drop_buffer) = drop_buffer.try_borrow_mut() {
                // Filtering with `needs_iterative_drop` here is slower. The visit
                // is cheap for values that reach nothing else.
                drop_buffer.extend(fields);

                IterativeDropHandler::bfs(&mut drop_buffer);
            } else {
                // A drain is already running further up this thread's stack, and
                // this drop was reached from inside it. Dropping in place would
                // recurse once per link of the chain being torn down, so hand the
                // values to the running drain, which empties `PENDING` before it
                // finishes.
                let mut fields = Some(fields);
                let _ = drop_impls::PENDING.try_with(|pending| {
                    if let Ok(mut pending) = pending.try_borrow_mut() {
                        pending.extend(fields.take().unwrap());
                    }
                });
                // During thread teardown `fields` drops in place here.
            }
        })
        .map_err(|_| ())
}

/// Drops what a container held, for its `Drop` to call. Dropping it in place goes a
/// level down the stack for every container in a chain of them, so past so many levels
/// it waits in a list instead, which the outermost of these drops empties.
pub(crate) fn drop_nested<T: 'static>(contents: T) {
    steel_parser::process_state! {
        #[state(Runtime)]
        thread_local! {
            static DEPTH: core::cell::Cell<u32> = const { core::cell::Cell::new(0) };
        }
        #[state(Runtime)]
        thread_local! {
            static WAITING: RefCell<Vec<Box<dyn core::any::Any>>> = const { RefCell::new(Vec::new()) };
        }
    }
    // Back to where it was when this returns, or a drop panics through it. What's
    // still waiting then goes with the next drop from the top.
    struct Depth(u32);
    impl Drop for Depth {
        fn drop(&mut self) {
            let _ = DEPTH.try_with(|x| x.set(self.0));
        }
    }

    // While the thread is being torn down, in place
    let Ok(depth) = DEPTH.try_with(|x| x.replace(x.get() + 1)) else {
        return;
    };
    let _depth = Depth(depth);
    if depth < 64 {
        drop(contents);
        if depth == 0 {
            // Each from the top again, so it goes as deep before it waits
            while let Some(waiting) = WAITING
                .try_with(|x| x.borrow_mut().pop())
                .ok()
                .flatten()
            {
                drop(waiting);
            }
        }
    } else {
        let mut contents = Some(contents);
        let _ = WAITING.try_with(|x| x.borrow_mut().push(Box::new(contents.take().unwrap())));
    }
}

#[cfg(not(feature = "without-drop-protection"))]
pub(crate) mod drop_impls {
    // use crate::values::recycler::{Recyclable, Recycle};

    use super::*;

    steel_parser::process_state! {
        #[state(Runtime)]
        thread_local! {
            pub static DROP_BUFFER: RefCell<VecDeque<SteelVal>> = RefCell::new(VecDeque::with_capacity(128));
        }
        #[state(Runtime)]
        thread_local! {
            /// Values handed over by drops that ran while `DROP_BUFFER` was
            /// borrowed; the running `IterativeDropHandler` drains them.
            pub static PENDING: RefCell<Vec<SteelVal>> = const { RefCell::new(Vec::new()) };
        }
        #[state(Runtime)]
        thread_local! {
            pub static FORMAT_BUFFER: RefCell<VecDeque<SteelVal>> = RefCell::new(VecDeque::with_capacity(128));
        }
    }

    /// Makes this thread's thread-locals that dropping a value uses. A
    /// thread-local holding Steel values calls this as it's made: at thread
    /// exit thread-locals are destroyed in the reverse of the order they were
    /// made, so it's then destroyed, and its values dropped, while these are
    /// still there. They are the drop buffers, im-lists' shared empty list, and
    /// the thread's id for biased counts. Without the id the drops still work,
    /// but take the slower path of values whose owner has exited.
    pub(crate) fn prepare_for_drops() {
        // The id first: im-lists' empty list has a biased count too, and is
        // dropped when its thread-local is destroyed
        let _ = steel_rc::ThreadId::current_thread();
        let _ = DROP_BUFFER.try_with(|_| ());
        let _ = PENDING.try_with(|_| ());
        let _ = crate::values::lists::List::<SteelVal>::new();
    }

    impl Drop for SteelVector {
        fn drop(&mut self) {
            if self.0.is_empty() {
                return;
            }

            if let Some(inner) = self.0.get_mut() {
                DROP_BUFFER
                    .try_with(|drop_buffer| {
                        if let Ok(mut drop_buffer) = drop_buffer.try_borrow_mut() {
                            for value in core::mem::take(inner).into_unique_iter() {
                                drop_buffer.push_back(value);
                            }

                            IterativeDropHandler::bfs(&mut drop_buffer);
                        }
                    })
                    .ok();
            }
        }
    }

    impl Drop for Pair {
        fn drop(&mut self) {
            // A pair that holds a pair is a link of what may be a long
            // chain, and dropping each half in place would go one level
            // down the stack for every link. Other pairs are left to drop
            // as they are, which is most of them and costs nothing here.
            if !matches!(self.car, SteelVal::Pair(_)) && !matches!(self.cdr, SteelVal::Pair(_)) {
                return;
            }

            let car = core::mem::replace(&mut self.car, SteelVal::Void);
            let cdr = core::mem::replace(&mut self.cdr, SteelVal::Void);
            // With no work list to give them to, they drop here.
            let _ = drop_fields_iteratively([car, cdr].into_iter());
        }
    }

    impl Drop for SteelHashMap {
        fn drop(&mut self) {
            if self.0.is_empty() {
                return;
            }

            if let Some(inner) = self.0.get_mut() {
                DROP_BUFFER
                    .try_with(|drop_buffer| {
                        if let Ok(mut drop_buffer) = drop_buffer.try_borrow_mut() {
                            for (key, value) in core::mem::take(inner).into_unique_iter() {
                                drop_buffer.push_back(key);
                                drop_buffer.push_back(value);
                            }

                            IterativeDropHandler::bfs(&mut drop_buffer);
                        }
                    })
                    .ok();
            }
        }
    }

    impl Drop for UserDefinedStruct {
        fn drop(&mut self) {
            if self.fields().is_empty() {
                return;
            }

            if DROP_BUFFER
                .try_with(|drop_buffer| {
                    if let Ok(mut drop_buffer) = drop_buffer.try_borrow_mut() {
                        // for value in core::mem::take(&mut self.fields) {
                        //     drop_buffer.push_back(value);
                        // }

                        drop_buffer.extend(
                            self.take_fields(),
                            // core::mem::replace(&mut self.fields, Recycle::noop()).into_iter(),
                        );

                        // core::mem::replace(&mut self, self.fields.put();

                        IterativeDropHandler::bfs(&mut drop_buffer);
                    }
                })
                .is_err()
            {
                let mut buffer = self.take_fields().collect();

                IterativeDropHandler::bfs(&mut buffer);
            }
        }
    }

    impl Drop for ByteCodeLambda {
        fn drop(&mut self) {
            if !self.captures.is_empty() {
                drop_nested(core::mem::take(&mut self.captures));
            }
        }
    }

    impl Drop for Syntax {
        fn drop(&mut self) {
            drop_nested((self.raw.take(), core::mem::take(&mut self.syntax)));
        }
    }
}

pub struct IterativeDropHandler<'a> {
    drop_buffer: &'a mut VecDeque<SteelVal>,
    #[cfg(feature = "experimental-drop-handler")]
    moved_threads: bool,
}

impl<'a> IterativeDropHandler<'a> {
    pub fn bfs(drop_buffer: &'a mut VecDeque<SteelVal>) {
        IterativeDropHandler {
            drop_buffer,
            #[cfg(feature = "experimental-drop-handler")]
            moved_threads: false,
        }
        .visit();
    }
}

impl<'a> BreadthFirstSearchSteelValVisitor for IterativeDropHandler<'a> {
    type Output = ();

    fn default_output(&mut self) -> Self::Output {}

    fn pop_front(&mut self) -> Option<SteelVal> {
        self.drop_buffer.pop_front().or_else(|| {
            // Anything a nested drop handed over. See `drop_fields_iteratively`.
            #[cfg(not(feature = "without-drop-protection"))]
            {
                drop_impls::PENDING
                    .try_with(|pending| pending.borrow_mut().pop())
                    .ok()
                    .flatten()
            }
            #[cfg(feature = "without-drop-protection")]
            {
                None
            }
        })
    }

    fn push_back(&mut self, value: SteelVal) {
        if needs_iterative_drop(&value) {
            self.drop_buffer.push_back(value);
        }
    }

    fn visit_bytevector(&mut self, _bytevector: SteelByteVector) -> Self::Output {}
    fn visit_bool(&mut self, _boolean: bool) {}
    fn visit_float(&mut self, _float: f64) {}
    fn visit_int(&mut self, _int: isize) {}
    fn visit_rational(&mut self, _: Rational32) {}
    fn visit_bigrational(&mut self, _: Gc<BigRational>) {}
    fn visit_char(&mut self, _c: char) {}
    fn visit_void(&mut self) {}
    fn visit_string(&mut self, _string: SteelString) {}
    fn visit_function_pointer(&mut self, _ptr: FunctionSignature) {}
    fn visit_symbol(&mut self, _symbol: SteelString) {}
    fn visit_port(&mut self, _port: SteelPort) {}
    fn visit_future(&mut self, _future: Gc<FutureResult>) {}
    fn visit_mutable_function(&mut self, _function: MutFunctionSignature) {}
    fn visit_complex(&mut self, _: Gc<SteelComplex>) {}
    fn visit_bignum(&mut self, _bignum: Gc<BigInt>) {}
    fn visit_future_function(&mut self, _function: BoxedAsyncFunctionSignature) {}
    fn visit_builtin_function(&mut self, _function: BuiltInSignature) {}
    fn visit_boxed_function(&mut self, _function: Gc<BoxedDynFunction>) {}

    fn visit_closure(&mut self, closure: Gc<ByteCodeLambda>) {
        if let Ok(mut inner) = closure.try_unwrap() {
            for value in core::mem::take(&mut inner.captures) {
                self.push_back(value);
            }
        }
    }

    fn visit_immutable_vector(&mut self, mut vector: SteelVector) {
        if let Some(inner) = vector.0.get_mut() {
            for value in core::mem::take(inner).into_unique_iter() {
                self.push_back(value);
            }
        }
    }

    fn visit_custom_type(&mut self, custom_type: GcMut<Box<dyn CustomType>>) {
        if let Ok(inner) = custom_type.try_unwrap() {
            let mut inner = inner.consume();

            // let this decide if we're doing anything with this custom type
            inner.drop_mut(self);
        }
    }

    fn visit_hash_map(&mut self, mut hashmap: SteelHashMap) {
        if let Some(inner) = hashmap.0.get_mut() {
            for (key, value) in core::mem::take(inner).into_unique_iter() {
                self.push_back(key);
                self.push_back(value);
            }
        }
    }

    fn visit_hash_set(&mut self, mut hashset: SteelHashSet) {
        if let Some(inner) = hashset.0.get_mut() {
            for key in core::mem::take(inner).into_unique_iter() {
                self.push_back(key);
            }
        }
    }

    fn visit_steel_struct(&mut self, mut steel_struct: StructRef) {
        if let Some(fields) = steel_struct.take_fields_if_unique() {
            for value in fields {
                self.push_back(value);
            }
        }
    }

    // The last handle going away empties the struct itself, and hands what
    // it held to this same work list once that nests deeply.
    fn visit_mutable_struct(&mut self, steel_struct: crate::values::structs::MutableStructRef) {
        drop(steel_struct);
    }

    fn visit_transducer(&mut self, transducer: Gc<Transducer>) {
        if let Ok(inner) = transducer.try_unwrap() {
            for transducer in inner.ops {
                match transducer {
                    crate::values::transducers::Transducers::Map(m) => self.push_back(m),
                    crate::values::transducers::Transducers::Filter(v) => self.push_back(v),
                    crate::values::transducers::Transducers::Take(t) => self.push_back(t),
                    crate::values::transducers::Transducers::Drop(d) => self.push_back(d),
                    crate::values::transducers::Transducers::FlatMap(fm) => self.push_back(fm),
                    crate::values::transducers::Transducers::Flatten => {}
                    crate::values::transducers::Transducers::Window(w) => self.push_back(w),
                    crate::values::transducers::Transducers::TakeWhile(tw) => self.push_back(tw),
                    crate::values::transducers::Transducers::DropWhile(dw) => self.push_back(dw),
                    crate::values::transducers::Transducers::Extend(e) => self.push_back(e),
                    crate::values::transducers::Transducers::Cycle => {}
                    crate::values::transducers::Transducers::Enumerating => {}
                    crate::values::transducers::Transducers::Zipping(z) => self.push_back(z),
                    crate::values::transducers::Transducers::Interleaving(i) => self.push_back(i),
                    crate::values::transducers::Transducers::MapPair(p) => self.push_back(p),
                }
            }
        }
    }

    fn visit_reducer(&mut self, reducer: Gc<Reducer>) {
        if let Ok(inner) = reducer.try_unwrap() {
            match inner {
                Reducer::ForEach(f) => self.push_back(f),
                Reducer::Generic(rf) => {
                    self.push_back(rf.initial_value);
                    self.push_back(rf.function);
                }
                _ => {}
            }
        }
    }

    // Walk the whole thing! This includes the stack and all the stack frames
    fn visit_continuation(&mut self, continuation: Continuation) {
        if let Ok(inner) =
            crate::gc::shared::StandardShared::try_unwrap(continuation.inner).map(|x| x.consume())
        {
            match inner {
                ContinuationMark::Closed(mut inner) => {
                    for value in core::mem::take(&mut inner.stack) {
                        self.push_back(value);
                    }

                    if let Some(inner) = inner.current_frame.function.get_mut() {
                        for value in core::mem::take(&mut inner.captures) {
                            self.push_back(value);
                        }
                    }

                    for mut frame in core::mem::take(&mut inner.stack_frames) {
                        if let Some(inner) = frame.function.get_mut() {
                            for value in core::mem::take(&mut inner.captures) {
                                self.push_back(value);
                            }
                        }
                    }
                }

                ContinuationMark::Open(mut inner) => {
                    for value in inner.current_stack_values {
                        self.push_back(value);
                    }

                    if let Some(inner) = inner.current_frame.function.get_mut() {
                        for value in core::mem::take(&mut inner.captures) {
                            self.push_back(value);
                        }
                    }
                }
            }
        }
    }

    fn visit_list(&mut self, list: List<SteelVal>) {
        // println!("VISITING LIST: {}", list.strong_count());
        // println!("list: {:?}", list);

        if list.strong_count() == 1 {
            for value in list.draining_iterator() {
                // println!(
                // "PUSHING BACK VALUE - queue size: {}",
                // self.drop_buffer.len()
                // );

                // println!("enqueueing: {}", value);

                self.push_back(value);
            }
        }
    }

    // TODO: When this gets replaced with heap storage, then we can do this more
    // effectively!
    // The last handle to a mutable vector: queue its elements here, so the
    // handle drops empty instead of tearing them down recursively. See `Drop
    // for HeapRef`.
    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) {
        if let Some(elements) = vector.take_if_last() {
            for value in elements {
                self.push_back(value);
            }
        }
    }

    // TODO: Once the root is added back to this, bring it back
    fn visit_boxed_iterator(&mut self, iterator: GcMut<OpaqueIterator>) {
        if let Ok(inner) = iterator.try_unwrap() {
            self.push_back(core::mem::take(&mut inner.consume().root))
        }
    }

    fn visit_syntax_object(&mut self, syntax_object: Gc<Syntax>) {
        if let Ok(inner) = syntax_object.try_unwrap() {
            let mut inner = inner;
            if let Some(raw) = inner.raw.take() {
                self.push_back(raw);
            }

            self.push_back(core::mem::take(&mut inner.syntax));
        }
    }

    fn visit_boxed_value(&mut self, boxed_value: crate::rvals::StrongBox) {
        if let Ok(inner) = boxed_value.try_unwrap() {
            self.push_back(core::mem::take(&mut inner.consume().0));
        }
    }

    fn visit_reference_value(&mut self, reference: Gc<OpaqueReference<'static>>) {
        if let Ok(mut inner) = Gc::try_unwrap(reference) {
            inner.drop_mut(self);
        }
    }

    // Same for a box.
    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) -> Self::Output {
        if let Some(value) = heap_ref.take_if_last() {
            self.push_back(value);
        }
    }

    // TODO: After a certain point, we should just pause
    // and continue the iteration on another thread. That will
    // help with long drops for recursive data structures.
    fn visit(&mut self) -> Self::Output {
        self.default_output();

        while let Some(value) = self.pop_front() {
            match value {
                Closure(c) => self.visit_closure(c),
                BoolV(b) => self.visit_bool(b),
                NumV(n) => self.visit_float(n),
                IntV(i) => self.visit_int(i),
                Rational(x) => self.visit_rational(x),
                BigRational(x) => self.visit_bigrational(x),
                BigNum(b) => self.visit_bignum(b),
                Complex(x) => self.visit_complex(x),
                CharV(c) => self.visit_char(c),
                VectorV(v) => self.visit_immutable_vector(v),
                // Take the elements when we hold the only reference, like the
                // immutable vector case. Cloning them would pay a refcount round
                // trip per element.
                FlatVector(mut v) => {
                    if let Some(inner) = v.get_mut() {
                        for value in core::mem::take(inner) {
                            self.push_back(value);
                        }
                    }
                    self.default_output()
                }
                Void => self.visit_void(),
                StringV(s) => self.visit_string(s),
                FuncV(f) => self.visit_function_pointer(f),
                SymbolV(s) => self.visit_symbol(s),
                KeywordV(s) => self.visit_symbol(s),
                SteelVal::Custom(c) => self.visit_custom_type(c),
                HashMapV(h) => self.visit_hash_map(h),
                HashSetV(s) => self.visit_hash_set(s),
                CustomStruct(c) => self.visit_steel_struct(c),
                MutableStruct(c) => self.visit_mutable_struct(c),
                PortV(p) => self.visit_port(p),
                IterV(t) => self.visit_transducer(t),
                ReducerV(r) => self.visit_reducer(r),
                FutureFunc(f) => self.visit_future_function(f),
                FutureV(f) => self.visit_future(f),
                BoxedFunction(b) => self.visit_boxed_function(b),
                ContinuationFunction(c) => self.visit_continuation(c),
                ListV(l) => self.visit_list(l),
                MutFunc(m) => self.visit_mutable_function(m),
                BuiltIn(b) => self.visit_builtin_function(b),
                MutableVector(b) => self.visit_mutable_vector(b),
                BoxedIterator(b) => self.visit_boxed_iterator(b),
                SteelVal::SyntaxObject(s) => self.visit_syntax_object(s),
                Boxed(b) => self.visit_boxed_value(b),
                Reference(r) => self.visit_reference_value(r),
                HeapAllocated(b) => self.visit_heap_allocated(b),
                Pair(p) => self.visit_pair(p),
                ByteVector(b) => self.visit_bytevector(b),
            };

            // Long recursive drops will block the main thread from continuing - we should
            // have another thread pick up the work?
            #[cfg(feature = "experimental-drop-handler")]
            if !self.moved_threads && self.drop_buffer.len() > 20 {
                self.moved_threads = true;

                steel_parser::process_state! {
                    #[state(Runtime)]
                    static DROP_THREAD: once_cell::sync::Lazy<
                        crossbeam_channel::Sender<OwnedIterativeDropHandler>,
                    > = once_cell::sync::Lazy::new(start_background_drop_thread);
                }

                fn start_background_drop_thread(
                ) -> crossbeam_channel::Sender<OwnedIterativeDropHandler> {
                    let (sender, receiver) =
                        crossbeam_channel::unbounded::<OwnedIterativeDropHandler>();

                    std::thread::spawn(move || {
                        while let Ok(mut value) = receiver.recv() {
                            // let now = crate::time::Instant::now();
                            value.visit();
                            // println!("Dropping: {:?}", now.elapsed());
                        }
                    });

                    sender
                }

                // let buffer = VecDeque::new();
                let original_buffer = core::mem::replace(self.drop_buffer, VecDeque::new());

                // println!("Moving to another thread");

                DROP_THREAD
                    .send(OwnedIterativeDropHandler {
                        drop_buffer: original_buffer,
                    })
                    .ok();

                // std::thread::spawn(move || {
                //     let mut handler = OwnedIterativeDropHandler {
                //         drop_buffer: original_buffer,
                //     };

                //     handler.visit();

                //     drop(handler)
                // });
            }
        }
    }

    fn visit_pair(&mut self, pair: Gc<Pair>) -> Self::Output {
        if let Ok(inner) = Gc::try_unwrap(pair) {
            let (car, cdr) = inner.into_parts();
            self.push_back(car);
            self.push_back(cdr);
        }
    }
}

// TODO: Figure out a more elegant way to do this!

#[cfg(feature = "experimental-drop-handler")]
pub struct OwnedIterativeDropHandler {
    drop_buffer: VecDeque<SteelVal>,
}

#[cfg(feature = "experimental-drop-handler")]
impl BreadthFirstSearchSteelValVisitor for OwnedIterativeDropHandler {
    type Output = ();

    fn default_output(&mut self) -> Self::Output {
        ()
    }

    fn pop_front(&mut self) -> Option<SteelVal> {
        self.drop_buffer.pop_front()
    }

    fn push_back(&mut self, value: SteelVal) {
        match &value {
            SteelVal::BoolV(_)
            | SteelVal::NumV(_)
            | SteelVal::IntV(_)
            | SteelVal::CharV(_)
            | SteelVal::Void
            | SteelVal::StringV(_)
            | SteelVal::FuncV(_)
            | SteelVal::SymbolV(_)
            | SteelVal::KeywordV(_)
            | SteelVal::FutureFunc(_)
            | SteelVal::FutureV(_)
            | SteelVal::BoxedFunction(_)
            | SteelVal::MutFunc(_)
            | SteelVal::BuiltIn(_)
            | SteelVal::ByteVector(_)
            | SteelVal::BigNum(_) => return,
            _ => {
                self.drop_buffer.push_back(value);
            }
        }
    }

    fn visit_bytevector(&mut self, _bytevector: SteelByteVector) -> Self::Output {}
    fn visit_bool(&mut self, _boolean: bool) {}
    fn visit_float(&mut self, _float: f64) {}
    fn visit_int(&mut self, _int: isize) {}
    fn visit_rational(&mut self, _: Rational32) {}
    fn visit_bigrational(&mut self, _: Gc<BigRational>) {}
    fn visit_char(&mut self, _c: char) {}
    fn visit_void(&mut self) {}
    fn visit_string(&mut self, _string: SteelString) {}
    fn visit_function_pointer(&mut self, _ptr: FunctionSignature) {}
    fn visit_symbol(&mut self, _symbol: SteelString) {}
    fn visit_port(&mut self, _port: SteelPort) {}
    fn visit_future(&mut self, _future: Gc<FutureResult>) {}
    fn visit_mutable_function(&mut self, _function: MutFunctionSignature) {}
    fn visit_complex(&mut self, _: Gc<SteelComplex>) {}
    fn visit_bignum(&mut self, _bignum: Gc<BigInt>) {}
    fn visit_future_function(&mut self, _function: BoxedAsyncFunctionSignature) {}
    fn visit_builtin_function(&mut self, _function: BuiltInSignature) {}
    fn visit_boxed_function(&mut self, _function: Gc<BoxedDynFunction>) {}

    fn visit_closure(&mut self, closure: Gc<ByteCodeLambda>) {
        if let Ok(mut inner) = closure.try_unwrap() {
            for value in core::mem::take(&mut inner.captures) {
                self.push_back(value);
            }
        }
    }

    fn visit_immutable_vector(&mut self, mut vector: SteelVector) {
        if let Some(inner) = vector.0.get_mut() {
            for value in core::mem::take(inner).into_unique_iter() {
                self.push_back(value);
            }
        }
    }

    fn visit_custom_type(&mut self, custom_type: GcMut<Box<dyn CustomType>>) {
        if let Ok(inner) = custom_type.try_unwrap() {
            let mut inner = inner.consume();

            // TODO: @matt - Don't leave this while merging
            // inner.drop_mut(self);

            // let this decide if we're doing anything with this custom type
            // inner.drop_mut(self);
        }
    }

    fn visit_hash_map(&mut self, mut hashmap: SteelHashMap) {
        if let Some(inner) = hashmap.0.get_mut() {
            for (key, value) in core::mem::take(inner).into_unique_iter() {
                self.push_back(key);
                self.push_back(value);
            }
        }
    }

    fn visit_hash_set(&mut self, mut hashset: SteelHashSet) {
        if let Some(inner) = hashset.0.get_mut() {
            for key in core::mem::take(inner).into_unique_iter() {
                self.push_back(key);
            }
        }
    }

    fn visit_steel_struct(&mut self, mut steel_struct: StructRef) {
        if let Some(fields) = steel_struct.take_fields_if_unique() {
            for value in fields {
                self.push_back(value);
            }
        }
    }

    // The last handle going away empties the struct itself, and hands what
    // it held to this same work list once that nests deeply.
    fn visit_mutable_struct(&mut self, steel_struct: crate::values::structs::MutableStructRef) {
        drop(steel_struct);
    }

    fn visit_transducer(&mut self, transducer: Gc<Transducer>) {
        if let Ok(inner) = transducer.try_unwrap() {
            for transducer in inner.ops {
                match transducer {
                    crate::values::transducers::Transducers::Map(m) => self.push_back(m),
                    crate::values::transducers::Transducers::Filter(v) => self.push_back(v),
                    crate::values::transducers::Transducers::Take(t) => self.push_back(t),
                    crate::values::transducers::Transducers::Drop(d) => self.push_back(d),
                    crate::values::transducers::Transducers::FlatMap(fm) => self.push_back(fm),
                    crate::values::transducers::Transducers::Flatten => {}
                    crate::values::transducers::Transducers::Window(w) => self.push_back(w),
                    crate::values::transducers::Transducers::TakeWhile(tw) => self.push_back(tw),
                    crate::values::transducers::Transducers::DropWhile(dw) => self.push_back(dw),
                    crate::values::transducers::Transducers::Extend(e) => self.push_back(e),
                    crate::values::transducers::Transducers::Cycle => {}
                    crate::values::transducers::Transducers::Enumerating => {}
                    crate::values::transducers::Transducers::Zipping(z) => self.push_back(z),
                    crate::values::transducers::Transducers::Interleaving(i) => self.push_back(i),
                }
            }
        }
    }

    fn visit_reducer(&mut self, reducer: Gc<Reducer>) {
        if let Ok(inner) = reducer.try_unwrap() {
            match inner {
                Reducer::ForEach(f) => self.push_back(f),
                Reducer::Generic(rf) => {
                    self.push_back(rf.initial_value);
                    self.push_back(rf.function);
                }
                _ => {}
            }
        }
    }

    // Walk the whole thing! This includes the stack and all the stack frames
    fn visit_continuation(&mut self, continuation: Continuation) {
        if let Ok(inner) = crate::gc::Shared::try_unwrap(continuation.inner).map(|x| x.consume()) {
            match inner {
                ContinuationMark::Closed(mut inner) => {
                    for value in core::mem::take(&mut inner.stack) {
                        self.push_back(value);
                    }

                    if let Some(inner) = inner.current_frame.function.get_mut() {
                        for value in core::mem::take(&mut inner.captures) {
                            self.push_back(value);
                        }
                    }

                    for mut frame in core::mem::take(&mut inner.stack_frames) {
                        if let Some(inner) = frame.function.get_mut() {
                            for value in core::mem::take(&mut inner.captures) {
                                self.push_back(value);
                            }
                        }
                    }
                }

                ContinuationMark::Open(mut inner) => {
                    for value in inner.current_stack_values {
                        self.push_back(value);
                    }

                    if let Some(inner) = inner.current_frame.function.get_mut() {
                        for value in core::mem::take(&mut inner.captures) {
                            self.push_back(value);
                        }
                    }
                }
            }
        }
    }

    fn visit_list(&mut self, list: List<SteelVal>) {
        // println!("VISITING LIST: {}", list.strong_count());
        // println!("list: {:?}", list);

        if list.strong_count() == 1 {
            for value in list.draining_iterator() {
                // println!(
                // "PUSHING BACK VALUE - queue size: {}",
                // self.drop_buffer.len()
                // );

                // println!("enqueueing: {}", value);

                self.push_back(value);
            }
        }
    }

    // TODO: When this gets replaced with heap storage, then we can do this more
    // effectively!
    // The last handle to a mutable vector: queue its elements here, so the
    // handle drops empty instead of tearing them down recursively. See `Drop
    // for HeapRef`.
    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) {
        if let Some(elements) = vector.take_if_last() {
            for value in elements {
                self.push_back(value);
            }
        }
    }

    // TODO: Once the root is added back to this, bring it back
    fn visit_boxed_iterator(&mut self, iterator: GcMut<OpaqueIterator>) {
        if let Ok(inner) = iterator.try_unwrap() {
            self.push_back(core::mem::take(&mut inner.consume().root))
        }
    }

    fn visit_syntax_object(&mut self, syntax_object: Gc<Syntax>) {
        if let Ok(inner) = syntax_object.try_unwrap() {
            let mut inner = inner;
            if let Some(raw) = inner.raw.take() {
                self.push_back(raw);
            }

            self.push_back(core::mem::take(&mut inner.syntax));
        }
    }

    fn visit_boxed_value(&mut self, boxed_value: crate::rvals::StrongBox) {
        if let Ok(inner) = boxed_value.try_unwrap() {
            self.push_back(core::mem::take(&mut inner.consume().0));
        }
    }

    fn visit_reference_value(&mut self, reference: Gc<OpaqueReference<'static>>) {
        if let Ok(mut inner) = Gc::try_unwrap(reference) {
            // TODO: @matt - Don't leave this while merging
            // inner.drop_mut(self);
        }
    }

    // Same for a box.
    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) -> Self::Output {
        if let Some(value) = heap_ref.take_if_last() {
            self.push_back(value);
        }
    }

    // TODO: After a certain point, we should just pause
    // and continue the iteration on another thread. That will
    // help with long drops for recursive data structures.
    fn visit(&mut self) -> Self::Output {
        let mut ret = self.default_output();

        while let Some(value) = self.pop_front() {
            ret = match value {
                Closure(c) => self.visit_closure(c),
                BoolV(b) => self.visit_bool(b),
                NumV(n) => self.visit_float(n),
                IntV(i) => self.visit_int(i),
                Rational(x) => self.visit_rational(x),
                BigRational(x) => self.visit_bigrational(x),
                BigNum(b) => self.visit_bignum(b),
                Complex(x) => self.visit_complex(x),
                CharV(c) => self.visit_char(c),
                VectorV(v) => self.visit_immutable_vector(v),
                // Take the elements when we hold the only reference, like the
                // immutable vector case. Cloning them would pay a refcount round
                // trip per element.
                FlatVector(mut v) => {
                    if let Some(inner) = v.get_mut() {
                        for value in core::mem::take(inner) {
                            self.push_back(value);
                        }
                    }
                    self.default_output()
                }
                Void => self.visit_void(),
                StringV(s) => self.visit_string(s),
                FuncV(f) => self.visit_function_pointer(f),
                SymbolV(s) => self.visit_symbol(s),
                KeywordV(s) => self.visit_symbol(s),
                SteelVal::Custom(c) => self.visit_custom_type(c),
                HashMapV(h) => self.visit_hash_map(h),
                HashSetV(s) => self.visit_hash_set(s),
                CustomStruct(c) => self.visit_steel_struct(c),
                MutableStruct(c) => self.visit_mutable_struct(c),
                PortV(p) => self.visit_port(p),
                IterV(t) => self.visit_transducer(t),
                ReducerV(r) => self.visit_reducer(r),
                FutureFunc(f) => self.visit_future_function(f),
                FutureV(f) => self.visit_future(f),
                BoxedFunction(b) => self.visit_boxed_function(b),
                ContinuationFunction(c) => self.visit_continuation(c),
                ListV(l) => self.visit_list(l),
                MutFunc(m) => self.visit_mutable_function(m),
                BuiltIn(b) => self.visit_builtin_function(b),
                MutableVector(b) => self.visit_mutable_vector(b),
                BoxedIterator(b) => self.visit_boxed_iterator(b),
                SteelVal::SyntaxObject(s) => self.visit_syntax_object(s),
                Boxed(b) => self.visit_boxed_value(b),
                Reference(r) => self.visit_reference_value(r),
                HeapAllocated(b) => self.visit_heap_allocated(b),
                Pair(p) => self.visit_pair(p),
                ByteVector(b) => self.visit_bytevector(b),
            };
        }

        ret
    }

    fn visit_pair(&mut self, pair: Gc<Pair>) -> Self::Output {
        if let Ok(inner) = Gc::try_unwrap(pair) {
            let (car, cdr) = inner.into_parts();
            self.push_back(car);
            self.push_back(cdr);
        }
    }
}

pub trait BreadthFirstSearchSteelValVisitor {
    type Output;

    fn default_output(&mut self) -> Self::Output;

    fn pop_front(&mut self) -> Option<SteelVal>;

    fn push_back(&mut self, value: SteelVal);

    fn visit(&mut self) -> Self::Output {
        let mut ret = self.default_output();

        while let Some(value) = self.pop_front() {
            ret = match value {
                Closure(c) => self.visit_closure(c),
                BoolV(b) => self.visit_bool(b),
                NumV(n) => self.visit_float(n),
                IntV(i) => self.visit_int(i),
                Rational(x) => self.visit_rational(x),
                BigRational(x) => self.visit_bigrational(x),
                BigNum(b) => self.visit_bignum(b),
                Complex(x) => self.visit_complex(x),
                CharV(c) => self.visit_char(c),
                VectorV(v) => self.visit_immutable_vector(v),
                // A flat vector is reference counted and can't be cyclic, so walk
                // its elements.
                FlatVector(v) => {
                    for value in v.iter() {
                        self.push_back(value.clone());
                    }
                    self.default_output()
                }
                Void => self.visit_void(),
                StringV(s) => self.visit_string(s),
                FuncV(f) => self.visit_function_pointer(f),
                SymbolV(s) => self.visit_symbol(s),
                KeywordV(s) => self.visit_symbol(s),
                SteelVal::Custom(c) => self.visit_custom_type(c),
                HashMapV(h) => self.visit_hash_map(h),
                HashSetV(s) => self.visit_hash_set(s),
                CustomStruct(c) => self.visit_steel_struct(c),
                MutableStruct(c) => self.visit_mutable_struct(c),
                PortV(p) => self.visit_port(p),
                IterV(t) => self.visit_transducer(t),
                ReducerV(r) => self.visit_reducer(r),
                FutureFunc(f) => self.visit_future_function(f),
                FutureV(f) => self.visit_future(f),
                BoxedFunction(b) => self.visit_boxed_function(b),
                ContinuationFunction(c) => self.visit_continuation(c),
                ListV(l) => self.visit_list(l),
                MutFunc(m) => self.visit_mutable_function(m),
                BuiltIn(b) => self.visit_builtin_function(b),
                MutableVector(b) => self.visit_mutable_vector(b),
                BoxedIterator(b) => self.visit_boxed_iterator(b),
                SteelVal::SyntaxObject(s) => self.visit_syntax_object(s),
                Boxed(b) => self.visit_boxed_value(b),
                Reference(r) => self.visit_reference_value(r),
                HeapAllocated(b) => self.visit_heap_allocated(b),
                Pair(p) => self.visit_pair(p),
                ByteVector(b) => self.visit_bytevector(b),
            };
        }

        ret
    }

    fn visit_closure(&mut self, closure: Gc<ByteCodeLambda>) -> Self::Output;
    fn visit_bool(&mut self, _: bool) -> Self::Output;
    fn visit_float(&mut self, _: f64) -> Self::Output;
    fn visit_int(&mut self, _: isize) -> Self::Output;
    fn visit_rational(&mut self, _: Rational32) -> Self::Output;
    fn visit_bigrational(&mut self, _: Gc<BigRational>) -> Self::Output;
    fn visit_bignum(&mut self, _: Gc<BigInt>) -> Self::Output;
    fn visit_complex(&mut self, _: Gc<SteelComplex>) -> Self::Output;
    fn visit_char(&mut self, _: char) -> Self::Output;
    fn visit_immutable_vector(&mut self, vector: SteelVector) -> Self::Output;
    fn visit_void(&mut self) -> Self::Output;
    fn visit_string(&mut self, string: SteelString) -> Self::Output;
    fn visit_function_pointer(&mut self, ptr: FunctionSignature) -> Self::Output;
    fn visit_symbol(&mut self, symbol: SteelString) -> Self::Output;
    fn visit_custom_type(&mut self, custom_type: GcMut<Box<dyn CustomType>>) -> Self::Output;
    fn visit_hash_map(&mut self, hashmap: SteelHashMap) -> Self::Output;
    fn visit_hash_set(&mut self, hashset: SteelHashSet) -> Self::Output;
    fn visit_steel_struct(&mut self, steel_struct: StructRef) -> Self::Output;
    fn visit_mutable_struct(
        &mut self,
        steel_struct: crate::values::structs::MutableStructRef,
    ) -> Self::Output;
    fn visit_port(&mut self, port: SteelPort) -> Self::Output;
    fn visit_transducer(&mut self, transducer: Gc<Transducer>) -> Self::Output;
    fn visit_reducer(&mut self, reducer: Gc<Reducer>) -> Self::Output;
    fn visit_future_function(&mut self, function: BoxedAsyncFunctionSignature) -> Self::Output;
    fn visit_future(&mut self, future: Gc<FutureResult>) -> Self::Output;
    fn visit_boxed_function(&mut self, function: Gc<BoxedDynFunction>) -> Self::Output;
    fn visit_continuation(&mut self, continuation: Continuation) -> Self::Output;
    fn visit_list(&mut self, list: List<SteelVal>) -> Self::Output;
    fn visit_mutable_function(&mut self, function: MutFunctionSignature) -> Self::Output;
    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) -> Self::Output;
    fn visit_builtin_function(&mut self, function: BuiltInSignature) -> Self::Output;
    fn visit_boxed_iterator(&mut self, iterator: GcMut<OpaqueIterator>) -> Self::Output;
    fn visit_syntax_object(&mut self, syntax_object: Gc<Syntax>) -> Self::Output;
    fn visit_boxed_value(&mut self, boxed_value: crate::rvals::StrongBox) -> Self::Output;
    fn visit_reference_value(&mut self, reference: Gc<OpaqueReference<'static>>) -> Self::Output;
    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) -> Self::Output;
    fn visit_pair(&mut self, pair: Gc<Pair>) -> Self::Output;
    fn visit_bytevector(&mut self, bytevector: SteelByteVector) -> Self::Output;
}

pub trait BreadthFirstSearchSteelValVisitor2 {
    type Output;

    fn default_output(&mut self) -> Self::Output;

    fn pop_front(&mut self) -> Option<SteelVal>;

    fn push_back(&mut self, value: &SteelVal);

    fn visit(&mut self) -> Self::Output {
        let mut ret = self.default_output();

        while let Some(value) = self.pop_front() {
            ret = match value {
                Closure(c) => self.visit_closure(c),
                BoolV(b) => self.visit_bool(b),
                NumV(n) => self.visit_float(n),
                IntV(i) => self.visit_int(i),
                Rational(x) => self.visit_rational(x),
                BigRational(x) => self.visit_bigrational(x),
                BigNum(b) => self.visit_bignum(b),
                Complex(x) => self.visit_complex(x),
                CharV(c) => self.visit_char(c),
                VectorV(v) => self.visit_immutable_vector(v),
                // A flat vector is reference counted and can't be cyclic, so walk
                // its elements.
                FlatVector(v) => {
                    for value in v.iter() {
                        self.push_back(value);
                    }
                    self.default_output()
                }
                Void => self.visit_void(),
                StringV(s) => self.visit_string(s),
                FuncV(f) => self.visit_function_pointer(f),
                SymbolV(s) => self.visit_symbol(s),
                KeywordV(s) => self.visit_symbol(s),
                SteelVal::Custom(c) => self.visit_custom_type(c),
                HashMapV(h) => self.visit_hash_map(h),
                HashSetV(s) => self.visit_hash_set(s),
                CustomStruct(c) => self.visit_steel_struct(c),
                MutableStruct(c) => self.visit_mutable_struct(c),
                PortV(p) => self.visit_port(p),
                IterV(t) => self.visit_transducer(t),
                ReducerV(r) => self.visit_reducer(r),
                FutureFunc(f) => self.visit_future_function(f),
                FutureV(f) => self.visit_future(f),
                BoxedFunction(b) => self.visit_boxed_function(b),
                ContinuationFunction(c) => self.visit_continuation(c),
                ListV(l) => self.visit_list(l),
                MutFunc(m) => self.visit_mutable_function(m),
                BuiltIn(b) => self.visit_builtin_function(b),
                MutableVector(b) => self.visit_mutable_vector(b),
                BoxedIterator(b) => self.visit_boxed_iterator(b),
                SteelVal::SyntaxObject(s) => self.visit_syntax_object(s),
                Boxed(b) => self.visit_boxed_value(b),
                Reference(r) => self.visit_reference_value(r),
                HeapAllocated(b) => self.visit_heap_allocated(b),
                Pair(p) => self.visit_pair(p),
                ByteVector(b) => self.visit_bytevector(b),
            };
        }

        ret
    }

    fn visit_closure(&mut self, closure: Gc<ByteCodeLambda>) -> Self::Output;
    fn visit_bool(&mut self, _: bool) -> Self::Output;
    fn visit_float(&mut self, _: f64) -> Self::Output;
    fn visit_int(&mut self, _: isize) -> Self::Output;
    fn visit_rational(&mut self, _: Rational32) -> Self::Output;
    fn visit_bigrational(&mut self, _: Gc<BigRational>) -> Self::Output;
    fn visit_bignum(&mut self, _: Gc<BigInt>) -> Self::Output;
    fn visit_complex(&mut self, _: Gc<SteelComplex>) -> Self::Output;
    fn visit_char(&mut self, _: char) -> Self::Output;
    fn visit_immutable_vector(&mut self, vector: SteelVector) -> Self::Output;
    fn visit_void(&mut self) -> Self::Output;
    fn visit_string(&mut self, string: SteelString) -> Self::Output;
    fn visit_function_pointer(&mut self, ptr: FunctionSignature) -> Self::Output;
    fn visit_symbol(&mut self, symbol: SteelString) -> Self::Output;
    fn visit_custom_type(&mut self, custom_type: GcMut<Box<dyn CustomType>>) -> Self::Output;
    fn visit_hash_map(&mut self, hashmap: SteelHashMap) -> Self::Output;
    fn visit_hash_set(&mut self, hashset: SteelHashSet) -> Self::Output;
    fn visit_steel_struct(&mut self, steel_struct: StructRef) -> Self::Output;
    fn visit_mutable_struct(
        &mut self,
        steel_struct: crate::values::structs::MutableStructRef,
    ) -> Self::Output;
    fn visit_port(&mut self, port: SteelPort) -> Self::Output;
    fn visit_transducer(&mut self, transducer: Gc<Transducer>) -> Self::Output;
    fn visit_reducer(&mut self, reducer: Gc<Reducer>) -> Self::Output;
    fn visit_future_function(&mut self, function: BoxedAsyncFunctionSignature) -> Self::Output;
    fn visit_future(&mut self, future: Gc<FutureResult>) -> Self::Output;
    fn visit_boxed_function(&mut self, function: Gc<BoxedDynFunction>) -> Self::Output;
    fn visit_continuation(&mut self, continuation: Continuation) -> Self::Output;
    fn visit_list(&mut self, list: List<SteelVal>) -> Self::Output;
    fn visit_mutable_function(&mut self, function: MutFunctionSignature) -> Self::Output;
    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) -> Self::Output;
    fn visit_builtin_function(&mut self, function: BuiltInSignature) -> Self::Output;
    fn visit_boxed_iterator(&mut self, iterator: GcMut<OpaqueIterator>) -> Self::Output;
    fn visit_syntax_object(&mut self, syntax_object: Gc<Syntax>) -> Self::Output;
    fn visit_boxed_value(&mut self, boxed_value: crate::rvals::StrongBox) -> Self::Output;
    fn visit_reference_value(&mut self, reference: Gc<OpaqueReference<'static>>) -> Self::Output;
    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) -> Self::Output;
    fn visit_pair(&mut self, pair: Gc<Pair>) -> Self::Output;
    fn visit_bytevector(&mut self, bytevector: SteelByteVector) -> Self::Output;
}

pub trait BreadthFirstSearchSteelValReferenceVisitor<'a> {
    type Output;

    fn default_output(&mut self) -> Self::Output;

    // TODO: Don't use the unsafe variant... if possible?
    fn pop_front(&mut self) -> Option<*const SteelVal>;

    fn push_back(&mut self, value: &SteelVal);

    fn visit(&mut self) -> Self::Output {
        let mut ret = self.default_output();

        while let Some(value) = self.pop_front() {
            ret = match unsafe { &(*value) } {
                Closure(c) => self.visit_closure(c),
                BoolV(b) => self.visit_bool(*b),
                NumV(n) => self.visit_float(*n),
                IntV(i) => self.visit_int(*i),
                Rational(x) => self.visit_rational(*x),
                BigRational(x) => self.visit_bigrational(x),
                Complex(_) => unimplemented!(),
                CharV(c) => self.visit_char(*c),
                VectorV(v) => self.visit_immutable_vector(v),
                // A flat vector is reference counted and can't be cyclic, so walk
                // its elements.
                FlatVector(v) => {
                    for value in v.iter() {
                        self.push_back(value);
                    }
                    self.default_output()
                }
                Void => self.visit_void(),
                StringV(s) => self.visit_string(s),
                FuncV(f) => self.visit_function_pointer(*f),
                SymbolV(s) => self.visit_symbol(s),
                KeywordV(s) => self.visit_symbol(s),
                SteelVal::Custom(c) => self.visit_custom_type(c),
                HashMapV(h) => self.visit_hash_map(h),
                HashSetV(s) => self.visit_hash_set(s),
                CustomStruct(c) => self.visit_steel_struct(c),
                MutableStruct(c) => self.visit_mutable_struct(c),
                PortV(p) => self.visit_port(p),
                IterV(t) => self.visit_transducer(t),
                ReducerV(r) => self.visit_reducer(r),
                FutureFunc(f) => self.visit_future_function(f),
                FutureV(f) => self.visit_future(f),
                BoxedFunction(b) => self.visit_boxed_function(b),
                ContinuationFunction(c) => self.visit_continuation(c),
                ListV(l) => self.visit_list(l),
                MutFunc(m) => self.visit_mutable_function(m),
                BuiltIn(b) => self.visit_builtin_function(b),
                MutableVector(b) => self.visit_mutable_vector(b),
                BoxedIterator(b) => self.visit_boxed_iterator(b),
                SteelVal::SyntaxObject(s) => self.visit_syntax_object(s),
                Boxed(b) => self.visit_boxed_value(b),
                Reference(r) => self.visit_reference_value(r),
                BigNum(b) => self.visit_bignum(b),
                HeapAllocated(b) => self.visit_heap_allocated(b),
                Pair(p) => self.visit_pair(p),
                ByteVector(b) => self.visit_bytevector(b),
            };
        }

        ret
    }

    fn visit_bytevector(&mut self, _: &'a SteelByteVector) -> Self::Output;
    fn visit_closure(&mut self, _: &'a Gc<ByteCodeLambda>) -> Self::Output;
    fn visit_bool(&mut self, _: bool) -> Self::Output;
    fn visit_float(&mut self, _: f64) -> Self::Output;
    fn visit_int(&mut self, _: isize) -> Self::Output;
    fn visit_rational(&mut self, _: Rational32) -> Self::Output;
    fn visit_bigrational(&mut self, _: &'a Gc<BigRational>) -> Self::Output;
    fn visit_bignum(&mut self, _: &'a Gc<BigInt>) -> Self::Output;
    fn visit_char(&mut self, _: char) -> Self::Output;
    fn visit_immutable_vector(&mut self, vector: &'a SteelVector) -> Self::Output;
    fn visit_void(&mut self) -> Self::Output;
    fn visit_string(&mut self, string: &'a SteelString) -> Self::Output;
    fn visit_function_pointer(&mut self, ptr: FunctionSignature) -> Self::Output;
    fn visit_symbol(&mut self, symbol: &'a SteelString) -> Self::Output;
    fn visit_custom_type(&mut self, custom_type: &'a GcMut<Box<dyn CustomType>>) -> Self::Output;
    fn visit_hash_map(&mut self, hashmap: &'a SteelHashMap) -> Self::Output;
    fn visit_hash_set(&mut self, hashset: &'a SteelHashSet) -> Self::Output;
    fn visit_steel_struct(&mut self, steel_struct: &'a StructRef) -> Self::Output;
    fn visit_mutable_struct(
        &mut self,
        steel_struct: &'a crate::values::structs::MutableStructRef,
    ) -> Self::Output;
    fn visit_port(&mut self, port: &'a SteelPort) -> Self::Output;
    fn visit_transducer(&mut self, transducer: &'a Gc<Transducer>) -> Self::Output;
    fn visit_reducer(&mut self, reducer: &'a Gc<Reducer>) -> Self::Output;
    fn visit_future_function(&mut self, function: &'a BoxedAsyncFunctionSignature) -> Self::Output;
    fn visit_future(&mut self, future: &'a Gc<FutureResult>) -> Self::Output;
    fn visit_boxed_function(&mut self, function: &'a Gc<BoxedDynFunction>) -> Self::Output;
    fn visit_continuation(&mut self, continuation: &'a Continuation) -> Self::Output;
    fn visit_list(&mut self, list: &'a List<SteelVal>) -> Self::Output;
    fn visit_mutable_function(&mut self, function: &'a MutFunctionSignature) -> Self::Output;
    fn visit_mutable_vector(&mut self, vector: &'a HeapRef<HeapVec>) -> Self::Output;
    fn visit_builtin_function(&mut self, function: &'a BuiltInSignature) -> Self::Output;
    fn visit_boxed_iterator(&mut self, iterator: &'a GcMut<OpaqueIterator>) -> Self::Output;
    fn visit_syntax_object(&mut self, syntax_object: &'a Gc<Syntax>) -> Self::Output;
    fn visit_boxed_value(&mut self, boxed_value: &'a crate::rvals::StrongBox) -> Self::Output;
    fn visit_reference_value(
        &mut self,
        reference: &'a Gc<OpaqueReference<'static>>,
    ) -> Self::Output;
    fn visit_heap_allocated(&mut self, heap_ref: &'a HeapRef<SteelVal>) -> Self::Output;
    fn visit_pair(&mut self, pair: &'a Gc<Pair>) -> Self::Output;
}

#[cfg(feature = "sync")]
pub(crate) trait BreadthFirstSearchSteelValReferenceVisitor2<'a> {
    type Output;

    fn default_output(&mut self) -> Self::Output;

    fn pop_front(&mut self) -> Option<SteelValPointer>;

    fn push_back(&mut self, value: &SteelVal);

    fn visit(&mut self) -> Self::Output {
        let mut ret = self.default_output();

        while let Some(value) = self.pop_front() {
            ret = match value {
                SteelValPointer::Closure(p) => self.visit_closure(unsafe { &(*p) }),
                SteelValPointer::VectorV(p) => self.visit_immutable_vector(unsafe { &(*p) }),
                SteelValPointer::Custom(p) => self.visit_custom_type(unsafe { &(*p) }),
                SteelValPointer::HashMapV(p) => self.visit_hash_map(unsafe { &(*p) }),
                SteelValPointer::HashSetV(p) => self.visit_hash_set(unsafe { &(*p) }),
                SteelValPointer::CustomStruct(p) => {
                    self.visit_steel_struct(unsafe { StructRef::fields_from_ptr(p) })
                }
                SteelValPointer::MutableStruct(cell) => self.visit_mutable_struct(cell),
                SteelValPointer::IterV(p) => self.visit_transducer(unsafe { &(*p) }),
                SteelValPointer::ReducerV(p) => self.visit_reducer(unsafe { &(*p) }),
                SteelValPointer::ContinuationFunction(p) => {
                    self.visit_continuation(unsafe { &(*p) })
                }
                SteelValPointer::ListV(raw_cell) => self.visit_list(raw_cell),
                SteelValPointer::Pair(p) => self.visit_pair(unsafe { &(*p) }),
                SteelValPointer::MutableVector(heap_ref) => self.visit_mutable_vector(heap_ref),
                SteelValPointer::SyntaxObject(p) => self.visit_syntax_object(unsafe { &(*p) }),
                SteelValPointer::BoxedIterator(p) => self.visit_boxed_iterator(unsafe { &(*p) }),
                SteelValPointer::Boxed(p) => self.visit_boxed_value(unsafe { &(*p) }),
                SteelValPointer::HeapAllocated(heap_ref) => self.visit_heap_allocated(heap_ref),
            };
        }

        ret
    }

    fn visit_closure(&mut self, _: &'a ByteCodeLambda) -> Self::Output;
    fn visit_immutable_vector(&mut self, vector: &'a Vector<SteelVal>) -> Self::Output;
    fn visit_custom_type(&mut self, custom_type: &'a RwLock<Box<dyn CustomType>>) -> Self::Output;
    fn visit_hash_map(&mut self, hashmap: &'a crate::HashMap<SteelVal, SteelVal>) -> Self::Output;
    fn visit_hash_set(&mut self, hashset: &'a crate::HashSet<SteelVal>) -> Self::Output;
    fn visit_steel_struct(&mut self, fields: &'a [SteelVal]) -> Self::Output;
    fn visit_mutable_struct(
        &mut self,
        cell: crate::values::structs::MutableStructCell,
    ) -> Self::Output;
    fn visit_transducer(&mut self, transducer: &'a Transducer) -> Self::Output;
    fn visit_reducer(&mut self, reducer: &'a Reducer) -> Self::Output;
    fn visit_continuation(&mut self, continuation: &'a RwLock<ContinuationMark>) -> Self::Output;
    fn visit_list(&mut self, list: crate::values::lists::CellPointer<SteelVal>) -> Self::Output;
    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) -> Self::Output;
    fn visit_boxed_iterator(&mut self, iterator: &'a RwLock<OpaqueIterator>) -> Self::Output;
    fn visit_syntax_object(&mut self, syntax_object: &'a Syntax) -> Self::Output;
    fn visit_boxed_value(
        &mut self,
        boxed_value: &'a crate::values::lock::SpinLock<crate::rvals::BoxContents>,
    ) -> Self::Output;
    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) -> Self::Output;
    fn visit_pair(&mut self, pair: &'a Pair) -> Self::Output;
}

steel_parser::process_state! {
    #[state(Runtime)]
    thread_local! {
        static LEFT_QUEUE: RefCell<Vec<SteelVal>> = RefCell::new(Vec::with_capacity(128));
    }
    #[state(Runtime)]
    thread_local! {
        static RIGHT_QUEUE: RefCell<Vec<SteelVal>> = RefCell::new(Vec::with_capacity(128));
    }
    #[state(Runtime)]
    thread_local! {
        static VISITED_SET: RefCell<FxHashSet<((usize, usize), (usize, usize))>> = RefCell::new(FxHashSet::default());
    }
    #[state(Runtime)]
    thread_local! {
        // The pairs added by comparisons that started inside another one, in order.
        static VISITED_NESTED: RefCell<Vec<((usize, usize), (usize, usize))>> = const { RefCell::new(Vec::new()) };
    }
    #[state(Runtime)]
    thread_local! {
        static EQ_DEPTH: Cell<usize> = const { Cell::new(0) };
    }
}

fn increment_eq_depth() {
    #[cfg(feature = "sandbox")]
    EQ_DEPTH.with(|x| x.set(x.get() + 1));
}

fn decrement_eq_depth() {
    #[cfg(feature = "sandbox")]
    EQ_DEPTH.with(|x| x.set(x.get() - 1));
}

fn reset_eq_depth() {
    #[cfg(feature = "sandbox")]
    EQ_DEPTH.with(|x| x.set(0));
}

fn eq_depth() -> usize {
    #[cfg(feature = "sandbox")]
    return EQ_DEPTH.with(|x| x.get());

    #[cfg(not(feature = "sandbox"))]
    0
}

struct RecursiveEqualityHandler<'a> {
    left: EqualityVisitor<'a>,
    right: EqualityVisitor<'a>,
    // Whether this comparison started inside another one, which looking a key
    // up in a hash map or a hash set does. The pairs compared are shared with
    // it, so a value both reach is compared once. A comparison that fails
    // takes its pairs back out, since the one around it goes on.
    nested: bool,
}

/// Whether two values that hold no other values are `equal?`, as `visit`
/// decides it, or None when either one can hold other values.
fn plain_equal(left: &SteelVal, right: &SteelVal) -> Option<bool> {
    match (left, right) {
        (IntV(l), IntV(r)) => Some(l == r),
        (NumV(l), NumV(r)) => Some(l == r),
        (BoolV(l), BoolV(r)) => Some(l == r),
        (CharV(l), CharV(r)) => Some(l == r),
        (Void, Void) => Some(true),
        (StringV(l), StringV(r)) => Some(l == r),
        (SymbolV(l), SymbolV(r)) => Some(l == r),
        (KeywordV(l), KeywordV(r)) => Some(l == r),
        _ => None,
    }
}

impl<'a> RecursiveEqualityHandler<'a> {
    pub fn compare_equality(&mut self, left: SteelVal, right: SteelVal) -> bool {
        self.left.push_back(left);
        self.right.push_back(right);

        self.visit()
    }

    /// Compares the elements of two vectors pairwise. Values that hold no others
    /// are compared here, and the rest are queued, which saves a clone, a push
    /// and a pop per element for vectors of plain values.
    fn compare_elements<'v>(
        &mut self,
        pairs: impl Iterator<Item = (&'v SteelVal, &'v SteelVal)>,
    ) -> bool {
        for (l, r) in pairs {
            match plain_equal(l, r) {
                Some(true) => {}
                Some(false) => return false,
                None => {
                    self.left.push_back(l.clone());
                    self.right.push_back(r.clone());
                }
            }
        }
        true
    }

    fn should_visit(&mut self, left: (usize, usize), right: (usize, usize)) -> bool {
        let added = VISITED_SET.with(|visited| visited.borrow_mut().insert((left, right)));
        if added && self.nested {
            VISITED_NESTED.with(|nested| nested.borrow_mut().push((left, right)));
        }
        added
    }

    fn visit(&mut self) -> bool {
        loop {
            let (left, right) = match (self.left.pop_front(), self.right.pop_front()) {
                (Some(l), Some(r)) => (l, r),
                (None, None) => return true,
                _ => return false,
            };

            // println!("{} - {}", left, right);

            // println!(
            //     "Queue size: {:?}",
            //     self.left.queue.len(),
            //     // self.right.queue.len()
            // );

            match (left, right) {
                (ListV(l), ListV(r)) => {
                    // If we've reached the same object, we're good
                    if l.ptr_eq(&r) || l.storage_ptr_eq(&r) {
                        continue;
                    }

                    if self.should_visit(l.identity_tuple(), r.identity_tuple()) {
                        if l.len() != r.len() {
                            return false;
                        }

                        for (lvalue, rvalue) in l.iter().zip(r.iter()) {
                            // TODO: @Matt - need to do optimistic checks here so we don't
                            // visit things we don't need to - basically a "check left" function
                            match (lvalue, rvalue) {
                                (SteelVal::ListV(llist), SteelVal::ListV(rlist))
                                    if (llist.is_empty() && rlist.is_empty())
                                        || llist.ptr_eq(rlist)
                                        || llist.storage_ptr_eq(rlist) =>
                                {
                                    continue;
                                }
                                // (SteelVal::ListV(llist), SteelVal::ListV(rlist)) if llist.len() == 1 && rlist.len() == 1 {

                                // }
                                (a, b) => {
                                    // println!("Pushing back: {}", a);

                                    self.left.push_back(a.clone());
                                    self.right.push_back(b.clone());
                                }
                            }
                        }
                    }

                    continue;
                }
                // If we run into issues with any stack overflow
                // check here first.
                (Pair(l), Pair(r)) => {
                    if Gc::ptr_eq(&l, &r) {
                        continue;
                    }

                    if self.should_visit((l.as_ptr() as usize, 0), (r.as_ptr() as usize, 0)) {
                        self.left.push_back(l.car());
                        self.right.push_back(r.car());

                        self.left.push_back(l.cdr());
                        self.right.push_back(r.cdr());
                    }

                    continue;
                }
                (BoolV(l), BoolV(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (NumV(l), NumV(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (IntV(l), IntV(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (Rational(l), Rational(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (BigRational(l), BigRational(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (Complex(l), Complex(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (CharV(l), CharV(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (VectorV(l), VectorV(r)) => {
                    if l.len() != r.len() {
                        return false;
                    }

                    // If these point to the same object, break early
                    if Gc::ptr_eq(&l.0, &r.0) {
                        continue;
                    }

                    // Should we visit these?
                    if self.should_visit((l.0.as_ptr() as usize, 0), (r.0.as_ptr() as usize, 0))
                        && !self.compare_elements(l.iter().zip(r.iter()))
                    {
                        return false;
                    }

                    continue;
                }
                // Flat vectors can't be cyclic, so compare the elements directly
                (FlatVector(l), FlatVector(r)) => {
                    if l.len() != r.len() {
                        return false;
                    }

                    if Gc::ptr_eq(&l, &r) {
                        continue;
                    }

                    if !self.compare_elements(l.iter().zip(r.iter())) {
                        return false;
                    }
                }

                (VectorV(l), MutableVector(r)) => {
                    if l.len() != r.borrow(|x| x.len()) {
                        return false;
                    }

                    if !r.borrow(|r| self.compare_elements(l.iter().zip(r.iter()))) {
                        return false;
                    }

                    continue;
                }
                (MutableVector(l), VectorV(r)) => {
                    if l.borrow(|x| x.len()) != r.len() {
                        return false;
                    }

                    if !l.borrow(|l| self.compare_elements(l.iter().zip(r.iter()))) {
                        return false;
                    }

                    continue;
                }

                (FlatVector(l), VectorV(r)) => {
                    if l.len() != r.len() {
                        return false;
                    }

                    if !self.compare_elements(l.iter().zip(r.iter())) {
                        return false;
                    }

                    continue;
                }
                (VectorV(l), FlatVector(r)) => {
                    if l.len() != r.len() {
                        return false;
                    }

                    if !self.compare_elements(l.iter().zip(r.iter())) {
                        return false;
                    }

                    continue;
                }
                (FlatVector(l), MutableVector(r)) => {
                    if l.len() != r.borrow(|x| x.len()) {
                        return false;
                    }

                    if !r.borrow(|r| self.compare_elements(l.iter().zip(r.iter()))) {
                        return false;
                    }

                    continue;
                }
                (MutableVector(l), FlatVector(r)) => {
                    if l.borrow(|x| x.len()) != r.len() {
                        return false;
                    }

                    if !l.borrow(|l| self.compare_elements(l.iter().zip(r.iter()))) {
                        return false;
                    }

                    continue;
                }
                (Void, Void) => {
                    continue;
                }
                (StringV(l), StringV(r)) => {
                    if l != r {
                        return false;
                    }
                    continue;
                }
                (FuncV(l), FuncV(r)) => {
                    if l as usize != r as usize {
                        return false;
                    }
                    continue;
                }
                (MutFunc(l), MutFunc(r)) => {
                    if l as usize != r as usize {
                        return false;
                    }
                    continue;
                }
                (BoxedFunction(l), BoxedFunction(r)) => {
                    if !Gc::ptr_eq(&l, &r) {
                        return false;
                    }
                    continue;
                }
                (ByteVector(l), ByteVector(r)) => {
                    if l != r {
                        return false;
                    }
                    continue;
                }
                (SymbolV(l), SymbolV(r)) | (KeywordV(l), KeywordV(r)) => {
                    if l != r {
                        return false;
                    }
                    continue;
                }
                (SteelVal::Custom(l), SteelVal::Custom(r)) => {
                    if l.read().inner_type_id() != r.read().inner_type_id() {
                        return false;
                    }

                    if l.read().check_equality_hint(r.read().as_ref()) {
                        // Go down to the next level
                        self.left.visit_custom_type(l);
                        self.right.visit_custom_type(r);
                        continue;
                    } else {
                        return false;
                    }
                }

                (SteelVal::Custom(l), other) => {
                    if l.read().check_equality_hint_general(&other) {
                        self.left.visit_custom_type(l);

                        match other {
                            Closure(x) => self.right.visit_closure(x),
                            VectorV(v) => self.right.visit_immutable_vector(v),
                            SteelVal::Custom(r) => self.right.visit_custom_type(r),
                            HashMapV(r) => self.right.visit_hash_map(r),
                            HashSetV(r) => self.right.visit_hash_set(r),
                            CustomStruct(r) => self.right.visit_steel_struct(r),
                            PortV(r) => self.right.visit_port(r),
                            IterV(r) => self.right.visit_transducer(r),
                            ReducerV(r) => self.right.visit_reducer(r),
                            ContinuationFunction(r) => self.right.visit_continuation(r),
                            ListV(r) => self.right.visit_list(r),
                            SteelVal::Pair(r) => self.right.visit_pair(r),
                            MutableVector(r) => self.right.visit_mutable_vector(r),
                            BoxedIterator(r) => self.right.visit_boxed_iterator(r),
                            SteelVal::SyntaxObject(r) => self.right.visit_syntax_object(r),
                            Boxed(r) => self.right.visit_boxed_value(r),
                            HeapAllocated(r) => self.right.visit_heap_allocated(r),
                            _ => {}
                        }

                        continue;
                    } else {
                        return false;
                    }
                }

                (other, SteelVal::Custom(r)) => {
                    if r.read().check_equality_hint_general(&other) {
                        match other {
                            Closure(x) => self.left.visit_closure(x),
                            VectorV(v) => self.left.visit_immutable_vector(v),
                            SteelVal::Custom(r) => self.left.visit_custom_type(r),
                            HashMapV(r) => self.left.visit_hash_map(r),
                            HashSetV(r) => self.left.visit_hash_set(r),
                            CustomStruct(r) => self.left.visit_steel_struct(r),
                            PortV(r) => self.left.visit_port(r),
                            IterV(r) => self.left.visit_transducer(r),
                            ReducerV(r) => self.left.visit_reducer(r),
                            ContinuationFunction(r) => self.left.visit_continuation(r),
                            ListV(r) => self.left.visit_list(r),
                            SteelVal::Pair(r) => self.left.visit_pair(r),
                            MutableVector(r) => self.left.visit_mutable_vector(r),
                            BoxedIterator(r) => self.left.visit_boxed_iterator(r),
                            SteelVal::SyntaxObject(r) => self.left.visit_syntax_object(r),
                            Boxed(r) => self.left.visit_boxed_value(r),
                            HeapAllocated(r) => self.left.visit_heap_allocated(r),
                            _ => {}
                        }

                        self.right.visit_custom_type(r);

                        continue;
                    } else {
                        return false;
                    }
                }

                (SteelVal::HashMapV(l), SteelVal::HashMapV(r)) => {
                    if Gc::ptr_eq(&l.0, &r.0) {
                        continue;
                    }

                    if self.should_visit((l.0.as_ptr() as usize, 0), (r.0.as_ptr() as usize, 0)) {
                        if l.len() != r.len() {
                            return false;
                        }

                        // TODO: Implicitly here we are assuming that this key was even hashable
                        // to begin with, since it ended up in the right spot, and didn't blow
                        // the stack on a recursive structure.
                        //
                        // This still does not handle the pathological edge case of something like
                        // (hash (hash (hash ...) value) value)
                        //
                        // In this case, we'll get a stack overflow, when trying to compare equality
                        // with these maps if they're sufficiently deep.
                        //
                        // The issue is that if the two maps are equivalent, we need to check the
                        // existence of each key in the left map with each key in the right map.
                        // Doing so invokes an equality check, where we'll then invoke this logic
                        // again. We could solve this by disallowing hashmaps as keys - then
                        // we would not the same issue where putting a hashmap into the map
                        // causes the equality checks to go off the rails.

                        if eq_depth() > 512 {
                            log::error!("Aborting eq checks before the stack overflows");

                            return false;
                        }

                        for (key, value) in l.0.iter() {
                            if let Some(right_value) = r.0.get(key) {
                                self.left.push_back(value.clone());
                                self.right.push_back(right_value.clone());
                            } else {
                                // We know that these are not equal, because the
                                // key in the left map does not exist in the right
                                return false;
                            }
                        }
                    }

                    continue;
                }
                (HashSetV(l), HashSetV(r)) => {
                    if Gc::ptr_eq(&l.0, &r.0) {
                        continue;
                    }

                    if self.should_visit((l.0.as_ptr() as usize, 0), (r.0.as_ptr() as usize, 0)) {
                        if l.len() != r.len() {
                            return false;
                        }
                        if eq_depth() > 512 {
                            log::error!("Aborting eq checks before the stack overflows");

                            return false;
                        }

                        for key in l.0.iter() {
                            if !r.0.contains(key) {
                                return false;
                            }
                        }
                    }

                    continue;
                }
                // An opaque struct is only equal to itself. Transparent ones of
                // the same type compare their fields, less any the type skips.
                (MutableStruct(l), MutableStruct(r)) => {
                    if l.ptr_eq(&r) {
                        continue;
                    }

                    if l.descriptor() != r.descriptor() || l.len() != r.len() {
                        return false;
                    }

                    let equality = l.descriptor().equality();
                    if !equality.transparent {
                        return false;
                    }

                    if self.should_visit((l.as_ptr() as usize, 0), (r.as_ptr() as usize, 0)) {
                        let (left, right) = (l.fields(), r.fields());
                        let pairs = left
                            .iter()
                            .zip(right.iter())
                            .enumerate()
                            .filter(|(i, _)| equality.compares(*i))
                            .map(|(_, pair)| pair);
                        if !self.compare_elements(pairs) {
                            return false;
                        }
                    }

                    continue;
                }
                (CustomStruct(l), CustomStruct(r)) => {
                    if l.ptr_eq(&r) {
                        continue;
                    }

                    if l.descriptor() != r.descriptor() {
                        return false;
                    }

                    let equality = l.descriptor().equality();
                    if !equality.transparent {
                        return false;
                    }

                    if self.should_visit((l.as_ptr() as usize, 0), (r.as_ptr() as usize, 0)) {
                        let pairs = l
                            .fields()
                            .iter()
                            .zip(r.fields().iter())
                            .enumerate()
                            .filter(|(i, _)| equality.compares(*i))
                            .map(|(_, pair)| pair);
                        if !self.compare_elements(pairs) {
                            return false;
                        }
                    }

                    continue;
                }
                (PortV(l), PortV(r)) => {
                    if l != r {
                        return false;
                    }

                    continue;
                }
                (IterV(l), IterV(r)) => {
                    self.left.visit_transducer(l);
                    self.right.visit_transducer(r);

                    continue;
                }
                (ReducerV(l), ReducerV(r)) => {
                    if core::mem::discriminant(&*l) != core::mem::discriminant(&*r) {
                        return false;
                    }

                    self.left.visit_reducer(l);
                    self.right.visit_reducer(r);

                    continue;
                }
                // FutureV(f) => self.visit_future(f),
                (ContinuationFunction(l), ContinuationFunction(r)) => {
                    if !Continuation::ptr_eq(&l, &r) {
                        return false;
                    }

                    continue;
                }
                (BuiltIn(l), BuiltIn(r)) => {
                    if l as usize != r as usize {
                        return false;
                    }
                    continue;
                }
                (FutureFunc(l), FutureFunc(r)) => {
                    if !crate::gc::Shared::ptr_eq(&l, &r) {
                        return false;
                    }

                    continue;
                }
                (FutureV(l), FutureV(r)) => {
                    if !Gc::ptr_eq(&l, &r) {
                        return false;
                    }

                    continue;
                }
                // MutableVector(b) => self.visit_mutable_vector(b),
                // BoxedIterator(b) => self.visit_boxed_iterator(b),
                // SteelVal::SyntaxObject(s) => self.visit_syntax_object(s),
                // Boxed(b) => self.visit_boxed_value(b),
                // Reference(r) => self.visit_reference_value(r),
                (BigNum(l), BigNum(r)) => {
                    if l != r {
                        return false;
                    }
                    continue;
                }
                (SyntaxObject(l), SyntaxObject(r)) => {
                    if Gc::ptr_eq(&l, &r) {
                        continue;
                    }

                    self.left.visit_syntax_object(l);
                    self.right.visit_syntax_object(r);

                    continue;
                }
                (Boxed(l), Boxed(r)) => {
                    if Gc::ptr_eq(&l, &r) {
                        continue;
                    }

                    // A box can hold itself
                    if self.should_visit((l.as_ptr() as usize, 0), (r.as_ptr() as usize, 0)) {
                        self.left.visit_boxed_value(l);
                        self.right.visit_boxed_value(r);
                    }

                    continue;
                }
                (HeapAllocated(l), HeapAllocated(r)) => {
                    if HeapRef::ptr_eq(&l, &r) {
                        continue;
                    }

                    if self.should_visit((l.as_ptr_usize(), 0), (r.as_ptr_usize(), 0)) {
                        self.left.visit_heap_allocated(l);
                        self.right.visit_heap_allocated(r);
                    }

                    continue;
                }

                (MutableVector(l), MutableVector(r)) => {
                    if HeapRef::ptr_eq(&l, &r) {
                        continue;
                    }

                    if self.should_visit((l.as_ptr_usize(), 0), (r.as_ptr_usize(), 0)) {
                        if l.borrow(|x| x.len()) != r.borrow(|x| x.len()) {
                            return false;
                        }

                        // A copy of one side, so that only one vector is locked
                        // at a time
                        let left: Vec<SteelVal> = l.borrow(|x| x.iter().cloned().collect());
                        if !r.borrow(|r| self.compare_elements(left.iter().zip(r.iter()))) {
                            return false;
                        }
                    }

                    continue;
                }
                (Closure(l), Closure(r)) => {
                    if l != r {
                        return false;
                    }

                    self.left.visit_closure(l);
                    self.right.visit_closure(r);

                    continue;
                }
                (_, _) => {
                    return false;
                }
            }

            // unreachable!();
        }
    }
}

// TODO: This _needs_ to use references. Or otherwise we'll thrash stuff on drop
pub struct EqualityVisitor<'a> {
    // Mark each node that we've visited, if we encounter any mutable objects
    // on the way, then we'll start using the visited set. But we'll optimistically
    // assume that there are no mutable objects, and we won't start using this
    // until we absolutely have to.
    // found_mutable_object: bool,
    queue: &'a mut Vec<SteelVal>,
}

impl<'a> BreadthFirstSearchSteelValVisitor for EqualityVisitor<'a> {
    type Output = ();

    fn default_output(&mut self) -> Self::Output {}

    fn pop_front(&mut self) -> Option<SteelVal> {
        self.queue.pop()
    }

    fn push_back(&mut self, value: SteelVal) {
        self.queue.push(value)
    }

    fn visit_closure(&mut self, _closure: Gc<ByteCodeLambda>) -> Self::Output {}

    // Leaf nodes, we don't need to do anything here
    fn visit_bytevector(&mut self, _bytevector: SteelByteVector) -> Self::Output {}
    fn visit_bool(&mut self, _boolean: bool) -> Self::Output {}
    fn visit_float(&mut self, _float: f64) -> Self::Output {}
    fn visit_int(&mut self, _int: isize) -> Self::Output {}
    fn visit_rational(&mut self, _: Rational32) -> Self::Output {}
    fn visit_bigrational(&mut self, _: Gc<BigRational>) -> Self::Output {}
    fn visit_bignum(&mut self, _: Gc<BigInt>) -> Self::Output {}
    fn visit_complex(&mut self, _: Gc<SteelComplex>) -> Self::Output {}
    fn visit_char(&mut self, _c: char) -> Self::Output {}
    fn visit_void(&mut self) -> Self::Output {}
    fn visit_string(&mut self, _string: SteelString) -> Self::Output {}
    fn visit_function_pointer(&mut self, _ptr: FunctionSignature) -> Self::Output {}
    fn visit_symbol(&mut self, _symbol: SteelString) -> Self::Output {}
    fn visit_port(&mut self, _port: SteelPort) -> Self::Output {}
    fn visit_boxed_function(&mut self, _function: Gc<BoxedDynFunction>) -> Self::Output {}
    fn visit_mutable_function(&mut self, _function: MutFunctionSignature) -> Self::Output {}
    fn visit_builtin_function(&mut self, _function: BuiltInSignature) -> Self::Output {}

    //
    fn visit_immutable_vector(&mut self, vector: SteelVector) -> Self::Output {
        // If we've found the mutable object, mark that this has been visited. Only
        // if self.should_visit(vector.0.as_ptr() as usize) {
        for value in vector.iter() {
            self.push_back(value.clone());
        }
        // }
    }

    // SHOULD SET MUTABLE HERE
    fn visit_custom_type(&mut self, custom_type: GcMut<Box<dyn CustomType>>) -> Self::Output {
        custom_type.read().visit_children_for_equality(self);
    }

    fn visit_hash_map(&mut self, _hashmap: SteelHashMap) -> Self::Output {
        // TODO: See comment above
    }

    fn visit_hash_set(&mut self, _hashset: SteelHashSet) -> Self::Output {
        // TODO: See comment above
    }

    fn visit_steel_struct(&mut self, steel_struct: StructRef) -> Self::Output {
        // if self.should_visit(steel_struct.as_ptr() as usize) {
        for value in steel_struct.fields().iter() {
            self.push_back(value.clone());
        }
        // }
    }

    fn visit_mutable_struct(
        &mut self,
        steel_struct: crate::values::structs::MutableStructRef,
    ) -> Self::Output {
        for value in steel_struct.fields() {
            self.push_back(value);
        }
    }

    fn visit_transducer(&mut self, transducer: Gc<Transducer>) -> Self::Output {
        for transducer in transducer.ops.iter() {
            match transducer.clone() {
                crate::values::transducers::Transducers::Map(m) => self.push_back(m),
                crate::values::transducers::Transducers::Filter(v) => self.push_back(v),
                crate::values::transducers::Transducers::Take(t) => self.push_back(t),
                crate::values::transducers::Transducers::Drop(d) => self.push_back(d),
                crate::values::transducers::Transducers::FlatMap(fm) => self.push_back(fm),
                crate::values::transducers::Transducers::Flatten => {}
                crate::values::transducers::Transducers::Window(w) => self.push_back(w),
                crate::values::transducers::Transducers::TakeWhile(tw) => self.push_back(tw),
                crate::values::transducers::Transducers::DropWhile(dw) => self.push_back(dw),
                crate::values::transducers::Transducers::Extend(e) => self.push_back(e),
                crate::values::transducers::Transducers::Cycle => {}
                crate::values::transducers::Transducers::Enumerating => {}
                crate::values::transducers::Transducers::Zipping(z) => self.push_back(z),
                crate::values::transducers::Transducers::Interleaving(i) => self.push_back(i),
                crate::values::transducers::Transducers::MapPair(p) => self.push_back(p),
            }
        }
    }

    fn visit_reducer(&mut self, reducer: Gc<Reducer>) -> Self::Output {
        match reducer.as_ref().clone() {
            Reducer::ForEach(f) => self.push_back(f),
            Reducer::Generic(rf) => {
                self.push_back(rf.initial_value);
                self.push_back(rf.function);
            }
            _ => {}
        }
    }

    fn visit_future_function(&mut self, _function: BoxedAsyncFunctionSignature) -> Self::Output {}
    fn visit_future(&mut self, _future: Gc<FutureResult>) -> Self::Output {}

    fn visit_continuation(&mut self, _continuation: Continuation) -> Self::Output {}

    fn visit_list(&mut self, list: List<SteelVal>) -> Self::Output {
        for value in list.iter() {
            self.push_back(value.clone());
        }
    }

    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) -> Self::Output {
        vector.borrow(|x| {
            for value in x.iter() {
                self.push_back(value.clone());
            }
        })
    }

    fn visit_boxed_iterator(&mut self, _iterator: GcMut<OpaqueIterator>) -> Self::Output {}

    fn visit_syntax_object(&mut self, syntax_object: Gc<Syntax>) -> Self::Output {
        if let Some(raw) = syntax_object.raw.clone() {
            self.push_back(raw);
        }

        self.push_back(syntax_object.syntax.clone());
    }

    fn visit_boxed_value(&mut self, boxed_value: crate::rvals::StrongBox) -> Self::Output {
        self.push_back(boxed_value.read().clone());
    }

    fn visit_reference_value(&mut self, _reference: Gc<OpaqueReference<'static>>) -> Self::Output {}

    // Should set mutable here
    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) -> Self::Output {
        // self.found_mutable_object = true;

        // if self.should_visit(heap_ref.as_ptr_usize()) {
        self.push_back(heap_ref.get());
        // }
    }

    fn visit_pair(&mut self, pair: Gc<Pair>) -> Self::Output {
        self.push_back(pair.car());
        self.push_back(pair.cdr());
    }
}

impl PartialEq for SteelVal {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Void, Void) => true,
            (BoolV(l), BoolV(r)) => l == r,
            (IntV(l), IntV(r)) => l == r,
            (NumV(l), NumV(r)) => l == r,
            (Rational(l), Rational(r)) => l == r,
            (BigRational(l), BigRational(r)) => l == r,
            (BigNum(l), BigNum(r)) => l == r,
            (Complex(l), Complex(r)) => l == r,
            (StringV(l), StringV(r)) => l == r,
            (SymbolV(l), SymbolV(r)) => l == r,
            (KeywordV(l), KeywordV(r)) => l == r,
            (CharV(l), CharV(r)) => l == r,
            (FuncV(l), FuncV(r)) => *l as usize == *r as usize,
            (ByteVector(l), ByteVector(r)) => l == r,
            (BoxedFunction(l), BoxedFunction(r)) => Gc::ptr_eq(l, r),
            // (VectorV(l), VectorV(r)) => l == r,
            // (ListV(l), ListV(r)) => l == r,
            // (HashSetV(l), HashSetV(r)) => l == r,
            // (HashMapV(l), HashMapV(r)) => l == r,
            // (Closure(l), Closure(r)) => l == r,
            // (IterV(l), IterV(r)) => l == r,
            // (ListV(l), ListV(r)) => l == r,
            // (CustomStruct(l), CustomStruct(r)) => l == r,
            // (Custom(l), Custom(r)) => Gc::ptr_eq(l, r),
            // (HeapAllocated(l), HeapAllocated(r)) => l.get() == r.get(),
            (left, right) => {
                LEFT_QUEUE.with(|left_queue| {
                    RIGHT_QUEUE.with(|right_queue| {
                        match (left_queue.try_borrow_mut(), right_queue.try_borrow_mut()) {
                            (Ok(mut left_queue), Ok(mut right_queue)) => {
                                let mut equality_handler = RecursiveEqualityHandler {
                                    left: EqualityVisitor {
                                        queue: &mut left_queue,
                                    },
                                    right: EqualityVisitor {
                                        queue: &mut right_queue,
                                    },
                                    nested: false,
                                };

                                let res =
                                    equality_handler.compare_equality(left.clone(), right.clone());

                                reset_eq_depth();

                                // Clean up!
                                equality_handler.left.queue.clear();
                                equality_handler.right.queue.clear();
                                VISITED_SET.with(|visited| visited.borrow_mut().clear());
                                VISITED_NESTED.with(|nested| nested.borrow_mut().clear());

                                res
                            }
                            // The queues are in use, so this is inside
                            // another comparison.
                            _ => {
                                let mut left_queue = Vec::new();
                                let mut right_queue = Vec::new();

                                let added = VISITED_NESTED.with(|nested| nested.borrow().len());

                                increment_eq_depth();

                                let mut equality_handler = RecursiveEqualityHandler {
                                    left: EqualityVisitor {
                                        queue: &mut left_queue,
                                    },
                                    right: EqualityVisitor {
                                        queue: &mut right_queue,
                                    },
                                    nested: true,
                                };

                                let res =
                                    equality_handler.compare_equality(left.clone(), right.clone());

                                decrement_eq_depth();

                                if !res {
                                    VISITED_NESTED.with(|nested| {
                                        VISITED_SET.with(|visited| {
                                            let mut visited = visited.borrow_mut();
                                            for pair in nested.borrow_mut().drain(added..) {
                                                visited.remove(&pair);
                                            }
                                        })
                                    });
                                }

                                res
                            }
                        }
                    })
                })
            }
        }
    }
}

// Whether a symbol's name would read back as something else written bare: a number, a boolean
// or another `#` form, a keyword, more than one datum, or nothing. Checked without the lexer,
// which interns every name it reads.
fn needs_bars(name: &str) -> bool {
    let Some(first) = name.chars().next() else {
        return true;
    };
    name == "."
        // `##` and `#%` names read as themselves
        || (first == '#' && !name.starts_with("##") && !name.starts_with("#%"))
        || name
            .chars()
            .any(|c| c.is_whitespace() || "()[]{}\"';`,|\\".contains(c))
        || steel_parser::lexer::parse_number(name, None).is_some()
}
