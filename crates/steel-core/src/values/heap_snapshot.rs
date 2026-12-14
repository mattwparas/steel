// A heap snapshot: every value reachable from the collector's roots, walked
// with the world stopped, as a graph. Part A of STEEL-HEAP-PROFILER.md. It
// reads what the marker reads and the same way, but sets no mark bits: values
// are told apart by address.
//
// From the graph: a census by kind, what each kind of root reaches, retained
// sizes (dominators), paths from the roots to a value, and the references
// held from outside the graph (reference counts less the references the walk
// found).
//
// Sizes are estimates: a header for the reference count and allocator prefix,
// the value, and the buffers it owns. Lists are one node per view, so tails
// that share cells can be counted twice or missed; persistent hash maps are
// one node each.

use std::collections::HashMap;

use num_bigint::BigInt;
use num_rational::{BigRational, Rational32};

use crate::gc::shared::ShareableMut;
use crate::gc::{unsafe_erased_pointers::OpaqueReference, Gc, GcMut};
use crate::rvals::cycles::BreadthFirstSearchSteelValVisitor;
use crate::rvals::{
    BoxedAsyncFunctionSignature, CustomType, FunctionSignature, FutureResult,
    MutFunctionSignature, OpaqueIterator, SteelByteVector, SteelComplex, SteelHashMap,
    SteelHashSet, SteelString, SteelVector, Syntax,
};
use crate::steel_vm::vm::{BuiltInSignature, Continuation, ContinuationMark};
use crate::values::closed::{HeapRef, HeapVec};
pub use crate::values::closed::RootKind;
use crate::values::functions::{BoxedDynFunction, ByteCodeLambda};
use crate::values::lists::{List, Pair};
use crate::values::port::SteelPort;
use crate::values::structs::{MutableStructRef, StructRef};
use crate::values::transducers::{Reducer, Transducer};
use crate::SteelVal;

// Reference count and allocator prefix, about
const HEADER: usize = 24;
const SLOT: usize = core::mem::size_of::<SteelVal>();
// The synthetic node the roots hang from
const ROOT: u32 = 0;

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct CensusRow {
    /// The value's kind: `pair`, `string`, `closure`, `struct:<name>`,
    /// `custom:<type>`, ...
    pub kind: String,
    pub count: usize,
    /// Estimated bytes
    pub bytes: usize,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RootRow {
    /// `global`, `stack`, `capture`, `thread-local`, `host`, ...
    pub kind: &'static str,
    /// Root values of that kind
    pub roots: usize,
    /// Objects and estimated bytes reached first from roots of that kind.
    /// Kinds are walked in the order of `RootKind`, globals first.
    pub objects: usize,
    pub bytes: usize,
}

/// Objects of one kind that have references from outside the graph: from
/// Rust, the host, compiled code's constants, or leaks
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct OutsideRow {
    pub kind: String,
    pub objects: usize,
    pub references: usize,
}

/// How an object refers to another
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Label {
    /// From the synthetic root: the root's kind and its index among them
    /// (a global's slot, a stack slot)
    Root(RootKind, u32),
    Car,
    Cdr,
    Element(u32),
    Field(u32),
    Capture(u32),
    Key,
    Value,
    /// A box's or a heap cell's value
    Contents,
    Contract,
    Handler,
    /// What a host type, future or port holds
    Child(u32),
    Other,
}

#[derive(Debug, Clone)]
pub struct Node {
    pub kind: u32,
    pub shallow: u32,
    /// Reference count, where the kind has one
    pub refcount: Option<u32>,
    pub address: usize,
}

#[derive(Debug, Clone, Copy)]
pub struct Edge {
    pub from: u32,
    pub to: u32,
    pub label: Label,
}

/// The heap as a graph. Node 0 is a synthetic root with an edge to each root.
#[derive(Debug, Clone, Default)]
pub struct HeapSnapshot {
    pub objects: usize,
    /// Estimated bytes of everything reached
    pub bytes: usize,
    /// Largest first
    pub census: Vec<CensusRow>,
    pub roots: Vec<RootRow>,
    pub kinds: Vec<String>,
    pub nodes: Vec<Node>,
    /// In the order they were found, which groups them by `from`
    pub edges: Vec<Edge>,
    /// Each global slot's name, where known
    pub global_names: Vec<String>,
    /// The field names of each struct kind, by kind
    pub field_names: HashMap<u32, Vec<String>>,
}

// Gathers the roots, grouped by kind
#[derive(Default)]
pub(crate) struct RootsByKind(pub(crate) Vec<(RootKind, Vec<SteelVal>)>);

impl RootsByKind {
    pub(crate) fn add(&mut self, kind: RootKind, value: &SteelVal) {
        match self.0.iter_mut().find(|(k, _)| *k == kind) {
            Some((_, values)) => values.push(value.clone()),
            None => self.0.push((kind, vec![value.clone()])),
        }
    }
}

impl crate::values::closed::RootSink for RootsByKind {
    fn root(&mut self, kind: RootKind, value: &SteelVal) {
        self.add(kind, value);
    }
}

pub(crate) struct Walker {
    ids: HashMap<usize, u32>,
    queue: Vec<(u32, SteelVal)>,
    kinds: Vec<String>,
    kind_ids: HashMap<String, u32>,
    nodes: Vec<Node>,
    // One clone of each node's value, so the reference counts read at the
    // end have exactly one reference from the walk
    values: Vec<SteelVal>,
    edges: Vec<Edge>,
    field_names: HashMap<u32, Vec<String>>,
    // The node whose children are being visited, and the next edge's label
    from: u32,
    label: Label,
    bytes: usize,
}

impl Walker {
    pub(crate) fn new() -> Self {
        Walker {
            ids: HashMap::new(),
            queue: Vec::new(),
            kinds: vec!["(roots)".to_string()],
            kind_ids: HashMap::new(),
            nodes: vec![Node {
                kind: 0,
                shallow: 0,
                refcount: None,
                address: 0,
            }],
            values: vec![SteelVal::Void],
            edges: Vec::new(),
            field_names: HashMap::new(),
            from: ROOT,
            label: Label::Other,
            bytes: 0,
        }
    }

    // Walks everything `roots` reach that nothing walked before reached
    pub(crate) fn walk_roots(&mut self, kind: RootKind, roots: Vec<SteelVal>) -> RootRow {
        let (objects, bytes) = (self.nodes.len(), self.bytes);
        let count = roots.len();
        for (index, root) in roots.into_iter().enumerate() {
            self.from = ROOT;
            self.label = Label::Root(kind, index as u32);
            self.push_back(root);
        }
        self.visit();
        RootRow {
            kind: kind.name(),
            roots: count,
            objects: self.nodes.len() - objects,
            bytes: self.bytes - bytes,
        }
    }

    /// Reads the reference counts (with the world still stopped) and builds
    /// the snapshot. The clones it kept are returned, to be dropped once the
    /// world goes on.
    pub(crate) fn finish(
        mut self,
        roots: Vec<RootRow>,
        global_names: Vec<String>,
    ) -> (HeapSnapshot, Vec<SteelVal>) {
        for (node, value) in self.nodes.iter_mut().zip(&self.values) {
            node.refcount = refcount(value).map(|count| count as u32);
        }
        let mut census: HashMap<u32, (usize, usize)> = HashMap::new();
        for node in &self.nodes[1..] {
            let row = census.entry(node.kind).or_default();
            row.0 += 1;
            row.1 += node.shallow as usize;
        }
        let mut census: Vec<CensusRow> = census
            .into_iter()
            .map(|(kind, (count, bytes))| CensusRow {
                kind: self.kinds[kind as usize].clone(),
                count,
                bytes,
            })
            .collect();
        census.sort_by(|a, b| b.bytes.cmp(&a.bytes).then(a.kind.cmp(&b.kind)));
        let snapshot = HeapSnapshot {
            objects: self.nodes.len() - 1,
            bytes: self.bytes,
            census,
            roots,
            kinds: self.kinds,
            nodes: self.nodes,
            edges: self.edges,
            global_names,
            field_names: self.field_names,
        };
        (snapshot, self.values)
    }

    fn kind_id(&mut self, kind: &str) -> u32 {
        if let Some(id) = self.kind_ids.get(kind) {
            return *id;
        }
        let id = self.kinds.len() as u32;
        self.kinds.push(kind.to_string());
        self.kind_ids.insert(kind.to_string(), id);
        id
    }

    // Keeps the field names of the struct being visited, once for its kind
    fn note_fields(&mut self, descriptor: crate::values::structs::StructTypeDescriptor) {
        let kind = self.nodes[self.from as usize].kind;
        if !self.field_names.contains_key(&kind) {
            self.field_names.insert(kind, descriptor.field_names());
        }
    }

    // Visits a child of the node being visited
    fn child(&mut self, label: Label, value: SteelVal) {
        self.label = label;
        self.push_back(value);
    }
}

// The address that tells a heap value apart, if it has one
fn identity(value: &SteelVal) -> Option<usize> {
    use SteelVal::*;
    Some(match value {
        Closure(x) => x.as_ptr() as usize,
        VectorV(x) => x.0.as_ptr() as usize,
        StringV(x) | SymbolV(x) => x.0.as_ptr() as usize,
        Custom(x) => x.as_ptr() as usize,
        HashMapV(x) => x.0.as_ptr() as usize,
        HashSetV(x) => x.0.as_ptr() as usize,
        CustomStruct(x) => x.as_ptr() as usize,
        IterV(x) => x.as_ptr() as usize,
        ReducerV(x) => x.as_ptr() as usize,
        FutureV(x) => x.as_ptr() as usize,
        BoxedFunction(x) => x.as_ptr() as usize,
        ListV(x) => x.as_ptr_usize(),
        Pair(x) => x.as_ptr() as usize,
        MutableVector(x) => x.as_ptr_usize(),
        BoxedIterator(x) => x.as_ptr() as usize,
        SyntaxObject(x) => x.as_ptr() as usize,
        Boxed(x) => x.as_ptr() as usize,
        HeapAllocated(x) => x.as_ptr_usize(),
        Reference(x) => x.as_ptr() as usize,
        BigNum(x) => x.as_ptr() as usize,
        MutableStruct(x) => x.as_ptr() as usize,
        ByteVector(x) => x.vec.as_ptr() as usize,
        ContinuationFunction(x) => {
            crate::gc::shared::StandardShared::as_ptr(&x.inner) as *const () as usize
        }
        _ => return None,
    })
}

// Its reference count, for the kinds that have one the graph accounts for
fn refcount(value: &SteelVal) -> Option<usize> {
    use SteelVal::*;
    Some(match value {
        Closure(x) => Gc::strong_count(x),
        VectorV(x) => Gc::strong_count(&x.0),
        StringV(x) | SymbolV(x) => Gc::strong_count(&x.0),
        Custom(x) => Gc::strong_count(x),
        HashMapV(x) => Gc::strong_count(&x.0),
        HashSetV(x) => Gc::strong_count(&x.0),
        CustomStruct(x) => x.strong_count(),
        MutableStruct(x) => x.strong_count(),
        Pair(x) => Gc::strong_count(x),
        SyntaxObject(x) => Gc::strong_count(x),
        Boxed(x) => Gc::strong_count(x),
        BigNum(x) => Gc::strong_count(x),
        ByteVector(x) => Gc::strong_count(&x.vec),
        _ => return None,
    })
}

// Its kind, and an estimate of the bytes it takes itself
fn kind_and_size(value: &SteelVal) -> (std::borrow::Cow<'static, str>, usize) {
    use std::borrow::Cow::{Borrowed, Owned};
    use SteelVal::*;
    match value {
        Closure(c) => (
            Borrowed("closure"),
            HEADER + core::mem::size_of::<ByteCodeLambda>() + c.captures().len() * SLOT,
        ),
        VectorV(v) => (Borrowed("vector"), HEADER + 64 + v.len() * SLOT),
        StringV(s) => (
            Borrowed("string"),
            HEADER + core::mem::size_of::<String>() + s.capacity(),
        ),
        SymbolV(s) => (
            Borrowed("symbol"),
            HEADER + core::mem::size_of::<String>() + s.capacity(),
        ),
        Custom(c) => {
            let c = c.read();
            (
                Owned(format!(
                    "custom:{}",
                    c.name().rsplit("::").next().unwrap_or_default()
                )),
                HEADER + core::mem::size_of_val(&**c),
            )
        }
        HashMapV(h) => (Borrowed("hash-map"), HEADER + 64 + h.len() * 3 * SLOT),
        HashSetV(h) => (Borrowed("hash-set"), HEADER + 64 + h.len() * 2 * SLOT),
        CustomStruct(s) => (
            Owned(format!("struct:{}", s.name().resolve())),
            HEADER + 32 + s.fields().len() * SLOT,
        ),
        MutableStruct(s) => {
            let fields = unsafe { s.cell().fields_unlocked() }.len();
            (
                Owned(format!("struct:{}", s.name().resolve())),
                HEADER + 32 + fields * SLOT,
            )
        }
        ListV(l) => (Borrowed("list"), HEADER + 16 + l.len() * SLOT),
        Pair(_) => (
            Borrowed("pair"),
            HEADER + core::mem::size_of::<crate::values::lists::Pair>(),
        ),
        MutableVector(v) => (
            Borrowed("mutable-vector"),
            2 * HEADER + v.strong_ptr().lock().value.capacity() * SLOT,
        ),
        ByteVector(b) => (Borrowed("bytevector"), HEADER + 32 + b.vec.read().capacity()),
        Boxed(_) => (Borrowed("box"), HEADER + SLOT),
        HeapAllocated(_) => (Borrowed("heap-cell"), 2 * HEADER + SLOT),
        SyntaxObject(_) => (Borrowed("syntax"), HEADER + core::mem::size_of::<Syntax>()),
        BigNum(b) => (Borrowed("bignum"), HEADER + 24 + (b.bits() as usize).div_ceil(8)),
        ContinuationFunction(c) => {
            let bytes = match &*c.inner.read() {
                ContinuationMark::Closed(c) => {
                    c.stack.len() * SLOT
                        + c.stack_frames.len()
                            * core::mem::size_of::<crate::steel_vm::vm::StackFrame>()
                }
                ContinuationMark::Open(_) => 0,
            };
            (Borrowed("continuation"), HEADER + 64 + bytes)
        }
        IterV(_) => (Borrowed("transducer"), HEADER + 32),
        ReducerV(_) => (Borrowed("reducer"), HEADER + 32),
        FutureV(_) => (Borrowed("future"), HEADER + 32),
        BoxedFunction(_) => (Borrowed("boxed-function"), HEADER + 32),
        BoxedIterator(_) => (Borrowed("iterator"), HEADER + 64),
        Reference(_) => (Borrowed("reference"), HEADER + 32),
        _ => (Borrowed("other"), HEADER),
    }
}

impl BreadthFirstSearchSteelValVisitor for Walker {
    type Output = ();

    fn default_output(&mut self) -> Self::Output {}

    fn pop_front(&mut self) -> Option<SteelVal> {
        let (id, value) = self.queue.pop()?;
        self.from = id;
        Some(value)
    }

    fn push_back(&mut self, value: SteelVal) {
        // A future or port made from Steel procedures stands for what it holds
        let mut held = Vec::new();
        if crate::values::closed::for_each_held(&value, |v| held.push(v)) {
            for (i, v) in held.into_iter().enumerate() {
                self.child(Label::Child(i as u32), v);
            }
            return;
        }
        let Some(address) = identity(&value) else {
            return;
        };
        let to = match self.ids.get(&address) {
            Some(id) => *id,
            None => {
                let (kind, bytes) = kind_and_size(&value);
                let kind = self.kind_id(&kind);
                let id = self.nodes.len() as u32;
                self.nodes.push(Node {
                    kind,
                    shallow: bytes as u32,
                    refcount: None,
                    address,
                });
                self.values.push(value.clone());
                self.ids.insert(address, id);
                self.bytes += bytes;
                self.queue.push((id, value));
                id
            }
        };
        self.edges.push(Edge {
            from: self.from,
            to,
            label: self.label,
        });
    }

    fn visit_bytevector(&mut self, _: SteelByteVector) {}
    fn visit_bignum(&mut self, _: Gc<BigInt>) {}
    fn visit_complex(&mut self, _: Gc<SteelComplex>) {}
    fn visit_bool(&mut self, _: bool) {}
    fn visit_boxed_function(&mut self, _: Gc<BoxedDynFunction>) {}
    fn visit_boxed_iterator(&mut self, iterator: GcMut<OpaqueIterator>) {
        let root = iterator.read().root.clone();
        self.child(Label::Contents, root);
    }
    fn visit_boxed_value(&mut self, boxed_value: crate::rvals::StrongBox) {
        let value = boxed_value.read().clone();
        self.child(Label::Contents, value);
    }
    fn visit_builtin_function(&mut self, _: BuiltInSignature) {}
    fn visit_char(&mut self, _: char) {}
    fn visit_closure(&mut self, closure: Gc<ByteCodeLambda>) {
        for (i, capture) in closure.captures().iter().enumerate() {
            self.child(Label::Capture(i as u32), capture.clone());
        }
        if let Some(contract) = closure.get_contract_information().as_ref() {
            self.child(Label::Contract, contract.clone());
        }
    }
    fn visit_continuation(&mut self, continuation: Continuation) {
        let continuation = (*continuation.inner.read()).clone();
        if let ContinuationMark::Closed(continuation) = continuation {
            for (i, value) in continuation.stack.into_iter().enumerate() {
                self.child(Label::Element(i as u32), value);
            }
            for (i, value) in continuation.current_frame.function.captures.iter().enumerate() {
                self.child(Label::Capture(i as u32), value.clone());
            }
            for frame in continuation.stack_frames {
                for (i, value) in frame.function.captures.iter().enumerate() {
                    self.child(Label::Capture(i as u32), value.clone());
                }
                if let Some(handler) = frame.attachments.as_ref().and_then(|x| x.handler.clone())
                {
                    self.child(Label::Handler, handler);
                }
            }
        }
    }
    fn visit_custom_type(&mut self, custom_type: GcMut<Box<dyn CustomType>>) {
        for (i, child) in crate::values::closed::custom_children(&custom_type)
            .into_iter()
            .enumerate()
        {
            self.child(Label::Child(i as u32), child);
        }
    }
    fn visit_float(&mut self, _: f64) {}
    fn visit_function_pointer(&mut self, _: FunctionSignature) {}
    fn visit_future(&mut self, _: Gc<FutureResult>) {}
    fn visit_future_function(&mut self, _: BoxedAsyncFunctionSignature) {}
    fn visit_hash_map(&mut self, hashmap: SteelHashMap) {
        for (key, value) in hashmap.iter() {
            self.child(Label::Key, key.clone());
            self.child(Label::Value, value.clone());
        }
    }
    fn visit_hash_set(&mut self, hashset: SteelHashSet) {
        for value in hashset.iter() {
            self.child(Label::Key, value.clone());
        }
    }
    fn visit_heap_allocated(&mut self, heap_ref: HeapRef<SteelVal>) {
        let value = heap_ref.strong_ptr().lock().value.clone();
        self.child(Label::Contents, value);
    }
    fn visit_immutable_vector(&mut self, vector: SteelVector) {
        for (i, value) in vector.iter().enumerate() {
            self.child(Label::Element(i as u32), value.clone());
        }
    }
    fn visit_int(&mut self, _: isize) {}
    fn visit_rational(&mut self, _: Rational32) {}
    fn visit_bigrational(&mut self, _: Gc<BigRational>) {}
    fn visit_list(&mut self, list: List<SteelVal>) {
        for (i, value) in list.into_iter().enumerate() {
            self.child(Label::Element(i as u32), value);
        }
    }
    fn visit_mutable_function(&mut self, _: MutFunctionSignature) {}
    fn visit_mutable_vector(&mut self, vector: HeapRef<HeapVec>) {
        // Copied out first: a vector can hold itself, and its lock isn't
        // reentrant
        let values: Vec<SteelVal> = vector.strong_ptr().lock().value.iter().cloned().collect();
        for (i, value) in values.into_iter().enumerate() {
            self.child(Label::Element(i as u32), value);
        }
    }
    fn visit_port(&mut self, _: SteelPort) {}
    fn visit_reducer(&mut self, reducer: Gc<Reducer>) {
        match reducer.as_ref().clone() {
            Reducer::ForEach(f) => self.child(Label::Other, f),
            Reducer::Generic(rf) => {
                self.child(Label::Other, rf.initial_value);
                self.child(Label::Other, rf.function);
            }
            _ => {}
        }
    }
    fn visit_reference_value(&mut self, _: Gc<OpaqueReference<'static>>) {}
    fn visit_steel_struct(&mut self, steel_struct: StructRef) {
        self.note_fields(steel_struct.descriptor());
        for (i, field) in steel_struct.fields().iter().enumerate() {
            self.child(Label::Field(i as u32), field.clone());
        }
    }
    fn visit_mutable_struct(&mut self, steel_struct: MutableStructRef) {
        self.note_fields(steel_struct.descriptor());
        // The world is stopped, as when the marker reads them
        for (i, field) in unsafe { steel_struct.cell().fields_unlocked() }
            .iter()
            .enumerate()
        {
            self.child(Label::Field(i as u32), field.clone());
        }
    }
    fn visit_string(&mut self, _: SteelString) {}
    fn visit_symbol(&mut self, _: SteelString) {}
    fn visit_syntax_object(&mut self, syntax_object: Gc<Syntax>) {
        if let Some(raw) = syntax_object.raw.clone() {
            self.child(Label::Other, raw);
        }
        self.child(Label::Contents, syntax_object.syntax.clone());
    }
    fn visit_transducer(&mut self, transducer: Gc<Transducer>) {
        use crate::values::transducers::Transducers::*;
        for (i, op) in transducer.ops.iter().enumerate() {
            match op.clone() {
                Map(v) | Filter(v) | Take(v) | Drop(v) | FlatMap(v) | Window(v)
                | TakeWhile(v) | DropWhile(v) | Extend(v) | Zipping(v) | Interleaving(v)
                | MapPair(v) => self.child(Label::Child(i as u32), v),
                Flatten | Cycle | Enumerating => {}
            }
        }
    }
    fn visit_void(&mut self) {}
    fn visit_pair(&mut self, pair: Gc<Pair>) {
        self.child(Label::Car, pair.car());
        self.child(Label::Cdr, pair.cdr());
    }
}

// What the graph tells
impl HeapSnapshot {
    /// The node of a value, if the walk reached it
    pub fn node_of(&self, value: &SteelVal) -> Option<u32> {
        let address = identity(value)?;
        self.nodes
            .iter()
            .position(|node| node.address == address && node.kind != 0)
            .map(|id| id as u32)
    }

    pub fn kind(&self, node: u32) -> &str {
        &self.kinds[self.nodes[node as usize].kind as usize]
    }

    /// How an edge reads in a path
    pub fn describe(&self, label: Label) -> String {
        match label {
            Label::Root(RootKind::Global, slot) => match self.global_names.get(slot as usize) {
                Some(name) if !name.is_empty() => format!("global {name}"),
                _ => format!("global #{slot}"),
            },
            Label::Root(kind, index) => format!("{} #{index}", kind.name()),
            Label::Car => "car".to_string(),
            Label::Cdr => "cdr".to_string(),
            Label::Element(i) => format!("[{i}]"),
            Label::Field(i) => format!("field {i}"),
            Label::Capture(i) => format!("capture {i}"),
            Label::Key => "key".to_string(),
            Label::Value => "value".to_string(),
            Label::Contents => "contents".to_string(),
            Label::Contract => "contract".to_string(),
            Label::Handler => "handler".to_string(),
            Label::Child(i) => format!("child {i}"),
            Label::Other => "->".to_string(),
        }
    }

    /// How an edge reads in a path: as `describe`, with a struct's field by
    /// its name
    pub fn describe_edge(&self, edge: &Edge) -> String {
        if let Label::Field(i) = edge.label {
            let kind = self.nodes[edge.from as usize].kind;
            if let Some(name) = self.field_names.get(&kind).and_then(|names| names.get(i as usize)) {
                return format!(".{name}");
            }
        }
        self.describe(edge.label)
    }

    // Each node's first edge, and the edges sorted by where they start
    fn adjacency(&self) -> (Vec<u32>, Vec<Edge>) {
        let mut edges = self.edges.clone();
        edges.sort_by_key(|e| e.from);
        let mut first = vec![0u32; self.nodes.len() + 1];
        for edge in &edges {
            first[edge.from as usize + 1] += 1;
        }
        for i in 1..first.len() {
            first[i] += first[i - 1];
        }
        (first, edges)
    }

    /// A shortest path from the roots to `node`, as the edges taken. Through
    /// compiled code's constants only if nothing else reaches it: a literal
    /// the program also keeps somewhere is shown where it keeps it.
    pub fn path_to(&self, node: u32) -> Option<Vec<Edge>> {
        self.path_avoiding(node, |_| false)
    }

    /// As `path_to`, not taking the edges `skip` picks
    pub fn path_avoiding(&self, node: u32, skip: impl Fn(&Edge) -> bool) -> Option<Vec<Edge>> {
        let constant = |edge: &Edge| matches!(edge.label, Label::Root(RootKind::Constant, _));
        self.shortest_path(node, |edge| skip(edge) || constant(edge))
            .or_else(|| self.shortest_path(node, &skip))
    }

    fn shortest_path(&self, node: u32, skip: impl Fn(&Edge) -> bool) -> Option<Vec<Edge>> {
        let (first, edges) = self.adjacency();
        let mut via: Vec<Option<Edge>> = vec![None; self.nodes.len()];
        let mut seen = vec![false; self.nodes.len()];
        let mut queue = std::collections::VecDeque::from([ROOT]);
        seen[ROOT as usize] = true;
        while let Some(at) = queue.pop_front() {
            if at == node {
                break;
            }
            for edge in &edges[first[at as usize] as usize..first[at as usize + 1] as usize] {
                if !seen[edge.to as usize] && !skip(edge) {
                    seen[edge.to as usize] = true;
                    via[edge.to as usize] = Some(*edge);
                    queue.push_back(edge.to);
                }
            }
        }
        if !seen[node as usize] {
            return None;
        }
        let mut path = Vec::new();
        let mut at = node;
        while let Some(edge) = via[at as usize] {
            path.push(edge);
            at = edge.from;
        }
        path.reverse();
        Some(path)
    }

    /// A path as text: `global points ▸ [3] ▸ field 0`
    pub fn describe_path(&self, path: &[Edge]) -> Vec<String> {
        path.iter().map(|edge| self.describe_edge(edge)).collect()
    }

    /// Each node's immediate dominator and retained size: what freeing it
    /// would free. Cooper, Harvey and Kennedy's iteration over reverse
    /// postorder.
    pub fn dominators(&self) -> (Vec<u32>, Vec<usize>) {
        let n = self.nodes.len();
        let (first, edges) = self.adjacency();
        let mut predecessors: Vec<Vec<u32>> = vec![Vec::new(); n];
        for edge in &edges {
            predecessors[edge.to as usize].push(edge.from);
        }
        // Postorder, without recursion
        let mut order = Vec::with_capacity(n);
        let mut visited = vec![false; n];
        let mut stack = vec![(ROOT, first[ROOT as usize])];
        visited[ROOT as usize] = true;
        while let Some((at, next)) = stack.last_mut() {
            let end = first[*at as usize + 1];
            if *next < end {
                let to = edges[*next as usize].to;
                *next += 1;
                if !visited[to as usize] {
                    visited[to as usize] = true;
                    stack.push((to, first[to as usize]));
                }
            } else {
                order.push(*at);
                stack.pop();
            }
        }
        let mut rank = vec![usize::MAX; n];
        for (i, node) in order.iter().enumerate() {
            rank[*node as usize] = i;
        }
        const NONE: u32 = u32::MAX;
        let mut idom = vec![NONE; n];
        idom[ROOT as usize] = ROOT;
        let intersect = |idom: &[u32], mut a: u32, mut b: u32| {
            while a != b {
                while rank[a as usize] < rank[b as usize] {
                    a = idom[a as usize];
                }
                while rank[b as usize] < rank[a as usize] {
                    b = idom[b as usize];
                }
            }
            a
        };
        let mut changed = true;
        while changed {
            changed = false;
            for &node in order.iter().rev() {
                if node == ROOT {
                    continue;
                }
                let mut new = NONE;
                for &p in &predecessors[node as usize] {
                    if idom[p as usize] == NONE {
                        continue;
                    }
                    new = if new == NONE { p } else { intersect(&idom, p, new) };
                }
                if new != NONE && idom[node as usize] != new {
                    idom[node as usize] = new;
                    changed = true;
                }
            }
        }
        let mut retained: Vec<usize> = self.nodes.iter().map(|n| n.shallow as usize).collect();
        for &node in &order {
            if node != ROOT && idom[node as usize] != NONE {
                retained[idom[node as usize] as usize] += retained[node as usize];
            }
        }
        (idom, retained)
    }

    /// The objects that keep the most alive, largest first
    pub fn top_retainers(&self, count: usize) -> Vec<(u32, usize)> {
        let (_, retained) = self.dominators();
        let mut nodes: Vec<(u32, usize)> = retained
            .iter()
            .enumerate()
            .skip(1)
            .map(|(id, size)| (id as u32, *size))
            .collect();
        nodes.sort_by(|a, b| b.1.cmp(&a.1));
        nodes.truncate(count);
        nodes
    }

    /// The references to each object from outside the graph: its count, less
    /// the snapshot's own clone, less the references the walk found. Grouped
    /// by kind, most objects first.
    pub fn held_outside(&self) -> Vec<OutsideRow> {
        let mut in_degree = vec![0usize; self.nodes.len()];
        for edge in &self.edges {
            in_degree[edge.to as usize] += 1;
        }
        let mut rows: HashMap<u32, (usize, usize)> = HashMap::new();
        for (id, node) in self.nodes.iter().enumerate().skip(1) {
            let Some(count) = node.refcount else {
                continue;
            };
            let outside = (count as usize).saturating_sub(1 + in_degree[id]);
            if outside > 0 {
                let row = rows.entry(node.kind).or_default();
                row.0 += 1;
                row.1 += outside;
            }
        }
        let mut rows: Vec<OutsideRow> = rows
            .into_iter()
            .map(|(kind, (objects, references))| OutsideRow {
                kind: self.kinds[kind as usize].clone(),
                objects,
                references,
            })
            .collect();
        rows.sort_by(|a, b| b.objects.cmp(&a.objects).then(a.kind.cmp(&b.kind)));
        rows
    }
}

/// How a kind changed between two snapshots
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct CensusDelta {
    pub kind: String,
    pub count: isize,
    pub bytes: isize,
}

impl HeapSnapshot {
    /// What changed since `before`, by kind: the kinds that grew or shrank,
    /// most bytes first. By kind and not by object, since addresses are used
    /// again once freed.
    pub fn compare(&self, before: &HeapSnapshot) -> Vec<CensusDelta> {
        let mut rows: HashMap<&str, (isize, isize)> = HashMap::new();
        for row in &self.census {
            let entry = rows.entry(&row.kind).or_default();
            entry.0 += row.count as isize;
            entry.1 += row.bytes as isize;
        }
        for row in &before.census {
            let entry = rows.entry(&row.kind).or_default();
            entry.0 -= row.count as isize;
            entry.1 -= row.bytes as isize;
        }
        let mut deltas: Vec<CensusDelta> = rows
            .into_iter()
            .filter(|(_, (count, bytes))| *count != 0 || *bytes != 0)
            .map(|(kind, (count, bytes))| CensusDelta {
                kind: kind.to_string(),
                count,
                bytes,
            })
            .collect();
        deltas.sort_by(|a, b| b.bytes.abs().cmp(&a.bytes.abs()).then(a.kind.cmp(&b.kind)));
        deltas
    }
}

impl HeapSnapshot {
    /// Writes the snapshot in Chrome's `.heapsnapshot` format, which the
    /// DevTools Memory tab loads: summary, containment, retainers, dominators.
    pub fn write_heapsnapshot(&self, out: &mut impl std::io::Write) -> std::io::Result<()> {
        const NODE_FIELDS: usize = 7;
        let (first, edges) = self.adjacency();
        let mut strings: Vec<String> = Vec::new();
        let mut string_ids: HashMap<String, usize> = HashMap::new();
        let mut string = |text: String| -> usize {
            if let Some(id) = string_ids.get(&text) {
                return *id;
            }
            strings.push(text.clone());
            string_ids.insert(text, strings.len() - 1);
            strings.len() - 1
        };
        // V8's node types
        let node_type = |kind: &str| match kind {
            "(roots)" => 9,
            "string" | "symbol" => 2,
            "closure" => 5,
            "list" | "vector" | "mutable-vector" => 1,
            _ => 3,
        };
        let mut nodes = Vec::with_capacity(self.nodes.len() * NODE_FIELDS);
        for (id, node) in self.nodes.iter().enumerate() {
            let kind = &self.kinds[node.kind as usize];
            let name = kind.strip_prefix("struct:").unwrap_or(kind).to_string();
            let edge_count = first[id + 1] - first[id];
            nodes.extend([
                node_type(kind),
                string(name),
                id * 2 + 1,
                node.shallow as usize,
                edge_count as usize,
                0,
                0,
            ]);
        }
        let mut edge_values = Vec::with_capacity(edges.len() * 3);
        for edge in &edges {
            let to = edge.to as usize * NODE_FIELDS;
            match edge.label {
                Label::Element(i) => edge_values.extend([1, i as usize, to]),
                _ => {
                    let name = string(self.describe_edge(edge));
                    edge_values.extend([2, name, to]);
                }
            }
        }
        let numbers = |values: &[usize]| {
            values
                .iter()
                .map(|v| v.to_string())
                .collect::<Vec<_>>()
                .join(",")
        };
        let strings_json = serde_json::to_string(&strings).map_err(std::io::Error::other)?;
        write!(
            out,
            "{{\"snapshot\":{{\"meta\":{{\
             \"node_fields\":[\"type\",\"name\",\"id\",\"self_size\",\"edge_count\",\"trace_node_id\",\"detachedness\"],\
             \"node_types\":[[\"hidden\",\"array\",\"string\",\"object\",\"code\",\"closure\",\"regexp\",\"number\",\"native\",\"synthetic\",\"concatenated string\",\"sliced string\",\"symbol\",\"bigint\",\"object shape\"],\"string\",\"number\",\"number\",\"number\",\"number\",\"number\"],\
             \"edge_fields\":[\"type\",\"name_or_index\",\"to_node\"],\
             \"edge_types\":[[\"context\",\"element\",\"property\",\"internal\",\"hidden\",\"shortcut\",\"weak\"],\"string_or_number\",\"node\"],\
             \"trace_function_info_fields\":[\"function_id\",\"name\",\"script_name\",\"script_id\",\"line\",\"column\"],\
             \"trace_node_fields\":[\"id\",\"function_info_index\",\"count\",\"size\",\"children\"],\
             \"sample_fields\":[\"timestamp_us\",\"last_assigned_id\"],\
             \"location_fields\":[\"object_index\",\"script_id\",\"line\",\"column\"]}},\
             \"node_count\":{},\"edge_count\":{},\"trace_function_count\":0}},\
             \"nodes\":[{}],\"edges\":[{}],\"trace_function_infos\":[],\"trace_tree\":[],\
             \"samples\":[],\"locations\":[],\"strings\":{}}}",
            self.nodes.len(),
            edges.len(),
            numbers(&nodes),
            numbers(&edge_values),
            strings_json
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // A snapshot of `edges` between nodes 1..=n, each `size` bytes, rooted
    // at the globals listed
    fn graph(n: u32, roots: &[u32], edges: &[(u32, u32)]) -> HeapSnapshot {
        let mut nodes = vec![Node {
            kind: 0,
            shallow: 0,
            refcount: None,
            address: 0,
        }];
        for i in 1..=n {
            nodes.push(Node {
                kind: 1,
                shallow: 10,
                refcount: Some(1),
                address: i as usize,
            });
        }
        let mut all = Vec::new();
        for (i, root) in roots.iter().enumerate() {
            all.push(Edge {
                from: ROOT,
                to: *root,
                label: Label::Root(RootKind::Global, i as u32),
            });
        }
        for (i, (from, to)) in edges.iter().enumerate() {
            all.push(Edge {
                from: *from,
                to: *to,
                label: Label::Element(i as u32),
            });
        }
        HeapSnapshot {
            objects: n as usize,
            bytes: n as usize * 10,
            kinds: vec!["(roots)".into(), "thing".into()],
            nodes,
            edges: all,
            global_names: roots.iter().map(|r| format!("g{r}")).collect(),
            ..Default::default()
        }
    }

    #[test]
    fn dominators_and_retained_sizes() {
        // 1 -> 2 -> 3, 1 -> 4 -> 3: 1 dominates all; 3 is shared by 2 and 4.
        // 5 is reached from two roots, so only the root dominates it.
        let g = graph(6, &[1, 5, 6], &[(1, 2), (2, 3), (1, 4), (4, 3), (6, 5)]);
        let (idom, retained) = g.dominators();
        assert_eq!(idom[2], 1);
        assert_eq!(idom[3], 1);
        assert_eq!(idom[4], 1);
        assert_eq!(idom[5], ROOT);
        assert_eq!(retained[1], 40);
        assert_eq!(retained[2], 10);
        assert_eq!(retained[6], 10);
        assert_eq!(g.top_retainers(1), vec![(1, 40)]);
    }

    #[test]
    fn paths_are_shortest_and_can_avoid_edges() {
        let g = graph(4, &[1, 4], &[(1, 2), (2, 3), (4, 3)]);
        let path = g.path_to(3).unwrap();
        assert_eq!(g.describe_path(&path), ["global g4", "[2]"]);
        let path = g
            .path_avoiding(3, |e| e.label == Label::Root(RootKind::Global, 1))
            .unwrap();
        assert_eq!(g.describe_path(&path), ["global g1", "[0]", "[1]"]);
        assert!(g.path_avoiding(4, |e| e.from == ROOT).is_none());
    }

    #[test]
    fn fields_by_name_and_constants_last() {
        let mut g = graph(3, &[1], &[]);
        // 1 is a struct whose field 1 holds 2; a constant also holds 2
        g.edges.push(Edge {
            from: 1,
            to: 2,
            label: Label::Field(1),
        });
        g.edges.push(Edge {
            from: ROOT,
            to: 2,
            label: Label::Root(RootKind::Constant, 0),
        });
        g.edges.push(Edge {
            from: ROOT,
            to: 3,
            label: Label::Root(RootKind::Constant, 1),
        });
        g.field_names.insert(1, vec!["name".into(), "inventory".into()]);
        let path = g.path_to(2).unwrap();
        assert_eq!(g.describe_path(&path), ["global g1", ".inventory"]);
        // Only a constant reaches 3
        let path = g.path_to(3).unwrap();
        assert_eq!(g.describe_path(&path), ["constant #1"]);
    }

    #[test]
    fn references_from_outside_the_graph() {
        let mut g = graph(3, &[1], &[(1, 2), (1, 3)]);
        // 2 has its one edge and the snapshot's clone; 3 has one more
        g.nodes[2].refcount = Some(2);
        g.nodes[3].refcount = Some(3);
        let rows = g.held_outside();
        assert_eq!(rows.len(), 1);
        assert_eq!((rows[0].objects, rows[0].references), (1, 1));
    }

    #[test]
    fn the_chrome_format_is_consistent() {
        let g = graph(4, &[1], &[(1, 2), (2, 3), (1, 4)]);
        let mut out = Vec::new();
        g.write_heapsnapshot(&mut out).unwrap();
        let json: serde_json::Value = serde_json::from_slice(&out).unwrap();
        let fields = json["snapshot"]["meta"]["node_fields"].as_array().unwrap().len();
        let nodes = json["nodes"].as_array().unwrap();
        let edges = json["edges"].as_array().unwrap();
        assert_eq!(nodes.len(), 5 * fields);
        assert_eq!(edges.len(), 4 * 3);
        // Edge counts add up, and each edge points at a node's first field
        let counted: u64 = (0..5).map(|i| nodes[i * fields + 4].as_u64().unwrap()).sum();
        assert_eq!(counted, 4);
        for edge in edges.chunks(3) {
            let to = edge[2].as_u64().unwrap() as usize;
            assert!(to % fields == 0 && to / fields < 5);
        }
        // The synthetic root comes first
        assert_eq!(nodes[0].as_u64(), Some(9));
    }
}
