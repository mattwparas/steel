//! Every file's `PROCESS_STATE` list, with steel-parser's (see
//! `steel_parser::process_state`)

use steel_parser::process_state::Entry;

// Read by the census test, and by nothing else yet
#[allow(dead_code)]
static LISTS: &[&[&Entry]] = &[
    crate::value_type::PROCESS_STATE,
    crate::core::labels::PROCESS_STATE,
    crate::compiler::session::PROCESS_STATE,
    crate::compiler::process_tables::PROCESS_STATE,
    crate::compiler::passes::steel_passes::PROCESS_STATE,
    crate::parser::expand_visitor::PROCESS_STATE,
    crate::steel_vm::engine::PROCESS_STATE,
];

#[allow(dead_code)]
pub(crate) fn entries() -> impl Iterator<Item = &'static Entry> {
    steel_parser::process_state::entries().chain(LISTS.iter().flat_map(|list| list.iter().copied()))
}
