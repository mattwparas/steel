use std::path::PathBuf;

use crate::compiler::modules::CompiledModule;
use crate::parser::ast::ExprKind;
use crate::parser::interner::InternedString;
use crate::parser::span::Span;

// The passes for contracts are written in Steel
// (scheme/modules/contract-passes.scm and contract-calls.scm). This is what
// the compile tells them, and what they leave for it.

// The module that defines `bind/c` and the contract combinators.
const CONTRACT_MODULE: &str = "#%private/steel/contract";

/// What to do with a call whose checks are known to pass.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ProvenCalls {
    /// Leave the checks in
    Checked,
    /// Take the checks out
    Unchecked,
    /// Leave the checks in, and have one that fails say the compiler was wrong
    Verified,
}

impl ProvenCalls {
    pub fn from_config() -> Self {
        let config = crate::config::config();
        if config.verify_contract_proofs {
            ProvenCalls::Verified
        } else if config.decide_contract_checks {
            ProvenCalls::Unchecked
        } else {
            ProvenCalls::Checked
        }
    }
}

/// What a contract says of a value: the result of a contracted call, its
/// arguments once it has returned, and the parameters of a contracted
/// function. This is the use made of it.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ContractFacts {
    /// Only to find calls that break a contract
    FindViolations,
    /// To decide the checks they settle as well
    DecideChecks,
}

impl ContractFacts {
    pub fn from_config() -> Self {
        if crate::config::config().trust_contract_facts {
            ContractFacts::DecideChecks
        } else {
            ContractFacts::FindViolations
        }
    }

    /// The use to make of them for calls handled as `proven` says. With the
    /// proofs being verified, a check they settle is left in to confirm it.
    pub fn when(self, proven: ProvenCalls) -> Self {
        if proven == ProvenCalls::Verified {
            ContractFacts::DecideChecks
        } else {
            self
        }
    }
}

/// A call that is known to break a contract whenever it runs.
#[derive(Debug, Clone)]
pub struct ProvenViolation {
    pub span: Span,
    pub message: String,
}

/// What the names of the contract module's own globals start with, once
/// the module is compiled.
pub fn library_prefix(modules: &crate::HashMap<PathBuf, CompiledModule>) -> Option<String> {
    modules
        .iter()
        .find(|(name, _)| name.to_str() == Some(CONTRACT_MODULE))
        .map(|(_, module)| module.prefix().to_string())
}

// What ends the name of a definition that holds the record of a contracted
// function.
const RECORD: &str = "##contract-record";

/// The records in `module`, a module's code, each with the name it is for.
pub(crate) fn contract_records(module: Option<&ExprKind>) -> Vec<(InternedString, ExprKind)> {
    let Some(ExprKind::Begin(block)) = module else {
        return Vec::new();
    };
    let record = |expr: &ExprKind| {
        let ExprKind::Define(d) = expr else {
            return None;
        };
        let name = d.name.atom_identifier()?.resolve().strip_suffix(RECORD)?;
        let ExprKind::Quote(record) = &d.body else {
            return None;
        };
        Some((name.into(), record.expr.clone()))
    };
    block.exprs.iter().filter_map(record).collect()
}
