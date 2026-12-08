use crate::rvals::{Result, SteelVal};
use crate::stop;

pub struct ControlOperations {}
impl ControlOperations {
    pub fn to_string() -> SteelVal {
        SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
            let mut error_message = String::new();

            for arg in args {
                let error_val = arg.to_string();
                error_message.push(' ');
                error_message.push_str(error_val.trim_matches('\"'));
            }

            Ok(SteelVal::StringV(error_message.into()))
        })
    }

    pub fn error() -> SteelVal {
        SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
            if !args.is_empty() {
                stop!(Generic => error_message(args));
            } else {
                stop!(ArityMismatch => "error takes at least one argument");
            }
        })
    }
}

/// Builds the message of an error from the arguments given to `error`,
/// separated by spaces. Strings are used as they are, not in their printed form.
pub(crate) fn error_message(args: &[SteelVal]) -> String {
    let mut message = String::new();

    for (i, arg) in args.iter().enumerate() {
        if i > 0 {
            message.push(' ');
        }

        match arg {
            SteelVal::StringV(s) => message.push_str(s),
            _ => message.push_str(arg.to_string().trim_matches('\"')),
        }
    }

    message
}
