use crate::rvals::{Result, SteelVal};
use crate::stop;
use std::io;
// use std::io::Write;

// mod primitives;

pub struct IoFunctions {}
impl IoFunctions {
    pub fn display() -> SteelVal {
        SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
            for arg in args {
                match &arg {
                    SteelVal::StringV(s) => print!("{s}"),
                    _ => print!("{arg}"),
                }
            }

            Ok(SteelVal::Void)
        })
    }

    pub fn displayln() -> SteelVal {
        SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
            for arg in args {
                match &arg {
                    SteelVal::StringV(s) => {
                        print!("{s}")
                    }
                    _ => print!("{arg}"),
                }
            }

            println!();

            Ok(SteelVal::Void)
        })
    }

    pub fn newline() -> SteelVal {
        SteelVal::FuncV(|args: &[SteelVal]| -> Result<SteelVal> {
            if args.is_empty() {
                println!();
                Ok(SteelVal::Void)
            } else {
                stop!(ArityMismatch => "newline takes no arguments");
            }
        })
    }

    pub fn read_to_string() -> SteelVal {
        SteelVal::FuncV(|_args: &[SteelVal]| -> Result<SteelVal> {
            let mut input_text = String::new();
            io::stdin().read_line(&mut input_text)?;
            Ok(SteelVal::StringV(input_text.trim_end().into()))
        })
    }
}
