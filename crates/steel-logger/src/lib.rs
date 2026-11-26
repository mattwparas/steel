//! A logger for steel's binaries, configured like env_logger 0.10.
//!
//! `RUST_LOG` is a comma separated list of directives, then optionally `/` and a regex:
//!
//! - `level` sets the level for every target (`error`, `warn`, `info`, `debug`, `trace`, `off`);
//! - `target` turns on every level for targets starting with `target`;
//! - `target=level` sets the level for targets starting with `target`;
//! - `/regex` only writes messages the regex (regex-lite syntax) matches.
//!
//! The longest matching target wins, and a later directive for the same target replaces an
//! earlier one. With no directives only errors are written. `RUST_LOG_STYLE` is `auto` (the
//! default: colours when stderr is a terminal, never on Windows), `always` or `never`.
//!
//! Records are written to stderr as `[2026-11-24T21:38:00Z INFO  target] message`.

use std::io::{IsTerminal, Write};
use std::str::FromStr;
use std::time::{SystemTime, UNIX_EPOCH};

use log::{Level, LevelFilter, Log, Metadata, Record, SetLoggerError};
use regex_lite::Regex;

#[derive(Debug, Clone, PartialEq, Eq)]
struct Directive {
    name: Option<String>,
    level: LevelFilter,
}

/// A parsed `RUST_LOG` spec.
#[derive(Debug)]
pub struct Filter {
    // Shortest name first, so the last match is the longest
    directives: Vec<Directive>,
    message: Option<Regex>,
}

impl Filter {
    /// Parses a spec, warning on stderr about the parts it ignores, as env_logger does.
    pub fn parse(spec: &str) -> Filter {
        let mut directives: Vec<Directive> = Vec::new();
        let mut message = None;

        let mut parts = spec.split('/');
        let mods = parts.next();
        let regex = parts.next();
        if parts.next().is_some() {
            eprintln!("warning: invalid logging spec '{spec}', ignoring it (too many '/'s)");
            return Filter::from_directives(directives, None);
        }

        for s in mods.into_iter().flat_map(|m| m.split(',')).map(str::trim) {
            if s.is_empty() {
                continue;
            }
            let mut parts = s.split('=');
            let directive = match (parts.next(), parts.next().map(str::trim), parts.next()) {
                // A level on its own is the default, anything else a target
                (Some(part0), None, None) => match LevelFilter::from_str(part0) {
                    Ok(level) => Directive { name: None, level },
                    Err(_) => Directive {
                        name: Some(part0.to_string()),
                        level: LevelFilter::max(),
                    },
                },
                (Some(part0), Some(""), None) => Directive {
                    name: Some(part0.to_string()),
                    level: LevelFilter::max(),
                },
                (Some(part0), Some(part1), None) => match LevelFilter::from_str(part1) {
                    Ok(level) => Directive {
                        name: Some(part0.to_string()),
                        level,
                    },
                    Err(_) => {
                        eprintln!("warning: invalid logging spec '{part1}', ignoring it");
                        continue;
                    }
                },
                _ => {
                    eprintln!("warning: invalid logging spec '{s}', ignoring it");
                    continue;
                }
            };
            match directives.iter_mut().find(|d| d.name == directive.name) {
                Some(existing) => *existing = directive,
                None => directives.push(directive),
            }
        }

        if let Some(regex) = regex {
            match Regex::new(regex) {
                Ok(regex) => message = Some(regex),
                Err(e) => eprintln!("warning: invalid regex filter - {e}"),
            }
        }

        Filter::from_directives(directives, message)
    }

    fn from_directives(mut directives: Vec<Directive>, message: Option<Regex>) -> Filter {
        if directives.is_empty() {
            directives.push(Directive {
                name: None,
                level: LevelFilter::Error,
            });
        }
        directives.sort_by_key(|d| d.name.as_ref().map_or(0, String::len));
        Filter {
            directives,
            message,
        }
    }

    /// The most verbose level any directive allows.
    pub fn max_level(&self) -> LevelFilter {
        self.directives
            .iter()
            .map(|d| d.level)
            .max()
            .unwrap_or(LevelFilter::Off)
    }

    /// Whether the directives allow `level` for `target`.
    pub fn enabled(&self, level: Level, target: &str) -> bool {
        for directive in self.directives.iter().rev() {
            match &directive.name {
                Some(name) if !target.starts_with(name.as_str()) => {}
                _ => return level <= directive.level,
            }
        }
        false
    }

    /// Whether a record passes the directives and the message regex.
    pub fn matches(&self, record: &Record) -> bool {
        if !self.enabled(record.level(), record.target()) {
            return false;
        }
        match &self.message {
            Some(regex) => regex.is_match(&record.args().to_string()),
            None => true,
        }
    }
}

/// The logger itself: a filter, and whether to colour the output.
pub struct Logger {
    filter: Filter,
    colour: bool,
}

impl Logger {
    /// A logger from `RUST_LOG` and `RUST_LOG_STYLE`.
    pub fn from_env() -> Logger {
        Logger::from_spec(&std::env::var("RUST_LOG").unwrap_or_default())
    }

    /// A logger from a spec in `RUST_LOG`'s syntax, colouring as `RUST_LOG_STYLE` says.
    pub fn from_spec(spec: &str) -> Logger {
        let filter = Filter::parse(spec);
        let colour = match std::env::var("RUST_LOG_STYLE").as_deref() {
            Ok("always") => true,
            Ok("never") => false,
            _ => {
                // Older Windows consoles print the escape codes unless VT mode is turned on,
                // which env_logger did and this doesn't
                !cfg!(windows)
                    && std::io::stderr().is_terminal()
                    && std::env::var_os("NO_COLOR").is_none()
                    && std::env::var("TERM").map_or(true, |t| t != "dumb")
            }
        };
        Logger { filter, colour }
    }

    fn format(&self, record: &Record) -> String {
        let (dim, reset) = if self.colour {
            ("\x1b[90m", "\x1b[0m")
        } else {
            ("", "")
        };
        let level = record.level();
        let level = if self.colour {
            let style = match level {
                Level::Error => "\x1b[1;31m",
                Level::Warn => "\x1b[33m",
                Level::Info => "\x1b[32m",
                Level::Debug => "\x1b[34m",
                Level::Trace => "\x1b[36m",
            };
            format!("{style}{level:<5}{reset}")
        } else {
            format!("{level:<5}")
        };
        let target = match record.target() {
            "" => String::new(),
            target => format!(" {target}"),
        };
        format!(
            "{dim}[{reset}{} {level}{target}{dim}]{reset} {}\n",
            timestamp(SystemTime::now()),
            record.args()
        )
    }
}

impl Log for Logger {
    fn enabled(&self, metadata: &Metadata) -> bool {
        self.filter.enabled(metadata.level(), metadata.target())
    }

    fn log(&self, record: &Record) {
        if self.filter.matches(record) {
            // One write per record, so lines from different threads don't interleave
            let _ = std::io::stderr().lock().write_all(self.format(record).as_bytes());
        }
    }

    fn flush(&self) {
        let _ = std::io::stderr().flush();
    }
}

/// Installs `logger`, unless one is installed already.
pub fn try_init_with(logger: Logger) -> Result<(), SetLoggerError> {
    let max_level = logger.filter.max_level();
    log::set_boxed_logger(Box::new(logger))?;
    log::set_max_level(max_level);
    Ok(())
}

/// Installs the logger from `RUST_LOG` and `RUST_LOG_STYLE`, unless one is installed already.
pub fn try_init() -> Result<(), SetLoggerError> {
    try_init_with(Logger::from_env())
}

/// Installs a logger for `spec`, written like `RUST_LOG` (`RUST_LOG` itself is ignored).
///
/// Panics if a logger is installed already.
pub fn init_from_spec(spec: &str) {
    try_init_with(Logger::from_spec(spec))
        .expect("steel_logger::init_from_spec should not be called after logger initialized");
}

/// Installs the logger from `RUST_LOG` and `RUST_LOG_STYLE`.
///
/// Panics if a logger is installed already, like `env_logger::init`.
pub fn init() {
    try_init().expect("steel_logger::init should not be called after logger initialized");
}

// RFC 3339 in UTC to the second, as env_logger writes it
fn timestamp(time: SystemTime) -> String {
    let secs = time.duration_since(UNIX_EPOCH).map_or(0, |d| d.as_secs());
    let (days, rem) = (secs / 86400, secs % 86400);
    let (year, month, day) = civil_from_days(days as i64);
    format!(
        "{year:04}-{month:02}-{day:02}T{:02}:{:02}:{:02}Z",
        rem / 3600,
        rem % 3600 / 60,
        rem % 60
    )
}

// Days since 1970-01-01 to a date (Howard Hinnant's civil_from_days)
fn civil_from_days(days: i64) -> (i64, u32, u32) {
    let z = days + 719468;
    let era = z.div_euclid(146097);
    let doe = z.rem_euclid(146097);
    let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let month = if mp < 10 { mp + 3 } else { mp - 9 } as u32;
    let year = yoe + era * 400 + i64::from(month <= 2);
    (year, month, day)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    fn dirs(spec: &str) -> Vec<(Option<&'static str>, LevelFilter)> {
        Filter::parse(spec)
            .directives
            .into_iter()
            .map(|d| (d.name.map(|n| &*n.leak()), d.level))
            .collect()
    }

    #[test]
    fn parses_like_env_logger() {
        use LevelFilter::*;
        assert_eq!(
            dirs("crate1::mod1=error,crate1::mod2,crate2=debug"),
            [
                (Some("crate2"), Debug),
                (Some("crate1::mod1"), Error),
                (Some("crate1::mod2"), Trace)
            ]
        );
        assert_eq!(
            dirs("crate1::mod1=warn=info,crate2=debug"),
            [(Some("crate2"), Debug)]
        );
        assert_eq!(
            dirs("crate1::mod1=noNumber,crate2=debug"),
            [(Some("crate2"), Debug)]
        );
        assert_eq!(dirs("crate1::mod1=wrong,crate2="), [(Some("crate2"), Trace)]);
        for empty in ["", "     ", ",", ",     ", "     ,", "a/b/c"] {
            assert_eq!(dirs(empty), [(None, Error)], "{empty:?}");
        }
        assert_eq!(dirs("warn,crate2=debug"), [(None, Warn), (Some("crate2"), Debug)]);
        assert_eq!(dirs("wArN"), [(None, Warn)]);
        assert_eq!(dirs("off"), [(None, Off)]);
        // A later directive for the same target wins
        assert_eq!(dirs("a=info,a=trace,warn,error"), [(None, Error), (Some("a"), Trace)]);
    }

    #[test]
    fn longest_target_wins() {
        let filter = Filter::parse("info,steel=warn,steel::compiler=trace");
        assert!(filter.enabled(Level::Info, "other"));
        assert!(!filter.enabled(Level::Debug, "other"));
        assert!(!filter.enabled(Level::Info, "steel::vm"));
        assert!(filter.enabled(Level::Warn, "steel::vm"));
        assert!(filter.enabled(Level::Trace, "steel::compiler::passes"));
        assert_eq!(filter.max_level(), LevelFilter::Trace);

        let filter = Filter::parse("steel");
        assert!(filter.enabled(Level::Trace, "steel_core"));
        assert!(!filter.enabled(Level::Error, "other"));
    }

    #[test]
    fn message_regex() {
        let filter = Filter::parse("trace/^comp(ile|iling) [0-9]+");
        let record = |args: std::fmt::Arguments<'_>| {
            filter.matches(&Record::builder().args(args).level(Level::Info).target("t").build())
        };
        assert!(record(format_args!("compile 12 modules")));
        assert!(record(format_args!("compiling 3")));
        assert!(!record(format_args!("a compile 12")));
        assert!(!record(format_args!("compile x")));

        let bad = Filter::parse("info/(");
        assert!(bad.message.is_none());
        assert_eq!(bad.max_level(), LevelFilter::Info);
    }

    #[test]
    fn format_without_colour() {
        let logger = Logger {
            filter: Filter::parse("trace"),
            colour: false,
        };
        let line = logger.format(
            &Record::builder()
                .args(format_args!("hello"))
                .level(Level::Warn)
                .target("steel::vm")
                .build(),
        );
        assert_eq!(line.len(), "[2026-11-24T21:38:00Z WARN  steel::vm] hello\n".len());
        assert!(line.ends_with(" WARN  steel::vm] hello\n"), "{line}");
    }

    #[test]
    fn timestamps() {
        let at = |secs| timestamp(UNIX_EPOCH + Duration::from_secs(secs));
        assert_eq!(at(0), "1970-01-01T00:00:00Z");
        assert_eq!(at(951_782_400), "2000-02-29T00:00:00Z");
        assert_eq!(at(1_795_901_880), "2026-11-28T21:38:00Z");
        assert_eq!(at(4_107_542_399), "2100-02-28T23:59:59Z");
    }
}
