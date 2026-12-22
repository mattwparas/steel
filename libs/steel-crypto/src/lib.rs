//! Native code for work that is too slow in Steel itself: a password hash
//! (Argon2id), SHA-256, random bytes from the operating system, and
//! unpacking deflate data with its CRC-32.
//!
//! `cogs/crypto` and `cogs/zip` do the same in Steel code and use this when
//! it is installed. Measured on one machine, a password hash that an
//! attacker has to match is 14 ms here and would be minutes in Steel, and
//! inflate is some hundreds of times faster.

use std::io::Read;

use abi_stable::std_types::RVec;
use argon2::password_hash::{PasswordHash, PasswordHasher, PasswordVerifier, SaltString};
use argon2::Argon2;
use sha2::Digest;
use steel::steel_vm::ffi::{FFIModule, FFIValue, RegisterFFIFn};

steel::declare_module!(build_module);

/// An error's text. Its `Debug` is the text alone, since that is what Steel
/// shows of an error from native code.
struct Problem(String);

impl core::fmt::Debug for Problem {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.write_str(&self.0)
    }
}

impl From<Problem> for FFIValue {
    fn from(problem: Problem) -> Self {
        FFIValue::StringV(problem.0.into())
    }
}

fn problem<T>(text: impl Into<String>) -> Result<T, Problem> {
    Err(Problem(text.into()))
}

fn bytes(data: Vec<u8>) -> FFIValue {
    FFIValue::ByteVector(data.into())
}

/// The most bytes `random-bytes` gives at once.
const MOST_RANDOM: usize = 1 << 20;

/// `count` bytes from the operating system's random source.
fn random_bytes(count: usize) -> Result<FFIValue, Problem> {
    if count > MOST_RANDOM {
        return problem(format!("random-bytes: at most {MOST_RANDOM} bytes at once, found: {count}"));
    }
    let mut out = vec![0u8; count];
    match getrandom::getrandom(&mut out) {
        Ok(()) => Ok(bytes(out)),
        Err(e) => problem(format!("random-bytes: the system's random source failed: {e}")),
    }
}

/// The line to store for a password: Argon2id at the crate's default
/// settings (19 MiB, 2 passes, 1 lane), with a random salt, in the standard
/// `$argon2id$v=19$m=...$SALT$HASH` form.
fn password_hash(password: String) -> Result<String, Problem> {
    let mut salt = [0u8; 16];
    if let Err(e) = getrandom::getrandom(&mut salt) {
        return problem(format!("password-hash: the system's random source failed: {e}"));
    }
    let salt = SaltString::encode_b64(&salt).map_err(|e| Problem(format!("password-hash: {e}")))?;
    match Argon2::default().hash_password(password.as_bytes(), &salt) {
        Ok(hash) => Ok(hash.to_string()),
        Err(e) => problem(format!("password-hash: {e}")),
    }
}

/// The most memory, in KiB, a stored line may ask `password-verify` to use:
/// 1 GiB. A line somebody else wrote can't make the caller take more.
const MOST_MEMORY: u32 = 1 << 20;
const MOST_PASSES: u32 = 64;

/// Whether a password is the one a stored line was made from. A line that
/// is not an Argon2 hash, or asks for more work than is allowed, is false.
fn password_verify(password: String, stored: String) -> bool {
    let Ok(hash) = PasswordHash::new(&stored) else { return false };
    let Ok(params) = argon2::Params::try_from(&hash) else { return false };
    if params.m_cost() > MOST_MEMORY || params.t_cost() > MOST_PASSES {
        return false;
    }
    Argon2::default().verify_password(password.as_bytes(), &hash).is_ok()
}

/// Whether a stored line is one `password-hash` here makes.
fn password_line(stored: String) -> bool {
    stored.starts_with("$argon2") && PasswordHash::new(&stored).is_ok()
}

fn range(data: &[u8], start: usize, end: usize, who: &str) -> Result<(), Problem> {
    if start > end || end > data.len() {
        return problem(format!("{who}: the range {start} to {end} is not inside {} bytes", data.len()));
    }
    Ok(())
}

/// The SHA-256 of the bytes from `start` up to `end`, as 32 bytes.
fn sha256(data: RVec<u8>, start: usize, end: usize) -> Result<FFIValue, Problem> {
    range(&data, start, end, "sha256")?;
    Ok(bytes(sha2::Sha256::digest(&data[start..end]).to_vec()))
}

/// The CRC-32 of the bytes from `start` up to `end`.
fn crc32(data: RVec<u8>, start: usize, end: usize) -> Result<isize, Problem> {
    range(&data, start, end, "crc32")?;
    Ok(crc32fast::hash(&data[start..end]) as isize)
}

/// Unpack deflate data: the bytes of `packed` from `start` up to `end`,
/// which unpack to exactly `size` bytes. No more than that is ever written.
fn inflate(packed: RVec<u8>, size: usize, start: usize, end: usize) -> Result<FFIValue, Problem> {
    range(&packed, start, end, "inflate")?;
    let mut out = Vec::with_capacity(size.min(1 << 20));
    // One byte more than it says it holds, to notice data that holds more.
    let read = flate2::read::DeflateDecoder::new(&packed[start..end]).take(size as u64 + 1).read_to_end(&mut out);
    match read {
        Err(_) => problem("inflate: the data is damaged"),
        Ok(_) if out.len() > size => problem("inflate: the data unpacks to more than it says"),
        Ok(_) if out.len() < size => problem("inflate: the data unpacks to fewer bytes than it says"),
        Ok(_) => Ok(bytes(out)),
    }
}

pub fn build_module() -> FFIModule {
    let mut module = FFIModule::new("steel/crypto-native");

    module
        .register_fn("native-random-bytes", random_bytes)
        .register_fn("native-password-hash", password_hash)
        .register_fn("native-password-verify", password_verify)
        .register_fn("native-password-line?", password_line)
        .register_fn("native-sha256", sha256)
        .register_fn("native-crc32", crc32)
        .register_fn("native-inflate", inflate);

    module
}

#[cfg(test)]
mod tests {
    use super::*;

    fn out(value: Result<FFIValue, Problem>) -> Vec<u8> {
        match value {
            Ok(FFIValue::ByteVector(b)) => b.into(),
            Ok(_) => panic!("not bytes"),
            Err(e) => panic!("{e:?}"),
        }
    }

    #[test]
    fn a_password_checks_against_its_own_line_only() {
        let stored = password_hash("correct horse".into()).unwrap();
        assert!(stored.starts_with("$argon2id$v=19$m=19456,t=2,p=1$"), "{stored}");
        assert!(password_line(stored.clone()));
        assert!(password_verify("correct horse".into(), stored.clone()));
        assert!(!password_verify("wrong".into(), stored.clone()));
        assert_ne!(stored, password_hash("correct horse".into()).unwrap());
        // What is not a line, and a line asking for more memory than allowed.
        for line in ["", "password", "pbkdf2-sha256$1$00$00", "$argon2id$v=19$m=4194304,t=2,p=1$c2FsdHNhbHQ$AAAAAAAAAAAAAAAAAAAAAA"] {
            assert!(!password_verify("password".into(), line.into()), "{line}");
        }
        assert!(!password_line("pbkdf2-sha256$1$00$00".into()));
    }

    #[test]
    fn hashes_and_checksums_are_the_published_ones() {
        let hex: String = out(sha256(b"abc".to_vec().into(), 0, 3)).iter().map(|b| format!("{b:02x}")).collect();
        assert_eq!(hex, "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
        assert_eq!(crc32(b"123456789".to_vec().into(), 0, 9).unwrap(), 3421780262);
        assert_eq!(crc32(b"xx123456789".to_vec().into(), 2, 11).unwrap(), 3421780262);
        assert!(crc32(b"abc".to_vec().into(), 2, 9).is_err());
        assert_eq!(out(random_bytes(16)).len(), 16);
        assert_ne!(out(random_bytes(16)), out(random_bytes(16)));
        assert!(random_bytes(MOST_RANDOM + 1).is_err());
    }

    #[test]
    fn inflate_gives_exactly_what_was_packed_or_an_error() {
        use std::io::Write;
        let text = b"hello hello hello hello, and again hello".repeat(20);
        let mut packer = flate2::write::DeflateEncoder::new(Vec::new(), flate2::Compression::best());
        packer.write_all(&text).unwrap();
        let packed = packer.finish().unwrap();
        let n = packed.len();
        assert_eq!(out(inflate(packed.clone().into(), text.len(), 0, n)), text);
        let mut padded = vec![1, 2, 3];
        padded.extend(&packed);
        assert_eq!(out(inflate(padded.into(), text.len(), 3, n + 3)), text);
        assert!(format!("{:?}", inflate(packed.clone().into(), text.len() - 1, 0, n).unwrap_err()).contains("more than it says"));
        assert!(format!("{:?}", inflate(packed.clone().into(), text.len() + 1, 0, n).unwrap_err()).contains("fewer"));
        assert!(inflate(packed.clone().into(), text.len(), 0, n - 3).is_err());
        assert!(inflate(packed.into(), text.len(), 2, n + 9).is_err());
    }
}
