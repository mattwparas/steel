//! Big integer algorithms that num-bigint does in quadratic time.
//!
//! Converting to and from digit strings: num-bigint works through the digits
//! one limb at a time, which took 4 s to print 6.4M bits. Here a number is
//! split in two at a power of the radix, and each half converted in turn, so
//! the cost is about that of multiplying. Radixes that are powers of two are
//! already linear in num-bigint.
//!
//! Division: num-bigint divides digit by digit, quadratic in the size of the
//! quotient times the divisor. Large divisions here multiply by a reciprocal
//! found by Newton's method instead, and square roots are built on them.

use alloc::{string::String, vec::Vec};
use num_bigint::{BigInt, BigUint, Sign};
use num_integer::Integer;
use num_traits::{Num, One, ToPrimitive, Zero};

// Strings with no more digits than this are left to num-bigint
const LEAF_DIGITS: usize = 1024;

// Reciprocals of numbers with no more bits than this are found by dividing
const RECIPROCAL_LEAF_BITS: u64 = 4096;

/// The integer that `src` spells in `radix`, with an optional sign. Unlike
/// num-bigint, `_` is not a digit.
pub fn parse_int(src: &str, radix: u32) -> Option<BigInt> {
    let (sign, digits) = match src.as_bytes().first() {
        Some(b'-') => (Sign::Minus, &src[1..]),
        Some(b'+') => (Sign::Plus, &src[1..]),
        _ => (Sign::Plus, src),
    };
    if digits.is_empty() || !digits.chars().all(|c| c.is_digit(radix)) {
        return None;
    }
    let magnitude = if digits.len() <= LEAF_DIGITS || radix.is_power_of_two() {
        BigUint::from_str_radix(digits, radix).ok()?
    } else {
        let powers = Powers::new(radix, digits.len());
        powers.parse(digits.as_bytes())
    };
    Some(BigInt::from_biguint(sign, magnitude))
}

/// `n` written in `radix`, with a `-` if it's negative
pub fn int_to_string(n: &BigInt, radix: u32) -> String {
    let digits = digit_count(n.magnitude(), radix);
    if digits <= 2 * LEAF_DIGITS || radix.is_power_of_two() {
        return n.to_str_radix(radix);
    }
    let mut out = String::with_capacity(digits + 1);
    if n.sign() == Sign::Minus {
        out.push('-');
    }
    let powers = Powers::new(radix, digits);
    let reciprocals = powers
        .powers
        .iter()
        .map(Reciprocal::new)
        .collect::<Vec<_>>();
    powers.write(
        n.magnitude(),
        powers.powers.len(),
        0,
        &reciprocals,
        &mut out,
    );
    out
}

/// About how many digits `n` has in `radix`, never fewer
pub fn digit_count(n: &BigUint, radix: u32) -> usize {
    // log2 of each radix in millionths, rounded down. Without floats for no_std.
    const LOG2_MILLIONTHS: [u64; 37] = [
        0, 0, 1000000, 1584962, 2000000, 2321928, 2584962, 2807354, 3000000, 3169925, 3321928,
        3459431, 3584962, 3700439, 3807354, 3906890, 4000000, 4087462, 4169925, 4247927, 4321928,
        4392317, 4459431, 4523561, 4584962, 4643856, 4700439, 4754887, 4807354, 4857980, 4906890,
        4954196, 5000000, 5044394, 5087462, 5129283, 5169925,
    ];
    (n.bits() as u128 * 1_000_000 / LOG2_MILLIONTHS[radix as usize] as u128) as usize + 1
}

// Divisions with a quotient or divisor of fewer bits than this are left to
// num-bigint
const DIV_LEAF_BITS: u64 = 8192;

// Square roots of numbers of fewer bits than this are left to num-integer
const SQRT_LEAF_BITS: u64 = 8192;

/// `a / b` and `a % b`, the quotient rounded toward zero, as num-bigint's
/// `div_rem`. Panics if `b` is zero.
pub fn div_rem(a: &BigInt, b: &BigInt) -> (BigInt, BigInt) {
    let (q, r) = div_rem_magnitude(a.magnitude(), b.magnitude());
    (
        BigInt::from_biguint(a.sign() * b.sign(), q),
        BigInt::from_biguint(a.sign(), r),
    )
}

/// As `div_rem`, with the quotient rounded down, so the remainder has the
/// sign of `b`
pub fn div_mod_floor(a: &BigInt, b: &BigInt) -> (BigInt, BigInt) {
    let (mut q, mut r) = div_rem(a, b);
    if !r.is_zero() && r.sign() != b.sign() {
        q -= 1;
        r += b;
    }
    (q, r)
}

/// As `div_rem`, with a remainder that is never negative
pub fn div_rem_euclid(a: &BigInt, b: &BigInt) -> (BigInt, BigInt) {
    let (mut q, mut r) = div_rem(a, b);
    if r.sign() == Sign::Minus {
        if b.sign() == Sign::Plus {
            q -= 1;
            r += b;
        } else {
            q += 1;
            r -= b;
        }
    }
    (q, r)
}

fn div_rem_magnitude(a: &BigUint, b: &BigUint) -> (BigUint, BigUint) {
    let (a_bits, b_bits) = (a.bits(), b.bits());
    if a_bits < b_bits {
        return (BigUint::zero(), a.clone());
    }
    let q_bits = a_bits - b_bits + 1;
    if q_bits.min(b_bits) < DIV_LEAF_BITS {
        return a.div_rem(b);
    }
    if b_bits > q_bits + 64 {
        // Only the top of the divisor matters for a short quotient. With 64
        // bits to spare, dividing the tops leaves it at most 1 out.
        let shift = b_bits - q_bits - 64;
        let (q, _) = div_rem_magnitude(&(a >> shift), &(b >> shift));
        return fix_quotient(a, b, q);
    }
    let reciprocal = Reciprocal::new(b);
    if a_bits <= 2 * b_bits {
        return reciprocal.div_rem(a, b);
    }
    // Long division with digits of `chunk` bits, which is no more than `b`'s
    // so each step has no more than twice `b`'s bits
    let chunk = (b_bits / 32 * 32) as usize;
    let limbs = chunk / 32;
    let digits = a.to_u32_digits();
    let mut quotient = Vec::with_capacity(digits.len());
    let mut remainder = BigUint::zero();
    for piece in digits.chunks(limbs).rev() {
        let step = (remainder << chunk) + BigUint::from_slice(piece);
        let (q, r) = reciprocal.div_rem(&step, b);
        let mut q = q.to_u32_digits();
        q.resize(limbs, 0);
        // Most significant first for now
        quotient.extend(q.into_iter().rev());
        remainder = r;
    }
    quotient.reverse();
    (BigUint::new(quotient), remainder)
}

// `q` is at most 1 away from `a / b`
fn fix_quotient(a: &BigUint, b: &BigUint, mut q: BigUint) -> (BigUint, BigUint) {
    let mut product = &q * b;
    while &product > a {
        q -= 1u32;
        product -= b;
    }
    let mut remainder = a - product;
    while &remainder >= b {
        q += 1u32;
        remainder -= b;
    }
    (q, remainder)
}

/// The square root of `n`, rounded down
pub fn sqrt(n: &BigUint) -> BigUint {
    if n.bits() < SQRT_LEAF_BITS {
        return n.sqrt();
    }
    // Newton's method doubling the bits each step, as in Python's math.isqrt,
    // so it costs about as much as the last step's division
    let c = (n.bits() - 1) / 2;
    let mut a = BigUint::one();
    let mut d = 0;
    for s in (0..u64::BITS - c.leading_zeros()).rev() {
        let e = d;
        d = c >> s;
        let top = n >> (2 * c - e - d + 1);
        let q = div_rem_magnitude(&top, &a).0;
        a = (a << (d - e - 1)) + q;
    }
    if &a * &a > *n {
        a -= 1u32;
    }
    a
}

/// `num / den` as the nearest float, in time linear in their sizes.
/// num-rational divides one by the other in full.
pub fn ratio_to_f64(num: &BigInt, den: &BigInt) -> f64 {
    let value = magnitude_ratio_to_f64(num.magnitude(), den.magnitude());
    if (num.sign() == Sign::Minus) != (den.sign() == Sign::Minus) {
        -value
    } else {
        value
    }
}

fn magnitude_ratio_to_f64(num: &BigUint, den: &BigUint) -> f64 {
    if num.is_zero() {
        return 0.0;
    }
    let difference = num.bits() as i64 - den.bits() as i64;
    // The ratio is at least 2 ^ (difference - 1)
    if difference - 1 > 1024 {
        return f64::INFINITY;
    }
    // A quotient of 66 or 67 bits, enough to round to 53, unless that is past
    // the smallest float: then units of 2^-1077, 3 bits below it
    let shift = (difference - 66).max(-1077);
    let (q, r) = if shift >= 0 {
        num.div_rem(&(den << shift as u64))
    } else {
        (num << (-shift) as u64).div_rem(den)
    };
    let q = q.to_u128().unwrap();
    let inexact = !r.is_zero();
    let top = shift + (u128::BITS - q.leading_zeros()) as i64 - 1;
    if top > 1023 {
        return f64::INFINITY;
    }
    // The unit of the last bit kept: 53 bits, or fewer for subnormals
    let unit = (top - 52).max(-1074);
    let dropped = (unit - shift) as u32;
    let kept = q >> dropped;
    let rest = q & ((1 << dropped) - 1);
    let half = 1 << (dropped - 1);
    // To nearest, ties to even
    let up = rest > half || (rest == half && (inexact || kept & 1 == 1));
    scale((kept + up as u128) as f64, unit)
}

// `x * 2^exp`, where the result is a float or too big for one. In steps that
// are each exact.
fn scale(mut x: f64, mut exp: i64) -> f64 {
    while exp != 0 {
        let step = exp.clamp(-1000, 1000);
        x *= f64::from_bits(((step + 1023) as u64) << 52);
        exp -= step;
    }
    x
}

// `powers[i]` is `radix` to the power of `LEAF_DIGITS << i`
struct Powers {
    radix: u32,
    powers: Vec<BigUint>,
}

impl Powers {
    // Enough powers to split `digits` digits in half until they're leaves:
    // the last one's square has at least that many digits
    fn new(radix: u32, digits: usize) -> Self {
        let mut powers = alloc::vec![BigUint::from(radix).pow(LEAF_DIGITS as u32)];
        while LEAF_DIGITS << powers.len() < digits {
            let last = powers.last().unwrap();
            powers.push(last * last);
        }
        Powers { radix, powers }
    }

    fn parse(&self, digits: &[u8]) -> BigUint {
        if digits.len() <= LEAF_DIGITS {
            return BigUint::parse_bytes(digits, self.radix).unwrap();
        }
        // The low part is the largest power-of-two count of leaves that leaves
        // some digits for the high part
        let mut level = 0;
        while LEAF_DIGITS << (level + 1) < digits.len() {
            level += 1;
        }
        let (high, low) = digits.split_at(digits.len() - (LEAF_DIGITS << level));
        self.parse(high) * &self.powers[level] + self.parse(low)
    }

    // Writes `n`, which is less than `radix ^ (LEAF_DIGITS << level)`, padded
    // with zeros to `width` digits
    fn write(
        &self,
        n: &BigUint,
        level: usize,
        width: usize,
        reciprocals: &[Reciprocal],
        out: &mut String,
    ) {
        if level == 0 {
            let digits = if n.is_zero() && width > 0 {
                String::new()
            } else {
                n.to_str_radix(self.radix)
            };
            out.extend(core::iter::repeat_n(
                '0',
                width.saturating_sub(digits.len()),
            ));
            out.push_str(&digits);
            return;
        }
        let low_width = LEAF_DIGITS << (level - 1);
        let power = &self.powers[level - 1];
        // Leading zeros are left out
        if width == 0 && n < power {
            return self.write(n, level - 1, 0, reciprocals, out);
        }
        let (high, low) = reciprocals[level - 1].div_rem(n, power);
        self.write(
            &high,
            level - 1,
            width.saturating_sub(low_width),
            reciprocals,
            out,
        );
        self.write(&low, level - 1, low_width, reciprocals, out);
    }
}

// `2 ^ (2 * bits) / d`, rounded down, where `d` has `bits` bits
struct Reciprocal {
    bits: u64,
    value: BigUint,
}

impl Reciprocal {
    fn new(d: &BigUint) -> Self {
        Reciprocal {
            bits: d.bits(),
            value: reciprocal(d),
        }
    }

    // `n / d` and `n % d` for an `n` of no more than twice the bits of `d`
    fn div_rem(&self, n: &BigUint, d: &BigUint) -> (BigUint, BigUint) {
        // The reciprocal is rounded down, so the quotient is at most 2 too small
        let mut quotient: BigUint = (n * &self.value) >> (2 * self.bits);
        let mut remainder = n - &quotient * d;
        while &remainder >= d {
            quotient += 1u32;
            remainder -= d;
        }
        (quotient, remainder)
    }
}

// By Newton's method: the reciprocal of the top half of `d`'s bits is right
// to about that many bits, and one step doubles that
fn reciprocal(d: &BigUint) -> BigUint {
    let bits = d.bits();
    let full = BigInt::one() << (2 * bits);
    if bits <= RECIPROCAL_LEAF_BITS {
        return (full.magnitude()) / d;
    }
    let top_bits = bits / 2 + 1;
    let shift = bits - top_bits;
    let guess = BigInt::from(reciprocal(&(d >> shift)) << shift);
    let d = BigInt::from(d.clone());
    let error = &full - &d * &guess;
    let mut x = &guess + ((&guess * &error) >> (2 * bits));
    // Within a few units now
    let mut remainder = full - &d * &x;
    while remainder.sign() == Sign::Minus {
        x -= 1;
        remainder += &d;
    }
    while remainder >= d {
        x += 1;
        remainder -= &d;
    }
    x.into_parts().1
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sample(bits: u64, seed: u64) -> BigUint {
        // A deterministic mix of bits
        let mut state = seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1;
        let mut words = Vec::new();
        for _ in 0..bits.div_ceil(32) {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            words.push(state as u32);
        }
        BigUint::new(words) >> ((32 - bits % 32) % 32)
    }

    #[test]
    fn matches_num_bigint() {
        for radix in [3, 7, 10, 12, 16] {
            for (i, bits) in [1, 64, 3000, 7000, 20_000, 70_000, 200_000]
                .into_iter()
                .enumerate()
            {
                for n in [
                    sample(bits, i as u64 + radix as u64),
                    BigUint::from(radix).pow((bits / 4) as u32),
                    BigUint::from(radix).pow((bits / 4) as u32) - 1u32,
                ] {
                    let n = BigInt::from_biguint(Sign::Minus, n);
                    let s = n.to_str_radix(radix);
                    assert_eq!(int_to_string(&n, radix), s, "radix {radix}, {bits} bits");
                    assert_eq!(parse_int(&s, radix), Some(n), "radix {radix}, {bits} bits");
                }
            }
        }
    }

    #[test]
    fn leading_zeros_and_signs() {
        let zeros = "0".repeat(5000);
        assert_eq!(parse_int(&zeros, 10), Some(BigInt::zero()));
        assert_eq!(
            parse_int(&format!("+{zeros}12"), 10),
            Some(BigInt::from(12))
        );
        assert_eq!(parse_int("1_000", 10), None);
        assert_eq!(parse_int("-", 10), None);
        assert_eq!(parse_int("+-1", 10), None);
        assert_eq!(parse_int("19", 9), None);
    }

    #[test]
    fn divisions_match_num_bigint() {
        let sizes = [100, 8191, 9000, 20_000, 70_000, 130_000, 150_000];
        for (i, &a_bits) in sizes.iter().enumerate() {
            for (j, &b_bits) in sizes.iter().enumerate() {
                let a = sample(a_bits, (i * 7 + j) as u64);
                let b = sample(b_bits, (i * 11 + j + 3) as u64) | BigUint::one();
                let mut cases = alloc::vec![(a.clone(), b.clone())];
                // A power of two minus one divided by one less than a power of two
                // leans hard on the corrections
                cases.push((
                    (BigUint::one() << a_bits) - 1u32,
                    (BigUint::one() << b_bits) - 1u32,
                ));
                cases.push((&b * &b - 1u32, b.clone()));
                for (a, b) in cases {
                    for (sa, sb) in [
                        (Sign::Plus, Sign::Plus),
                        (Sign::Minus, Sign::Plus),
                        (Sign::Plus, Sign::Minus),
                        (Sign::Minus, Sign::Minus),
                    ] {
                        let a = BigInt::from_biguint(sa, a.clone());
                        let b = BigInt::from_biguint(sb, b.clone());
                        assert_eq!(div_rem(&a, &b), a.div_rem(&b), "{a_bits} / {b_bits}");
                        assert_eq!(
                            div_mod_floor(&a, &b),
                            a.div_mod_floor(&b),
                            "{a_bits} / {b_bits}"
                        );
                        let (q, r) = div_rem_euclid(&a, &b);
                        assert!(
                            r.sign() != Sign::Minus
                                && r.magnitude() < b.magnitude()
                                && q * &b + r == a
                        );
                    }
                }
            }
        }
    }

    #[test]
    fn square_roots() {
        for bits in [10, 8191, 8192, 9001, 30_000, 100_000] {
            for seed in 0..3 {
                let n = sample(bits, seed);
                for n in [n.clone(), &n * &n, &n * &n - 1u32, &n * &n + 1u32] {
                    assert_eq!(sqrt(&n), n.sqrt(), "{bits} bits");
                }
            }
        }
    }

    #[test]
    fn ratios_round_to_nearest() {
        use num_rational::BigRational;
        let one = BigInt::one();
        let mut cases = alloc::vec![
            (BigInt::from(1), BigInt::from(3)),
            (BigInt::from(-7), BigInt::from(2)),
            (BigInt::from(0), BigInt::from(5)),
            // Ties: 2^53 + 1 is halfway between two floats
            ((&one << 53u32) + 1, one.clone()),
            ((&one << 53u32) + 3, one.clone()),
            // Subnormals and their ties, and past the smallest
            (one.clone(), &one << 1074u32),
            (BigInt::from(3), &one << 1075u32),
            (one.clone(), &one << 1075u32),
            (one.clone(), (&one << 1075u32) - 1),
            (BigInt::from(5), &one << 1076u32),
            (one.clone(), &one << 1100u32),
            // Past the largest
            (&one << 1024u32, one.clone()),
            ((&one << 1024u32) - (&one << 970u32), one.clone()),
            ((&one << 1024u32) - (&one << 971u32), one.clone()),
        ];
        for (bits, seed) in [(70, 1), (2000, 2), (2000, 3), (5000, 4)] {
            let n = BigInt::from(sample(bits, seed));
            let d = BigInt::from(sample(bits / 2 + 17, seed + 9) | BigUint::one());
            cases.push((n.clone(), d.clone()));
            cases.push((d, n));
        }
        for (n, d) in cases {
            let expected = BigRational::new(n.clone(), d.clone()).to_f64().unwrap();
            assert_eq!(
                ratio_to_f64(&n, &d).to_bits(),
                expected.to_bits(),
                "{n} / {d}"
            );
        }
    }

    #[test]
    fn reciprocals() {
        for bits in [4097, 5000, 10_000, 65_536, 100_001] {
            for seed in 0..4 {
                let d = sample(bits, seed) | (BigUint::one() << (bits - 1));
                let expected = (BigUint::one() << (2 * d.bits())) / &d;
                assert_eq!(reciprocal(&d), expected, "{bits} bits");
            }
        }
    }
}
