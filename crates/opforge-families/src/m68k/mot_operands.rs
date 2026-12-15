// SPDX-License-Identifier: GPL-3.0-or-later
//! Normalize complete Motorola operands. Instruction availability, register
//! classes, addressing limits and encoding stay with the active CPU package.

// Only the noncanonical register spelling needs the compatibility helper.
// Leave all other operands on the CPU path, including invalid immediates.
pub(super) fn raw_mask(args: &str) -> bool {
    matches!(
        args.as_bytes(),
        [
            b'd' | b'D',
            b'0'..=b'7',
            b',',
            b'd' | b'D',
            b'4'..=b'7',
            b',',
            b'(',
            b'a' | b'A',
            b'0'..=b'7',
            b')',
            b'+'
        ]
    )
}

// Motorola omits the word qualifier for a scaled data index. Only consume
// a trailing empty comment after a complete address and destination.
fn scaled_move(args: &str) -> Option<String> {
    let code = args
        .strip_suffix('*')
        .filter(|s| s.ends_with([' ', '\t']))
        .map(str::trim_end)
        .unwrap_or(args);
    match code.as_bytes() {
        [b'(', b'a' | b'A', b'0'..=b'7', b',', b'd' | b'D', b'0'..=b'7', b'*', b'1' | b'2' | b'4' | b'8', b')', b',', b'a' | b'A', b'0'..=b'7'] => {
            Some(format!("{}.w{}", &code[..6], &code[6..]))
        }
        _ => None,
    }
}

// Parse a bounded decimal and optional integer multiplier as an exact
// rational. Round once, after multiplication. These bounds keep even the
// doubled remainder in 32 bits and exclude subnormals and overflow.
fn decimal_single(text: &str) -> Option<u32> {
    fn number(text: &str) -> Option<u32> {
        if text.len() > 9 || !text.bytes().all(|c| c.is_ascii_digit()) {
            return None;
        }
        text.parse().ok()
    }
    let sign = if text.starts_with('-') { 1 << 31 } else { 0 };
    let text = text.strip_prefix('-').unwrap_or(text);
    let (value, factor) = text.split_once('*').unwrap_or((text, "1"));
    let (whole, fraction) = value.split_once('.')?;
    if whole.is_empty() || fraction.is_empty() || whole.len() + fraction.len() > 9 {
        return None;
    }
    let mut d = 10u32.pow(fraction.len() as u32);
    let mut n = (number(whole)? * d + number(fraction)?).checked_mul(number(factor)?)?;
    if n > 999_999_999 {
        return None;
    }
    if n == 0 {
        return Some(sign);
    }
    let mut exponent = 126;
    while n < d {
        n *= 2;
        exponent -= 1;
    }
    while n >= d * 2 {
        d *= 2;
        exponent += 1;
    }
    let mut bits = 0;
    for _ in 0..24 {
        bits *= 2;
        if n >= d {
            n -= d;
            bits += 1;
        }
        n *= 2;
    }
    if n > d || (n == d && bits & 1 != 0) {
        bits += 1;
    }
    // Addition absorbs the implicit bit and any rounding carry.
    Some(sign | ((exponent << 23) + bits))
}

pub(super) fn translate(op: &str, args: &str) -> Result<Option<String>, &'static str> {
    if op.eq_ignore_ascii_case("move.l") || op.eq_ignore_ascii_case("movea.l") {
        if let Some(indexed) = scaled_move(args) {
            return Ok(Some(format!("{op} {indexed}")));
        }
    }
    if op.eq_ignore_ascii_case("storem3") && raw_mask(args) {
        return Ok(Some(format!("MOT_MASK3 {args}")));
    }
    let Some(immediate) = args.strip_prefix('#') else {
        return Ok(None);
    };
    if ["fmove.s", "fmul.s", "fsub.s"]
        .iter()
        .any(|name| op.eq_ignore_ascii_case(name))
    {
        if let Some((value, dest)) = immediate.split_once(',') {
            if value.split_once('.').is_some_and(|(whole, frac)| {
                whole
                    .trim_start_matches('-')
                    .bytes()
                    .all(|b| b.is_ascii_digit())
                    && frac.starts_with(|c: char| c.is_ascii_digit())
            }) {
                let bits = decimal_single(value).ok_or("Expected [-]digits.digits[*unsigned] with at most nine digits in the mantissa, multiplier and scaled numerator")?;
                return Ok(Some(format!("{op} #${bits:08x}.bits,{dest}")));
            }
        }
    }
    if op.eq_ignore_ascii_case("perm") && immediate.starts_with('@') {
        const ERROR: &str = "PERM expects an octal constant from @0 through @7777";
        let (digits, registers) = immediate[1..].split_once(',').ok_or(ERROR)?;
        if registers.contains(char::is_whitespace) {
            return Err("PERM octal notation requires compact operands without spaces");
        }
        if !digits.bytes().all(|b| matches!(b, b'0'..=b'7')) {
            return Err(ERROR);
        }
        let value = u16::from_str_radix(digits, 8)
            .ok()
            .filter(|&v| v <= 0xfff)
            .ok_or(ERROR)?;
        return Ok(Some(format!("{op} #${value:x},{registers}")));
    }

    // Only literal immediate -> literal absolute forms. In particular do not
    // attach a size to a symbol, an expression or an already sized operand.
    if !["btst", "move.b", "move.w", "move.l"]
        .iter()
        .any(|name| op.eq_ignore_ascii_case(name))
    {
        return Ok(None);
    }
    let Some((source, dest)) = immediate.split_once(',') else {
        return Ok(None);
    };
    let Some(hex) = dest.strip_prefix('$') else {
        return Ok(None);
    };
    if super::mot::unsigned(source).is_none()
        || hex.is_empty()
        || !hex.bytes().all(|b| b.is_ascii_hexdigit())
    {
        return Ok(None);
    }
    let address = u32::from_str_radix(hex, 16).map_err(|_| "Absolute address exceeds 32 bits")?;
    // Absolute short addressing sign-extends the low word. In particular
    // $8000 and $ffff8000 are different addresses.
    let width = if address == (address as i16 as i32 as u32) {
        'w'
    } else {
        'l'
    };
    Ok(Some(format!("{op} {args}.{width}")))
}
