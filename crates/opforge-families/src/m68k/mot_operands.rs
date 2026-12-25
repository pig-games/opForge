// SPDX-License-Identifier: GPL-3.0-or-later
//! Normalize complete Motorola operands. Instruction availability, register
//! classes, addressing limits and encoding stay with the active CPU package.

use std::borrow::Cow;
use types::hierarchy::lowercase_key;

// Speed choices and normalization inspect the same fields. Only a rewritten
// operand needs independent storage.
pub(super) struct Operands<'a> {
    pub(super) text: &'a str,
    pub(super) fields: Vec<Cow<'a, str>>,
}

impl<'a> Operands<'a> {
    pub(super) fn new(text: &'a str) -> Self {
        let fields = opcore::macro_processor::macro_arguments(text)
            .map(Cow::Borrowed)
            .collect();
        Self { text, fields }
    }
}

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

pub(super) fn translate(op: &str, operands: Operands<'_>) -> Result<Option<String>, &'static str> {
    let args = operands.text;
    if op.eq_ignore_ascii_case("move.l") || op.eq_ignore_ascii_case("movea.l") {
        if let Some(indexed) = scaled_move(args) {
            return Ok(Some(format!("{op} {indexed}")));
        }
    }
    if let Some(row) = classic(op, args, operands.fields)? {
        return Ok(Some(row));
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

pub(super) fn register(text: &str, kind: u8) -> bool {
    matches!(text.as_bytes(), [prefix, b'0'..=b'7'] if prefix.to_ascii_lowercase() == kind)
        || (kind == b'a' && text.eq_ignore_ascii_case("sp"))
}

fn signed_literal(text: &str) -> Option<i64> {
    text.strip_prefix('-')
        .and_then(super::mot::unsigned)
        .map(|n| -i64::from(n))
        .or_else(|| super::mot::unsigned(text).map(i64::from))
}

/// The preset chooses a checked library statement; the ordinary encoder still
/// validates the generated instruction. Numeric choices use only source-local
/// constant expressions.
pub(super) fn speed(op: &str, operands: &Operands<'_>) -> Option<String> {
    let args = operands.text;
    if op.eq_ignore_ascii_case("clr.l") && register(args, b'd') {
        return Some(format!("SPEED_MOVEQ 0,{args}"));
    }
    let [source, dest] = operands.fields.as_slice() else {
        return None;
    };
    let op = lowercase_key(op);
    if op == "lea" && register(dest, b'a') {
        let (offset, base) = source.split_once('(')?;
        if base.strip_suffix(')')?.eq_ignore_ascii_case(dest) {
            let n = signed_literal(offset)?;
            if (-8..=-1).contains(&n) {
                return Some(format!("SPEED_SUBL {},{dest}", -n));
            }
            if (1..=8).contains(&n) {
                return Some(format!("SPEED_ADDL {n},{dest}"));
            }
        }
        return None;
    }
    let value = constant_expression(source.strip_prefix('#')?)?;
    if op == "cmp.w" && value == 0 && register(dest, b'd') {
        return Some(format!("SPEED_TSTW {dest}"));
    }
    if i16::try_from(value).is_ok() {
        let pattern = value as u16;
        if op == "add.l" && register(dest, b'd') && !(1..=8).contains(&value) {
            return Some(format!("SPEED_ADDIW {pattern},{dest}"));
        }
        if op == "cmp.l" && value != 0 {
            if register(dest, b'd') {
                return Some(format!("SPEED_CMPIW {pattern},{dest}"));
            }
            let (disp, base) = dest.split_once('(')?;
            let base = base.strip_suffix(')')?;
            let disp = super::mot::unsigned(disp)?;
            if register(base, b'a') && disp <= 32767 {
                return Some(format!("SPEED_CMPIW {pattern},{disp},{base}"));
            }
        }
    }
    let move_value = if (0..=u32::MAX as i64).contains(&value) {
        i64::from(value as u32 as i32)
    } else {
        value
    };
    if op == "move.l" && register(dest, b'd') && (-128..=127).contains(&move_value) {
        // Unsigned spelling keeps the scalar capture out of the operand
        // parser's predecrement grammar. MOVEQ validates the wrapped i32 value.
        let captured = if move_value < 0 {
            i64::from(move_value as u32)
        } else {
            move_value
        };
        return Some(format!("SPEED_MOVEQ {captured},{dest}"));
    }
    let (base, size) = op.split_once('.').unwrap_or((&op, "w"));
    if matches!(base, "add" | "sub")
        && matches!(size, "b" | "w" | "l")
        && (1..=8).contains(&value)
        && (register(dest, b'd') || register(dest, b'a') && size != "b" || memory_destination(dest))
    {
        // The shared scalar capture grammar cannot represent d16(An).
        // Its canonical quick instruction still goes through CPU EA checks.
        if dest
            .split_once('(')
            .is_some_and(|(prefix, _)| !prefix.is_empty() && prefix != "-")
        {
            return Some(format!("{base}q.{size} #{value},{dest}"));
        }
        return Some(format!(
            "SPEED_{}{} {value},{dest}",
            base.to_ascii_uppercase(),
            size.to_ascii_uppercase()
        ));
    }
    None
}

fn classic(
    op: &str,
    args: &str,
    mut operands: Vec<Cow<'_, str>>,
) -> Result<Option<String>, &'static str> {
    let key = lowercase_key(op);
    let (base, suffix) = key.split_once('.').unwrap_or((&key, ""));
    if !matches!(
        base,
        "move"
            | "movea"
            | "moveq"
            | "add"
            | "adda"
            | "addi"
            | "addq"
            | "sub"
            | "suba"
            | "subi"
            | "subq"
            | "cmp"
            | "cmpa"
            | "cmpi"
            | "clr"
            | "tst"
            | "lsr"
            | "lsl"
            | "asr"
            | "asl"
            | "and"
            | "andi"
            | "or"
            | "ori"
            | "eor"
            | "eori"
            | "btst"
            | "bset"
            | "bclr"
            | "lea"
            | "jsr"
            | "jmp"
    ) {
        return Ok(None);
    }
    let mut mnemonic = Cow::Borrowed(key.as_ref());
    if suffix.is_empty()
        && !matches!(
            base,
            "moveq" | "btst" | "bset" | "bclr" | "lea" | "jsr" | "jmp"
        )
    {
        mnemonic.to_mut().push_str(".w");
    }
    if base == "moveq" && suffix == "l" {
        mnemonic = Cow::Borrowed("moveq");
    }
    // Preserve the established diagnostic for whitespace in literal absolute
    // immediate forms rather than changing a previously rejected signature.
    if args.starts_with('#') && args.contains(", $") {
        return Ok(None);
    }
    if operands.len() == 2 {
        let dest = operands[1].trim();
        let size = mnemonic.rsplit_once('.').map(|(_, s)| s).unwrap_or("w");
        if matches!(base, "add" | "sub" | "cmp" | "move") && register(dest, b'a') {
            mnemonic = format!("{base}a.{size}").into();
        } else if operands[0].starts_with('#')
            && (base == "eor"
                || !register(dest, b'd') && matches!(base, "add" | "sub" | "cmp" | "and" | "or"))
        {
            mnemonic = format!("{base}i.{size}").into();
        }
        let character = operands[0].strip_prefix('#').and_then(|text| {
            let quote = text.chars().next()?;
            matches!(quote, '\'' | '"')
                .then(|| text.strip_prefix(quote)?.strip_suffix(quote))
                .flatten()
        });
        if let Some(text) = character {
            if !text.is_empty() && text.len() <= 4 && text.is_ascii() {
                let value = text
                    .bytes()
                    .fold(0u32, |value, byte| value * 256 + u32::from(byte));
                operands[0] = format!("#${value:x}").into();
            }
        }
    }
    for operand in &mut operands {
        if let Some(folded) = numeric_groups(operand) {
            *operand = folded.into();
        }
        if let Some(bits) = operand.strip_prefix("#%") {
            if !bits.is_empty()
                && bits.len() <= 32
                && bits.bytes().all(|bit| matches!(bit, b'0' | b'1'))
            {
                *operand = format!("#${:x}", u32::from_str_radix(bits, 2).unwrap()).into();
            }
        }
        if let Some(normalized) = index_operand(operand) {
            *operand = normalized.into();
        } else if let Some(value) = constant_expression(operand) {
            if !(-2147483648..=4294967295).contains(&value) {
                return Err("Absolute address exceeds 32 bits");
            }
            let address = value as u32;
            let width = if address == (address as i16 as i32 as u32) {
                'w'
            } else {
                'l'
            };
            *operand = format!("${address:x}.{width}").into();
        }
    }
    if mnemonic == key
        && operands
            .iter()
            .all(|operand| matches!(operand, Cow::Borrowed(_)))
    {
        return Ok(None);
    }
    let normalized = operands.join(",");
    if mnemonic != key || normalized != args {
        Ok(Some(format!("{mnemonic} {normalized}")))
    } else {
        Ok(None)
    }
}

fn index_operand(operand: &str) -> Option<String> {
    let (displacement, tuple) = operand.split_once('(')?;
    let tuple = tuple.strip_suffix(')')?;
    let mut items = tuple.split(',').map(str::trim);
    let first = items.next()?;
    let second = items.next()?;
    let (disp, base, index) = match items.next() {
        None => (
            if displacement.is_empty() {
                "0"
            } else {
                displacement
            },
            first,
            second,
        ),
        Some(third) if displacement.is_empty() && items.next().is_none() => (first, second, third),
        _ => return None,
    };
    if !register(base, b'a') && !base.eq_ignore_ascii_case("pc") {
        return None;
    }
    let (reg, scale) = index.split_once('*').unwrap_or((index, "1"));
    if !matches!(scale, "1" | "2" | "4" | "8") {
        return None;
    }
    let (reg, width) = reg.split_once('.').unwrap_or((reg, "w"));
    if (!register(reg, b'd') && !register(reg, b'a'))
        || !matches!(lowercase_key(width).as_ref(), "w" | "l")
    {
        return None;
    }
    let scale = if scale == "1" {
        String::new()
    } else {
        format!("*{scale}")
    };
    Some(format!("({disp},{base},{reg}.{width}{scale})"))
}

fn memory_destination(text: &str) -> bool {
    if signed_literal(text).is_some()
        || super::mot_structure::ident(text) && !crate::m68k::is_register(text)
    {
        return true;
    }
    let indirect = text.strip_prefix('-').unwrap_or(text);
    let indirect = indirect.strip_suffix('+').unwrap_or(indirect);
    if let Some(base) = indirect.strip_prefix('(').and_then(|s| s.strip_suffix(')')) {
        if register(base, b'a') {
            return true;
        }
    }
    if let Some((_, base)) = text
        .split_once('(')
        .and_then(|(disp, tail)| tail.strip_suffix(')').map(|base| (disp, base)))
    {
        if register(base, b'a') {
            return true;
        }
    }
    index_operand(text).is_some() && !text.to_ascii_lowercase().contains("pc")
}

// Evaluate only source-local integer arithmetic. Symbol values and position
// dependence belong to instruction selection, never to the syntax adapter.
pub(super) fn constant_expression(text: &str) -> Option<i64> {
    use opcore::parser::{BinaryOp, Expr, UnaryOp};
    fn value(expr: &Expr) -> Option<i64> {
        match expr {
            Expr::Number(text, _) => signed_literal(text),
            Expr::Indirect(inner, _) => value(inner),
            Expr::Unary { op, expr, .. } => match op {
                UnaryOp::Plus => value(expr),
                UnaryOp::Minus => value(expr)?.checked_neg(),
                _ => None,
            },
            Expr::Binary {
                op, left, right, ..
            } => {
                let a = value(left)?;
                let b = value(right)?;
                match op {
                    BinaryOp::Add => a.checked_add(b),
                    BinaryOp::Subtract => a.checked_sub(b),
                    BinaryOp::Multiply => a.checked_mul(b),
                    BinaryOp::Divide => a.checked_div(b),
                    _ => None,
                }
            }
            _ => None,
        }
    }
    // A numeric expression needs a decimal or hex literal after any
    // opening parentheses and unary signs. Registers, symbols and immediate
    // markers cannot produce a value here. Parse every candidate as usual.
    let first = text.trim_start_matches([' ', '\t', '(', '+', '-']);
    if !matches!(first.as_bytes().first(), Some(b'0'..=b'9' | b'$')) {
        return None;
    }
    let tokens = opcore::services::tokenize_line(text, 1).ok()?;
    value(&opcore::services::parse_expression(tokens).ok()?)
}

// Motorola uses parentheses for both arithmetic grouping and effective
// addresses. Fold only wholly numeric groups before the EA parser sees them.
fn numeric_groups(text: &str) -> Option<String> {
    if !text.contains('(') || text.contains(['\'', '"']) {
        return None;
    }
    let mut result = Cow::Borrowed(text);
    let mut openings = Vec::new();
    loop {
        openings.clear();
        let mut replacement = None;
        for (i, byte) in result.bytes().enumerate() {
            if byte == b'(' {
                openings.push(i);
            }
            if byte == b')' {
                let start = openings.pop()?;
                // A displacement and an address tuple are distinct tokens.
                // Never concatenate digits around an invalid group.
                if (start > 0 && !result[..start].ends_with(['#', '+', '-', '*', '/', '(']))
                    || (i + 1 < result.len()
                        && !result[i + 1..].starts_with(['+', '-', '*', '/', ')']))
                {
                    continue;
                }
                if let Some(value) = constant_expression(&result[start + 1..i]) {
                    replacement = Some((start..i + 1, value.to_string()));
                    break;
                }
            }
        }
        let Some((range, value)) = replacement else {
            break;
        };
        result.to_mut().replace_range(range, &value);
    }
    match result {
        Cow::Borrowed(_) => None,
        Cow::Owned(text) => Some(text),
    }
}

#[cfg(test)]
mod tests {
    use super::{constant_expression, index_operand, numeric_groups};

    #[test]
    fn numeric_candidates_retain_checked_arithmetic_and_address_boundaries() {
        assert_eq!(constant_expression("\t- (+$1f * (7-2))"), Some(-155));
        assert_eq!(constant_expression(" + 3 ; A0"), Some(3));
        assert_eq!(constant_expression("($ffffffff * $ffffffff)"), None);
        for term in ["#1", "(a0)", "-(sp)", "4(a0)", "foo + 1", "%101", "1/0"] {
            assert_eq!(constant_expression(term), None, "{term}");
        }
        assert_eq!(numeric_groups("#((2+3)*4)").as_deref(), Some("#20"));
        assert_eq!(numeric_groups("4(a0,d0.w)"), None);
        assert_eq!(numeric_groups("1(2+3)"), None);
        assert_eq!(index_operand("4(a0,d0)").as_deref(), Some("(4,a0,d0.w)"));
        assert_eq!(index_operand("(4,a0,d0)").as_deref(), Some("(4,a0,d0.w)"));
        assert_eq!(index_operand("4(4,a0,d0)"), None);
        assert_eq!(index_operand("(4,a0,d0,)"), None);
    }
}
