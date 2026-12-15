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

pub(super) fn translate(op: &str, args: &str) -> Result<Option<String>, &'static str> {
    if op.eq_ignore_ascii_case("storem3") && raw_mask(args) {
        return Ok(Some(format!("MOT_MASK3 {args}")));
    }
    let Some(immediate) = args.strip_prefix('#') else {
        return Ok(None);
    };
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
