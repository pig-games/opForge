// SPDX-License-Identifier: GPL-3.0-or-later
//! Opt-in source spellings for address-dependent speed choices.
use super::table::{parse_mnemonic, MnemonicKind};

pub(super) fn translate(op: &str, args: &str) -> Option<String> {
    let parsed = parse_mnemonic(op)?;
    if matches!(parsed.kind, MnemonicKind::Lea) && !op.contains('.') {
        return pc_operand("LEA.AUTO", args);
    }
    if !matches!(
        parsed.kind,
        MnemonicKind::Bra | MnemonicKind::Bsr | MnemonicKind::Bcc(_)
    ) {
        return None;
    }
    if let Some((base, suffix)) = op.rsplit_once('.') {
        (suffix.eq_ignore_ascii_case("b") || suffix.eq_ignore_ascii_case("s"))
            .then(|| format!("{base}.AUTOSHORT {args}"))
    } else {
        Some(format!("{op}.AUTO {args}"))
    }
}

pub(super) fn pc_source(op: &str, args: &str) -> Option<String> {
    let key = types::hierarchy::lowercase_key(op);
    let (base, width) = key.split_once('.')?;
    if !matches!(width, "b" | "w" | "l")
        || !matches!(
            base,
            "move" | "movea" | "tst" | "clr" | "not" | "and" | "add" | "sub" | "cmp" | "muls"
        )
    {
        return None;
    }
    pc_operand(format_args!("{base}.autopc{width}"), args)
}

fn pc_operand(op: impl std::fmt::Display, args: &str) -> Option<String> {
    let (source, tail) = args.split_at(args.find(',').unwrap_or(args.len()));
    let (base, offset) = source
        .trim()
        .split_once('+')
        .map_or((source.trim(), None), |(base, offset)| (base, Some(offset)));
    if !super::mot_structure::ident(base) || super::is_register(base) {
        return None;
    }
    // Preserve the label for section provenance and fold only a checked
    // scalar addend. Never treat an indexed EA as an absolute expression.
    if let Some(offset) = offset {
        let value = super::mot_operands::constant_expression(offset)?;
        return (0..=i32::MAX as i64)
            .contains(&value)
            .then(|| format!("{op} {base}+{value}{tail}"));
    }
    Some(format!("{op} {args}"))
}
