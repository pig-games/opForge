// SPDX-License-Identifier: GPL-3.0-or-later
//! Verify implicit and explicit helper signatures before any source expansion.
use super::{mot::unsigned, mot_structure::ident};
use opcore::macro_processor::SourceStatement;

const fn alias(statement: &'static str, spelling: &'static str) -> registry::registry::SyntaxAlias {
    registry::registry::SyntaxAlias {
        syntax: types::source_map::SourceSyntax::Mot,
        module: super::module::COMPAT.module,
        statement,
        spelling,
    }
}

// These change instruction sizes. Their narrower signatures and normal
// operand checks still apply after the build explicitly selects a spelling.
pub(super) const VASM_SPEED: &[registry::registry::SyntaxAlias] = &[
    alias("SHORT_BEQ", "BEQ"),
    alias("SHORT_BCS", "BCS"),
    alias("RESTORE_A", "MOVEM.L"),
    alias("WORD_FMUL", "FMUL.S"),
];

const FIELDS: &[&str] = &[
    "aptr", "label", "byte", "ubyte", "word", "uword", "long", "ulong", "eitem",
];

pub(super) fn field_op(op: &str) -> bool {
    FIELDS.contains(&op) || matches!(op, "structure" | "struct" | "bitdef" | "enum")
}

// Only shorten exact, nonnegative decimal integers that fit a signed
// Motorola word. Other immediates still use the ordinary .S selector.
pub(super) fn word_fmul(args: &str) -> bool {
    let Some((number, register)) = args.strip_prefix('#').and_then(|s| s.split_once(',')) else {
        return false;
    };
    number.bytes().all(|b| b.is_ascii_digit())
        && number.parse::<i16>().is_ok()
        && matches!(register.as_bytes(), [b'f' | b'F', b'p' | b'P', b'0'..=b'7'])
}

pub(super) fn speed_instruction(helper: &str) -> Option<&'static str> {
    Some(match helper {
        "speed_addiw" => "add.l",
        "speed_cmpiw" => "cmp.l",
        "speed_tstw" => "cmp.w",
        "speed_moveq" => "move.l",
        "speed_addb" => "add.b",
        "speed_addw" => "add.w",
        "speed_addl" => "add.l",
        "speed_subb" => "sub.b",
        "speed_subw" => "sub.w",
        "speed_subl" => "sub.l",
        _ => return None,
    })
}

pub(super) fn validate(
    declared: &str,
    visible: &str,
    args: &str,
    call: &SourceStatement<'_>,
) -> Option<Result<(), &'static str>> {
    if let Some(op) = speed_instruction(declared) {
        let valid = match (declared, args.split(',').collect::<Vec<_>>().as_slice()) {
            ("speed_tstw", [dest]) => super::mot_operands::register(dest, b'd'),
            ("speed_addiw" | "speed_cmpiw", [word, dest]) => {
                matches!(unsigned(word), Some(0..=65535))
                    && super::mot_operands::register(dest, b'd')
            }
            ("speed_cmpiw", [word, offset, base]) => {
                matches!(unsigned(word), Some(0..=65535))
                    && matches!(unsigned(offset), Some(0..=32767))
                    && super::mot_operands::register(base, b'a')
            }
            _ => {
                let input = format!("#{args}");
                let operands = super::mot_operands::Operands::new(&input);
                super::mot_operands::speed(op, &operands).is_some_and(|body| {
                    body.split_whitespace()
                        .next()
                        .is_some_and(|name| name.eq_ignore_ascii_case(declared))
                })
            }
        };
        return Some(
            (visible == declared && call.reviewed_library && call.keyword.start != 0 && valid)
                .then_some(())
                .ok_or("Use a checked speed helper with a matching destination and immediate"),
        );
    }
    if declared != visible && field_op(visible) {
        return Some(Err("An alias cannot replace a different field operation"));
    }
    let (valid, usage) = match declared {
        "word_fmul" => (
            (visible == "fmul.s" || !super::mot_source::instruction(visible)) && word_fmul(args),
            "WORD_FMUL expects #0..32767,FP0..FP7 in decimal",
        ),
        "mot_mask3" => (
            visible == declared && super::mot_operands::raw_mask(args),
            "MOT_MASK3 requires Dn,D4..D7,(An)+",
        ),
        "short_beq" | "short_bcs" => {
            let branch = declared.strip_prefix("short_")?;
            (
                (visible == branch || !super::mot_source::instruction(visible))
                    && ident(args.strip_prefix('.').unwrap_or(args)),
                "Use a plain branch target and the matching short branch alias",
            )
        }
        // When A7 is also the destination, MOVEM updates the base
        // register differently. Apollo vasm retains the original MOVEM.
        "restore_a" => (
            (visible == "movem.l" || !super::mot_source::instruction(visible))
                && matches!(
                    args.as_bytes(),
                    [b'(', b's', b'p', b')', b'+', b',', b'a', b'0'..=b'6']
                ),
            "RESTORE_A expects (sp)+,a0 through (sp)+,a6",
        ),
        op if field_op(op) => {
            let field = |s: &str| {
                ident(s) && !s.eq_ignore_ascii_case("SOFFSET") && !s.eq_ignore_ascii_case("EOFFSET")
            };
            let parts: Vec<_> = args.split(',').collect();
            let valid = match (declared, parts.as_slice()) {
                ("structure" | "struct", [name, size]) => {
                    field(name) && (unsigned(size).is_some() || field(size))
                }
                ("enum", [base]) => base.is_empty() || unsigned(base).is_some(),
                (op, [name]) if FIELDS.contains(&op) => field(name),
                ("bitdef", [base, name, bit]) => {
                    ident(base) && ident(name) && matches!(unsigned(bit), Some(0..=31))
                }
                _ => false,
            };
            (valid && !call.labelled && !super::mot_source::instruction(visible),
             "Use unlabelled field helpers with plain names, literal or symbolic offsets and bit numbers 0..31")
        }
        _ => return None,
    };
    Some(if !call.reviewed_library {
        Err("Use the supplied compat.mot statement definition")
    } else if valid && call.keyword.start != 0 {
        Ok(())
    } else {
        Err(usage)
    })
}
