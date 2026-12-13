// SPDX-License-Identifier: GPL-3.0-or-later

use super::*;
use crate::packed_statement_vm::{compile, prepare_tokens};
use opcore::tokenizer::{Token, TokenKind, Tokenizer};
fn span() -> Span {
    Span {
        line: 1,
        col_start: 1,
        col_end: 1,
    }
}
fn policy() -> Policy {
    Policy::decode(&[0xa9, 7, b'A', b'Z', b'a', b'z', b'0', b'9'], span()).unwrap()
}
#[test]
fn current_match_program_requires_complete_invocation_policy() {
    let program = package::statement_program::match_program();
    let policy =
        3 + package::statement_program::TYPE_ROW_BYTES * package::statement_program::TYPE_COUNT;
    assert_eq!(program.len(), policy + 10);
    decode_program(&program, span()).unwrap();
    let mut superseded = program.clone();
    superseded.drain(policy..policy + 8);
    assert!(decode_program(&superseded, span()).is_err());
    for index in [0, 1, 2, 4, 6, 8, 9] {
        let offset = policy + index;
        let mut malformed = program.clone();
        malformed[offset] = 255;
        assert!(
            decode_program(&malformed, span()).is_err(),
            "offset {offset}"
        );
    }
}
fn tokens(source: &str) -> Vec<Token> {
    let mut lexer = Tokenizer::new(source, 1);
    let mut out = Vec::new();
    loop {
        let token = lexer.next_token().unwrap();
        if matches!(token.kind, TokenKind::End) {
            return out;
        }
        out.push(token);
    }
}
fn plan(signature: &str) -> Plan {
    compile(
        &package::statement_program::compile_program(),
        &tokens(signature),
        span(),
    )
    .unwrap()
}
#[test]
fn numeric_route_preserves_column_one_label_and_longest_prefix() {
    for (source, label, head) in [
        (" nXmore 7", NONE, 0),
        ("label nXmore 7", 0, 1),
        ("label: nXmore 7", 0, 2),
    ] {
        let (views, arena) = prepare_tokens(&tokens(source));
        let mut route = extract_head(&policy(), &views, &arena, span())
            .unwrap()
            .unwrap();
        assert_eq!(route.prefix_bytes, 0);
        let view = views[route.head_token as usize];
        let head_bytes = text(&arena, view.literal_offset, view.literal_bytes, span()).unwrap();
        for key in [b"N".as_slice(), b"NX"] {
            if prefix_match(&policy(), head_bytes, key, span()).unwrap() {
                route.prefix_bytes = route.prefix_bytes.max(key.len() as u32);
            }
        }
        assert_eq!(
            route,
            Route {
                label_token: label,
                head_token: head,
                prefix_bytes: 2
            }
        );
    }
    for source in ["N", " .N 7", "label : N 7"] {
        let (views, arena) = prepare_tokens(&tokens(source));
        assert!(extract_head(&policy(), &views, &arena, span())
            .unwrap()
            .is_none());
    }
    assert!(!prefix_match(&policy(), b"Unknown", b"N", span()).unwrap());
    assert!(prefix_match(&policy(), b"N", b"", span()).is_err());
}
#[test]
fn normal_match_precedes_fallback_and_ambiguity_is_terminal() {
    let plans = [plan("byte:x"), plan("char:x[{byte:y}]")];
    let (views, arena) = prepare_tokens(&tokens("d0"));
    let program = package::statement_program::match_program();
    let pass = |views: &[_], ids: &[usize]| {
        let mut accumulator = Accumulator::new(&program, views, &arena, span())?;
        for &id in ids {
            accumulator.offer(&plans[id], id as u32, id as u32 + 100)?;
        }
        accumulator.finish()
    };
    // Caller terminates on this normal match, before allocating fallback views.
    let selected = pass(&views, &[0, 1]).unwrap().unwrap();
    assert_eq!(selected.plan_id, 0);
    assert!(!selected.used_fallback);
    assert!(pass(&views, &[1]).unwrap().is_none());
    let fallback = fallback_views(&policy(), &views, &arena, span()).unwrap();
    assert_eq!(pass(&fallback, &[1]).unwrap().unwrap().plan_id, 1);
    assert_eq!(fallback.len(), 2);
    assert_eq!(fallback[0].col_end, fallback[1].col_start);
    assert_eq!(fallback[1].numeric_value, 0);
    assert_eq!(
        pass(&views, &[0, 0]).unwrap_err().message,
        "Ambiguous statement signature"
    );
}
#[test]
fn fallback_preserves_register_kind_spelling_and_numeric_overflow() {
    let mut input = tokens("D18446744073709551616");
    let TokenKind::Identifier(name) = input[0].kind.clone() else {
        panic!()
    };
    input[0].kind = TokenKind::Register(name);
    let (views, arena) = prepare_tokens(&input);
    let fallback = fallback_views(&policy(), &views, &arena, span()).unwrap();
    assert_eq!(fallback[0].kind, 1);
    assert_eq!(&arena[..1], b"D");
    assert_eq!(fallback[1].kind, 2);
    assert_eq!(fallback[1].numeric_status, 0);
    assert_eq!(fallback[1].numeric_value, 0);
}

#[test]
fn later_specific_match_clears_pending_tie() {
    let program = package::statement_program::match_program();
    let (views, arena) = prepare_tokens(&tokens("7"));
    let mut accumulator = Accumulator::new(&program, &views, &arena, span()).unwrap();
    accumulator.offer(&plan("byte:x"), 10, 100).unwrap();
    accumulator.offer(&plan("byte:y"), 20, 200).unwrap();
    accumulator.offer(&plan("\"7\""), 30, 300).unwrap();
    let selected = accumulator.finish().unwrap().unwrap();
    assert_eq!((selected.plan_id, selected.template_id), (30, 300));
    assert!(selected.captures.is_empty());
}
#[test]
fn semantic_validation_applies_only_to_offered_plans() {
    use types::packed_statement::{HEADER_BYTES, KIND};
    let program = package::statement_program::match_program();
    let (views, arena) = prepare_tokens(&tokens("7"));
    let good = plan("byte:x");
    let mut bytes = good.0.to_vec();
    bytes[HEADER_BYTES + KIND] = 255;
    let malformed = Plan(bytes.into());
    let definitions = [(b"N".as_slice(), &good), (b"NX".as_slice(), &malformed)];
    let select = |head: &[u8]| {
        let mut accumulator = Accumulator::new(&program, &views, &arena, span())?;
        let mut longest = 0;
        for (key, _) in &definitions {
            if prefix_match(&policy(), head, key, span())? {
                longest = longest.max(key.len());
            }
        }
        for (id, (key, plan)) in definitions.iter().enumerate() {
            if key.len() == longest && prefix_match(&policy(), head, key, span())? {
                accumulator.offer(plan, id as u32, id as u32)?;
            }
        }
        accumulator.finish()
    };
    assert_eq!(select(b"N").unwrap().unwrap().plan_id, 0);
    assert_eq!(
        select(b"NX").unwrap_err().message,
        "Invalid statement signature plan"
    );
}
#[test]
fn normal_match_does_not_require_valid_fallback_columns() {
    let program = package::statement_program::match_program();
    let (mut views, arena) = prepare_tokens(&tokens("d0"));
    views[0].col_start = u32::MAX;
    views[0].col_end = u32::MAX;
    let mut accumulator = Accumulator::new(&program, &views, &arena, span()).unwrap();
    accumulator.offer(&plan("byte:x"), 10, 100).unwrap();
    assert!(accumulator.finish().unwrap().is_some());
    // Preparing fallback eagerly would fail even though the normal pass won.
    assert_eq!(
        fallback_views(&policy(), &views, &arena, span())
            .unwrap_err()
            .message,
        "Invalid statement invocation columns"
    );
}
