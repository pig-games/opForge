// SPDX-License-Identifier: GPL-3.0-or-later
use crate::macro_lexical::*;
use crate::tokenizer::{Token, TokenKind, Tokenizer};

fn input(source: &str) -> (Vec<Token>, SpellingExtent) {
    let mut tokenizer = Tokenizer::new(source, 1);
    let mut rows = Vec::new();
    loop {
        let row = tokenizer.next_token().unwrap();
        if row.kind == TokenKind::End {
            let len = (row.span.col_start - 1) as u32;
            rows.push(row);
            return (rows, SpellingExtent { start: 0, len });
        }
        rows.push(row);
    }
}
fn policy(header: bool) -> DescriptorPolicy {
    DescriptorPolicy {
        envelope_mode: if header { 2 } else { 1 },
        envelope_flags: if header { 11 } else { 15 },
        split_policy: 1,
        separator: b',',
        formal_policy: header.then_some(1),
    }
}
fn run(source: &str, header: bool) -> Result<Vec<Descriptor>, DescriptorError> {
    let (tokens, extent) = input(source);
    describe(
        &tokens,
        extent,
        if header {
            SelectedRole::Macro
        } else {
            SelectedRole::Call
        },
        policy(header),
        64,
        10000,
    )
}
#[test]
fn selected_spelling_and_opaque_string_boundaries() {
    let source = ".m  a , [1,2], \"x,y\"  ;ignored";
    let rows = run(source, false).unwrap();
    let copied = |r: &Descriptor| &source[r.source_start as usize..r.source_end as usize];
    assert_eq!(copied(&rows[0]), "a , [1,2], \"x,y\"  ");
    assert_eq!(rows[0].aux[1], 3);
    assert_eq!(copied(&rows[3]), "\"x,y\"");
    assert_eq!(run(".m ), b", false).unwrap()[0].aux[1], 2);
    assert_eq!(run(".m AF', b", false).unwrap()[0].aux[1], 2);
}
#[test]
fn formal_rows_preserve_types_default_order_and_empty_defaults() {
    let source = ".macro m(byte p = [1,2], q= )";
    let rows = run(source, true).unwrap();
    assert_eq!(
        rows.iter().map(|r| r.kind).collect::<Vec<_>>(),
        [8, 10, 10, 11, 11]
    );
    assert_ne!(rows[1].aux[0], NONE);
    assert_eq!(rows[1].aux[1], 3);
    assert_eq!(rows[2].aux[1], 4);
    assert_eq!(
        &source[rows[3].source_start as usize..rows[3].source_end as usize],
        "[1,2]"
    );
    assert_eq!(rows[4].source_start, rows[4].source_end);
    assert!(run("m .macro(p)", true).is_err());
    assert!(run(".macro m p==1", true).is_err());
    assert!(run(".macro m p= =1", true).is_ok());
    assert!(run(".macro m AF'", true).is_err());
}
#[test]
fn numeric_extent_and_atomic_resource_failures() {
    let (mut tokens, extent) = input(".m a,b");
    let call = SelectedRole::Call;
    assert_eq!(
        describe(&tokens, extent, call, policy(false), 2, 100)
            .unwrap_err()
            .status,
        7
    );
    assert_eq!(
        describe(&tokens, extent, call, policy(false), 64, 1)
            .unwrap_err()
            .status,
        12
    );
    assert_eq!(
        describe(
            &tokens,
            extent,
            SelectedRole::Segment,
            policy(false),
            64,
            100
        )
        .unwrap_err()
        .status,
        6
    );
    tokens[1].span.col_start = 0;
    assert_eq!(
        describe(&tokens, extent, call, policy(false), 64, 100)
            .unwrap_err()
            .status,
        5
    );
    assert_eq!(
        describe(
            &[],
            SpellingExtent {
                start: u32::MAX,
                len: 1
            },
            call,
            policy(false),
            64,
            100
        )
        .unwrap_err()
        .status,
        5
    );
    for source in [".m,", ".m a,,b", ".m(a) extra", ".m(a", ". m"] {
        assert!(run(source, false).is_err(), "{source}");
    }
}
