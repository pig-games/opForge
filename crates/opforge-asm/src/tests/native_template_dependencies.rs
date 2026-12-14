// SPDX-License-Identifier: GPL-3.0-or-later
//! Exported templates keep private dependencies without exposing them via .use.
use super::native_source_cases::{self, Case};

fn cases() -> Vec<Case> {
    let provider = ".module parts\n.cpu 68020
.priv
EmitByte .macro value
    .byte .value
.endmacro
NextPart .segment
    .EmitByte $23
opened := 1
.endsegment
.statement INNER
    .NextPart
.endstatement
.pub
.statement SELECTPART
    .NextPart
.endstatement
Outer .macro
    .EmitByte $34
.endmacro
Nested .segment
    INNER
.endsegment
.endmodule\n";
    let inputs = [
        ("statement", "SELECTPART", "NextPart .segment\n .byte $ff\n.endsegment\nopened := 0\n SELECTPART\n .byte opened\n .NextPart", Some(vec![0x23, 1, 0xff])),
        ("alias", "Outer as chosen", "EmitByte .macro\n .byte $ff\n.endmacro\n .chosen\n .EmitByte", Some(vec![0x34, 0xff])),
        ("nested", "*", ".statement INNER\n .byte $ff\n.endstatement\nopened := 0\n .Nested\n INNER\n .byte opened", Some(vec![0x23, 0xff, 1])),
        ("qualified", "", " .parts.Outer", Some(vec![0x34])),
        ("hidden-qualified", "", " .parts.Outer\n .parts.EmitByte 1", None),
        ("hidden", "*", " .Outer\n .EmitByte 4", None),
        ("hidden-statement", "*", " INNER", None),
    ];
    inputs
        .into_iter()
        .map(|(name, imports, body, expected)| {
            let clause = if imports.is_empty() {
                String::new()
            } else {
                format!(" ({imports})")
            };
            let entry =
                format!(".module main\n.cpu 68020\n.use parts{clause}\n{body}\n.endmodule\n");
            Case {
                name: format!("private-{name}"),
                cpu: "68020".into(),
                files: vec![("entry.asm", entry), ("parts.i", provider.into())],
                expected,
            }
        })
        .collect()
}

#[test]
fn private_helpers_desktop() {
    for case in cases() {
        native_source_cases::checked_oracle_with_args(&case, &[]);
    }
}

#[test]
#[ignore = "requires FS-UAE"]
fn private_helpers_fs_uae() {
    let (root, image) = native_source_cases::profile_guest_image();
    native_source_cases::run_source_language_batch(&root, &image, &cases(), 32);
}
