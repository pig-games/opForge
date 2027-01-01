//! Component proof for the actual native package validator, independent of CLI loading.
use super::*;
use crate::native_runtime_package::{self as wire, inspect, DICTIONARY_CAPACITY, NAME_DOMAIN};
use std::path::PathBuf;

#[path = "binary_source_package_validation/indexed.rs"]
mod indexed;

const BRANCH_PLAN_OFFSET: usize = 204;
const BRANCH_PLAN_BYTES_OFFSET: usize = 208;

struct Scratch(PathBuf);
impl Scratch {
    fn new() -> Self {
        let path = std::env::temp_dir().join(format!(
            "opforge-package-validation-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir(&path).unwrap();
        Self(path)
    }
}
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn cpu_argument_entry(wire: &[u8]) -> usize {
    let mut entry = u32::from_be_bytes(wire[8..12].try_into().unwrap()) as usize;
    let count = u32::from_be_bytes(wire[12..16].try_into().unwrap());
    for _ in 0..count {
        if wire[entry + 5] == 32 {
            return entry;
        }
        let length = u16::from_be_bytes(wire[entry..entry + 2].try_into().unwrap()) as usize;
        entry += (6 + length).next_multiple_of(2);
    }
    panic!("package has no CPU argument facet");
}

fn fixtures() -> Vec<(&'static str, Vec<u8>, u32)> {
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline("m68030", None).unwrap();
    let valid = prepare_package(&core, &resolved).unwrap();
    let rows = u32::from_be_bytes(valid[16..20].try_into().unwrap()) as usize;
    let count = u32::from_be_bytes(valid[20..24].try_into().unwrap()) as usize;
    let detail = inspect::detail(&valid, rows).unwrap();
    assert!(count > 0);
    assert_eq!(&valid[..4], b"BS55");
    assert!(rows + count * crate::native_runtime_package::ROW <= valid.len());
    assert_eq!(&valid[detail + 24..detail + 26], &[0, 0]);
    assert_eq!((valid[rows + 3], valid[detail + 22]), (1, 0));
    let mut invalid_ds = valid.clone();
    let name_count = u16::from_be_bytes(valid[62..64].try_into().unwrap());
    invalid_ds[crate::native_runtime_package::DS_DIRECTIVE
        ..crate::native_runtime_package::DS_DIRECTIVE + 2]
        .copy_from_slice(&name_count.to_be_bytes());
    let mut invalid_error = valid.clone();
    invalid_error[crate::native_runtime_package::ERROR_DIRECTIVE
        ..crate::native_runtime_package::ERROR_DIRECTIVE + 2]
        .copy_from_slice(&name_count.to_be_bytes());
    let mut invalid_warning = valid.clone();
    invalid_warning[crate::native_runtime_package::WARNING_DIRECTIVE
        ..crate::native_runtime_package::WARNING_DIRECTIVE + 2]
        .copy_from_slice(&name_count.to_be_bytes());
    let mut reserved = valid.clone();
    reserved[detail + 25] = 1;
    let mut form = valid.clone();
    // A real wrapper code, invalid on this single-operand row.
    form[detail + 22] = 12;
    let mut cases = vec![
        ("valid-package", valid.clone(), 0),
        ("invalid-ds-directive-id", invalid_ds, 1),
        ("invalid-error-directive-id", invalid_error, 1),
        ("invalid-warning-directive-id", invalid_warning, 1),
        ("nonzero-row-reserved", reserved, 1),
        ("invalid-third-form", form, 1),
    ];
    let programs = u32::from_be_bytes(valid[32..36].try_into().unwrap()) as usize;
    let program_offset = programs + crate::native_runtime_package::PROGRAM_OFFSET;
    let program_length = programs + crate::native_runtime_package::PROGRAM_LENGTH;
    assert_ne!(u32::from_be_bytes(valid[28..32].try_into().unwrap()), 0);
    assert_ne!(u32::from_be_bytes(valid[36..40].try_into().unwrap()), 0);
    let runtime_bytes = u32::from_be_bytes(valid[72..76].try_into().unwrap());
    for (name, offset, value) in [
        ("dictionary-capacity-too-large", DICTIONARY_CAPACITY, 65536),
        (
            "dictionary-capacity-below-count",
            DICTIONARY_CAPACITY,
            u32::from_be_bytes(valid[12..16].try_into().unwrap()) - 1,
        ),
        ("register-count-too-large", 28, 65536),
        ("register-table-header-overlap", 24, 4),
        ("register-table-odd-offset", 24, 1),
        ("register-table-at-runtime-end", 24, runtime_bytes),
        ("register-table-span-overflow", 24, u32::MAX - 1),
        ("program-count-too-large", 36, 65536),
        ("program-table-header-overlap", 32, 4),
        ("program-table-odd-offset", 32, 1),
        ("program-table-at-runtime-end", 32, runtime_bytes),
        ("program-table-span-overflow", 32, u32::MAX - 1),
        ("program-body-header-overlap", program_offset, 4),
        ("program-body-odd-offset", program_offset, 1),
        ("program-body-at-runtime-end", program_offset, runtime_bytes),
        ("program-body-span-overflow", program_offset, u32::MAX - 1),
        ("program-body-empty", program_length, 0),
        ("program-body-length-overflow", program_length, u32::MAX),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    for (name, kind) in [("program-kind-zero", 0u16), ("program-kind-unknown", 8)] {
        let mut malformed = valid.clone();
        malformed[programs..programs + 2].copy_from_slice(&kind.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    let mut old_container = valid.clone();
    old_container[..4].copy_from_slice(b"BS42");
    cases.push(("obsolete-container", old_container, 1));
    let mut invalid_domain = valid.clone();
    invalid_domain[NAME_DOMAIN..NAME_DOMAIN + 8].fill(0);
    cases.push(("missing-name-domain", invalid_domain, 1));
    let entry = cpu_argument_entry(&valid);
    for (name, offset, value) in [
        ("qualified-cpu-argument", entry + 4, 1),
        ("mixed-cpu-argument-role", entry + 5, 33),
    ] {
        let mut malformed = valid.clone();
        malformed[offset] = value;
        cases.push((name, malformed, 1));
    }
    let tokenizer = u32::from_be_bytes(valid[40..44].try_into().unwrap()) as usize;
    for (name, offset, value) in [
        ("tokenizer-no-states", tokenizer + 2, 0u16),
        ("tokenizer-start-out-of-bounds", tokenizer, u16::MAX),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + 2].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    for (name, mode) in [
        ("tokenizer-case-unknown", 3u16),
        ("tokenizer-case-max", u16::MAX),
    ] {
        let mut malformed = valid.clone();
        malformed[tokenizer + crate::native_runtime_package::TOKENIZER_CASE_RULE
            ..tokenizer + crate::native_runtime_package::TOKENIZER_CASE_RULE + 2]
            .copy_from_slice(&mode.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    let states =
        u16::from_be_bytes(valid[tokenizer + 2..tokenizer + 4].try_into().unwrap()) as usize;
    let tokenizer_bytes = u32::from_be_bytes(valid[44..48].try_into().unwrap()) as usize;
    let body_bytes = tokenizer_bytes - 10 - states * 4;
    for (name, offset, value) in [
        ("tokenizer-zero-budget", tokenizer + 6, 0u32),
        ("tokenizer-negative-budget", tokenizer + 6, u32::MAX),
        (
            "tokenizer-first-state-at-end",
            tokenizer + 10,
            body_bytes as u32,
        ),
        (
            "tokenizer-last-state-past-end",
            tokenizer + 10 + (states - 1) * 4,
            u32::MAX,
        ),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    let loop_program = u32::from_be_bytes(valid[196..200].try_into().unwrap()) as usize;
    for (name, offset, program_offset, value) in [
        ("for-name-out-of-bounds", 66, loop_program + 1, name_count),
        (
            "endfor-name-out-of-bounds",
            98,
            loop_program + 5,
            name_count,
        ),
        (
            "for-endfor-identical",
            98,
            loop_program + 5,
            u16::from_be_bytes(valid[66..68].try_into().unwrap()),
        ),
    ] {
        let mut malformed = valid.clone();
        // Keep header/program agreement so rejection proves the range or
        // distinct-name invariant rather than the existing agreement check.
        malformed[offset..offset + 2].copy_from_slice(&value.to_be_bytes());
        malformed[program_offset..program_offset + 2].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    let metadata = u32::from_be_bytes(valid[136..140].try_into().unwrap()) as usize;
    for (name, offset, value) in [
        ("metadata-invalid-opcode", metadata, 255u8),
        ("metadata-nonzero-reserved", metadata + 1, 1),
        ("metadata-invalid-row-context", metadata + 8 + 2, 0),
    ] {
        let mut malformed = valid.clone();
        malformed[offset] = value;
        cases.push((name, malformed, 1));
    }
    let role_row = (0..count)
        .map(|index| rows + index * crate::native_runtime_package::ROW)
        .find(|&row| inspect::detail_word(&valid, row, 26).unwrap() != 0)
        .expect("generated package includes independent operand roles");
    let role_detail = inspect::detail(&valid, role_row).unwrap();
    let mut role_reserved = valid.clone();
    role_reserved[role_detail + 29] = 1;
    cases.push(("nonzero-role-reserved", role_reserved, 1));
    let mut role_count = valid.clone();
    role_count[role_detail + 26..role_detail + 28].copy_from_slice(&17_u16.to_be_bytes());
    cases.push(("excessive-role-count", role_count, 1));
    let mut role_absent = valid.clone();
    role_absent[role_detail + 26..role_detail + 28].fill(0);
    cases.push(("absent-role-nonzero-offset", role_absent, 1));
    for (name, offset) in [
        ("role-header-overlap", 4_u32),
        (
            "role-odd-offset",
            u32::from_be_bytes(valid[role_row + 12..role_row + 16].try_into().unwrap()) | 1,
        ),
        ("role-out-of-bounds", valid.len() as u32),
        ("role-span-overflow", u32::MAX),
    ] {
        let mut malformed = valid.clone();
        malformed[role_row + 12..role_row + 16].copy_from_slice(&offset.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    for (name, offset, value) in [
        ("expression-absent", 184, 0),
        ("expression-header-overlap", 184, 206),
        ("expression-odd-offset", 184, 209),
        ("expression-past-runtime", 184, valid.len() as u32),
        ("expression-empty", 188, 0),
        ("expression-too-large", 188, 65536),
        ("expression-span-overflow", 188, u32::MAX),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    for (name, offset, value) in [
        ("builtin-name-out-of-bounds", 192, u16::MAX),
        ("builtin-reserved", 194, 1),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + 2].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    let loop_offset = u32::from_be_bytes(valid[196..200].try_into().unwrap()) as usize;
    assert_eq!(u32::from_be_bytes(valid[200..204].try_into().unwrap()), 17);
    let mut odd = valid.clone();
    odd[loop_offset + 1..loop_offset + 18].copy_from_slice(&valid[loop_offset..loop_offset + 17]);
    odd[196..200].copy_from_slice(&((loop_offset + 1) as u32).to_be_bytes());
    cases.push(("loop-odd-offset", odd, 1));
    let branch_offset = u32::from_be_bytes(
        valid[BRANCH_PLAN_OFFSET..BRANCH_PLAN_OFFSET + 4]
            .try_into()
            .unwrap(),
    ) as usize;
    let branch_bytes = u32::from_be_bytes(
        valid[BRANCH_PLAN_BYTES_OFFSET..BRANCH_PLAN_BYTES_OFFSET + 4]
            .try_into()
            .unwrap(),
    ) as usize;
    assert_eq!(branch_bytes, package::package::PACKED_BRANCH_PROGRAM_BYTES);
    for (name, offset) in [
        ("branch-header-overlap", 4_u32),
        ("branch-odd-offset", (branch_offset as u32) | 1),
        ("branch-out-of-bounds", valid.len() as u32),
        ("branch-span-overflow", u32::MAX),
    ] {
        let mut malformed = valid.clone();
        malformed[BRANCH_PLAN_OFFSET..BRANCH_PLAN_OFFSET + 4]
            .copy_from_slice(&offset.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    for (name, byte) in [
        ("branch-corrupt-opcode", 0),
        ("branch-corrupt-count", 1),
        ("branch-invalid-role", 4),
        ("branch-invalid-expression-policy", 5),
        ("match-invalid-role", 2 + 4 * 4 + 2),
        ("match-invalid-expression-policy", 2 + 4 * 4 + 3),
        ("case-invalid-expression-policy", 2 + 5 * 4 + 3),
        ("default-invalid-expression-policy", 2 + 6 * 4 + 3),
        ("branch-corrupt-end", branch_bytes - 1),
    ] {
        let mut malformed = valid.clone();
        malformed[branch_offset + byte] = 0xff;
        cases.push((name, malformed, 1));
    }
    let mut branch_name = valid.clone();
    branch_name[branch_offset + 2..branch_offset + 4].copy_from_slice(&u16::MAX.to_be_bytes());
    cases.push(("branch-invalid-name", branch_name, 1));
    let mut branch_truncated = valid.clone();
    branch_truncated[BRANCH_PLAN_BYTES_OFFSET..BRANCH_PLAN_BYTES_OFFSET + 4]
        .copy_from_slice(&((branch_bytes - 1) as u32).to_be_bytes());
    cases.push(("branch-truncated-program", branch_truncated, 1));
    for (name, offset, value) in [
        ("loop-header-overlap", 196, 216u32),
        ("loop-out-of-bounds", 196, valid.len() as u32),
        ("loop-truncated-program", 200, 12u32),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    for (name, offset, width) in [
        ("loop-corrupt-opcode", loop_offset, 1),
        ("loop-wrong-head", loop_offset + 1, 2),
        ("loop-name-out-of-bounds", loop_offset + 3, 2),
        ("loop-invalid-endfor", loop_offset + 5, 2),
        ("loop-invalid-while", loop_offset + 7, 2),
        ("loop-invalid-endwhile", loop_offset + 9, 2),
        ("loop-invalid-bfor", loop_offset + 11, 2),
        ("loop-invalid-bwhile", loop_offset + 13, 2),
        ("loop-corrupt-return", loop_offset + 15, 1),
        ("loop-corrupt-stop", loop_offset + 16, 1),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + width].fill(255);
        cases.push((name, malformed, 1));
    }
    let mut superseded = valid.clone();
    superseded[..4].copy_from_slice(b"BS39");
    cases.push(("superseded-package", superseded, 1));
    use crate::native_runtime_package::{STATEMENT_COMPILE, STATEMENT_HEAD, STATEMENT_MATCH};
    for (field, names) in [
        (
            STATEMENT_COMPILE,
            [
                "statement-compile-overlap",
                "statement-compile-odd",
                "statement-compile-empty",
                "statement-compile-overflow",
                "statement-compile-opcode",
            ],
        ),
        (
            STATEMENT_MATCH,
            [
                "statement-match-overlap",
                "statement-match-odd",
                "statement-match-empty",
                "statement-match-overflow",
                "statement-match-opcode",
            ],
        ),
        (
            STATEMENT_HEAD,
            [
                "statement-head-overlap",
                "statement-head-odd",
                "statement-head-empty",
                "statement-head-overflow",
                "statement-head-opcode",
            ],
        ),
    ] {
        let program = u32::from_be_bytes(valid[field..field + 4].try_into().unwrap());
        for (name, offset, value) in [
            (
                names[0],
                field,
                crate::native_runtime_package::HEADER as u32,
            ),
            (names[1], field, program | 1),
            (names[2], field + 4, 0),
            (names[3], field + 4, u32::MAX),
        ] {
            let mut malformed = valid.clone();
            malformed[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
            cases.push((name, malformed, 1));
        }
        let mut malformed = valid.clone();
        malformed[program as usize] = 0xff;
        cases.push((names[4], malformed, 1));
    }
    let head = u32::from_be_bytes(
        valid[STATEMENT_HEAD..STATEMENT_HEAD + 4]
            .try_into()
            .unwrap(),
    ) as usize;
    for (name, offset) in [
        ("statement-definition-id", head + 2),
        ("statement-end-id", head + 4),
    ] {
        let mut malformed = valid.clone();
        malformed[offset..offset + 2].copy_from_slice(&name_count.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    use crate::native_runtime_package::{OPERAND_SOURCE_BYTES, OPERAND_SOURCE_PLAN};
    let surface = u32::from_be_bytes(
        valid[OPERAND_SOURCE_PLAN..OPERAND_SOURCE_PLAN + 4]
            .try_into()
            .unwrap(),
    ) as usize;
    assert!(u16::from_be_bytes(valid[surface + 2..surface + 4].try_into().unwrap()) > 1);
    for (name, field, value) in [
        ("operand-source-header-overlap", OPERAND_SOURCE_PLAN, 4),
        (
            "operand-source-odd-offset",
            OPERAND_SOURCE_PLAN,
            surface as u32 | 1,
        ),
        (
            "operand-source-outside-runtime",
            OPERAND_SOURCE_PLAN,
            runtime_bytes,
        ),
        ("operand-source-empty", OPERAND_SOURCE_BYTES, 0),
        ("operand-source-overflow", OPERAND_SOURCE_BYTES, u32::MAX),
    ] {
        let mut malformed = valid.clone();
        malformed[field..field + 4].copy_from_slice(&value.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    for (name, offset, value) in [
        ("operand-source-opcode", 0, 0),
        ("operand-source-reserved", 1, 1),
        ("operand-source-count", 2, 2),
        ("operand-source-ordinal", 7, 3),
        ("operand-source-separator", 10, 4),
        ("operand-source-flags", 11, 4),
    ] {
        let mut malformed = valid.clone();
        malformed[surface + offset] = value;
        cases.push((name, malformed, 1));
    }
    for (name, offset) in [
        ("operand-source-mnemonic-id", 4),
        ("operand-source-callee-id", 8),
    ] {
        let mut malformed = valid.clone();
        malformed[surface + offset..surface + offset + 2]
            .copy_from_slice(&name_count.to_be_bytes());
        cases.push((name, malformed, 1));
    }
    let mut overlap = valid.clone();
    overlap[surface + 12..surface + 20].copy_from_slice(&valid[surface + 4..surface + 12]);
    cases.push(("operand-source-overlap", overlap, 1));
    cases.push((
        "truncated-current-header",
        valid[..crate::native_runtime_package::HEADER - 1].to_vec(),
        1,
    ));
    cases
}

fn source() -> &'static str {
    r#".module validation_probe
.cpu 68020
.use opforge.packages.validation as validation
EXEC_OPEN_LIBRARY = -552
EXEC_CLOSE_LIBRARY = -414
DOS_OPEN = -30
DOS_CLOSE = -36
DOS_READ = -42
DOS_WRITE = -48
MODE_NEWFILE = 1006
MODE_OLDFILE = 1005
PACKAGE_CAPACITY = 1048576
.section entry,kind=code
.pub
; Shell entry; preserve D2-D7/A2-A6. Status artifact is the validator's D0,
; while a nonzero Shell exit means the harness could not publish that result.
start .block
 movem.l d2-d7/a2-a6,-(sp)
 lea DosName,a1
 moveq #36,d0
 movea.l 4.w,a6
 jsr EXEC_OPEN_LIBRARY(a6)
 tst.l d0
 beq.w unavailable
 movea.l d0,a5
 movea.l a5,a6
 ; One frozen validator receives the actual isolated case's input bytes.
 ; Read failure cannot publish a validator result or supply native proof.
 move.l #InputName,d1
 move.l #MODE_OLDFILE,d2
 jsr DOS_OPEN(a6)
 tst.l d0
 beq.w failed
 move.l d0,d4
 move.l d4,d1
 move.l #Payload,d2
 move.l #PACKAGE_CAPACITY,d3
 jsr DOS_READ(a6)
 move.l d0,d5
 move.l d4,d1
 jsr DOS_CLOSE(a6)
 tst.l d0
 beq.w failed
 tst.l d5
 bmi.w failed
 cmpi.l #PACKAGE_CAPACITY,d5
 bhs.w failed
 lea Payload,a0
 move.l d5,d0
 suba.l a1,a1
 jsr validation.validate
 move.l d0,Result
 move.l #OutputName,d1
 move.l #MODE_NEWFILE,d2
 jsr DOS_OPEN(a6)
 tst.l d0
 beq.w failed
 move.l d0,d4
 move.l d4,d1
 move.l #Result,d2
 moveq #4,d3
 jsr DOS_WRITE(a6)
 move.l d0,d5
 move.l d4,d1
 jsr DOS_CLOSE(a6)
 tst.l d0
 beq.w failed
 cmpi.l #4,d5
 bne.w failed
 moveq #0,d7
 bra.w closeLibrary
failed
 moveq #20,d7
closeLibrary
 movea.l a5,a1
 movea.l 4.w,a6
 jsr EXEC_CLOSE_LIBRARY(a6)
 move.l d7,d0
 bra.w done
unavailable
 moveq #20,d0
done
 movem.l (sp)+,d2-d7/a2-a6
 tst.l d0
 rts
.bend ; start
.endsection
.section data,kind=data
DosName .byte "dos.library",0
InputName .byte "Work:input.bin",0
OutputName .byte "Work:validation.bin",0
.align 2
Result .long 0
.endsection
.section bss,kind=bss
Payload .res byte,PACKAGE_CAPACITY
.endsection
.output "validation-probe.hunk",format=hunk,sections=entry,code,data,bss
.endmodule
.end
"#
}

#[test]
fn compact_package_validation_component_fixture_contract() {
    let cases = fixtures();
    let valid = &cases[0].1;
    let rows = u32::from_be_bytes(valid[16..20].try_into().unwrap()) as usize;
    let count = u32::from_be_bytes(valid[20..24].try_into().unwrap()) as usize;
    let detail = inspect::detail(valid, rows).unwrap();
    let role_row = (0..count)
        .map(|index| rows + index * crate::native_runtime_package::ROW)
        .find(|&row| inspect::detail_word(valid, row, 26).unwrap() != 0)
        .unwrap();
    let role_detail = inspect::detail(valid, role_row).unwrap();
    let loop_offset = u32::from_be_bytes(valid[196..200].try_into().unwrap()) as usize;
    let branch_offset = u32::from_be_bytes(
        valid[BRANCH_PLAN_OFFSET..BRANCH_PLAN_OFFSET + 4]
            .try_into()
            .unwrap(),
    ) as usize;
    for (name, bytes, expected) in cases.iter().skip(1) {
        let changed = valid
            .iter()
            .zip(bytes)
            .enumerate()
            .filter_map(|(offset, (left, right))| (left != right).then_some(offset))
            .collect::<Vec<_>>();
        assert_eq!(*expected, 1, "{name}");
        if *name == "loop-odd-offset" {
            assert_eq!(
                &bytes[loop_offset + 1..loop_offset + 18],
                &valid[loop_offset..loop_offset + 17]
            );
            assert!(changed.iter().all(|offset| (196..200).contains(offset)
                || (loop_offset..loop_offset + 18).contains(offset)));
            continue;
        }
        if matches!(
            *name,
            "for-name-out-of-bounds" | "endfor-name-out-of-bounds" | "for-endfor-identical"
        ) {
            let (header, program) = if *name == "for-name-out-of-bounds" {
                (66..68, loop_offset + 1..loop_offset + 3)
            } else {
                (98..100, loop_offset + 5..loop_offset + 7)
            };
            assert_eq!(bytes.len(), valid.len(), "{name}");
            assert_eq!(&bytes[header.clone()], &bytes[program.clone()], "{name}");
            assert_ne!(&bytes[header.clone()], &valid[header.clone()], "{name}");
            assert_ne!(&bytes[program.clone()], &valid[program.clone()], "{name}");
            assert!(
                changed
                    .iter()
                    .all(|offset| header.contains(offset) || program.contains(offset)),
                "{name}"
            );
            for offset in 0..valid.len() {
                if !header.contains(&offset) && !program.contains(&offset) {
                    assert_eq!(bytes[offset], valid[offset], "{name}: byte {offset}");
                }
            }
            continue;
        }
        let tokenizer = u32::from_be_bytes(valid[40..44].try_into().unwrap()) as usize;
        let field = match *name {
            "register-count-too-large" => 28..32,
            "register-table-header-overlap"
            | "register-table-odd-offset"
            | "register-table-at-runtime-end"
            | "register-table-span-overflow" => 24..28,
            "program-count-too-large" => 36..40,
            "program-table-header-overlap"
            | "program-table-odd-offset"
            | "program-table-at-runtime-end"
            | "program-table-span-overflow" => 32..36,
            "program-body-header-overlap"
            | "program-body-odd-offset"
            | "program-body-at-runtime-end"
            | "program-body-span-overflow" => {
                let programs = u32::from_be_bytes(valid[32..36].try_into().unwrap()) as usize;
                let offset = programs + crate::native_runtime_package::PROGRAM_OFFSET;
                offset..offset + 4
            }
            "program-body-empty" | "program-body-length-overflow" => {
                let programs = u32::from_be_bytes(valid[32..36].try_into().unwrap()) as usize;
                let offset = programs + crate::native_runtime_package::PROGRAM_LENGTH;
                offset..offset + 4
            }
            "program-kind-zero" | "program-kind-unknown" => {
                let programs = u32::from_be_bytes(valid[32..36].try_into().unwrap()) as usize;
                programs..programs + 2
            }
            "obsolete-container" => 0..4,
            "missing-name-domain" => NAME_DOMAIN..NAME_DOMAIN + 8,
            "dictionary-capacity-too-large" | "dictionary-capacity-below-count" => {
                DICTIONARY_CAPACITY..DICTIONARY_CAPACITY + 4
            }
            "qualified-cpu-argument" | "mixed-cpu-argument-role" => {
                let entry = cpu_argument_entry(valid);
                let field = if *name == "qualified-cpu-argument" {
                    4
                } else {
                    5
                };
                entry + field..entry + field + 1
            }
            "tokenizer-no-states" => tokenizer + 2..tokenizer + 4,
            "tokenizer-start-out-of-bounds" => tokenizer..tokenizer + 2,
            "tokenizer-case-unknown" | "tokenizer-case-max" => {
                tokenizer + crate::native_runtime_package::TOKENIZER_CASE_RULE
                    ..tokenizer + crate::native_runtime_package::TOKENIZER_CASE_RULE + 2
            }
            "tokenizer-zero-budget" | "tokenizer-negative-budget" => tokenizer + 6..tokenizer + 10,
            "tokenizer-first-state-at-end" => tokenizer + 10..tokenizer + 14,
            "tokenizer-last-state-past-end" => {
                let states =
                    u16::from_be_bytes(valid[tokenizer + 2..tokenizer + 4].try_into().unwrap())
                        as usize;
                tokenizer + 10 + (states - 1) * 4..tokenizer + 10 + states * 4
            }
            "metadata-invalid-opcode"
            | "metadata-nonzero-reserved"
            | "metadata-invalid-row-context" => {
                let metadata = u32::from_be_bytes(valid[136..140].try_into().unwrap()) as usize;
                let relative = match *name {
                    "metadata-invalid-opcode" => 0,
                    "metadata-nonzero-reserved" => 1,
                    _ => 10,
                };
                metadata + relative..metadata + relative + 1
            }
            "nonzero-row-reserved" => detail + 25..detail + 26,
            "invalid-third-form" => detail + 22..detail + 23,
            "nonzero-role-reserved" => role_detail + 28..role_detail + 30,
            "excessive-role-count" | "absent-role-nonzero-offset" => {
                role_detail + 26..role_detail + 28
            }
            "role-header-overlap"
            | "role-odd-offset"
            | "role-out-of-bounds"
            | "role-span-overflow" => role_row + 12..role_row + 16,
            "expression-absent"
            | "expression-header-overlap"
            | "expression-odd-offset"
            | "expression-past-runtime" => 184..188,
            "expression-empty" | "expression-too-large" | "expression-span-overflow" => 188..192,
            "builtin-name-out-of-bounds" => 192..194,
            "builtin-reserved" => 194..196,
            "loop-header-overlap" | "loop-out-of-bounds" => 196..200,
            "loop-truncated-program" => 200..204,
            "loop-corrupt-opcode" => loop_offset..loop_offset + 1,
            "loop-wrong-head" => loop_offset + 1..loop_offset + 3,
            "loop-name-out-of-bounds" => loop_offset + 3..loop_offset + 5,
            "loop-invalid-endfor" => loop_offset + 5..loop_offset + 7,
            "loop-invalid-while" => loop_offset + 7..loop_offset + 9,
            "loop-invalid-endwhile" => loop_offset + 9..loop_offset + 11,
            "loop-invalid-bfor" => loop_offset + 11..loop_offset + 13,
            "loop-invalid-bwhile" => loop_offset + 13..loop_offset + 15,
            "loop-corrupt-return" => loop_offset + 15..loop_offset + 16,
            "loop-corrupt-stop" => loop_offset + 16..loop_offset + 17,
            "branch-header-overlap"
            | "branch-odd-offset"
            | "branch-out-of-bounds"
            | "branch-span-overflow" => BRANCH_PLAN_OFFSET..BRANCH_PLAN_OFFSET + 4,
            "branch-truncated-program" => BRANCH_PLAN_BYTES_OFFSET..BRANCH_PLAN_BYTES_OFFSET + 4,
            "branch-corrupt-opcode" => branch_offset..branch_offset + 1,
            "branch-corrupt-count" => branch_offset + 1..branch_offset + 2,
            "branch-invalid-name" => branch_offset + 2..branch_offset + 4,
            "branch-invalid-role" => branch_offset + 4..branch_offset + 5,
            "branch-invalid-expression-policy" => branch_offset + 5..branch_offset + 6,
            "match-invalid-role" => branch_offset + 20..branch_offset + 21,
            "match-invalid-expression-policy" => branch_offset + 21..branch_offset + 22,
            "case-invalid-expression-policy" => branch_offset + 25..branch_offset + 26,
            "default-invalid-expression-policy" => branch_offset + 29..branch_offset + 30,
            "branch-corrupt-end" => {
                branch_offset + package::package::PACKED_BRANCH_PROGRAM_BYTES - 1
                    ..branch_offset + package::package::PACKED_BRANCH_PROGRAM_BYTES
            }
            "invalid-ds-directive-id" => {
                crate::native_runtime_package::DS_DIRECTIVE
                    ..crate::native_runtime_package::DS_DIRECTIVE + 2
            }
            "invalid-error-directive-id" => {
                crate::native_runtime_package::ERROR_DIRECTIVE
                    ..crate::native_runtime_package::ERROR_DIRECTIVE + 2
            }
            "invalid-warning-directive-id" => {
                crate::native_runtime_package::WARNING_DIRECTIVE
                    ..crate::native_runtime_package::WARNING_DIRECTIVE + 2
            }
            "superseded-package" => 0..4,
            name if name.starts_with("operand-source-") => {
                use crate::native_runtime_package::{OPERAND_SOURCE_BYTES, OPERAND_SOURCE_PLAN};
                let surface = u32::from_be_bytes(
                    valid[OPERAND_SOURCE_PLAN..OPERAND_SOURCE_PLAN + 4]
                        .try_into()
                        .unwrap(),
                ) as usize;
                match name {
                    "operand-source-header-overlap"
                    | "operand-source-odd-offset"
                    | "operand-source-outside-runtime" => {
                        OPERAND_SOURCE_PLAN..OPERAND_SOURCE_PLAN + 4
                    }
                    "operand-source-empty" | "operand-source-overflow" => {
                        OPERAND_SOURCE_BYTES..OPERAND_SOURCE_BYTES + 4
                    }
                    "operand-source-opcode" => surface..surface + 1,
                    "operand-source-reserved" => surface + 1..surface + 2,
                    "operand-source-count" => surface + 2..surface + 3,
                    "operand-source-ordinal" => surface + 7..surface + 8,
                    "operand-source-separator" => surface + 10..surface + 11,
                    "operand-source-flags" => surface + 11..surface + 12,
                    "operand-source-mnemonic-id" => surface + 4..surface + 6,
                    "operand-source-callee-id" => surface + 8..surface + 10,
                    "operand-source-overlap" => surface + 12..surface + 20,
                    _ => panic!("unclassified operand source fixture {name}"),
                }
            }
            name if name.starts_with("statement-") => {
                use crate::native_runtime_package::{
                    STATEMENT_COMPILE, STATEMENT_HEAD, STATEMENT_MATCH,
                };
                let field = if name.starts_with("statement-compile-") {
                    STATEMENT_COMPILE
                } else if name.starts_with("statement-match-") {
                    STATEMENT_MATCH
                } else {
                    STATEMENT_HEAD
                };
                let program =
                    u32::from_be_bytes(valid[field..field + 4].try_into().unwrap()) as usize;
                if name.ends_with("opcode") {
                    program..program + 1
                } else if name == "statement-definition-id" {
                    program + 2..program + 4
                } else if name == "statement-end-id" {
                    program + 4..program + 6
                } else if name.ends_with("empty") || name.ends_with("overflow") {
                    field + 4..field + 8
                } else {
                    field..field + 4
                }
            }
            "truncated-current-header" => {
                assert_eq!(bytes.len(), crate::native_runtime_package::HEADER - 1);
                assert_eq!(bytes, &valid[..crate::native_runtime_package::HEADER - 1]);
                assert!(changed.is_empty());
                continue;
            }
            _ => panic!("unclassified invalid fixture {name}"),
        };
        assert_eq!(bytes.len(), valid.len(), "{name}");
        assert!(!changed.is_empty(), "{name}");
        assert!(
            changed.iter().all(|offset| field.contains(offset)),
            "{name}"
        );
        assert_eq!(&bytes[..field.start], &valid[..field.start], "{name}");
        assert_eq!(&bytes[field.end..], &valid[field.end..], "{name}");
    }
}

fn assemble_probe(scratch: &Scratch) -> Vec<u8> {
    use clap::Parser;
    use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};
    let input = scratch.0.join("entry.asm");
    std::fs::write(&input, source()).unwrap();
    // Keep the module tree and its relative instrumentation includes intact.
    let modules = workspace_root().join("native/motorola68000");
    let includes = modules.join("amigaos");
    let cli = Cli::parse_from([
        "opForge",
        input.to_str().unwrap(),
        "--cpu",
        "68020",
        "-M",
        modules.to_str().unwrap(),
        "-I",
        includes.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(scratch.0.clone());
    run_with_validated_cli_with_context(&cli, &config)
        .expect("assemble current validator and its shared packed dependencies");
    std::fs::read(scratch.0.join("validation-probe.hunk")).unwrap()
}

#[test]
fn compact_package_validation_component_host_assembles() {
    assert!(!assemble_probe(&Scratch::new()).is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE; actual native validator component status, not full CLI parity"]
fn compact_package_validation_component_fs_uae() {
    use crate::fs_uae_smoke::{
        run_prebuilt_compact_cli_breadth_from_env, OpforgeNativeCliPackageMode,
        OpforgeNativeCliParityCase, OpforgeNativeCliProof,
    };
    let root = workspace_root();
    let scratch = Scratch::new();
    let mut cases: Vec<_> = fixtures()
        .into_iter()
        .map(|(name, bytes, status)| (name.to_owned(), bytes, status))
        .collect();
    cases.extend(indexed::fixtures(&cases[0].1));
    cases.extend(indexed::catalog());
    let selected = std::env::var("OPFORGE_PACKAGE_VALIDATION_CASES").ok();
    if let Some(names) = &selected {
        assert!(names
            .split(',')
            .all(|name| cases.iter().any(|case| case.0 == name)));
    }
    cases.retain(|case| {
        selected
            .as_ref()
            .is_none_or(|names| names.split(',').any(|name| name == case.0))
    });
    assert!(!cases.is_empty());
    assert!(cases.iter().all(|case| case.1.len() < 1048576));
    let image = assemble_probe(&scratch);
    let expected: Vec<_> = cases.iter().map(|case| case.2.to_be_bytes()).collect();
    let requests: Vec<_> = cases
        .iter()
        .zip(&expected)
        .map(
            |((name, package, _), expected)| OpforgeNativeCliParityCase {
                name,
                cpu_override: "68020",
                extra_assembly_defines: &[],
                source_override: Some(package),
                command_template: Some(""),
                package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
                extra_guest_files: &[],
                proof: OpforgeNativeCliProof::ExactArtifact {
                    relative_path: "Work/validation.bin",
                    rust_oracle: expected,
                },
            },
        )
        .collect();
    let results = run_prebuilt_compact_cli_breadth_from_env(&root, &requests, &image, 64)
        .expect("fresh native package validation batch");
    assert_eq!(results.len(), cases.len());
    let failures: Vec<_> = cases
        .iter()
        .zip(&results)
        .filter_map(|(case, result)| match &result.run {
            Some(run)
                if result.error.is_none()
                    && run.protocol_completed
                    && run.exit_code == Some(0)
                    && run.success =>
            {
                None
            }
            _ => Some(format!("{}: {:?}", case.0, result.error)),
        })
        .collect();
    assert!(
        failures.is_empty(),
        "validator component failures: {failures:?}"
    );
    eprintln!("PACKAGE_VALIDATOR cases={} fresh_exact=true", cases.len());
}
