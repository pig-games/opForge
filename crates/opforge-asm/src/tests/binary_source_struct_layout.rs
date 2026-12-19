//! Shared structure layouts lower to numeric constants, without output storage.
use super::*;

const LAYOUTS: &str = r#".module layouts
.cpu m68020
.pub
Span .struct
Start .long ?
End .long ?
File .long ?
.endstruct
IncludeFrame .struct
Handle .long ?
Buffer .long ?
Cursor .long ?
End .long ?
Line .long ?
Origin .long ?
Path .byte ?
.endstruct
.struct Odd
Tag .db ?
Value .dw ?
Pointer .long ?
.endstruct
.endmodule
.module app
.cpu m68020
.if 0
Ignored .struct
invalid .byte 99
.endif
.use layouts as shape
.byte shape.Span.Start,shape.Span.End,shape.Span.File,shape.Span
.byte shape.IncludeFrame.Path,shape.IncludeFrame
.byte shape.Odd.Tag,shape.Odd.Value,shape.Odd.Pointer,shape.Odd
frameBytes = shape.IncludeFrame.Path+256
.long frameBytes
.endmodule
"#;

const RESERVED: &str = r#".cpu m6502
count = 5
Buffer .struct
Tag .byte ?
Bytes .res count*3
Tail .word ?
.endstruct
.byte Buffer.Tag,Buffer.Bytes,Buffer.Tail,Buffer
.end
"#;

const STRUCT_LENGTH_RESERVATION: &str = r#".module main
.cpu m68020
Header .struct
Tag .byte ?
Payload .long ?
Tail .word ?
.endstruct
Alias .const Header
.region room, $1000, $10ff
.section code, kind=code
.byte .len(Header),.len(Alias),AfterHeader-CaseHeader
.endsection
.section scratch, kind=bss
CaseHeader .res byte, .len(Header)
AfterHeader .res byte, 1
.endsection
.pack in room : code, scratch
.endmodule
"#;

#[test]
fn compact_struct_type_length_reservation_rust() {
    assert_eq!(
        oracle(STRUCT_LENGTH_RESERVATION, "68020").unwrap(),
        [7, 7, 7]
    );
    let invalid = STRUCT_LENGTH_RESERVATION.replace(
        ".len(Header),.len(Alias),AfterHeader-CaseHeader",
        ".len(Header { Tag: 1, Payload: 2, Tail: 3 })",
    );
    let error = oracle(&invalid, "68020").unwrap_err();
    assert!(error.contains("expects a string, range, list or struct type"));
}

#[test]
#[ignore = "requires configured FS-UAE; struct type byte length and BSS reservation"]
fn compact_struct_type_length_reservation_fs_uae() {
    native(STRUCT_LENGTH_RESERVATION, "m68020");
}

const MACRO: &str = r#".cpu m6502
emit .macro
Local .struct
End .long ?
Tag .byte ?
.endstruct
.byte Local.End,Local.Tag,Local
.endmacro
.emit
.emit
.end
"#;

const SELF_HOST_DESCRIPTOR_FIELDS: &str = r#".module opforge.vm.prvm.macro_descriptors
.cpu m68020
.pub
State .struct
Source .long ?
SourceLen .long ?
CodeEnd .long ?
Tokens .long ?
TokenCount .long ?
Budget .long ?
Capacity .long ?
Count .long ?
ListStart .long ?
ListEnd .long ?
Header .long ?
.endstruct
.long State.ListEnd
.endmodule
"#;

#[test]
fn compact_self_host_descriptor_fields_rust_oracle() {
    assert_eq!(
        oracle(SELF_HOST_DESCRIPTOR_FIELDS, "68020").unwrap(),
        [0, 0, 0, 36]
    );
}

#[test]
#[ignore = "requires configured FS-UAE; isolated self-host descriptor structure"]
fn compact_self_host_descriptor_fields_fs_uae() {
    native(SELF_HOST_DESCRIPTOR_FIELDS, "m68020");
}

#[test]
#[ignore = "requires configured FS-UAE; gated assembly rejection trace"]
fn compact_assembly_instruction_failure_trace_fs_uae() {
    let diagnostic = native_rejection_for_cpu(".cpu m68020\n\tINVALIDOP #0\n", "m68020");
    if std::env::var("OPFORGE_PREPARATION_PROGRESS").as_deref() == Ok("1") {
        assert!(diagnostic.contains("progress p=00000018 f=0000000C"));
        assert!(diagnostic.contains("progress p=00000019 f="));
    }
}

fn package_layout_source() -> String {
    let package = include_str!("../../../../native/motorola68000/amigaos/packages/format.asm");
    format!("{package}\n.module app\n.cpu m68020\n.use opforge.packages.format as pkg\n.long pkg.PARAMETER_BYTES,pkg.Context.High,pkg.Context.Package,pkg.Parameter.Low,pkg.Parameter.High\n.endmodule\n")
}

const LONG_IMPORTED_FIELD: &str = r#".module opforge.assembler.prepare.record_order
.cpu m68020
.pub
Frame .struct
OrderCount .long ?
SourceCount .long ?
SourceSpans .long ?
SourceSpanCount .long ?
.endstruct
.endmodule
.module app
.cpu m68020
.use opforge.assembler.prepare.record_order as ordered
.byte ordered.Frame.SourceSpanCount
.endmodule
"#;

#[test]
fn compact_struct_long_imported_field_rust_oracle() {
    assert_eq!(oracle(LONG_IMPORTED_FIELD, "68020").unwrap(), [12]);
}

#[test]
#[ignore = "requires configured FS-UAE; import binding beyond old 63-byte path cap"]
fn compact_struct_long_imported_field_fs_uae() {
    native(LONG_IMPORTED_FIELD, "m68020");
}

fn imported_reservation_source(owner_first: bool) -> String {
    let abi = include_str!("../../../../native/motorola68000/amigaos/vm/prvm/abi.asm");
    let app = ".module app\n.cpu m68020\n.use opforge.vm.prvm.abi as abi\nFrame .struct\nRequest .res abi.PRVM_REQUEST_FRAME_SIZE\nResult .res 32\n.endstruct\n.byte Frame.Result\n.endmodule\n";
    if owner_first {
        format!("{abi}\n{app}")
    } else {
        format!("{app}\n{abi}")
    }
}

#[test]
fn compact_struct_imported_reservation_rust_oracle() {
    for owner_first in [true, false] {
        assert_eq!(
            oracle(&imported_reservation_source(owner_first), "68020").unwrap(),
            [106] // Current PRVM request ends after the longword at offset 102.
        );
    }
}

#[test]
#[ignore = "requires configured FS-UAE; imported constants in structure reservations"]
fn compact_struct_imported_reservation_fs_uae() {
    native(&imported_reservation_source(true), "m68020");
}

#[test]
#[ignore = "requires configured FS-UAE; unresolved preparation before dependency ordering"]
fn compact_struct_imported_reservation_input_order_fs_uae() {
    // The live Rust oracle accepts both module orders. Native must eventually do
    // the same; retain the failing positive regression until preparation moves.
    native(&imported_reservation_source(false), "m68020");
}

const RESERVATION_BINDINGS: &str = r#".module owner
.cpu m68020
.pub
Count = 5
.endmodule
.module aliases
.use owner as dep
Frame .struct
Data .res dep.Count
.endstruct
.byte Frame
.endmodule
.module selection
.use owner (Count as size)
Frame .struct
Data .res size
.endstruct
.byte Frame
.endmodule
.module wildcard
.use owner (*)
Frame .struct
Data .res Count
.endstruct
.byte Frame
.endmodule
"#;

#[test]
fn compact_struct_reservation_bindings_rust_oracle() {
    assert_eq!(oracle(RESERVATION_BINDINGS, "68020").unwrap(), [5, 5, 5]);
}

#[test]
#[ignore = "requires configured FS-UAE; alias, selected and wildcard reservation bindings"]
fn compact_struct_reservation_bindings_fs_uae() {
    native(RESERVATION_BINDINGS, "m68020");
}

fn reservation_rejections() -> [String; 3] {
    let owner = ".module owner\n.cpu m68020\n.pub\nCount = 5\n.priv\nSecret = 7\n.endmodule\n";
    let app = |name: &str| {
        format!(".module app\n.cpu m68020\n.use owner as dep\nFrame .struct\nData .res dep.{name}\n.endstruct\n.byte Frame\n.endmodule\n")
    };
    [
        format!("{owner}{}", app("Secret")),
        format!("{owner}{}", app("Missing")),
        ".module app\n.cpu m68020\nFrame .struct\nData .res unknown\n.endstruct\n.byte Frame\n.endmodule\n".into(),
    ]
}

#[test]
fn compact_struct_reservation_rejection_rust_oracles() {
    for source in reservation_rejections() {
        assert!(oracle(&source, "68020").is_err(), "{source}");
    }
}

#[test]
#[ignore = "requires configured FS-UAE; private, missing and unknown reservation values"]
fn compact_struct_reservation_rejections_fs_uae() {
    for source in reservation_rejections() {
        assert!(oracle(&source, "68020").is_err());
        native_rejection_for_cpu(&source, "m68020");
    }
}

#[test]
fn compact_package_layout_rust_oracle() {
    // Package follows the existing section/provenance fields in Context.
    assert_eq!(
        oracle(&package_layout_source(), "68020").unwrap(),
        [0, 0, 0, 12, 0, 0, 0, 16, 0, 0, 0, 40, 0, 0, 0, 4, 0, 0, 0, 8]
    );
}

#[test]
#[ignore = "requires configured FS-UAE; real self-host package layouts and derived stride"]
fn compact_package_layout_fs_uae() {
    native(&package_layout_source(), "m68020");
}

#[test]
#[ignore = "requires configured FS-UAE; local qualified fields in module constants"]
fn compact_struct_local_field_constant_fs_uae() {
    native(".module layouts\n.cpu m68020\nParameter .struct\nId .word ?\nReserved .word ?\nLow .long ?\nHigh .long ?\n.endstruct\nstride=Parameter.High+4\n.long stride,Parameter.High\n.endmodule\n", "m68020");
}

fn scoped_field_source(shadow: bool) -> String {
    let local = if shadow {
        "Cell .struct\nPad .long ?\nHigh .word ?\n.endstruct\n"
    } else {
        ""
    };
    format!(".module app\n.cpu m68020\nCell .struct\nPad .byte ?\nHigh .word ?\n.endstruct\nroutine .block\n{local}.namespace inner\n.long Cell.High\n.endnamespace\n.bend\n.long routine,Cell.High\n.endmodule\n")
}

#[test]
fn compact_struct_scoped_field_rust_oracles() {
    for shadow in [false, true] {
        assert_eq!(
            oracle(&scoped_field_source(shadow), "68020").unwrap(),
            [0, 0, 0, if shadow { 4 } else { 1 }, 0, 0, 0, 0, 0, 0, 0, 1]
        );
    }
}

#[test]
#[ignore = "requires configured FS-UAE; ancestor field lookup and local struct shadowing"]
fn compact_struct_scoped_field_fs_uae() {
    for shadow in [false, true] {
        native(&scoped_field_source(shadow), "m68020");
    }
}

fn forward_field_source() -> String {
    scoped_field_source(true).replace(
        "routine .block\nCell .struct\nPad .long ?\nHigh .word ?\n.endstruct\n.namespace inner\n.long Cell.High\n.endnamespace\n",
        "routine .block\n.namespace inner\n.long Cell.High\n.endnamespace\nCell .struct\nPad .long ?\nHigh .word ?\n.endstruct\n",
    )
}

#[test]
fn compact_struct_forward_field_rust_oracle() {
    assert_eq!(
        oracle(&forward_field_source(), "68020").unwrap(),
        [0, 0, 0, 4, 0, 0, 0, 0, 0, 0, 0, 1],
    );
}

#[test]
#[ignore = "requires configured FS-UAE; forward exact field symbols retain lexical priority"]
fn compact_struct_forward_field_fs_uae() {
    native(&forward_field_source(), "m68020");
}

#[test]
#[ignore = "requires configured FS-UAE; missing members and nonstruct bases remain errors"]
fn compact_struct_member_rejection_fs_uae() {
    for declaration in ["Cell = 41\n", "Cell .struct\nHigh .word ?\n.endstruct\n"] {
        let source = format!(".module app\n.cpu m68020\n{declaration}routine .block\n.word Cell.Missing\n.bend\n.word routine\n.endmodule\n");
        assert!(oracle(&source, "68020").is_err());
        native_rejection_for_cpu(&source, "m68020");
    }
}

fn exact_field_sources() -> Vec<(String, Vec<u8>)> {
    // `slot` is a normal loop label. Its bare spelling must not prevent lookup
    // of the complete `Slot.Identity` field in an enclosing lexical scope.
    let layout = "Slot .struct\nPad .byte ?\nIdentity .word ?\n.endstruct\n";
    let body = "slot\n.word Slot.Identity\n";
    let block = |body: &str| format!("probe .block\n{body}.bend\n.word probe\n");
    let module =
        |body: &str| format!(".module app\n.cpu m68020\n.org 0\n{layout}{body}.endmodule\n.end\n");
    vec![
        (
            format!(".cpu m68020\n.org 0\n{layout}{}.end\n", block(body)),
            vec![0, 1, 0, 0],
        ),
        (module(&block(body)), vec![0, 1, 0, 0]),
        (
            module(&block(&format!(".namespace inner\n{body}.endnamespace\n"))),
            vec![0, 1, 0, 0],
        ),
        (
            module(&format!(
                "emit .macro\n{body}.endmacro\n{}",
                block(".emit\n")
            )),
            vec![0, 1, 0, 0],
        ),
        (
            format!(
                ".cpu m68020\n.org 0\nSlot.Identity = 7\nSlot = 41\n{}.end\n",
                block(".namespace inner\n.word Slot.Identity\n.endnamespace\n"),
            ),
            vec![0, 7, 0, 0],
        ),
    ]
}

#[test]
fn compact_struct_exact_field_rust_oracles() {
    for (source, expected) in exact_field_sources() {
        assert_eq!(oracle(&source, "68020").unwrap(), expected, "{source}");
    }
}

#[test]
#[ignore = "requires configured FS-UAE; complete dotted names precede bare member bases"]
fn compact_struct_exact_field_fs_uae() {
    for (source, _) in exact_field_sources() {
        native(&source, "m68020");
    }
}

fn long_exact_field_source() -> String {
    // The inner candidate needs 256 bytes, while the stored scope/label names
    // and the ancestor's complete field name fit the 255-byte spelling bound.
    let scope = "n".repeat(238);
    format!(".module app\n.cpu m68020\nSlot .struct\nPad .byte ?\nIdentity .word ?\n.endstruct\n{scope} .block\nslot\n.word Slot.Identity\n.bend\n.word {scope}\n.endmodule\n")
}

#[test]
fn compact_struct_long_exact_field_rust_oracle() {
    assert_eq!(
        oracle(&long_exact_field_source(), "68020").unwrap(),
        [0, 1, 0, 0],
    );
}

#[test]
#[ignore = "requires configured FS-UAE; oversized inner candidate does not hide an ancestor"]
fn compact_struct_long_exact_field_fs_uae() {
    native(&long_exact_field_source(), "m68020");
}

fn oracle(source: &str, cpu: &str) -> Result<Vec<u8>, String> {
    let dir = create_temp_dir("compact-struct-layout-oracle");
    let input = dir.join("input.asm");
    let output = dir.join("output.bin");
    fs::write(&input, source).unwrap();
    let cli = Cli::parse_from([
        "opForge".to_string(),
        input.to_string_lossy().into_owned(),
        "--cpu".to_string(),
        cpu.to_string(),
        "--bin".to_string(),
        output.to_string_lossy().into_owned(),
    ]);
    let config = validate_cli(&cli).unwrap();
    let result = run_with_validated_cli_with_context(&cli, &config)
        .map(|_| fs::read(output).unwrap())
        .map_err(|error| format!("{error:?}"));
    fs::remove_dir_all(dir).unwrap();
    result
}

#[test]
fn compact_struct_layout_rust_oracles() {
    assert_eq!(
        oracle(LAYOUTS, "68020").unwrap(),
        [0, 4, 8, 12, 24, 25, 0, 1, 3, 7, 0, 0, 1, 24]
    );
    assert_eq!(oracle(RESERVED, "6502").unwrap(), [0, 1, 16, 18]);
    assert_eq!(oracle(MACRO, "6502").unwrap(), [0, 4, 5, 0, 4, 5]);
    for body in [
        "A .struct\nB .struct\n.endstruct\n.endstruct\n",
        "A .struct\nf .byte ?\nf .word ?\n.endstruct\n",
        "A .struct\nf .byte ?\n",
        "A .struct\nf .byte 1\n.endstruct\n",
        "A .struct\nf .res long,1\n.endstruct\n",
    ] {
        assert!(oracle(&format!(".cpu m6502\n{body}"), "6502").is_err());
    }
}

fn native(source: &str, cpu: &str) {
    let expected = oracle(source, cpu).unwrap();
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline(cpu, None).unwrap();
    let package = prepare_package(&core, &resolved).unwrap();
    let result = if let Some(path) = std::env::var_os("OPFORGE_STRUCT_IMAGE") {
        // Reuse an identified executable within this batch; the source, live
        // Rust oracle, guest completion challenge and output remain fresh.
        assert!(matches!(cpu, "68020" | "m68020"));
        let image = fs::read(path).unwrap();
        let files = [crate::fs_uae_smoke::OpforgeNativeCliGuestFile {
            relative_path: "entry.asm",
            bytes: source.as_bytes(),
        }];
        let case = crate::fs_uae_smoke::OpforgeNativeCliParityCase {
            name: "struct-binding",
            cpu_override: "68020",
            extra_assembly_defines: &[],
            source_override: Some(source.as_bytes()),
            command_template: Some("Work:entry.asm --bin Work:output.bin"),
            package_mode: crate::fs_uae_smoke::OpforgeNativeCliPackageMode::EmbeddedDefault,
            extra_guest_files: &files,
            proof: crate::fs_uae_smoke::OpforgeNativeCliProof::ExactArtifact {
                relative_path: "Work/output.bin",
                rust_oracle: &expected,
            },
        };
        crate::fs_uae_smoke::run_prebuilt_compact_cli_case_from_env(
            &workspace_root(),
            &case,
            &image,
        )
    } else {
        crate::fs_uae_smoke::run_compact_cli_from_env(
            &workspace_root(),
            &package,
            source.as_bytes(),
            Some(&expected),
        )
    }
    .expect("fresh native struct layout comparison");
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("real FS-UAE execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].success && runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(0));
    let image = &runs[0].captured_artifacts[&PathBuf::from("Work/build/opforge")];
    eprintln!("COMPACT_STRUCT_LAYOUT cpu={cpu} source_bytes={} output_bytes={} seconds={:?} image_bytes={} linked_reserved_bytes={}", source.len(), expected.len(), runs[0].start_to_done_host_seconds, image.len(), hunk::allocation(image).unwrap().total());
    if std::env::var("OPFORGE_COMPARE_MEMORY").as_deref() == Ok("1") {
        let record = &runs[0].captured_artifacts[&PathBuf::from("Work/memory.bin")];
        let words = record
            .chunks_exact(4)
            .map(|word| u32::from_be_bytes(word.try_into().unwrap()))
            .collect::<Vec<_>>();
        assert_eq!(words[0], 0x4d454d44);
        assert_eq!(words[1], 0, "all owned storage must be released");
        assert_eq!(words[3], words[4], "allocation accounting must balance");
        eprintln!(
            "COMPACT_STRUCT_LAYOUT_INSTRUMENTED peak_owned_bytes={} profiling_errors={}",
            words[2], words[29]
        );
    }
}

#[test]
#[ignore = "requires configured FS-UAE; complete imported layouts and field constants"]
fn compact_struct_layout_fs_uae() {
    native(LAYOUTS, "m68020");
}

#[test]
#[ignore = "requires configured FS-UAE; shared reservation field size"]
fn compact_struct_reserved_layout_fs_uae() {
    native(RESERVED, "m6502");
}

#[test]
#[ignore = "requires configured FS-UAE; qualified macro-local layout readiness boundary"]
fn compact_struct_macro_layout_readiness_fs_uae() {
    // Rust supports invocation-local qualified paths. Native currently retains
    // their definition-time qualification and must reject, not emit wrong bytes.
    assert_eq!(oracle(MACRO, "6502").unwrap(), [0, 4, 5, 0, 4, 5]);
    native_rejection(MACRO);
}

#[test]
#[ignore = "requires configured FS-UAE; explicit invalid structure rejection"]
fn compact_struct_unclosed_fs_uae() {
    let source = ".cpu m6502\nUnfinished .struct\nf .byte ?\n";
    assert!(oracle(source, "6502").is_err());
    let diagnostic = native_rejection(source);
    assert!(diagnostic.contains("[file 00000001, line 00000004]"));
    let path = diagnostic
        .lines()
        .find_map(|line| line.strip_prefix("source: "));
    assert!(path.is_some_and(|path| path.ends_with("/input.asm")));
}

fn native_rejection(source: &str) -> String {
    native_rejection_for_cpu(source, "m6502")
}

fn native_rejection_for_cpu(source: &str, cpu: &str) -> String {
    let core = RuntimeModelCore::from_registry(&default_registry()).unwrap();
    let resolved = core.resolve_pipeline(cpu, None).unwrap();
    let package = prepare_package(&core, &resolved).unwrap();
    let result = crate::fs_uae_smoke::run_compact_cli_from_env(
        &workspace_root(),
        &package,
        source.as_bytes(),
        None,
    )
    .expect("fresh native structure rejection");
    let FsUaeSmokeOutcome::Completed { runs } = result else {
        panic!("real FS-UAE execution required");
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed);
    assert_eq!(runs[0].exit_code, Some(20));
    assert!(runs[0].stdout.contains("unsupported or invalid input"));
    runs[0].stdout.clone()
}
