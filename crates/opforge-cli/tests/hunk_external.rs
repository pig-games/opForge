// SPDX-License-Identifier: GPL-3.0-or-later
use std::{fs, path::Path, process::Command};

fn build(source: &str, syntax: &str, flags: &[&str]) -> Result<Vec<u8>, String> {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::write(root.join("unit.s"), source).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_opforge"))
        .current_dir(root)
        .args(["--no-env", "--cpu", "68080", "--syntax", syntax, "-M"])
        .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../support/compat"))
        .args(flags)
        .arg("unit.s")
        .output()
        .unwrap();
    if !result.status.success() {
        for name in ["unit.o", "unit.hunk", "unit.bin"] {
            assert!(!root.join(name).exists(), "unexpected {name} for {source}");
        }
        return Err(String::from_utf8_lossy(&result.stderr).into_owned());
    }
    Ok(fs::read(root.join("unit.o")).unwrap())
}

const OBJECT: &[&str] = &["--hunk-object", "unit.o"];

#[test]
fn absolute_32_bit_references_preserve_exact_names_addends_and_offsets() {
    let src = ".extern _External\n move.l #_External+4,d0\n .long _External-4\n rts\n";
    let unit = build(src, "opforge", OBJECT).unwrap();
    let records = [
        1001u32,
        3,
        0x203c_0000,
        0x0004_ffff,
        0xfffc_4e75,
        1007,
        0x8100_0003,
        0x5f45_7874,
        0x6572_6e61,
        0x6c00_0000,
        2,
        2,
        6,
        0,
        1010,
    ];
    assert!(unit.ends_with(
        &records
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>()
    ));
    let mot = src.replace(".extern", " XREF");
    assert_eq!(build(&mot, "mot", OBJECT).unwrap(), unit);
    assert_eq!(
        build(&mot.replace(".long", "DC.L"), "mot", OBJECT).unwrap(),
        unit
    );
    let alias = format!(
        ".use compat.mot (DC.L as PTR)\n{}",
        mot.replace(".long", "PTR")
    );
    assert_eq!(build(&alias, "mot", OBJECT).unwrap(), unit);
    let output = format!("{src}.output \"unit.o\",format=hunk-object\n");
    assert_eq!(build(&output, "opforge", &[]).unwrap(), unit);
}

#[test]
fn checked_data_keeps_each_relocation_and_rejects_bad_addends() {
    let source = ".extern _Ptr\nstart: .long _Ptr+4,4+_Ptr,_Ptr-4,end,start,$ffffffff\nend: rts\n";
    let fields = "_Ptr+4,4+_Ptr,_Ptr-4,end,start,$ffffffff";
    let expected = build(source, "opforge", OBJECT).unwrap();
    let checked = source.replace(fields, &format!(".checked({fields})"));
    assert_eq!(build(&checked, "opforge", OBJECT).unwrap(), expected);
    let template = format!(
        ".statement PTRS List<expr>:items\n .long .checked(.items)\n.endstatement\n{}",
        source.replace(".long", "PTRS")
    );
    assert_eq!(build(&template, "opforge", OBJECT).unwrap(), expected);
    for invalid in [
        ".long .checked(_Ptr+4294967296)",
        ".long .checked(_Ptr-2147483649)",
        ".long .checked(_Ptr+_Ptr)",
        ".long .checked(-_Ptr)",
        ".long .checked(42,_Ptr*2)",
        ".long .checked(_Typo)",
        ".word .checked(_Ptr)",
        ".byte .checked(_Ptr)",
        ".if .checked(_Ptr)\n nop\n .endif",
        ".long .checked(1),2",
        ".long .checked()",
        ".long .checked(\"abc\")",
    ] {
        let input = format!(".extern _Ptr\n {invalid}\n rts\n");
        assert!(build(&input, "opforge", OBJECT).is_err(), "{invalid}");
    }
    for invalid in [
        "DC.L _Ptr+4294967295+1",
        "DC.L _Ptr-2147483648-1",
        "DC.W _Ptr",
        "DC.B _Ptr",
        "DC.L _Ptr+_Ptr",
        "DC.L _Ptr,missing",
    ] {
        let input = format!(" XREF _Ptr\n {invalid}\n rts\n");
        assert!(build(&input, "mot", OBJECT).is_err(), "{invalid}");
    }
}

#[test]
fn verified_vector_calls_use_displacement_fields_and_allow_one_absolute_definition() {
    // Apollo vasm 2.0g, -Fhunk -m68080 -m68881 -opt-speed -kick1hunks.
    let src = " XREF _Vector\n XREF _Local\n_Local EQU -78\n jsr _Local(a6)\n jsr _Vector(a6)\n jsr _Vector+4(a6)\n rts\n";
    let unit = build(src, "mot", OBJECT).unwrap();
    let records = [
        1001u32,
        4,
        0x4eae_ffb2,
        0x4eae_0000,
        0x4eae_0004,
        0x4e75_4e71,
        1007,
        0x8300_0002,
        0x5f56_6563,
        0x746f_7200,
        2,
        6,
        10,
        0x0200_0002,
        0x5f4c_6f63,
        0x616c_0000,
        0xffff_ffb2,
        0,
        1010,
    ];
    assert!(unit.ends_with(
        &records
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>()
    ));
    let alias = format!(
        ".use compat.mot (XREF as Ref)\n{}",
        src.replace(" XREF ", " Ref ")
    );
    assert_eq!(build(&alias, "mot", OBJECT).unwrap(), unit);
    let native = src
        .replace(" XREF _Local", " .extern _Local, allow_absolute")
        .replace(" XREF", " .extern")
        .replace(" EQU ", " = ");
    assert_eq!(build(&native, "opforge", OBJECT).unwrap(), unit);
}

#[test]
fn imports_never_escape_into_final_artifacts_or_scalar_uses() {
    let src = ".extern _Ext\n .long _Ext\n";
    for args in [
        &["--hunk", "unit.hunk"][..],
        &["-b", "unit.bin"],
        &["--hunk-object", "unit.o", "-b", "unit.bin"],
    ] {
        assert!(build(src, "opforge", args)
            .unwrap_err()
            .contains(".extern requires"));
    }
    assert!(build(
        &format!("{src}.output \"unit.hunk\",format=hunk\n"),
        "opforge",
        OBJECT
    )
    .is_err());
    for statement in [
        " .word _Ext",
        " .byte _Ext",
        " .if _Ext\n nop\n .endif",
        " .long _Ext*3",
        " bne _Ext",
        " moveq #_Ext,d0",
        " jsr _Ext(pc)",
        " jsr _Ext(a5)",
        " jsr _Ext+32768(a6)",
        " jsr _Ext-32769(a6)",
        " .long _Typo",
        " .extern _Ext",
        "_Ext = 1",
        "_Ext: nop",
    ] {
        let src = format!(".extern _Ext\n{statement}\n rts\n");
        assert!(build(&src, "opforge", OBJECT).is_err(), "{statement}");
    }
}

#[test]
fn xref_and_alias_require_valid_names_and_bindings() {
    for statement in [
        " XREF 1",
        " XREF _A,,_B",
        " XREF _A,",
        " XREF _A,_a",
        " XREF _A _B",
        " XREF _A,_B+1",
        " XREF _A,_B.foo",
        " XDEF _A,_A",
        " XDEF _A,_B+1",
        ".use compat.mot (XREF as Ref)\n Ref _A,1",
        ".use compat.mot (XREF as Ref)\n Ref _A,_B.foo",
        ".use compat.mot (XDEF as Def)\n Def _A,_A",
        " XREF _A+1",
        "here: XREF _A",
        "_A EQU 1\n XREF _A",
        " XREF _A\n_A SET 2",
        " XREF _A\n_A EQU 1\n_A EQU 2",
        " XREF _A\n_A EQU other\nother: nop",
        " XREF _A\n_A: nop",
        ".use compat.mot (XREF as Ref)\n Ref _A+1",
        ".use compat.mot (XREF as Ref)\n .cpu 6502\n Ref _A",
        ".syntax opforge\n.use compat.mot (XREF as Ref)\n Ref _A",
    ] {
        assert!(
            build(&format!("{statement}\n .byte 0\n"), "mot", OBJECT).is_err(),
            "{statement}"
        );
    }
}

#[test]
fn linkage_lists_match_individual_declarations_and_preserve_alias_checks() {
    // Apollo vasm 2.0g -m68080 -m68881 -opt-speed -Fhunk -kick1hunks -nosym
    // emits all names, including when blanks or tabs surround commas.
    let code = "_First:\n .long _Ext1\n_Second:\n .long _Ext2\n_Third:\n .long _Ext3\n";
    let single = format!(
        " .export _First\n .export _Second\n .export _Third\n .extern _Ext1\n .extern _Ext2\n .extern _Ext3\n{code}"
    );
    let expected = build(&single, "opforge", OBJECT).unwrap();
    for (imports, export, import) in [
        ("", "XDEF", "XREF"),
        (".use compat.mot (XDEF as EX, XREF as Ref)", "EX", "Ref"),
        (".use compat.mot as m", "m.XDEF", "m.XREF"),
    ] {
        let source = format!("{imports}\n {export} _First , _Second,\t_Third ; public\n {import} _Ext1,_Ext2, _Ext3\n{code}");
        assert_eq!(build(&source, "mot", OBJECT).unwrap(), expected, "{source}");
    }
}
