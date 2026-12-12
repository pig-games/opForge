//! Native OFI/CFP wire integrity assertions and one bounded corruption helper.
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

// OIC3 source entry in configuration_program.Source. Keep the independent
// wire reader and the guest corruption helper on the same stride.
const SOURCE_BYTES: usize = 4 + 256 + 16 + 4; // owner, path, file info, content guard

// Inspect the actual native wire output; this does not construct cache entries.
// The OFI payload order is key, source guards, dependencies, configuration,
// then origin guards. Configuration origins are local occurrence ordinals.
fn configuration_program(metadata: &[u8]) -> &[u8] {
    let word = |bytes: &[u8], at: usize| {
        u32::from_be_bytes(
            bytes
                .get(at..at + 4)
                .expect("bounded wire word")
                .try_into()
                .unwrap(),
        ) as usize
    };
    const HEADER: usize = 60;
    assert!(metadata.len() >= HEADER);
    assert_eq!(&metadata[..4], b"OIC3");
    assert_eq!(word(metadata, 4), metadata.len());
    let sources = word(metadata, 16);
    let start = HEADER + word(metadata, 12) + sources * SOURCE_BYTES + word(metadata, 20) * 40;
    let size = word(metadata, 48);
    assert!(size >= 28, "published early configuration is required");
    let cfg = metadata
        .get(start..start + size)
        .expect("bounded configuration");
    assert_eq!(&cfg[..4], b"CFP2");
    assert_eq!(word(cfg, 4), cfg.len());
    let align = |bytes: usize| (bytes + 3) & !3;
    let origins = 28 + align(word(cfg, 12)) + align(word(cfg, 8));
    let count = word(cfg, 20);
    assert!(
        count >= 2,
        "provider and definitions include retain authorship"
    );
    for index in 0..count {
        assert!(
            word(cfg, origins + index * 4) < sources,
            "wire source index"
        );
    }
    let mut cursor = origins + count * 4;
    assert_eq!(cursor + word(cfg, 24), cfg.len());
    assert!(cursor < cfg.len());
    const CAPTURE_HEADER: usize = 48;
    while cursor < cfg.len() {
        let size = word(cfg, cursor + 4);
        assert!(size >= CAPTURE_HEADER && size % 4 == 0);
        let row = cfg.get(cursor..cursor + size).expect("bounded capture row");
        assert_eq!(&row[..4], b"BCP3");
        assert!((1..=count).contains(&word(row, 16)), "local record origin");
        assert_eq!(row[47], 0, "wire does not retain a prior root-file bit");
        let tokens = usize::from(row[46]);
        assert!(tokens <= 64);
        let lexemes = CAPTURE_HEADER + tokens * 20;
        let lexeme_end = lexemes + word(row, 8);
        assert!(
            word(row, 32) <= word(row, 12),
            "retained code extent fits original source geometry"
        );
        let kind = |index: usize| {
            let token = CAPTURE_HEADER + index * 20;
            u16::from_be_bytes(row[token..token + 2].try_into().unwrap())
        };
        for index in 0..tokens {
            let token = CAPTURE_HEADER + index * 20;
            assert!(word(row, token + 12) + word(row, token + 16) <= word(row, 8));
        }
        let head = if tokens >= 2 && kind(0) <= 1 {
            if kind(1) == 5 {
                2
            } else {
                1
            }
        } else {
            0
        };
        let import = if head + 1 < tokens && kind(head) == 7 && kind(head + 1) <= 1 {
            let token = CAPTURE_HEADER + (head + 1) * 20;
            let start = lexemes + word(row, token + 12);
            let end = start + word(row, token + 16);
            let name = std::str::from_utf8(&row[start..end])
                .unwrap()
                .to_ascii_lowercase();
            assert!(
                ![
                    "macro",
                    "endmacro",
                    "segment",
                    "endsegment",
                    "statement",
                    "endstatement",
                    "for",
                    "endfor",
                    "while",
                    "endwhile",
                    "block",
                    "bend",
                    "namespace",
                    "endnamespace"
                ]
                .contains(&name.as_str()),
                "body envelope leaked into sparse configuration: {name}"
            );
            name == "use"
        } else {
            false
        };
        if import {
            assert!(word(row, 28) > 0, "imports retain their lexical view");
            assert_eq!(
                row.len(),
                align(align(lexeme_end) + 8 * word(row, 20) + word(row, 28) + word(row, 40))
            );
        } else {
            assert_eq!(row.len(), align(lexeme_end));
            assert_eq!(word(row, 20), 0, "no recipes on compact rows");
            assert_eq!(word(row, 24), 0);
            assert_eq!(word(row, 28), 0);
            assert_eq!(word(row, 36), 1, "compact line plan is absent");
            assert_eq!(word(row, 40), 0, "compact row does not retain a head view");
        }
        cursor += size;
    }
    cfg
}

// Read one valid native metadata file, change one identifier byte inside its
// CFP record extent, and leave its length, geometry and stored digest intact.
// This helper executes between CLI invocations, outside their measured lifetime.
const PATCH: &str = r#".module patch
.cpu 68020
.use amigaos.exec as exec
.use amigaos.dos.interface as dos
DOS_SEEK = -66 ; DOS seek is used only by this test helper
.section entry,kind=code
entry .block
 movem.l d1-d7/a0-a6,-(sp)
 moveq #20,d7
 movea.l 4.w,a6
 lea DosName,a1
 moveq #0,d0
 jsr exec.OPEN_LIBRARY(a6)
 tst.l d0
 beq.w done
 movea.l d0,a6
 move.l #Metadata,d1
 move.l #1005,d2
 jsr dos.OPEN(a6)
 move.l d0,d6
 beq.w library
 move.l d6,d1
 move.l #Buffer,d2
 move.l #65536,d3
 jsr dos.READ(a6)
 move.l d0,d4
 bmi.w close
 cmpi.l #60,d4
 blo.w close
 lea Buffer,a4
 cmpi.l #$4f494333,(a4)
 bne.w close
 cmp.l 4(a4),d4
 bne.w close
 move.l 16(a4),d0
 mulu.l #SOURCE_BYTES,d0
 add.l 12(a4),d0
 move.l 20(a4),d1
 mulu.l #40,d1
 add.l d1,d0
 addi.l #60,d0
 cmp.l d4,d0
 bhs.w close
 move.l 48(a4),d5
 cmpi.l #28,d5
 blo.w close
 add.l d0,d5
 cmp.l d4,d5
 bhi.w close
 lea 0(a4,d0.l),a0
 cmpi.l #$43465032,(a0)
 bne.w close
 move.l 12(a0),d0
 addq.l #3,d0
 andi.l #$fffffffc,d0
 move.l 8(a0),d1
 addq.l #3,d1
 andi.l #$fffffffc,d1
 add.l d1,d0
 move.l 20(a0),d1
 lsl.l #2,d1
 add.l d1,d0
 addi.l #28,d0
 adda.l d0,a0
 lea 0(a4,d5.l),a1
search
 move.l a1,d0
 sub.l a0,d0
 cmpi.l #5,d0
 blo.w close
 cmpi.l #$73617665,(a0)
 bne.w next
 cmpi.b #'d',4(a0)
 beq.w found
next
 addq.l #1,a0
 bra.w search
found
 move.b #'t',(a0)
 move.l d6,d1
 moveq #0,d2
 moveq #-1,d3
 jsr DOS_SEEK(a6)
 cmpi.l #-1,d0
 beq.w close
 move.l d6,d1
 move.l a4,d2
 move.l d4,d3
 jsr dos.WRITE(a6)
 cmp.l d4,d0
 bne.w close
 moveq #0,d7
close
 move.l d6,d1
 jsr dos.CLOSE(a6)
library
 movea.l a6,a1
 movea.l 4.w,a6
 jsr exec.CLOSE_LIBRARY(a6)
done
 move.l d7,d0
 movem.l (sp)+,d1-d7/a0-a6
 rts
 .bend
.endsection
.section data,kind=data
DosName .byte "dos.library",0
Metadata .byte "Work:cache/provider-0000.ofi",0
.endsection
.section bss,kind=bss
.align 4
Buffer .res byte,65536
.endsection
.output "patch-cfg.hunk",format=hunk,sections=entry,data,bss
.endmodule
"#;

pub(super) fn patcher(root: &Path, dir: &Path) -> Vec<u8> {
    let input = dir.join("patch-cfg.asm");
    fs::write(
        &input,
        PATCH.replace("SOURCE_BYTES", &SOURCE_BYTES.to_string()),
    )
    .unwrap();
    let cli = Cli::parse_from([
        "opforge".to_owned(),
        input.to_string_lossy().into_owned(),
        "-M".to_owned(),
        root.join("native/motorola68000/amigaos")
            .to_string_lossy()
            .into_owned(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config)
        .expect("bounded guest CFP corruption helper");
    fs::read(dir.join("patch-cfg.hunk")).unwrap()
}

#[test]
fn preparation_reuse_corruption_helper_host_assembles() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = scratch();
    assert!(!patcher(&root, &dir.0).is_empty());
}

pub(super) fn verify(artifacts: &std::collections::BTreeMap<PathBuf, Vec<u8>>) {
    let metadata = |phase: &str| {
        let parent = PathBuf::from(format!("Work/{phase}-cache"));
        let mut matches = artifacts.iter().filter(|(path, _)| {
            path.parent() == Some(parent.as_path())
                && path
                    .file_name()
                    .unwrap()
                    .to_string_lossy()
                    .starts_with("provider-")
                && path.extension().is_some_and(|extension| extension == "ofi")
        });
        let (_, bytes) = matches.next().expect("provider metadata snapshot");
        assert!(matches.next().is_none());
        bytes.as_slice()
    };
    let cold = configuration_program(metadata("cold"));
    for phase in ["warm", "changed", "rewarm", "parameter", "parameter-warm"] {
        assert_eq!(
            configuration_program(metadata(phase)),
            cold,
            "unchanged provider configuration: {phase}"
        );
    }
    // These phases force fresh writes after include edits, metadata removal,
    // and a stale-digest rejection. Check their records too, not just cold data
    // subsequently carried forward by reuse. Exact binary parity and rebuild
    // counters remain independently checked by the calling CLI test.
    for phase in [
        "include",
        "include-warm",
        "missing",
        "missing-warm",
        "corrupt",
        "corrupt-warm",
    ] {
        configuration_program(metadata(phase));
    }
    let valid = metadata("missing-warm");
    let damaged = metadata("damaged");
    let valid_cfg = configuration_program(valid);
    let damaged_cfg = configuration_program(damaged);
    assert_eq!(valid.len(), damaged.len());
    assert_eq!(
        &valid[52..60],
        &damaged[52..60],
        "stored payload digest stays unchanged"
    );
    let differences: Vec<_> = valid_cfg
        .iter()
        .zip(damaged_cfg)
        .filter(|(a, b)| a != b)
        .collect();
    assert_eq!(
        differences,
        [(&b's', &b't')],
        "one geometry-preserving CFP identifier change"
    );
}
