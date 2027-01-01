//! Fixed signed PC fields can move if all possible displacements fit.
use super::{private_oracle, private_pipeline_native_cases, PrivateCase, PRIVATE_OUTPUTS};

const SAME_FRAGMENT: &str = r#"entry .block
backward
 .word $2468
 dbra d0,forward
 dbf d7,backward
 dbra d3,backward+2
forward
 dbf d5,forward
 rts
.bend
"#;

fn case(name: &'static str, body: &str, accepted_modules: u32) -> PrivateCase {
    PrivateCase {
        name,
        accepted_modules,
        files: vec![
            ("entry.asm", format!(".module main\n.cpu 68020\n.use worker\n.section code,kind=code\n.long worker.entry\n.endsection\n.section data,kind=data\n.word $1122\n.endsection\n{PRIVATE_OUTPUTS}")),
            // This mandatory dependency moves the worker away from its private
            // origin. Its raw bytes and the root pointer are checked by Rust.
            ("library/base.asm", ".module base\n.cpu 68020\n.section code,kind=code\n.word $1357\n.endsection\n.endmodule\n".into()),
            ("library/worker.asm", format!(".module worker\n.cpu 68020\n.use base\n.pub\n.section code,kind=code\n{body}.endsection\n.endmodule\n")),
        ],
    }
}

pub(super) fn cases() -> Vec<PrivateCase> {
    vec![
        case("private-pc-cancel-same-fragment", SAME_FRAGMENT, 2),
        // A change of padding must update the stored displacement from 6 to 4.
        case(
            "private-pc-cancel-cross-align",
            "entry .block\n dbra d2,target\n .align 8\ntarget\n rts\n.bend\n",
            2,
        ),
        // The signed field can refer to a different owner in this section.
        case(
            "private-pc-cancel-cross-block",
            "entry .block\n dbf d6,target\n rts\n.bend\ntarget .block\n rts\n.bend\n",
            2,
        ),
        // PC bias leaves a two-byte gap plus 0..7 bytes of padding.
        // Both actual links fit. Only the first bound fits for every layout.
        case(
            "private-pc-cancel-signed-fit",
            "entry .block\n dbra d2,target+32758\n .align 8\ntarget\n rts\n.bend\n",
            2,
        ),
        case(
            "private-pc-cancel-signed-limit",
            "entry .block\n dbra d2,target+32759\n .align 8\ntarget\n rts\n.bend\n",
            1,
        ),
        // A positional expression needs an exact anchor, even when its value
        // currently coincides with the instruction's address.
        case(
            "private-pc-cancel-unanchored-pc",
            "entry .block\n dbra d1,$\n rts\n.bend\n",
            1,
        ),
    ]
}

pub(super) fn check(name: &str, binary: &[u8]) {
    assert!(
        binary.starts_with(&[0x13, 0x57]),
        "dependency must precede the moved worker"
    );
    assert!(binary.ends_with(&[0x11, 0x22]));
    if name == "private-pc-cancel-same-fragment" {
        assert_eq!(&binary[2..4], [0x24, 0x68]);
        for register_bits in [0xc8, 0xcf, 0xcb, 0xcd] {
            assert!(
                binary
                    .windows(2)
                    .any(|bytes| bytes == [0x51, register_bits]),
                "counter register encoding must survive placement"
            );
        }
        return;
    }
    let field: u32 = match name {
        "private-pc-cancel-cross-align" => 0x51ca_0004,
        "private-pc-cancel-cross-block" => 0x51ce_0004,
        "private-pc-cancel-signed-fit" => 0x51ca_7ffa,
        "private-pc-cancel-signed-limit" => 0x51ca_7ffb,
        "private-pc-cancel-unanchored-pc" => 0x51c9_fffe,
        _ => panic!("missing displacement check for {name}"),
    };
    assert_eq!(&binary[2..6], field.to_be_bytes(), "{name}");
}

pub(super) fn object_counts(name: &str) -> Option<(usize, usize)> {
    let count = match name.strip_prefix("private-pc-cancel-")? {
        "unanchored-pc" | "signed-limit" => 1,
        "same-fragment" | "cross-align" | "cross-block" | "signed-fit" => 2,
        _ => panic!("missing object count for {name}"),
    };
    Some((0, count))
}

pub(super) fn check_objects<'a>(name: &str, images: impl Iterator<Item = &'a [u8]>) {
    let (stored, addend): (u32, u32) = match name {
        "private-pc-cancel-cross-align" => (0x51ca_0006, 0),
        "private-pc-cancel-cross-block" => (0x51ce_0004, 0),
        "private-pc-cancel-signed-fit" => (0x51ca_7ffc, 32758),
        _ => return,
    };
    let mut found = false;
    for image in images {
        let blocks = super::initialized_blocks(image);
        if blocks == [0x1357u16.to_be_bytes()] {
            continue;
        }
        assert!(!found, "duplicate worker for {name}");
        found = true;
        assert_eq!(blocks.len(), 2);
        assert_eq!(&blocks[0][..4], stored.to_be_bytes(), "{name}");
        assert_eq!(blocks[1], [0x4e, 0x75]);
        // One signed big-endian word at block 1 + 2, targeting block 2.
        assert_eq!(image[16..20], 1u32.to_be_bytes());
        let offset = u32::from_be_bytes(image[20..24].try_into().unwrap()) as usize;
        let row = [1, 2, 2, addend, 2, 0xffff_fffc, 0].map(u32::to_be_bytes);
        assert_eq!(&image[offset..offset + 28], row.as_flattened(), "{name}");
    }
    assert!(found, "missing worker for {name}");
}

#[test]
fn module_pc_cancellation_live_rust_oracles() {
    for case in cases() {
        private_oracle(&case);
    }
}

#[test]
#[ignore = "requires instrumented compact CLI; signed PC fields and conservative fallback"]
fn native_module_pc_cancellation_disk_progress() {
    private_pipeline_native_cases(true, true, cases());
}
