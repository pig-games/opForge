//! Compiled objects retain whole owners and follow only live relocation edges.
use super::{private_oracle, private_pipeline_native_cases, PrivateCase, PRIVATE_OUTPUTS};

fn cases() -> Vec<PrivateCase> {
    let mut cases = vec![
        PrivateCase {
            name: "direct-owners-transitive-and-inert",
            accepted_modules: 3,
            files: vec![
                (
                    "entry.asm",
                    format!(
                        r#".module main
.cpu 68020
.use consumer as worker
ALIAS = worker.entry
.section code,kind=code
.long ALIAS
.endsection
.section data,kind=data
.byte $55
.endsection
{PRIVATE_OUTPUTS}"#
                    ),
                ),
                (
                    "library/consumer.asm",
                    r#".module consumer
.cpu 68020
.use leaf
.use poison
.pub
.section code,kind=code
.long leaf.payload
entry .block
.long leaf.kept
.byte $a1
inside
.byte $a2
nested .block
.byte $a3
.bend
 rts
.bend
unused .block
.long poison.unused
.long $deadbeef
.bend
.endsection
.endmodule
"#
                    .into(),
                ),
                (
                    "library/leaf.asm",
                    r#".module leaf
.cpu 68020
.pub
.section code,kind=code
kept .block
.long tail
.byte $b1
.bend
tail .block
.byte $b2,$b3
.bend
unused .block
.long $bad0cafe
.bend
.endsection
.section data,kind=data
payload .block
.long $12345678
.bend
.endsection
.endmodule
"#
                    .into(),
                ),
                (
                    "library/poison.asm",
                    r#".module poison
.cpu 68020
.pub
.section code,kind=code
unused .block
.long $deadc0de
.bend
.endsection
.endmodule
"#
                    .into(),
                ),
            ],
        },
        // Only the imported object declares code/BSS. Root output and placement
        // must see those declarations without a manufactured carrier stream.
        PrivateCase {
            name: "direct-owners-imported-sections",
            accepted_modules: 1,
            files: vec![
                (
                    "entry.asm",
                    r#".module main
.cpu 68020
.use provider
.section entry,kind=code
start .block
.long provider.entry,provider.storage
.bend
.endsection
.region ram,0,$ffff
.place entry in ram
.place code in ram
.place bss in ram
.output "build/module.bin",format=bin,sections=entry,code
.output "build/module.hunk",format=hunk,sections=entry,code,bss
.endmodule
"#
                    .into(),
                ),
                (
                    "library/provider.asm",
                    r#".module provider
.cpu 68020
.pub
.section code,kind=code
entry .block
 rts
.bend
.endsection
.section bss,kind=bss
storage .block
.res byte,5
.bend
.endsection
.endmodule
"#
                    .into(),
                ),
            ],
        },
        // A root expansion reaches code through a captured public value alias.
        // It must not depend on the retired synthetic owner-wrapper identities.
        PrivateCase {
            name: "direct-owners-root-template-alias",
            accepted_modules: 1,
            files: vec![
                (
                    "entry.asm",
                    format!(
                        r#".module main
.cpu 68020
.use provider
.use provider (EMIT as out)
.section code,kind=code
.namespace inner
.out
.endnamespace
.endsection
.section data,kind=data
.byte $55
.endsection
{PRIVATE_OUTPUTS}"#
                    ),
                ),
                (
                    "library/provider.asm",
                    r#".module provider
.cpu 68020
.pub
EMIT .macro
.long provider.service
.endmacro
.section code,kind=code
service .block
 rts
.bend
unused .block
.long $deadc0de
.bend
.endsection
.endmodule
"#
                    .into(),
                ),
            ],
        },
        // The second import's ordinal, patch offset and target section differ.
        // Exact Hunk comparison protects relocation callbacks after source-ID
        // bookkeeping is removed; owner-zero data keeps both imports live.
        PrivateCase {
            name: "direct-owners-imported-hunk-fields",
            accepted_modules: 2,
            files: vec![
                (
                    "entry.asm",
                    r#".module main
.cpu 68020
.use consumer
.section code,kind=code
.long consumer.entry
.endsection
.section data,kind=data
.endsection
.section bss,kind=bss
.endsection
.region ram,0,$ffff
.place code in ram
.place data in ram
.place bss in ram
.output "build/module.bin",format=bin,sections=code,data
.output "build/module.hunk",format=hunk,sections=code,data,bss
.endmodule
"#
                    .into(),
                ),
                (
                    "library/consumer.asm",
                    r#".module consumer
.cpu 68020
.use leaf
.pub
.section code,kind=code
entry .block
 rts
.bend
.endsection
.section data,kind=data
.long 0,leaf.first,leaf.second+4
.endsection
.endmodule
"#
                    .into(),
                ),
                (
                    "library/leaf.asm",
                    r#".module leaf
.cpu 68020
.pub
.section code,kind=code
first .block
 rts
.bend
.endsection
.section bss,kind=bss
.res byte,8
second .block
.res byte,12
.bend
.endsection
.endmodule
"#
                    .into(),
                ),
            ],
        },
    ];
    let base = cases
        .iter()
        .find(|case| case.name == "direct-owners-imported-sections")
        .unwrap();
    let mut mixed = PrivateCase {
        name: "direct-owners-mixed-section-placement",
        accepted_modules: 1,
        files: base.files.clone(),
    };
    mixed.files[0].1 = mixed.files[0]
        .1
        .replace(".use provider", ".use earlier\n.use provider")
        .replace(".place bss in ram", ".place data in ram\n.place bss in ram")
        .replace("sections=entry,code", "sections=entry,code,data");
    mixed.files.extend([
        (
            "library/earlier.asm",
            r#".module earlier
.cpu 68020
LOAD .macro file
.include .file
.endmacro
.section data,kind=data
.LOAD "parts/payload.inc"
.endsection
.endmodule
"#
            .into(),
        ),
        ("library/parts/payload.inc", ".byte $44\n".into()),
    ]);
    cases.push(mixed);
    cases
}

pub(super) fn check(name: &str, binary: &[u8]) {
    if name == "direct-owners-root-template-alias" {
        assert_eq!(binary, [0x4e, 0x75, 0, 0, 0, 0, 0x55]);
    }
    if name == "direct-owners-transitive-and-inert" {
        for discarded in [0xdeadbeef_u32, 0xbad0cafe, 0xdeadc0de] {
            assert!(!binary
                .windows(4)
                .any(|bytes| bytes == discarded.to_be_bytes()));
        }
        assert!(binary.windows(3).any(|bytes| bytes == [0xa1, 0xa2, 0xa3]));
        assert!(binary.windows(2).any(|bytes| bytes == [0xb2, 0xb3]));
        assert!(binary
            .windows(4)
            .any(|bytes| bytes == 0x12345678_u32.to_be_bytes()));
    }
}

#[test]
fn direct_owner_live_rust_oracles() {
    for case in cases() {
        private_oracle(&case);
    }
}

#[test]
#[ignore = "requires configured FS-UAE and progress CLI; direct object owner closure"]
fn native_module_direct_owners_disk_progress() {
    private_pipeline_native_cases(true, true, cases());
}

#[test]
#[ignore = "requires configured FS-UAE and progress CLI; resident section completion"]
fn native_module_direct_owners_resident_progress() {
    let cases = cases()
        .into_iter()
        .filter(|case| {
            matches!(
                case.name,
                "direct-owners-imported-sections" | "direct-owners-mixed-section-placement"
            )
        })
        .collect();
    private_pipeline_native_cases(true, false, cases);
}
