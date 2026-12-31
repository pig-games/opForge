//! Interleaved prepared pages and privately published include blocks.
use super::{initialized_blocks, PrivateCase, PRIVATE_OUTPUTS};

pub(super) const EVICTION: &str = "private-prepared-page-read-append-eviction";
pub(super) const INCLUDES: &str = "private-prepared-page-include-publication";

pub(super) const FALLBACK: &str = "private-active-include-reference-fallback-once";
pub(super) const PUBLISHED: &str = "private-active-include-publication-once";

enum Fillers {
    Replay,
    Publish,
}

pub(super) fn cases() -> [PrivateCase; 2] {
    [case(Fillers::Replay), case(Fillers::Publish)]
}

// Private replay can materialize macro includes. Keep the original chain to
// check that path. To exercise ordinary page eviction, give the fillers no
// local CPU reset and order independent suppliers from the root. This forces
// reads of the prepared suffix between appends across the four-page cache.
fn case(fillers: Fillers) -> PrivateCase {
    const FILLERS: [&str; 5] = [
        "library/filler0.asm",
        "library/filler1.asm",
        "library/filler2.asm",
        "library/filler3.asm",
        "library/filler4.asm",
    ];
    const SUPPLIERS: [&str; 5] = [
        "library/private0.asm",
        "library/private1.asm",
        "library/private2.asm",
        "library/private3.asm",
        "library/private4.asm",
    ];
    const PAYLOADS: [&str; 5] = [
        "library/parts/payload0.inc",
        "library/parts/payload1.inc",
        "library/parts/payload2.inc",
        "library/parts/payload3.inc",
        "library/parts/payload4.inc",
    ];
    let (name, accepted_modules, imports, reset) = match fillers {
        Fillers::Replay => (
            EVICTION,
            5,
            (0..5)
                .map(|i| format!(".use filler{i}\n.use private{i}\n"))
                .collect::<String>(),
            "",
        ),
        Fillers::Publish => (INCLUDES, 10, ".use private4\n".into(), ".cpu 68020\n"),
    };
    let mut files = vec![(
        "entry.asm",
        format!(".module main\n.cpu 68020\n{imports}.section code,kind=code\n.byte private4.VALUE\n.endsection\n.region ram,0,$3ffff\n.place code in ram\n.output \"build/module.bin\",format=bin,sections=code\n.output \"build/module.hunk\",format=hunk,sections=code\n.endmodule\n"),
    )];
    for index in 0..5 {
        let mut dependency = String::new();
        let mut supplier_input = String::new();
        if matches!(fillers, Fillers::Publish) {
            if index != 0 {
                dependency = format!(".use private{}\n", index - 1);
            }
            supplier_input = format!(".use filler{index}\n");
        }
        files.push((FILLERS[index], format!(
            ".module filler{index}\n{reset}{dependency}.priv\nLOAD .macro file\n.include .file\n.endmacro\n.section code,kind=code\n.LOAD \"parts/payload{index}.inc\"\n.endsection\n.endmodule\n"
        )));
        files.push((SUPPLIERS[index], format!(
            ".module private{index}\n.cpu 68020\n{supplier_input}.pub\nVALUE .const {index}\n.section code,kind=code\n.long {index}\n.endsection\n.endmodule\n"
        )));
        let values = vec![(0x40 + index).to_string(); 16].join(",");
        files.push((PAYLOADS[index], format!(".byte {values}\n").repeat(2048)));
    }
    PrivateCase {
        name,
        files,
        accepted_modules,
    }
}

// Only the provider's CPU reset changes. The active include must use the
// invocation directory exactly once during either private or ordinary replay.
pub(super) fn active_includes() -> [PrivateCase; 2] {
    let outputs = PRIVATE_OUTPUTS;
    [(FALLBACK, "", 0), (PUBLISHED, ".cpu 68020\n", 1)].map(|(name, reset, accepted_modules)| {
        PrivateCase {
            name,
            files: vec![
                ("entry.asm", format!(".module main\n.cpu 68020\n.use provider\n.section code,kind=code\n.long provider.entry\n.endsection\n.section data,kind=data\n.byte $55\n.endsection\n{outputs}")),
                ("library/provider.asm", format!(".module provider\n{reset}.priv\nLOAD .macro file\n.include .file\n.endmacro\n.pub\n.section code,kind=code\nentry .block\n.LOAD \"parts/payload.inc\"\n.byte $6b\n.bend\n.endsection\n.endmodule\n")),
                ("library/parts/payload.inc", ".byte $7a\n".into()),
                // Invocation-relative resolution must not use the root copy.
                ("parts/payload.inc", ".byte $99\n".into()),
            ],
            accepted_modules,
        }
    })
}

pub(super) fn check_binary(binary: &[u8]) {
    let mut expected = Vec::new();
    for index in 0u32..5 {
        expected.extend(std::iter::repeat_n(0x40 + index as u8, 64 * 512));
        expected.extend(index.to_be_bytes());
    }
    expected.push(4);
    assert_eq!(
        binary, expected,
        "include payload must execute exactly once"
    );
    assert!(binary.len() > 4 * 32768);
}

pub(super) fn check_objects<'a>(name: &str, images: impl Iterator<Item = &'a [u8]>) {
    let mut missing = std::collections::BTreeSet::new();
    match name {
        PUBLISHED => {
            missing.insert(vec![0x7a, 0x6b]);
        }
        EVICTION | INCLUDES => {
            // The five suppliers always contribute one long each. Only
            // the fully private graph also publishes the five filler pages.
            for i in 0u32..5 {
                missing.insert(i.to_be_bytes().to_vec());
                if name == INCLUDES {
                    missing.insert(vec![0x40 + i as u8; 32768]);
                }
            }
        }
        _ => return,
    }
    for image in images {
        let blocks = initialized_blocks(image);
        assert_eq!(blocks.len(), 1, "{name}");
        assert!(
            missing.remove(blocks[0]),
            "{name}: unexpected or repeated payload"
        );
    }
    assert!(missing.is_empty(), "{name}: missing payloads");
}
