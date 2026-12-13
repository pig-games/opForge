//! Typed template tails share the same source, bytes and rejections on both editions.
use super::native_iterable_loops::{build_image, oracle, scratch};
use super::native_source_cases::{self, Case};
use super::*;

fn data_list_cases() -> Vec<Case> {
    let fixtures = [
        ("list-byte-macro", "Emit .macro List<byte> data\n .byte .len({.data}), .data\n.endmacro\n .Emit \"text\", $a0, 0\n", Some(b"\x06text\xa0\0".to_vec())),
        ("list-word-segment", "Emit .segment List<word> data\n .word .data\n.endsegment\n .Emit 1,{$abcd,{3,4}},65535\n", Some(vec![0,1,0xab,0xcd,0,3,0,4,255,255])),
        ("list-expr-segment", "Count .segment List<expr> items\n .byte .len({.items}), .items\n.endsegment\n .Count \"text\", $a0, 0\n .Count 1+2, {7,8}[1]\n", Some(b"\x03text\xa0\0\x02\x03\x08".to_vec())),
        ("list-index-loop", "Emit .macro List<byte> data\n .byte {.data}[0]\n .for item in {.data}\n .byte item\n .endfor\n.endmacro\n .Emit \"ab\",{3,4}\n", Some(b"aab\x03\x04".to_vec())),
        ("list-byte-statement", ".statement EMIT List<byte>:data\n .byte .len({.data}), .data\n.endstatement\n EMIT \"text\", $a0, 0 ; trailing\n", Some(b"\x06text\xa0\0".to_vec())),
        ("list-long-statement", ".statement EMIT List<long>:data\n .long .data\n.endstatement\n EMIT $89abcdef,1,{$ffffffff}\n", Some(vec![0x89,0xab,0xcd,0xef,0,0,0,1,255,255,255,255])),
        ("list-expr-statement", ".statement EMIT List<expr>:items\n .byte .items\n.endstatement\n EMIT later, 2+3, \"a,b\"\nlater .const 9\n", Some(b"\x09\x05a,b".to_vec())),
        ("list-forward", ".statement PACK byte:tag \",\" List<byte>:values\n .byte .tag, .len({.values}), .values\n.endstatement\n.macro Send(tag, List<byte> data)\n PACK .tag, .data\n.endmacro\n .Send tag=9, data=\"text\", $a0, 0\n .Send 8, {1,2}, {\"A,;\",{3,4}}, 5\n", Some(b"\x09\x06text\xa0\0\x08\x08\x01\x02A,;\x03\x04\x05".to_vec())),
        ("list-full-tail", "Emit .macro List<byte> data\n .byte .data\n.endmacro\n .Emit \"0123456789abcdef0123456789abcdef\"\n", Some(b"0123456789abcdef0123456789abcdef".to_vec())),
        ("list-many", "Emit .macro List<byte> data\n .byte .data\n.endmacro\n .Emit 0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15\n", Some((0..16).collect())),
        ("list-string-count", "Count .segment List<expr> items\n .byte .len({.items})\n.endsegment\n .Count \"text\", $a0, 0\n", Some(vec![3])),
        ("list-string-emit", "Count .segment List<expr> items\n .byte .items\n.endsegment\n .Count \"text\", $a0, 0\n", Some(b"text\xa0\0".to_vec())),
        ("list-expr-index", "Count .segment List<expr> items\n .byte .len({.items}), .items\n.endsegment\n .Count 1+2, {7,8}[1]\n", Some(vec![2,3,8])),
        ("list-index", "Emit .macro List<byte> data\n .byte {.data}[0]\n.endmacro\n .Emit \"ab\",{3,4}\n", Some(vec![97])),
        ("list-loop", "Emit .macro List<byte> data\n .for item in {.data}\n .byte item\n .endfor\n.endmacro\n .Emit 1,2,3\n", Some(vec![1,2,3])),
        ("list-warning", ".statement PACK List<byte>:values\n .guard .len({.values}) <= 2\n .warning \"long row\"\n .endguard\n .byte .values\n.endstatement\n PACK \"Hi\",0\n PACK 7\n", Some(b"Hi\0\x07".to_vec())),
        ("list-scalar-prefix", ".statement SEND byte:tag \",\" List<word>:values\n .word .tag, .values\n.endstatement\n SEND 3, 10,20,30\n", Some(vec![0,3,0,10,0,20,0,30])),
        ("list-bad-prefix", ".statement SEND byte:tag List<byte>:data\n .byte .data\n.endstatement\n .byte 9\n",None),
        ("list-empty-statement", ".statement EMIT List<byte>:data\n .byte 1\n.endstatement\n EMIT\n", None),
        ("list-long-overflow", ".statement EMIT List<long>:data\n .byte 1\n.endstatement\n EMIT $100000000\n", None),
        ("list-bad-word", "Emit .macro List<word> data\n .byte 1\n.endmacro\n .Emit 65536\n", None),
        ("list-bad-number", "Emit .macro List<byte> data\n .byte 1\n.endmacro\n .Emit 1+2\n", None),
        ("list-literal-count", ".byte .len({\"text\",160,0})\n", Some(vec![3])),
        ("list-literal-loop", "Emit .macro\n .for item in {1,2,3}\n .byte item\n .endfor\n.endmacro\n .Emit\n", Some(vec![1,2,3])),
        ("list-segment-loop", "Emit .segment List<byte> data\n .for item in {.data}\n .byte item\n .endfor\n.endsegment\n .Emit 1,2,3\n", Some(vec![1,2,3])),
        ("list-statement-loop", ".statement NEXTROW List<byte>:data\n .for item in {.data}\n .byte item\n .endfor\n.endstatement\n NEXTROW 1,2,3\n", Some(vec![1,2,3])),
        ("list-loop-constant", "Emit .macro List<byte> data\n .for item in {.data}\n .byte 9\n .endfor\n.endmacro\n .Emit 1,2,3\n", Some(vec![9,9,9])),
        ("list-string-len", ".byte .len({\"ab\"})\n", Some(vec![1])),
        ("list-string-scalar", ".byte .len({\"A\",3})\n", Some(vec![2])),
        ("list-overflow", "Emit .macro List<byte> data\n .byte 1\n.endmacro\n .Emit {0,256}\n", None),
        ("list-string-word", ".statement EMIT List<word>:data\n .byte 1\n.endstatement\n EMIT \"bad\"\n", None),
        ("list-empty", "Emit .segment List<byte> data\n .byte 1\n.endsegment\n .Emit {}\n", None),
        ("list-nonfinal", "Emit .macro List<byte> data, x\n.endmacro\n .byte 1\n", None),
        ("list-default", "Emit .macro List<byte> data=3\n.endmacro\n .byte 1\n", None),
        ("list-bad-expr", "Emit .macro List<expr> data\n .byte 1\n.endmacro\n .Emit 1,2+\n", None),
        ("list-overload", ".statement EMIT List<byte>:a\n .byte 1\n.endstatement\n.statement EMIT byte:x\n .byte 2\n.endstatement\n EMIT 1\n", None),
        ("list-hole", ".statement EMIT List<byte>:a\n .byte 1\n.endstatement\n EMIT 1,,3\n", None),
    ];
    let mut cases: Vec<Case> = fixtures
        .into_iter()
        .map(|(name, body, expected)| Case {
            name: name.into(),
            cpu: "68020".into(),
            files: vec![("entry.asm", format!(".cpu 68020\n.org 0\n{body}.end\n"))],
            expected,
        })
        .collect();
    cases.push(Case {
        name: "list-import".into(),
        cpu: "68020".into(),
        files: vec![
            ("entry.asm", ".module app\n.cpu 68020\n.use provider (EMIT as SEND)\n SEND \"abc\",0\n.endmodule\n".into()),
            ("provider.asm", ".module provider\n.cpu 68020\n.pub\n.statement EMIT List<byte>:data\n .byte .data\n.endstatement\n.endmodule\n".into()),
        ],
        expected: Some(b"abc\0".to_vec()),
    });
    cases
}

#[test]
fn native_data_lists_rust_oracles() {
    let dir = scratch();
    for case in data_list_cases() {
        match case.expected {
            Some(bytes) => assert_eq!(
                super::native_active_includes::live_oracle(&dir.0, &case.files),
                bytes,
                "{}",
                case.name
            ),
            None => assert!(oracle(&dir.0, &case.files[0].1).is_err(), "{}", case.name),
        }
    }
}

#[test]
#[ignore = "requires configured FS-UAE; active typed data lists and rejected calls"]
fn native_data_lists_fs_uae() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let dir = scratch();
    let image = std::env::var_os("OPFORGE_MACRO_IMAGE")
        .map(|path| fs::read(path).unwrap())
        .unwrap_or_else(|| build_image(&root, &dir.0));
    let packages = crate::native_package_build::test_family_packages(&["motorola68000"]);
    let files = packages
        .iter()
        .map(|(name, bytes)| OpforgeNativeCliGuestFile {
            relative_path: name,
            bytes,
        })
        .collect::<Vec<_>>();
    native_source_cases::run_source_language_batch_with_packages(
        &root,
        &image,
        &data_list_cases(),
        48,
        &files,
    );
}
