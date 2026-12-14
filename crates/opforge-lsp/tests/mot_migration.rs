// SPDX-License-Identifier: GPL-3.0-or-later
#[path = "mot_migration/automatic.rs"]
mod automatic;
mod common;

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use common::lsp_client::{path_to_file_uri, LspTestClient};
use libopforge::asm::{Assembler, BinOutputSpec};
use libopforge::io::MemoryOutputSink;
use libopforge::SourceSyntax;
use serde_json::{json, Value};

struct Scratch(PathBuf);
impl Scratch {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let path = std::env::temp_dir().join(format!(
            "lsp-mot-{}-{nonce}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
}
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn client(root: &Path) -> LspTestClient {
    let mut client = LspTestClient::spawn().expect("spawn LSP server");
    client.initialize(json!({"opforgeLsp": {
        "roots": [root], "defaultSyntax": "mot", "defaultCpu": "68000",
        "validation": {"debounceMs": 0, "onSave": true}
    }}));
    client.notify("initialized", json!({}));
    client
}

fn open(client: &mut LspTestClient, uri: &str, text: &str) {
    client.notify(
        "textDocument/didOpen",
        json!({"textDocument": {
            "uri": uri, "languageId": "opforge", "version": 1, "text": text
        }}),
    );
}

fn actions(client: &mut LspTestClient, uri: &str, range: Value) -> Vec<Value> {
    client
        .request(
            "textDocument/codeAction",
            json!({
                "textDocument": {"uri": uri}, "range": range,
                "context": {"diagnostics": []}
            }),
        )
        .as_array()
        .expect("code action array")
        .clone()
}

fn range(start_line: usize, start: usize, end_line: usize, end: usize) -> Value {
    json!({"start": {"line": start_line, "character": start},
           "end": {"line": end_line, "character": end}})
}

// Convert UTF-16 protocol positions to Rust byte offsets, including astral comments.
fn offset(text: &str, position: &Value) -> usize {
    let line = position["line"].as_u64().unwrap() as usize;
    let units = position["character"].as_u64().unwrap() as usize;
    let start: usize = text.split_inclusive('\n').take(line).map(str::len).sum();
    let mut consumed = 0;
    for (index, ch) in text[start..].char_indices() {
        if consumed == units {
            return start + index;
        }
        assert_ne!(ch, '\n', "position exceeds line");
        consumed += ch.len_utf16();
    }
    assert_eq!(consumed, units);
    text.len()
}

fn apply(action: &Value, uri: &str, version: i64, text: &str, tokens: &[&str]) -> String {
    assert!(
        action["edit"].get("changes").is_none(),
        "use versioned edits: {action}"
    );
    let changes = action["edit"]["documentChanges"]
        .as_array()
        .expect("documentChanges");
    assert_eq!(changes.len(), 1);
    assert_eq!(
        changes[0]["textDocument"],
        json!({"uri": uri, "version": version})
    );
    let edits = changes[0]["edits"].as_array().expect("text edits");
    assert_eq!(edits.len(), tokens.len(), "one edit per token: {action}");
    let mut replacements: Vec<_> = edits
        .iter()
        .map(|edit| {
            let start = offset(text, &edit["range"]["start"]);
            let end = offset(text, &edit["range"]["end"]);
            assert!(
                tokens.contains(&&text[start..end]),
                "must replace only a directive token: {edit}"
            );
            (start, end, edit["newText"].as_str().unwrap())
        })
        .collect();
    replacements.sort_by_key(|edit| edit.0);
    for pair in replacements.windows(2) {
        assert!(pair[0].1 <= pair[1].0);
    }
    let mut result = text.to_owned();
    for (start, end, replacement) in replacements.into_iter().rev() {
        result.replace_range(start..end, replacement);
    }
    result
}

fn assemble(root: &Path) -> Vec<u8> {
    let sink = MemoryOutputSink::new();
    let specs = [BinOutputSpec {
        name: Some("/virtual/mot-result.bin".into()),
        range: None,
    }];
    let report = Assembler::builder(root)
        .source_syntax(SourceSyntax::Mot)
        .cpu_override("68000")
        .output_sink(&sink)
        .bin_specs(&specs)
        .default_outputs(false)
        .assemble()
        .expect("assemble migration result");
    assert_eq!(report.error_count(), 0, "{:?}", report.diagnostics());
    sink.bytes("/virtual/mot-result.bin").expect("binary bytes")
}

#[test]
fn address_register_move_edits_preserve_the_encoding() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.s");
    let original = "entry: MOVE.L D0,A1 ; save\n move.w d4,A2\n move.l d1,d0\n";
    fs::write(&main, original).unwrap();
    let baseline = assemble(&main);
    assert_eq!(baseline, [0x22, 0x40, 0x34, 0x44, 0x20, 0x01]);
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, original);
    let selection = actions(&mut client, &uri, range(0, 0, 2, 0));
    let action = selection
        .iter()
        .find(|a| a["title"] == "Convert selection to opForge notation")
        .expect("address register conversion");
    let converted = apply(action, &uri, 1, original, &["MOVE.L", "move.w"]);
    assert_eq!(
        converted,
        "entry: movea.l D0,A1 ; save\n movea.w d4,A2\n move.l d1,d0\n"
    );
    fs::write(&main, converted).unwrap();
    assert_eq!(assemble(&main), baseline);
    client.shutdown();
}

#[test]
fn mixed_tree_actions_preserve_bytes_and_follow_unsaved_utf16_selection() {
    let scratch = Scratch::new();
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR")).join("../opforge-cli/tests/mot");
    for name in ["main.asm", "middle.i", "leaf.i"] {
        fs::copy(fixture.join(name), scratch.0.join(name)).unwrap();
    }
    let middle = fs::read_to_string(scratch.0.join("middle.i")).unwrap();
    fs::write(
        scratch.0.join("middle.i"),
        format!(
            ".syntax opforge\n{}",
            middle
                .replace("DC.B", ".byte")
                .replace("INCLUDE", ".include")
        ),
    )
    .unwrap();
    let main = scratch.0.join("main.asm");
    let original = fs::read_to_string(&main).unwrap();
    let baseline = assemble(&main);
    assert_eq!(baseline, [0x12, 0x34, 0x56, 0x78, 0x9a, 0xbc]);
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, &original);
    let validation = client
        .wait_for_publish_diagnostics(&uri, Duration::from_secs(30))
        .expect("mixed tree validation result");
    assert_eq!(validation["diagnostics"], json!([]), "{validation}");
    let line = actions(&mut client, &uri, range(1, 10, 1, 10));
    let quick = line
        .iter()
        .find(|action| action["kind"] == "quickfix")
        .expect("line quickfix");
    assert!(!quick["diagnostics"][0]["data"]["fixits"]
        .as_array()
        .expect("migration fixit data")
        .is_empty());
    // A code action is returned to the client, never applied on its behalf.
    assert!(client
        .wait_for_notification("workspace/applyEdit", Duration::from_millis(30))
        .is_none());
    let rewritten = apply(quick, &uri, 1, &original, &["INCLUDE"]);
    assert!(rewritten.contains(".include \"middle.i\""));
    fs::write(&main, &rewritten).unwrap();
    assert_eq!(assemble(&main), baseline);
    fs::write(&main, &original).unwrap();

    let unsaved = original.replace(
        "last:  DC.B $9a,$bc",
        "last:  DC.B $9a,$bc ; 🦀 preserve comment",
    );
    client.notify(
        "textDocument/didChange",
        json!({"textDocument": {"uri": uri, "version": 7}, "contentChanges": [{"text": unsaved}]}),
    );
    let end = unsaved.lines().nth(2).unwrap().encode_utf16().count();
    let selection = actions(&mut client, &uri, range(0, 0, 2, end));
    let action = selection
        .iter()
        .find(|action| action["title"] == "Convert selection to opForge notation")
        .expect("selection migration action");
    assert_eq!(action["kind"], "refactor.rewrite");
    let converted = apply(action, &uri, 7, &unsaved, &["DC.B", "INCLUDE", "DC.B"]);
    assert!(converted.contains("; 🦀 preserve comment"));
    assert_eq!(
        fs::read_to_string(&main).unwrap(),
        original,
        "didChange must remain unsaved"
    );
    fs::write(&main, &unsaved).unwrap();
    let unsaved_bytes = assemble(&main);
    fs::write(&main, converted).unwrap();
    assert_eq!(assemble(&main), unsaved_bytes);
    assert_eq!(unsaved_bytes, baseline);

    for (version, header) in [(8, ".syntax opforge"), (9, ".cpu 6502")] {
        client.notify(
            "textDocument/didChange",
            json!({
                "textDocument": {"uri": uri, "version": version},
                "contentChanges": [{"text": format!("{header}\n{original}")}]
            }),
        );
        assert!(actions(&mut client, &uri, range(1, 0, 3, 0)).is_empty());
    }
    client.shutdown();
}

#[test]
fn quoted_data_and_padding_are_grouped_without_touching_legacy_neighbors() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.asm");
    let text = include_str!("../../opforge-cli/tests/mot_strings/main.asm");
    fs::write(&main, text).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, text);
    let group = actions(&mut client, &uri, range(0, 0, 5, 0));
    let action = group
        .iter()
        .find(|action| action["kind"] == "refactor.rewrite")
        .unwrap();
    let rewritten = apply(action, &uri, 1, text, &["*", "*", "*", "DC.B", "EVEN"]);
    assert_eq!(
        rewritten,
        text.replacen('*', ";", 1)
            .replace("\n*", "\n;")
            .replacen("DC.B", ".byte", 1)
            .replacen("EVEN", ".fill byte, $ & 1, 0", 1)
    );
    let bytes = assemble(&main);
    assert_eq!(bytes, b"A,B;C * D\x00x;*,\xff\x00\x01\x02Z\x00");
    fs::write(&main, rewritten).unwrap();
    assert_eq!(assemble(&main), bytes);

    let invalid = text.replacen("      EVEN", "mark: EVEN", 1);
    client.notify(
        "textDocument/didChange",
        json!({"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": invalid}]}),
    );
    let blocked = actions(&mut client, &uri, range(0, 0, 5, 0));
    assert!(blocked.iter().any(|a| a["disabled"]["reason"]
        .as_str()
        .is_some_and(|s| s.contains("label"))));
    assert!(blocked.iter().all(|a| a.get("edit").is_none()));
    client.shutdown();
}

#[test]
fn unsaved_user_statement_blocks_a_lookalike_directive() {
    let scratch = Scratch::new();
    let uri = path_to_file_uri(&scratch.0.join("main.asm"));
    let mut client = client(&scratch.0);
    open(&mut client, &uri, "    EVEN\n");
    assert!(actions(&mut client, &uri, range(0, 5, 0, 5))
        .iter()
        .any(|a| a["kind"] == "quickfix"));
    let text = ".statement EVEN\n .byte $23\n.endstatement\n    EVEN\n";
    client.notify(
        "textDocument/didChange",
        json!({"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": text}]}),
    );
    let blocked = actions(&mut client, &uri, range(3, 0, 3, 8));
    assert!(
        blocked.iter().any(|a| a["disabled"]["reason"]
            .as_str()
            .is_some_and(|s| s.contains("statement"))),
        "{blocked:?}"
    );
    assert!(blocked.iter().all(|a| a.get("edit").is_none()));
    client.shutdown();
}

#[test]
fn unsupported_selection_is_disabled_and_editor_syntax_defaults_revalidate() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.asm");
    let text = "    INCLUDE \"leaf.i\"\n    DS.B 2\n    DCB.B 3,$7f\n";
    fs::write(&main, text).unwrap();
    fs::write(scratch.0.join("leaf.i"), "    DC.B $12\n").unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, text);
    // An unsupported line elsewhere must not suppress a safe cursor fix.
    assert!(actions(&mut client, &uri, range(0, 6, 0, 6))
        .iter()
        .any(|a| a["kind"] == "quickfix"));
    let blocked = actions(&mut client, &uri, range(0, 0, 1, 10));
    let action = blocked
        .iter()
        .find(|action| action["title"] == "Convert selection to opForge notation")
        .expect("disabled selection action");
    assert!(!action["disabled"]["reason"]
        .as_str()
        .expect("disabled reason")
        .is_empty());
    assert!(
        action.get("edit").is_none(),
        "blocked selection cannot contain edits"
    );

    // A module may implement the call. A spelling alone cannot authorize an edit.
    let repeat = actions(&mut client, &uri, range(2, 0, 2, 14));
    assert!(repeat.iter().all(|a| a.get("edit").is_none()));
    assert!(repeat.iter().any(|a| a["disabled"]["reason"]
        .as_str()
        .is_some_and(|s| s.contains("DCB.B"))));

    // Use a supported tree to isolate configuration validation from DS.B support.
    let supported = "    INCLUDE \"leaf.i\"\n";
    client.notify("textDocument/didChange", json!({"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": supported}]}));
    let deadline = std::time::Instant::now() + Duration::from_secs(30);
    loop {
        assert!(
            std::time::Instant::now() < deadline,
            "MOT default did not validate include tree"
        );
        if let Some(publish) = client.wait_for_publish_diagnostics(&uri, Duration::from_millis(250))
        {
            if publish["diagnostics"] == json!([]) {
                break;
            }
        }
    }
    client.notify(
        "workspace/didChangeConfiguration",
        json!({"settings": {"opforgeLsp": {"defaultSyntax": "opforge"}}}),
    );
    let deadline = std::time::Instant::now() + Duration::from_secs(30);
    loop {
        assert!(
            std::time::Instant::now() < deadline,
            "opforge default must reject bare INCLUDE"
        );
        if let Some(publish) = client.wait_for_publish_diagnostics(&uri, Duration::from_millis(250))
        {
            if publish["diagnostics"]
                .as_array()
                .is_some_and(|diagnostics| {
                    diagnostics.iter().any(|diagnostic| {
                        diagnostic["severity"] == 1 && diagnostic["range"]["start"]["line"] == 0
                    })
                })
            {
                break;
            }
        }
    }
    client.shutdown();
}

const LIBRARY: &str = include_str!("../../../support/compat/mot.i");
const PREVIEW: &str = "opforge/previewStatementExpansion";

fn expansion_request(client: &mut LspTestClient, uri: &str, line: usize) -> Value {
    let offered = actions(client, uri, range(line, 1, line, 1));
    let action = offered
        .iter()
        .find(|action| action["kind"] == "refactor.inline")
        .unwrap_or_else(|| panic!("missing inline action: {offered:?}"));
    assert_eq!(action["title"], "Expand statement in place");
    assert!(action.get("edit").is_none());
    assert_eq!(
        action["command"]["command"],
        "opforge.previewStatementExpansion"
    );
    action["command"]["arguments"][0].clone()
}

#[test]
fn preview_live_statement_calls_and_reassemble_edits() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.s");
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let original = ".module main\r\n.use compat.mot (EVEN as PAD, DCB.B)\r\n .byte 1\r\n PAD ; 🦀\r\n\tDCB.B 2,1  ; data\r\n.endmodule\r\n";
    fs::write(&main, original).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, original);
    let old = expansion_request(&mut client, &uri, 4);
    let live = original.replace("2,1", "3,$7f");
    client.notify(
        "textDocument/didChange",
        json!({
            "textDocument":{"uri":uri,"version":7},"contentChanges":[{"text":live}]
        }),
    );
    assert!(client.request(PREVIEW, old)["disabled"]["reason"].is_string());
    let request = expansion_request(&mut client, &uri, 4);
    let preview = client.request(PREVIEW, request);
    assert_eq!(preview["before"], "\tDCB.B 3,$7f  ; data", "{preview}");
    assert_eq!(preview["after"], "\t.fill byte, 3, $7f  ; data");
    let edited = apply(&preview, &uri, 7, &live, &["DCB.B 3,$7f"]);
    client.notify(
        "textDocument/didChange",
        json!({
            "textDocument":{"uri":uri,"version":8},"contentChanges":[{"text":edited}]
        }),
    );
    let request = expansion_request(&mut client, &uri, 3);
    let preview = client.request(PREVIEW, request);
    assert_eq!(preview["after"], " .fill byte, $ & 1, 0 ; 🦀", "{preview}");
    let result = apply(&preview, &uri, 8, &edited, &["PAD"]);
    assert_eq!(
        result,
        live.replace(" PAD ;", " .fill byte, $ & 1, 0 ;")
            .replace("DCB.B 3,$7f", ".fill byte, 3, $7f")
    );
    assert_eq!(fs::read_to_string(&main).unwrap(), original);
    client.shutdown();
    for text in [live, edited, result] {
        fs::write(&main, text).unwrap();
        assert_eq!(assemble(&main), [1, 0, 127, 127, 127]);
    }
}

#[test]
fn preview_section_keeps_switching_in_the_selected_profile() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.s");
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let original = ".syntax mot\n.module main\n.use compat.mot (SECTION as Switch)\n.region ram,0,$ff\nMotSwitchSection .segment\n .error \"caller helper\"\n.endsegment\n Switch gfx,DaTa ; pixels\n .byte $23,0\n Switch text,CODE\n nop\n.endsection\n.place gfx in ram\n.place text in ram\n.output \"result.bin\",format=bin,sections=gfx,text\n.endmodule\n";
    fs::write(&main, original).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, original);
    let mut request = expansion_request(&mut client, &uri, 7);
    request["range"] = json!({"start":{"line":7,"character":0},"end":{"line":8,"character":0}});
    request["verifyBinary"] = json!(true);
    let preview = client.request(PREVIEW, request.clone());
    assert_eq!(
        preview["after"],
        original.replace(
            " Switch gfx,DaTa",
            " __mot_section_open :?= 0\n .if (__mot_section_open)\n     .endsection\n .endif\n __mot_section_open := 1\n .section gfx,kind=data,memory=any,autoclose"
        ),
        "{preview}"
    );
    let edited = apply(&preview, &uri, 1, original, &["Switch gfx,DaTa"]);
    assert_eq!(edited, preview["after"]);
    assert_eq!(
        preview["binaryComparison"],
        json!({"equal":true,"bytes":4}),
        "{preview}"
    );
    // A changed private body invalidates the reviewed expansion too.
    open(
        &mut client,
        &path_to_file_uri(&scratch.0.join("mot.i")),
        &LIBRARY.replace("__mot_section_open := 1", "__mot_section_open := 0"),
    );
    let rejected = client.request(PREVIEW, request);
    assert!(rejected.get("edit").is_none(), "{rejected}");
    assert!(rejected["disabled"]["reason"].is_string(), "{rejected}");
    client.shutdown();
    assert!(!scratch.0.join("result.bin").exists());
}

#[test]
fn preview_requires_active_reviewed_definition_and_valid_call() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.s");
    let module = scratch.0.join("mot.i");
    fs::write(&module, LIBRARY).unwrap();
    let qualified = ".module main\n.use compat.mot as m\n m.DCB.B 2,42\n.endmodule\n";
    fs::write(&main, qualified).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, qualified);
    let params = expansion_request(&mut client, &uri, 2);
    let preview = client.request(PREVIEW, params.clone());
    assert_eq!(preview["after"], " .fill byte, 2, 42", "{preview}");

    // Identical module name and signature, different body in the open editor.
    let module_uri = path_to_file_uri(&module);
    open(
        &mut client,
        &module_uri,
        &LIBRARY.replace(".count, .value", ".count, 0"),
    );
    let rejected = client.request(PREVIEW, params);
    assert!(
        rejected["disabled"]["reason"]
            .as_str()
            .unwrap()
            .contains("definition"),
        "{rejected}"
    );
    assert!(rejected.get("edit").is_none());
    client.notify(
        "textDocument/didClose",
        json!({"textDocument":{"uri":module_uri}}),
    );

    for (i, (header, imports, body)) in [
        ("", ".use compat.mot (*)", " DCB.B 2, 1"),
        ("", ".use compat.mot (*)\n .byte 1", " DC.W 2\n"),
        ("", ".use compat.mot (*)\n .byte 1,2", " CNOP 0,4\n"),
        ("", ".use compat.mot (*)", "mark: EVEN"),
        ("", ".use compat.mot (DCB.B as REP)", " REP 0,1"),
        ("", "", " EVEN extra"),
        (
            "",
            ".use compat.mot (*)\n.macro helper",
            " EVEN\n.endmacro\n .helper",
        ),
        (".syntax opforge\n", ".use compat.mot (*)", " EVEN"),
        ("", ".use compat.mot (*)\n .cpu 6502", " EVEN"),
        ("", ".use compat.mot (*)\n .if 0", " EVEN\n .endif"),
        ("", ".use compat.mot (*)", " EVEN\n .unknown_directive"),
    ]
    .into_iter()
    .enumerate()
    {
        let prefix = format!("{header}.module main\n{imports}\n");
        let index = prefix.lines().count();
        let text = format!("{prefix}{body}\n.endmodule\n");
        let version = i + 2;
        client.notify(
            "textDocument/didChange",
            json!({
                "textDocument":{"uri":uri,"version":version},"contentChanges":[{"text":text}]
            }),
        );
        let response = client.request(
            PREVIEW,
            json!({"textDocument":{"uri":uri,"version":version},"line":index}),
        );
        assert!(
            response["disabled"]["reason"].is_string() && response.get("edit").is_none(),
            "{text}: {response}"
        );
        if !body.contains('\n') && !imports.contains(".if") {
            assert!(
                actions(&mut client, &uri, range(index, 1, index, 1))
                    .iter()
                    .all(|a| a["kind"] != "refactor.inline"),
                "{text}"
            );
        }
    }
    client.shutdown();
}

#[test]
fn preview_with_workspace_module_path_and_source_output_writes_nothing() {
    let scratch = Scratch::new();
    let library = Scratch::new();
    fs::write(library.0.join("mot.i"), LIBRARY).unwrap();
    let main = scratch.0.join("main.s");
    let output = scratch.0.join("result.bin");
    let text = format!(".syntax mot\n.module main\n.use compat.mot (*)\n.region ram, $1000, $10ff\n.section code\n .byte 1\n EVEN\n.endsection\n.place code in ram\n.output \"{}\", format=bin, sections=code\n.endmodule\n",output.display());
    fs::write(&main, &text).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = LspTestClient::spawn().unwrap();
    client.initialize(json!({"opforgeLsp":{
        "roots":[scratch.0], "modulePaths":[library.0],
        "defaultSyntax":"opforge", "defaultCpu":"68000"
    }}));
    client.notify("initialized", json!({}));
    open(&mut client, &uri, &text);
    let mut request = expansion_request(&mut client, &uri, 6);
    request.as_object_mut().unwrap().remove("line");
    request["wholeFile"] = json!(true);
    request["verifyBinary"] = json!(true);
    let response = client.request(PREVIEW, request);
    assert!(
        response["after"]
            .as_str()
            .unwrap_or_default()
            .contains(" .fill byte, $ & 1, 0"),
        "{response}"
    );
    assert_eq!(
        response["binaryComparison"],
        json!({"equal":true,"bytes":2}),
        "{response}"
    );
    client.shutdown();
    assert!(!output.exists());
}

#[test]
fn multiline_preview_preserves_guards_indentation_and_comments() {
    let scratch = Scratch::new();
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let main = scratch.0.join("main.s");
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    let mut text = ".module main\r\n.use compat.mot (*)\r\n .byte 1,2,3\r\n\tCNOP 0,4\r\n\tDC.W $4e7a,$1809, 3,4,5,6,7,8,9,10\r\n\tDC.L $89abcdef,1\r\n\tDCB.W 2,$abcd\r\n\tDCB.L 2,$fedcba98 ; 🦀\r\n\tDS.W 2\r\n.endmodule\r\n".to_string();
    fs::write(&main, &text).unwrap();
    let expected = assemble(&main);
    open(&mut client, &uri, &text);
    // Expand bottom-up to keep the original physical line indices.
    for (offset, (call, result)) in [
        ("DS.W 2", ".res word, 2, 0"),
        ("DCB.L 2,$fedcba98", ".fill long, 2, $fedcba98 ; 🦀"),
        ("DCB.W 2,$abcd", ".fill word, 2, $abcd"),
        ("DC.L $89abcdef,1", ".long .checked($89abcdef, 1)"),
        (
            "DC.W $4e7a,$1809, 3,4,5,6,7,8,9,10",
            ".word .checked($4e7a, $1809, 3, 4, 5, 6, 7, 8, 9, 10)",
        ),
        ("CNOP 0,4", ".fill byte, (0 - $) & (4 - 1), 0"),
    ]
    .into_iter()
    .enumerate()
    {
        let request = expansion_request(&mut client, &uri, 8 - offset);
        let preview = client.request(PREVIEW, request);
        let block = preview["after"]
            .as_str()
            .unwrap_or_else(|| panic!("{preview}"));
        assert!(
            block.starts_with("\t.if ")
                && block.contains("\r\n\t    .error ")
                && block.contains("\r\n\t.endif\r\n")
                && block.ends_with(&format!("\r\n\t{result}")),
            "{block:?}"
        );
        text = apply(&preview, &uri, offset as i64 + 1, &text, &[call]);
        client.notify(
            "textDocument/didChange",
            json!({
                "textDocument":{"uri":uri,"version":offset+2},"contentChanges":[{"text":text}]
            }),
        );
    }
    client.shutdown();
    assert!(!text.replace("\r\n", "").contains('\n'));
    fs::write(&main, &text).unwrap();
    assert_eq!(assemble(&main), expected);
    // After conversion no adapter or import is needed. Earlier edits must
    // still trigger both checks even when assembling as ordinary opForge.
    let native = text.replace(
        ".module main\r\n.use compat.mot (*)",
        ".syntax opforge\r\n.module main",
    );
    fs::write(&main, &native).unwrap();
    assert_eq!(assemble(&main), expected);
    for (shifted, message) in [
        (native.replace("1,2,3", "1,2"), "CNOP padding differs"),
        (
            native.replacen("\t.if ($ & 1)", "\t.byte 0\r\n\t.if ($ & 1)", 1),
            "DC.W requires an even address",
        ),
    ] {
        fs::write(&main, shifted).unwrap();
        let err = Assembler::builder(&main).cpu_override("68000").check();
        let diagnostics = format!("{:?}", err.map(|r| r.diagnostics().to_vec()));
        assert!(diagnostics.contains(message), "{diagnostics}");
    }
}

#[test]
fn byte_list_preview_uses_the_live_statement_and_retains_the_label() {
    let scratch = Scratch::new();
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let main = scratch.0.join("main.s");
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    let text =
        ".module main\n.use compat.mot (DC.B)\nmsg: DC.B \"text\", $a0, 0 ; 🦀\n.endmodule\n";
    fs::write(&main, text).unwrap();
    let expected = assemble(&main);
    open(&mut client, &uri, text);
    let request = expansion_request(&mut client, &uri, 2);
    let preview = client.request(PREVIEW, request);
    assert_eq!(
        preview["after"], "msg: .byte .checked(\"text\", $a0, 0) ; 🦀",
        "{preview}"
    );
    let edited = apply(&preview, &uri, 1, text, &["DC.B \"text\", $a0, 0"]);
    client.shutdown();
    fs::write(&main, edited).unwrap();
    assert_eq!(assemble(&main), expected);
}

#[test]
fn include_preview_keeps_the_callers_relative_path() {
    let scratch = Scratch::new();
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let main = scratch.0.join("main.s");
    fs::write(scratch.0.join("child.i"), ".syntax opforge\n.byte 42\n").unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    let text =
        ".module main\n.use compat.mot (INCLUDE as LOAD)\n LOAD \"child.i\" ; β\n.endmodule\n";
    fs::write(&main, text).unwrap();
    let expected = assemble(&main);
    assert_eq!(expected, [42]);
    open(&mut client, &uri, text);
    let request = expansion_request(&mut client, &uri, 2);
    let preview = client.request(PREVIEW, request);
    assert_eq!(preview["after"], " .include \"child.i\" ; β", "{preview}");
    let edited = apply(&preview, &uri, 1, text, &["LOAD \"child.i\""]);
    client.shutdown();
    fs::write(&main, edited).unwrap();
    assert_eq!(assemble(&main), expected);
}

#[test]
fn batch_preview_is_atomic_live_and_byte_identical() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.s");
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let disk = ".syntax mot\r\n.module main\r\n.use compat.mot (*)\r\n .byte 1\r\n EVEN ; 🦀\r\n DCB.B 2,7\r\n DC.W $1234\r\n.endmodule\r\n";
    fs::write(&main, disk).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, disk);
    let live = disk.replace("2,7", "4,9");
    client.notify(
        "textDocument/didChange",
        json!({"textDocument":{"uri":uri,"version":2},
        "contentChanges":[{"text":live}]}),
    );
    let offered = actions(&mut client, &uri, range(4, 0, 7, 0));
    let request = offered
        .iter()
        .find(|action| action["kind"] == "refactor.inline")
        .expect("batch action")["command"]["arguments"][0]
        .clone();
    let preview = client.request(PREVIEW, request);
    assert_eq!(preview["before"], live);
    let edited = apply(
        &preview,
        &uri,
        2,
        &live,
        &["EVEN", "DCB.B 4,9", "DC.W $1234"],
    );
    assert_eq!(preview["after"], edited);
    assert!(edited.starts_with(".syntax mot\r\n.module main\r\n.use compat.mot (*)\r\n"));
    let whole = client.request(
        PREVIEW,
        json!({"textDocument":{"uri":uri,"version":2},"wholeFile":true}),
    );
    assert_eq!(whole, preview);
    assert_eq!(fs::read_to_string(&main).unwrap(), disk);
    assert!(client.request(
        PREVIEW,
        json!({"textDocument":{"uri":uri,"version":1},"wholeFile":true})
    )["disabled"]
        .is_object());
    // A selected inactive call blocks the complete edit; no partial expansion.
    let inactive = live.replace(" DCB.B 4,9", " .if 0\r\n DCB.B 4,9\r\n .endif");
    client.notify(
        "textDocument/didChange",
        json!({"textDocument":{"uri":uri,"version":3},
        "contentChanges":[{"text":inactive}]}),
    );
    let blocked = client.request(
        PREVIEW,
        json!({"textDocument":{"uri":uri,"version":3},"wholeFile":true}),
    );
    assert!(
        blocked["disabled"].is_object() && blocked.get("edit").is_none(),
        "{blocked}"
    );
    client.shutdown();
    fs::write(&main, &live).unwrap();
    let expected = assemble(&main);
    fs::write(&main, edited).unwrap();
    assert_eq!(assemble(&main), expected);
}

#[test]
fn batch_preview_rejects_bad_headers_and_utf16_boundaries() {
    let scratch = Scratch::new();
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let main = scratch.0.join("main.s");
    let uri = path_to_file_uri(&main);
    let text = ".module main\n.use compat.mot (*)\n EVEN ; 🦀\n.endmodule";
    fs::write(&main, text).unwrap();
    let mut client = client(&scratch.0);
    open(&mut client, &uri, text);
    let params = json!({"textDocument":{"uri":uri,"version":1},"range":range(2, 0, 2, 9)});
    assert!(client.request(PREVIEW, params)["disabled"].is_object());
    for (index, bad) in [
        format!(".syntax mot\n.syntax mot\n{text}"),
        format!("{text}\n.syntax mot"),
        text.replace(" EVEN", " EVEN extra"),
    ]
    .into_iter()
    .enumerate()
    {
        client.notify(
            "textDocument/didChange",
            json!({"textDocument":{"uri":uri,"version":index+2},"contentChanges":[{"text":bad}]}),
        );
        let response = client.request(
            PREVIEW,
            json!({"textDocument":{"uri":uri,"version":index+2},"wholeFile":true}),
        );
        assert!(
            response["disabled"].is_object() && response.get("edit").is_none(),
            "{response}"
        );
    }
    client.shutdown();
}

#[test]
fn expand_labelled_expression_rows_keeps_each_label_once_and_checks_ranges() {
    let scratch = Scratch::new();
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let main = scratch.0.join("main.s");
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    let text = ".module main\n.use compat.mot (*)\nbytes: DC.B \"a\",end-bytes\nwords DC.W end-words\nend: DC.B 7\n.endmodule\n";
    fs::write(&main, text).unwrap();
    open(&mut client, &uri, text);
    let preview = client.request(
        PREVIEW,
        json!({"textDocument":{"uri":uri,"version":1},"wholeFile":true,"verifyBinary":true}),
    );
    let after = preview["after"]
        .as_str()
        .unwrap_or_else(|| panic!("{preview}"));
    assert_eq!(preview["binaryComparison"]["bytes"], 5);
    assert_eq!(after.matches("bytes:").count(), 1);
    assert_eq!(after.matches("words: ").count(), 1);
    assert_eq!(after.matches(".checked(").count(), 3);
    assert!(after.contains(".byte .checked(\"a\", end-bytes)"));
    assert!(after.contains(".word .checked(end-words)"));
    client.shutdown();
    fs::write(&main, after).unwrap();
    assert_eq!(assemble(&main), [97, 4, 0, 2, 7]);
}

#[test]
fn object_project_revalidates_unsaved_exports_and_aliases_on_settings_changes() {
    let scratch = Scratch::new();
    let main = scratch.0.join("routine.s");
    fs::write(&main, "    rts\n").unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = LspTestClient::spawn().unwrap();
    client.initialize(json!({"opforgeLsp":{
        "roots":[scratch.0], "defaultCpu":"68080", "defaultSyntax":"mot",
        "outputFormat":"hunk-object", "syntaxAliases":["SHORT_BEQ=BEQ"]
    }}));
    client.notify("initialized", json!({}));
    let text = "    XDEF _Entry\n_Entry:\n    beq target\n    DCB.B 140,0\ntarget:\n    rts\n";
    open(&mut client, &uri, text);
    let diagnostics = |client: &mut LspTestClient| {
        client
            .wait_for_publish_diagnostics(&uri, Duration::from_secs(30))
            .expect("project diagnostics")["diagnostics"]
            .clone()
    };
    let config = |client: &mut LspTestClient, settings: Value| {
        client.notify(
            "workspace/didChangeConfiguration",
            json!({"settings":{"opforgeLsp":settings}}),
        );
    };

    // The branch fits the ordinary encoding, but not the selected short form.
    let errors = diagnostics(&mut client);
    assert!(
        errors
            .to_string()
            .contains("BEQ.S branch displacement out of range"),
        "{errors}"
    );
    config(&mut client, json!({"syntaxAliases":[]}));
    assert_eq!(diagnostics(&mut client), json!([]));
    config(&mut client, json!({"outputFormat":"default"}));
    assert!(diagnostics(&mut client)
        .to_string()
        .contains("defined section label"));
    config(&mut client, json!({"outputFormat":"hunk-object"}));
    assert_eq!(diagnostics(&mut client), json!([]));

    // An actual case mismatch must still fail with the implicit code section.
    client.notify(
        "textDocument/didChange",
        json!({
            "textDocument":{"uri":uri,"version":2},
            "contentChanges":[{"text":text.replace("_Entry:", "_entry:")}]
        }),
    );
    assert!(diagnostics(&mut client)
        .to_string()
        .contains("matching case"));
    config(&mut client, json!({"syntaxAliases":["BAD=BEQ"]}));
    let errors = diagnostics(&mut client);
    assert!(
        errors.to_string().contains("Unsupported --syntax-alias"),
        "{errors}"
    );
    client.shutdown();
    assert_eq!(fs::read_to_string(main).unwrap(), "    rts\n");
    assert_eq!(fs::read_dir(&scratch.0).unwrap().count(), 1);
}

#[test]
fn object_project_previews_compare_the_object_in_memory() {
    let scratch = Scratch::new();
    let main = scratch.0.join("routine.s");
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let original = ".module main\n.use compat.mot (EVEN)\n    XDEF _Entry\n_Entry:\n    .byte 1\n    EVEN\n    rts\n.endmodule\n";
    fs::write(&main, original).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    client.notify(
        "workspace/didChangeConfiguration",
        json!({"settings":{"opforgeLsp":{"outputFormat":"hunk-object"}}}),
    );
    open(&mut client, &uri, original);
    let preview = client.request(
        PREVIEW,
        json!({
            "textDocument":{"uri":uri,"version":1},
            "range":range(5,0,6,0), "verifyBinary":true
        }),
    );
    assert_eq!(preview["binaryComparison"]["equal"], true, "{preview}");
    assert!(preview["binaryComparison"]["bytes"].as_u64().unwrap() > 4);
    assert_eq!(
        preview["after"],
        original.replace("    EVEN", "    .fill byte, $ & 1, 0")
    );
    client.shutdown();
    assert_eq!(fs::read_dir(&scratch.0).unwrap().count(), 2);
}

#[test]
fn automatic_exports_and_alignment_preview_real_definitions_without_a_library_file() {
    let scratch = Scratch::new();
    let main = scratch.0.join("routine.s");
    fs::write(&main, "    rts\n").unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    client.notify(
        "workspace/didChangeConfiguration",
        json!({"settings":{"opforgeLsp":{"defaultCpu":"68080","outputFormat":"hunk-object"}}}),
    );
    let live = "* entry points\r\n\txDeF _First,_Second ; 🦀\r\n\tCNOP 0,4 ; keep\r\n_First:\r\n    nop\r\n_Second:\r\n    rts\r\n";
    open(&mut client, &uri, live);
    let request = expansion_request(&mut client, &uri, 1);
    let export = client.request(PREVIEW, request);
    assert_eq!(
        export["after"], "\t.export _First\r\n\t.export _Second ; 🦀",
        "{export}"
    );
    let request = expansion_request(&mut client, &uri, 2);
    let align = client.request(PREVIEW, request);
    let guard = "\t.if ((0 - $) & (4 - 1)) > 1\r\n\t    .error \"CNOP padding differs with -devpac\"\r\n\t.endif\r\n\t.fill byte, (0 - $) & (4 - 1), 0 ; keep";
    assert_eq!(align["after"], guard, "{align}");
    let selection = actions(&mut client, &uri, range(1, 0, 3, 0));
    let mut params = selection
        .iter()
        .find(|action| action["kind"] == "refactor.inline")
        .unwrap()["command"]["arguments"][0]
        .clone();
    params["verifyBinary"] = json!(true);
    let preview = client.request(PREVIEW, params);
    assert_eq!(preview["binaryComparison"]["equal"], true, "{preview}");
    let after = apply(
        &preview,
        &uri,
        1,
        live,
        &["xDeF _First,_Second", "CNOP 0,4"],
    );
    assert_eq!(preview["after"], after);
    assert_eq!(
        after,
        live.replace("xDeF _First,_Second", ".export _First\r\n\t.export _Second")
            .replace("\tCNOP 0,4 ; keep", guard)
    );
    assert_eq!(fs::read_to_string(main).unwrap(), "    rts\n");
    client.shutdown();
}

#[test]
fn continuous_linkage_selection_expands_each_call_and_preserves_object_records() {
    let scratch = Scratch::new();
    let main = scratch.0.join("linkage.s");
    fs::write(&main, "    rts\n").unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    client.notify(
        "workspace/didChangeConfiguration",
        json!({"settings":{"opforgeLsp":{"outputFormat":"hunk-object"}}}),
    );
    let live = concat!(
        "\tXDEF _First\n\tXDEF _Second ; 🦀\n",
        "\tXREF _Left,_Right\n\txref _Vector\n",
        "\tCNOP 0,4\n_Vector EQU -78\n",
        "_First:\n\tdc.l _Left,_Right\n_Second:\n\trts\n",
    );
    open(&mut client, &uri, live);
    let selection = actions(&mut client, &uri, range(0, 1, 4, 0));
    let mut params = selection
        .iter()
        .find(|a| a["kind"] == "refactor.inline")
        .expect("expand selection")["command"]["arguments"][0]
        .clone();
    params["verifyBinary"] = json!(true);
    let preview = client.request(PREVIEW, params);
    assert_eq!(preview["binaryComparison"]["equal"], true, "{preview}");
    let after = apply(
        &preview,
        &uri,
        1,
        live,
        &[
            "XDEF _First",
            "XDEF _Second",
            "XREF _Left,_Right",
            "xref _Vector",
        ],
    );
    assert_eq!(preview["after"], after);
    assert_eq!(
        after,
        live.replace("XDEF ", ".export ")
            .replace(
                "XREF _Left,_Right",
                ".extern _Left, allow_absolute\n\t.extern _Right, allow_absolute"
            )
            .replace("xref _Vector", ".extern _Vector, allow_absolute")
    );
    client.shutdown();
}

#[test]
fn automatic_expansion_declines_unsafe_or_shadowed_calls() {
    let scratch = Scratch::new();
    fs::write(scratch.0.join("mot.i"), LIBRARY).unwrap();
    let main = scratch.0.join("blocked.s");
    fs::write(&main, "    rts\n").unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    client.notify(
        "workspace/didChangeConfiguration",
        json!({"settings":{"opforgeLsp":{"outputFormat":"hunk-object"}}}),
    );
    open(&mut client, &uri, "    rts\n");
    let cases = [
        (".module main\n.use compat.mot (XREF as XDEF)\n    XDEF _External\n    rts\n.endmodule\n", 2),
        ("    XDEF _A\n    XREF _E,_E\n_A:\n    rts\n", 1),
        ("    XDEF _Missing\n    rts\n", 0),
        ("    XDEF _A,_A\n_A:\n    rts\n", 0),
        ("    XDEF _A\n    CNOP 1,4\n_A:\n    rts\n", 1),
        ("    .byte 1,2\n    CNOP 0,4\n", 1),
        ("    .if 0\n    CNOP 0,2\n    .endif\n    rts\n", 1),
        ("    .statement CNOP byte:a \",\" byte:b\n    .byte 99\n    .endstatement\n    CNOP 0,2\n", 3),
        ("    .macro M\n    CNOP 0,2\n    .endmacro\n    .M\n", 1),
        (".syntax opforge\n    CNOP 0,4\n", 1),
        ("    .cpu 6502\n    CNOP 0,4\n", 1),
    ];
    for (i, (text, line)) in cases.into_iter().enumerate() {
        let version = i + 2;
        client.notify(
            "textDocument/didChange",
            json!({
                "textDocument":{"uri":uri,"version":version},"contentChanges":[{"text":text}]
            }),
        );
        for target in [json!({"line":line}), json!({"wholeFile":true})] {
            let mut params = target;
            params["textDocument"] = json!({"uri":uri,"version":version});
            let result = client.request(PREVIEW, params);
            assert!(result["disabled"]["reason"].is_string(), "{text}: {result}");
            assert!(result.get("edit").is_none(), "{text}: {result}");
        }
    }
    client.shutdown();
}
