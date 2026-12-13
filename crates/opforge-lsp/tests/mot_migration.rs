// SPDX-License-Identifier: GPL-3.0-or-later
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
