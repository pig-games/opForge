// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

#[allow(dead_code)]
mod common;

use common::lsp_client::LspTestClient;
use lsp::session::path_to_file_uri;
use serde_json::{json, Value};
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

struct Workspace(PathBuf);

impl Workspace {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let path = std::env::temp_dir().join(format!(
            "opforge-lsp-symbols-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).expect("create test workspace");
        Self(fs::canonicalize(path).expect("canonical workspace path"))
    }

    fn file(&self, name: &str, source: &str) -> PathBuf {
        let path = self.0.join(name);
        fs::write(&path, source).expect("write fixture");
        path
    }

    fn client(&self) -> LspTestClient {
        let mut client = LspTestClient::spawn().expect("spawn LSP");
        client.request(
            "initialize",
            json!({"capabilities": {}, "rootUri": path_to_file_uri(&self.0)}),
        );
        client.notify("initialized", json!({}));
        client
    }
}

impl Drop for Workspace {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn open(client: &mut LspTestClient, path: &Path) -> String {
    let uri = path_to_file_uri(path);
    client.notify(
        "textDocument/didOpen",
        json!({"textDocument": {"uri": uri, "languageId": "opforge", "version": 1,
            "text": fs::read_to_string(path).expect("fixture text")}}),
    );
    uri
}

fn start(line: u32, character: u32) -> Value {
    json!({"line": line, "character": character})
}

fn rename(client: &mut LspTestClient, uri: &str, position: Value, new_name: &str) -> Value {
    client.request(
        "textDocument/rename",
        json!({"textDocument": {"uri": uri}, "position": position, "newName": new_name}),
    )["changes"]
        .clone()
}

fn starts_and_text(edits: &Value) -> Vec<(Value, &str)> {
    edits
        .as_array()
        .unwrap()
        .iter()
        .map(|edit| {
            (
                edit["range"]["start"].clone(),
                edit["newText"].as_str().unwrap(),
            )
        })
        .collect()
}

#[test]
fn short_extension_modules_are_indexed_without_opening_them() {
    let workspace = Workspace::new();
    let main = workspace.file(
        "main.s",
        ".module main\n.use math (value)\n.use tables (count)\n.byte value,count\n.endmodule\n",
    );
    let math = workspace.file("math.i", ".module math\n.pub\nvalue = 42\n.endmodule\n");
    let tables = workspace.file("tables.S", ".module tables\n.pub\ncount = 3\n.endmodule\n");
    let mut client = workspace.client();
    let uri = open(&mut client, &main);
    for (column, target) in [(7, math), (13, tables)] {
        let definitions = client.request(
            "textDocument/definition",
            json!({"textDocument": {"uri": uri}, "position": start(3, column)}),
        );
        assert_eq!(
            definitions[0]["uri"],
            path_to_file_uri(&target),
            "{definitions}"
        );
    }
    client.shutdown();
}

#[test]
fn nested_template_definitions_references_and_rename_share_call_resolution() {
    let workspace = Workspace::new();
    let path = workspace.file(
        "template.asm",
        ".cpu 68000
Button .macro title
    .byte .title
.endmacro
Toolbar .macro List<Instruction> children
    .splice .children
.endmacro
    .Toolbar children=.Button 7
    .Toolbar .Button 8
    .byte \".Button\" ; .Button
",
    );
    let mut client = workspace.client();
    let uri = open(&mut client, &path);
    let params = json!({"textDocument": {"uri": uri}, "position": start(7, 24),
        "context": {"includeDeclaration": true}});
    let definitions = client.request("textDocument/definition", params.clone());
    assert_eq!(
        definitions[0]["range"]["start"],
        start(1, 0),
        "{definitions}"
    );
    let references = client.request("textDocument/references", params);
    let positions: Vec<_> = references
        .as_array()
        .unwrap()
        .iter()
        .map(|location| location["range"]["start"].clone())
        .collect();
    assert_eq!(positions, [start(1, 0), start(7, 23), start(8, 14)]);
    let edits = rename(&mut client, &uri, start(7, 24), "Action");
    assert_eq!(
        starts_and_text(&edits[&uri]),
        [
            (start(1, 0), "Action"),
            (start(7, 23), "Action"),
            (start(8, 14), "Action"),
        ]
    );
    client.shutdown();
}

#[test]
fn rename_updates_import_selectors_and_unaliased_uses_without_rewriting_aliases() {
    let workspace = Workspace::new();
    let math = workspace.file("math.asm", ".module math\n.pub\nvalue = 42\n.endmodule\n");
    let selected = workspace.file(
        "selected.asm",
        ".module sel\n.use math (value)\n.byte value\n.endmodule\n",
    );
    let aliased = workspace.file(
        "aliased.asm",
        ".module aliased\n.use math (value as VALUE)\n.byte VALUE\n.endmodule\n",
    );
    let shadowed = workspace.file(
        "shadowed.asm",
        ".module shadowed\n.use math as M\nvalue = 5\n.byte value, M.value\n.endmodule\n",
    );
    let mut client = workspace.client();
    let math_uri = open(&mut client, &math);
    let selected_uri = open(&mut client, &selected);
    let aliased_uri = path_to_file_uri(&aliased);
    let shadowed_uri = path_to_file_uri(&shadowed);
    let edits = rename(&mut client, &selected_uri, start(2, 8), "count");
    assert_eq!(starts_and_text(&edits[&math_uri]), [(start(2, 0), "count")]);
    assert_eq!(
        starts_and_text(&edits[&selected_uri]),
        [(start(1, 11), "count"), (start(2, 6), "count"),]
    );
    assert_eq!(
        starts_and_text(&edits[&aliased_uri]),
        [(start(1, 11), "count")]
    );
    assert_eq!(
        starts_and_text(&edits[&shadowed_uri]),
        [(start(3, 13), "M.count")]
    );
    client.shutdown();
}

#[test]
fn unopened_include_created_after_initialize_participates_in_rename() {
    let workspace = Workspace::new();
    let main = workspace.file("main.asm", ".include \"new.i\"\n.byte included\n");
    let mut client = workspace.client();
    let included = workspace.file("new.i", "included = 3\n");
    let include_uri = path_to_file_uri(&included);
    let uri = open(&mut client, &main);
    let definitions = client.request(
        "textDocument/definition",
        json!({
            "textDocument": {"uri": uri}, "position": start(1, 9)
        }),
    );
    assert_eq!(definitions[0]["uri"], include_uri);
    assert_eq!(definitions[0]["range"]["start"], start(0, 0));
    let edits = rename(&mut client, &uri, start(1, 9), "other");
    assert_eq!(
        starts_and_text(&edits[&include_uri]),
        [(start(0, 0), "other")]
    );
    assert_eq!(starts_and_text(&edits[&uri]), [(start(1, 6), "other")]);
    client.shutdown();
}

#[test]
fn rename_ranges_count_utf16_units_and_skip_quoted_names() {
    let workspace = Workspace::new();
    let path = workspace.file(
        "unicode.asm",
        "token = 42
.byte \"é\", token
.byte \"🙂\", token
.byte \"token\" ; token
",
    );
    let mut client = workspace.client();
    let uri = open(&mut client, &path);
    let edits = rename(&mut client, &uri, start(2, 14), "count");
    assert_eq!(
        starts_and_text(&edits[&uri]),
        [
            (start(0, 0), "count"),
            (start(1, 11), "count"),
            (start(2, 12), "count"),
        ]
    );
    client.shutdown();
}

#[test]
fn scoped_capture_members_and_named_arguments_rename_their_bindings() {
    let workspace = Workspace::new();
    let source = "\
.cpu 68000
Button .macro title
    .byte .title
.endmacro
Toolbar .macro List<Instruction> children
    .for child in .children
        .byte .child.mnemonic
    .endfor
    .splice .children
.endmacro
    .Toolbar children=.Button title=7
";
    let path = workspace.file("captures.asm", source);
    let mut client = workspace.client();
    let uri = open(&mut client, &path);
    let child_definition = client.request(
        "textDocument/definition",
        json!({
            "textDocument": {"uri": uri}, "position": start(6, 16)
        }),
    );
    assert_eq!(child_definition[0]["range"]["start"], start(5, 9));
    let edits = rename(&mut client, &uri, start(6, 16), "node");
    assert_eq!(
        starts_and_text(&edits[&uri]),
        [(start(5, 9), "node"), (start(6, 15), "node"),]
    );

    let edits = rename(&mut client, &uri, start(1, 16), "caption");
    assert_eq!(
        starts_and_text(&edits[&uri]),
        [
            (start(1, 14), "caption"),
            (start(2, 11), "caption"),
            (start(10, 30), "caption"),
        ]
    );
    client.shutdown();
}

#[test]
fn included_macro_navigation_and_hover_follow_defines_and_open_buffers() {
    let workspace = Workspace::new();
    fs::create_dir(workspace.0.join("src")).unwrap();
    fs::create_dir(workspace.0.join("debug")).unwrap();
    let main = workspace.file(
        "src/main.asm",
        ".module app\n.namespace Trace\n.include \"../debug/select.i\"\n    .TRACK 1\n.endnamespace\n    .Trace.TRACK 2 ; .Trace.TRACK\n    .byte \".Trace.TRACK\"\n.endmodule\n.include \"missing.i\"\n",
    );
    let selector = workspace.file(
        "debug/select.i",
        ".ifdef FEATURE\nTRACK .macro debugValue\n    .byte .debugValue\n.endmacro\n.else\n.include \"noop.i\"\n.endif\n",
    );
    let noop = workspace.file("debug/noop.i", "Track .macro value\n.endmacro\n");
    let mut client = workspace.client();
    let uri = open(&mut client, &main);
    let noop_uri = path_to_file_uri(&noop);
    let selector_uri = path_to_file_uri(&selector);
    let assert_hover = |client: &mut LspTestClient, position, file, line, declaration| {
        let hover = client.request(
            "textDocument/hover",
            json!({"textDocument": {"uri": uri}, "position": position}),
        );
        let markdown = hover["contents"]["value"].as_str().expect("macro hover");
        for expected in [
            "Kind: `macro`".to_owned(),
            format!("File: `{file}`"),
            format!("Line: `{line}`"),
            format!("Decl: `{declaration}`"),
        ] {
            assert!(markdown.contains(&expected), "{markdown}");
        }
    };

    for position in [start(3, 7), start(5, 14)] {
        let definitions = client.request(
            "textDocument/definition",
            json!({
                "textDocument": {"uri": uri}, "position": position,
            }),
        );
        assert_eq!(definitions.as_array().unwrap().len(), 1, "{definitions}");
        assert_eq!(definitions[0]["uri"], noop_uri);
        assert_eq!(definitions[0]["range"]["start"], start(0, 0));
        assert_hover(&mut client, position, "noop.i", 1, "Track .macro value");
    }

    for position in [start(5, 27), start(6, 18)] {
        let hover = client.request(
            "textDocument/hover",
            json!({"textDocument": {"uri": uri}, "position": position}),
        );
        assert!(hover.is_null(), "{hover}");
    }

    open(&mut client, &noop);
    client.notify(
        "textDocument/didChange",
        json!({
            "textDocument": {"uri": noop_uri, "version": 2},
            "contentChanges": [{"text": "; Unsaved header\nTrack .macro edited\n.endmacro\n"}],
        }),
    );
    let definitions = client.request(
        "textDocument/definition",
        json!({
            "textDocument": {"uri": uri}, "position": start(3, 7),
        }),
    );
    assert_eq!(definitions[0]["uri"], noop_uri);
    assert_eq!(definitions[0]["range"]["start"], start(1, 0));
    assert_hover(&mut client, start(3, 7), "noop.i", 2, "Track .macro edited");

    client.notify(
        "workspace/didChangeConfiguration",
        json!({
            "settings": {"opforgeLsp": {"defines": ["FEATURE"]}},
        }),
    );
    let definitions = client.request(
        "textDocument/definition",
        json!({
            "textDocument": {"uri": uri}, "position": start(5, 14),
        }),
    );
    assert_eq!(definitions.as_array().unwrap().len(), 1, "{definitions}");
    assert_eq!(definitions[0]["uri"], selector_uri);
    assert_eq!(definitions[0]["range"]["start"], start(1, 0));
    assert_hover(
        &mut client,
        start(5, 14),
        "select.i",
        2,
        "TRACK .macro debugValue",
    );
    client.shutdown();
}

#[test]
fn struct_type_and_field_requests_resolve_each_part_of_type_field() {
    let workspace = Workspace::new();
    let other = workspace.file(
        "other.asm",
        ".module fixture.other\nBlock .struct\nPointer .byte ?\n.endstruct\n.endmodule\n",
    );
    let source = "\
    .module fixture.memory
    .cpu 68000
Block\t.struct
Pointer\t.long ?
Capacity\t.long ?
.endstruct
.namespace Layout
    .struct Block
Pointer .word ?
.endstruct
.endnamespace
release .block
    move.l Block.Pointer(a0), d0
    clr.l block.capacity(a2)
.bend
    .word Layout.Block.Pointer
    .use fixture.other as other
    .byte other.Block.Pointer
.endmodule
";
    let path = workspace.file("memory.asm", source);
    let mut client = workspace.client();
    let uri = open(&mut client, &path);
    let other_uri = path_to_file_uri(&other);

    for (use_line, word, decl, def_uri, def_line, def_col, kind) in [
        (12, "Block", "Block\t.struct", &uri, 2, 0, "struct"),
        (12, "Pointer", "Pointer\t.long ?", &uri, 3, 0, "field"),
        (13, "capacity", "Capacity\t.long ?", &uri, 4, 0, "field"),
        (15, "Block", ".struct Block", &uri, 7, 12, "struct"),
        (15, "Pointer", "Pointer .word ?", &uri, 8, 0, "field"),
        (17, "Block", "Block .struct", &other_uri, 1, 0, "struct"),
        (17, "Pointer", "Pointer .byte ?", &other_uri, 2, 0, "field"),
    ] {
        let use_col = source.lines().nth(use_line).unwrap().find(word).unwrap() as u32 + 1;
        let params =
            json!({"textDocument": {"uri": uri}, "position": start(use_line as u32, use_col)});
        let definitions = client.request("textDocument/definition", params.clone());
        assert_eq!(definitions.as_array().unwrap().len(), 1, "{definitions}");
        assert_eq!(&definitions[0]["uri"], def_uri);
        assert_eq!(definitions[0]["range"]["start"], start(def_line, def_col));

        let hover = client.request("textDocument/hover", params);
        let text = hover["contents"]["value"].as_str().expect("struct hover");
        assert!(text.contains(&format!("Kind: `{kind}`")), "{text}");
        assert!(text.contains(&format!("Decl: `{decl}`")), "{text}");
    }

    client.shutdown();
}

#[test]
fn completions_replace_dotted_tokens_and_only_the_field_of_a_member_access() {
    let workspace = Workspace::new();
    workspace.file("library.asm", ".module library\nLimit = 12\n.endmodule\n");
    let source = "\
.cpu 68000
.use library as lib
Pair .struct
Pointer .long ?
.endstruct
    move.¦
    .byte \"🙂\", lib.Li¦
    move.l Pair.Poi¦XYZ(a0), d0
";
    let path = workspace.file("ranges.asm", &source.replace('¦', ""));
    let mut client = workspace.client();
    let uri = open(&mut client, &path);
    for (number, label, old_text) in [
        (5, "move.l", "move."),
        (6, "lib.Limit", "lib.Li"),
        (7, "Pointer", "PoiXYZ"),
    ] {
        let line = source.lines().nth(number).unwrap();
        let (before, _) = line.split_once('¦').unwrap();
        let line = line.replace('¦', "");
        let byte_start = line.find(old_text).unwrap();
        let col = line[..byte_start].encode_utf16().count() as u32;
        let edit = client.request(
            "textDocument/completion",
            json!({"textDocument": {"uri": uri},
                "position": start(number as u32, before.encode_utf16().count() as u32)}),
        );
        let item = edit
            .as_array()
            .unwrap()
            .iter()
            .find(|item| item["label"] == label)
            .unwrap_or_else(|| panic!("missing {label} in {edit}"));
        assert_eq!(
            item["textEdit"],
            json!({
                "newText":label, "range":{"start":start(number as u32,col),
                "end":start(number as u32,col + old_text.len() as u32)}
            })
        );
    }
    client.shutdown();
}

#[test]
fn macro_completions_use_active_includes_call_syntax_and_binding_scope() {
    let workspace = Workspace::new();
    workspace.file(
        "library.asm",
        ".module library\nPublicTemplate .segment value\n    .byte .value\n.ends\n.endmodule\n",
    );
    workspace.file(
        "trace.i",
        "\
.ifdef TRACE
TraceDebug .macro
.endmacro
.else
TraceNoop .macro
.endmacro
.endif
",
    );
    let source = "\
.module completion.app
.cpu 68000
.use library as lib
.use library (PublicTemplate as EmitPublic)
.include \"trace.i\"
Button .macro title, handler=2
.endmacro
.macro Panel(title=\"a,b;c\", List<Instruction> children)
    .var toolbar
    .let immutable = .children
    .for child  in   .immutable
        .assign too¦
        .assign imm¦
        .byte .child.t¦
        .splice .tit¦
    .endfor
    .guardlet primary = .toolbar
        .splice .pri¦
    .endguard
    .splice .pri¦
    .iflet footer = .toolbar
        .splice .foo¦
    .endif
    .splice .foo¦
.endmacro
    .Pa¦
    .Trace¦
    .lib.Publ¦
    .EmitP¦
    .Panel children=.But¦
    .Button \"x,y\", hand¦
    .Button handler=1, hand¦
    .Panel(chi¦
.endmodule
.module completion.other
    .lib.Publ¦
.endmodule
";
    let path = workspace.file("macros.asm", &source.replace('¦', ""));
    let mut client = workspace.client();
    let uri = open(&mut client, &path);
    let probes: Vec<_> = source
        .lines()
        .enumerate()
        .filter_map(|(line, text)| {
            let (before, _) = text.split_once('¦')?;
            Some(start(line as u32, before.encode_utf16().count() as u32))
        })
        .collect();
    let request = |client: &mut LspTestClient, position: &Value| {
        client.request(
            "textDocument/completion",
            json!({"textDocument": {"uri": uri}, "position": position}),
        )
    };
    let expectations: &[(&[&str], &[&str])] = &[
        (&["toolbar"], &[]),
        (&[], &["immutable"]),
        (&["text"], &["mnemonic"]),
        (&[], &[".title"]),
        (&[], &[".primary", ".priv"]),
        (&[".primary"], &[".priv"]),
        (&[".footer"], &[]),
        (&[], &[".footer"]),
        (&[".Panel"], &[]),
        (&[".TraceNoop"], &[".TraceDebug"]),
        (&[".lib.PublicTemplate"], &[]),
        (&[".EmitPublic"], &[]),
        (&[".Button"], &[]),
        (&["handler="], &["title=", "handler"]),
        (&[], &["handler=", "handler"]),
        (&["children="], &[]),
        (&[], &[".lib.PublicTemplate"]),
    ];
    assert_eq!(probes.len(), expectations.len());
    for (position, (expected, absent)) in probes.iter().zip(expectations) {
        let items = request(&mut client, position);
        let labels: Vec<_> = items
            .as_array()
            .unwrap()
            .iter()
            .filter_map(|item| item["label"].as_str())
            .collect();
        for label in *expected {
            assert!(
                labels.contains(label),
                "{position} missing {label}: {labels:?}"
            );
        }
        for label in *absent {
            assert!(
                !labels.contains(label),
                "{position} unexpectedly suggested {label}: {labels:?}"
            );
        }
    }
    client.notify(
        "workspace/didChangeConfiguration",
        json!({"settings":{"opforgeLsp":{"defines":["TRACE"]}}}),
    );
    let items = request(&mut client, &probes[9]);
    let labels: Vec<_> = items
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|item| item["label"].as_str())
        .collect();
    assert!(labels.contains(&".TraceDebug"), "{labels:?}");
    assert!(!labels.contains(&".TraceNoop"), "{labels:?}");
    client.shutdown();
}
