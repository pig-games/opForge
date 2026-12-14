use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::thread;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use lsp::config::LspConfig;
use lsp::session::{path_to_file_uri, LspSession, OutboundMessage};
use lsp::validation_runner::run_validation;
use serde_json::{json, Value};

struct Scratch(PathBuf);
impl Scratch {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let sequence = NEXT.fetch_add(1, Ordering::Relaxed);
        let path = std::env::temp_dir().join(format!(
            "lsp-validation-{}-{nonce}-{sequence}",
            std::process::id()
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

fn published(messages: Vec<OutboundMessage>, uri: &str) -> Option<Value> {
    messages.into_iter().find_map(|message| match message {
        OutboundMessage::Notification { method, params }
            if method == "textDocument/publishDiagnostics" && params["uri"] == uri =>
        {
            Some(params)
        }
        _ => None,
    })
}

fn wait_publish(session: &mut LspSession, uri: &str) -> Value {
    let deadline = Instant::now() + Duration::from_secs(5);
    loop {
        if let Some(params) = published(session.poll_async_notifications(), uri) {
            return params;
        }
        assert!(
            Instant::now() < deadline,
            "validation publication timed out"
        );
        thread::sleep(Duration::from_millis(10));
    }
}

#[test]
fn debounced_final_edit_is_eventually_validated_without_save_or_another_edit() {
    let scratch = Scratch::new();
    let path = scratch.0.join("main.asm");
    let text = ".cpu 6502\n.byte 1\n";
    fs::write(&path, text).unwrap();
    let uri = path_to_file_uri(&path);
    let mut session = LspSession::new();
    session.handle_message(&json!({"id":1,"method":"initialize","params":{
        "initializationOptions":{"opforgeLsp":{"roots":[scratch.0],
            "validation":{"debounceMs":1000,"onSave":true}}}
    }}));
    let messages = session.handle_message(&json!({"method":"textDocument/didOpen","params":{
        "textDocument":{"uri":uri,"version":1,"text":text}
    }}));
    let initial = published(messages, &uri).unwrap_or_else(|| wait_publish(&mut session, &uri));
    assert_eq!(initial["diagnostics"], json!([]));
    for (version, symbol) in [(2, "first_missing"), (3, "final_missing")] {
        let messages = session.handle_message(&json!({"method":"textDocument/didChange","params":{
            "textDocument":{"uri":uri,"version":version},
            "contentChanges":[{"text":format!(".cpu 6502\n.byte {symbol}\n")}]
        }}));
        assert!(published(messages, &uri).is_none());
    }
    let until = Instant::now() + Duration::from_millis(100);
    while Instant::now() < until {
        assert!(published(session.poll_async_notifications(), &uri).is_none());
        thread::sleep(Duration::from_millis(10));
    }
    let final_result = wait_publish(&mut session, &uri);
    let diagnostics = final_result["diagnostics"].to_string();
    assert!(diagnostics.contains("final_missing"), "{diagnostics}");
    assert!(!diagnostics.contains("first_missing"), "{diagnostics}");
}

#[test]
fn parent_relative_includes_resolve_after_workspace_settings_refresh() {
    let scratch = Scratch::new();
    let workspace = scratch.0.join("workspace");
    let platform = workspace.join("platform");
    let debug = workspace.join("debug");
    fs::create_dir_all(&platform).unwrap();
    fs::create_dir_all(&debug).unwrap();
    let header = debug.join("telemetry.i");
    fs::write(&header, "FROM_DEBUG = 7\n").unwrap();
    let path = platform.join("main.asm");
    let text = ".cpu 6502\n.include \"../debug/telemetry.i\"\n.byte FROM_DEBUG\n";
    fs::write(&path, text).unwrap();
    let workspace_uri = path_to_file_uri(&workspace);
    let uri = path_to_file_uri(&path);
    let mut session = LspSession::new();
    session.handle_message(&json!({"id":1,"method":"initialize","params":{
        "workspaceFolders":[{"uri":workspace_uri,"name":"workspace"}]
    }}));
    let opened = session.handle_message(&json!({"method":"textDocument/didOpen","params":{
        "textDocument":{"uri":uri,"version":1,"text":text}
    }}));
    let initial = published(opened, &uri).unwrap_or_else(|| wait_publish(&mut session, &uri));
    assert_eq!(initial["diagnostics"], json!([]), "{initial}");

    let refreshed = session.handle_message(&json!({
        "method":"workspace/didChangeConfiguration",
        "params":{"settings":{"opforgeLsp":{
            "roots":[],"includePaths":[],"validation":{"debounceMs":100}
        }}}
    }));
    let refreshed = published(refreshed, &uri).unwrap_or_else(|| wait_publish(&mut session, &uri));
    assert_eq!(refreshed["diagnostics"], json!([]), "{refreshed}");

    for (line, character) in [(1, 21), (2, 9)] {
        let messages = session.handle_message(&json!({
            "id":2,"method":"textDocument/definition","params":{
                "textDocument":{"uri":uri},"position":{"line":line,"character":character}
            }
        }));
        let result = messages
            .into_iter()
            .find_map(|message| match message {
                OutboundMessage::Response { result, .. } => Some(result),
                _ => None,
            })
            .expect("definition response");
        let target = result[0]["uri"].as_str().expect("include target URI");
        let target_path = lsp::session::uri_to_path(target).unwrap();
        assert_eq!(
            fs::canonicalize(target_path).unwrap(),
            fs::canonicalize(&header).unwrap()
        );
    }
}

#[test]
fn workspace_include_boundary_rejects_parent_paths_outside_the_workspace() {
    let scratch = Scratch::new();
    let workspace = scratch.0.join("workspace");
    fs::create_dir_all(workspace.join("platform")).unwrap();
    fs::write(scratch.0.join("outside.i"), ".byte 7\n").unwrap();
    let path = workspace.join("platform/main.asm");
    let text = ".include \"../../outside.i\"\n";
    fs::write(&path, text).unwrap();
    let uri = path_to_file_uri(&path);
    let mut session = LspSession::new();
    session.handle_message(&json!({"id":1,"method":"initialize","params":{
        "rootUri": path_to_file_uri(&workspace)
    }}));
    let opened = session.handle_message(&json!({"method":"textDocument/didOpen","params":{
        "textDocument":{"uri":uri,"version":1,"text":text}
    }}));
    let result = published(opened, &uri).unwrap_or_else(|| wait_publish(&mut session, &uri));
    assert_eq!(
        result["diagnostics"][0]["code"],
        json!("asm102"),
        "{result}"
    );
    assert!(session
        .handle_message(&json!({
            "id":2,"method":"textDocument/definition","params":{
                "textDocument":{"uri":uri},"position":{"line":0,"character":17}
            }
        }))
        .into_iter()
        .any(|message| matches!(
            message, OutboundMessage::Response { result, .. } if result == json!([])
        )));
}

#[test]
fn absolute_workspace_include_root_uses_overlay_contents() {
    let scratch = Scratch::new();
    let source = scratch.0.join("source");
    let overlay = scratch.0.join("overlay");
    for root in [&source, &overlay] {
        fs::create_dir_all(root.join("nested")).unwrap();
        fs::create_dir_all(root.join("debug")).unwrap();
    }
    // The disk dependency differs deliberately: validation must use the overlay.
    fs::write(source.join("debug/bits.i"), ".bogus\n").unwrap();
    fs::write(overlay.join("debug/bits.i"), ".byte 1\n").unwrap();
    let main = overlay.join("nested/main.asm");
    fs::write(&main, ".include \"../debug/bits.i\"\n").unwrap();
    let config = LspConfig {
        include_paths: vec![source.to_string_lossy().to_string()],
        ..LspConfig::default()
    };
    let result = run_validation(&config, &main, &overlay, &source, &[]);
    assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
}

#[test]
fn parser_diagnostics_use_physical_lines_after_expansion() {
    let scratch = Scratch::new();
    let source = scratch.0.join("main.asm");
    fs::write(
        &source,
        ".cpu 65c02\n.byte \"unterminated\n123\n\"abc\"\n+\n",
    )
    .unwrap();
    let result = run_validation(&LspConfig::default(), &source, &scratch.0, &scratch.0, &[]);
    for (message, line) in [
        ("Unterminated", 2),
        ("Found: 123", 3),
        ("Found: \"abc\"", 4),
        ("Found: +", 5),
    ] {
        assert!(
            result.diagnostics.iter().any(|d| d
                .message
                .to_lowercase()
                .contains(&message.to_lowercase())
                && d.line == line),
            "{message} at {line}: {:?}",
            result.diagnostics
        );
    }
    assert!(
        result.diagnostics.iter().all(|d| d.line <= 5),
        "{:?}",
        result.diagnostics
    );
}

#[test]
fn read_only_validation_reports_linker_output_layout_errors() {
    let scratch = Scratch::new();
    let examples = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/opcore");
    for (name, message, line) in [
        (
            "linker_regions_phase6_contiguous_gap.asm",
            "contiguous output requires adjacent sections",
            19,
        ),
        (
            "linker_regions_phase6_image_span_overflow.asm",
            "Invalid image span range",
            15,
        ),
    ] {
        let source = scratch.0.join(name);
        fs::copy(examples.join(name), &source).unwrap();
        let result = run_validation(&LspConfig::default(), &source, &scratch.0, &scratch.0, &[]);
        assert!(
            result.diagnostics.iter().any(|d| d.code == "asm202"
                && d.line == line
                && d.severity == "error"
                && d.message.contains(message)),
            "{:?}",
            result.diagnostics
        );
        assert!(!scratch.0.join("build").exists());
        assert_eq!(
            fs::read_dir(&scratch.0).unwrap().count(),
            if name.contains("contiguous") { 1 } else { 2 }
        );
    }
}

#[test]
fn read_only_validation_accepts_huge_sparse_image_without_emitting_payload() {
    let scratch = Scratch::new();
    let source = scratch.0.join("huge.asm");
    fs::write(&source, ".cpu 6502\n.region ram, $1000, $10ff\n.section code\n.byte $ea\n.endsection\n.place code in ram\n.output \"build/huge.bin\", format=bin, image=\"$00000000..$fffffffe\", fill=$ff, contiguous=false, sections=code\n").unwrap();
    let result = run_validation(&LspConfig::default(), &source, &scratch.0, &scratch.0, &[]);
    assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    assert_eq!(fs::read_dir(&scratch.0).unwrap().count(), 1);
}
