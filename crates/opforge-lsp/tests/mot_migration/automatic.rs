// SPDX-License-Identifier: GPL-3.0-or-later
use super::*;

fn batch(client: &mut LspTestClient, uri: &str) -> Value {
    client.request(
        PREVIEW,
        json!({"textDocument":{"uri":uri,"version":1},"wholeFile":true,"verifyBinary":true}),
    )
}

#[test]
fn expand_the_bundled_library_in_one_object_check() {
    let scratch = Scratch::new();
    let main = scratch.0.join("all.s");
    fs::write(&main, "    rts\n").unwrap();
    fs::write(scratch.0.join("data.bin"), [1, 2]).unwrap();
    fs::write(scratch.0.join("leaf.i"), "    .byte 1,2\n").unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    client.notify("workspace/didChangeConfiguration",json!({"settings":{"opforgeLsp":{
        "outputFormat":"hunk-object","syntaxAliases":["SHORT_BEQ=BEQ","SHORT_BCS=BCS","RESTORE_A=MOVEM.L"]}}}));
    let live = r#"Count EQU 2
Total SET 3
    XDEF _Entry
    XREF _Elsewhere
_Entry:
    STRUCTURE Base,0
    APTR MyPtr
    BYTE MyByte
    UBYTE MyUByte
    WORD MyWord
    UWORD MyUWord
    LONG MyLong
    ULONG MyULong
    STRUCT Tail,8
    LABEL FinalSize
    ENUM
    EITEM MyItem
    ENUM 10
    EITEM NextItem
    BITDEF Test,Flag,3
    MOVE.L d0,a1
    MOVE.W d1,a2
    BEQ done
    BCS .near    * Branch here
    MOVEM.L (sp)+,a6
.near:
done:
    EVEN
    CNOP 0,2
Payload DC.B 1,2
    DC.W $1234
    DC.L _Elsewhere
    DCB.B 2,7
    DCB.W 1,$1234
    DCB.L 1,4
    DCB.B 2
    DCB.W 1
    DCB.L 1
    DS.B 2
    DS.W 1
    DS.L 1
    INCLUDE 'leaf.i'
    INCBIN "data.bin"
    rts
"#;
    open(&mut client, &uri, live);
    let preview = batch(&mut client, &uri);
    assert_eq!(preview["binaryComparison"]["equal"], true, "{preview}");
    let edits = preview["edit"]["documentChanges"][0]["edits"]
        .as_array()
        .unwrap();
    assert_eq!(edits.len(), 40);
    let after = preview["after"].as_str().unwrap();
    for row in [
        "Count = 2",
        "Total := 3",
        "MyPtr = SOFFSET",
        "TestF_Flag = 1<<3",
        "EOFFSET := 10",
        "beq.s done",
        "bcs.s .near    ; Branch here",
        "movea.l (sp)+,a6",
        "Payload: .byte .checked(1, 2)",
        ".include \"leaf.i\"",
        ".incbin \"data.bin\"",
    ] {
        assert!(after.contains(row), "{row} missing in {after}");
    }
    assert!(!after.contains("__mot_local_"));
    client.shutdown();
}

#[test]
fn implicit_sections_inline_private_dependencies_and_skip_unselected_aliases() {
    let scratch = Scratch::new();
    let main = scratch.0.join("sections.s");
    let text=".region ram,0,$ff\n SECTION gfx,DaTa\n DC.B 1,0\n SECTION text,CODE\n beq target\n nop\ntarget:\n rts\n.endsection\n.place gfx in ram\n.place text in ram\n.output \"result.bin\",format=bin,sections=gfx,text\n";
    fs::write(&main, text).unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, text);
    let preview = batch(&mut client, &uri);
    assert_eq!(preview["binaryComparison"]["equal"], true, "{preview}");
    let after = preview["after"].as_str().unwrap();
    assert_eq!(after.matches("__mot_section_open := 1").count(), 2);
    assert!(after.contains(" beq target\n"));
    client.shutdown();
}

fn definition(client: &mut LspTestClient, uri: &str, line: u32, column: u32) -> Value {
    client.request(
        "textDocument/definition",
        json!({"textDocument":{"uri":uri},"position":{"line":line,"character":column}}),
    )
}

#[test]
fn extern_definition_follows_exact_linkage_and_unsaved_includes() {
    let scratch = Scratch::new();
    let main = scratch.0.join("main.s");
    let sdk = scratch.0.join("vectors.i");
    let provider = scratch.0.join("provider.s");
    let text="    .extern _Missing\n    .extern _Vector, allow_absolute\n    .extern _Function\n    INCLUDE \"vectors.i\"\n    jsr _Missing(a6)\n    jsr _Vector(a6)\n    jsr _Function\n    jsr _function\n";
    fs::write(&main, text).unwrap();
    fs::write(&sdk, "; disk\n").unwrap();
    fs::write(
        &provider,
        "    .export _Function\n_Function:\n    rts\n_Missing:\n    rts\n",
    )
    .unwrap();
    let uri = path_to_file_uri(&main);
    let mut client = client(&scratch.0);
    open(&mut client, &uri, text);
    open(
        &mut client,
        &path_to_file_uri(&sdk),
        "_VECTOR EQU 0\n_Vector EQU -78\n",
    );
    let target = definition(&mut client, &uri, 4, 11);
    assert_eq!(target, json!([{"uri":uri,"range":range(0,12,0,20)}]));
    for (line, col) in [(1, 14), (5, 11)] {
        let target = definition(&mut client, &uri, line, col);
        assert_eq!(
            target,
            json!([{"uri":path_to_file_uri(&sdk),"range":range(1,0,1,7)}])
        );
    }
    let target = definition(&mut client, &uri, 6, 11);
    assert_eq!(
        target,
        json!([{"uri":path_to_file_uri(&provider),"range":range(1,0,1,9)}])
    );
    assert_eq!(definition(&mut client, &uri, 7, 11), json!([]));
    client.shutdown();
}
