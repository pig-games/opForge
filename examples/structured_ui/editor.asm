; Experimental structured-body DSL. Produces data, not executable UI code.
.cpu 68000
.org 0

.namespace UiTag
closeNode .const 0
openNode .const 1
.endnamespace

UiFileHeader .struct
magic .long ?
version .byte ?
.endstruct

uiHeader .const UiFileHeader { magic: $4f465549, version: '1' } ; ASCII "OFUI1"
demoText .const .split("opForge IDE|Ready", "|")

EditorPane .macro title, List<Instruction> children
    .guard .len(.children) > 0
        .error "EditorPane requires children"
    .endguard

    .var toolbar
    .var status
    .for child in .children
        .match .child.mnemonic
        .case "Toolbar"
            .assign toolbar = .child
        .case "Status"
            .assign status = .child
        .endmatch
    .endfor

    .guardlet primary = .toolbar
        .error "EditorPane requires a Toolbar"
    .endguard

    .byte UiTag.openNode, "EditorPane", 0
    .null .title
    .byte 0
    .splice .primary
    .iflet footer = .status
        .splice .footer
    .endif
    .byte UiTag.closeNode
.endmacro

Toolbar .macro List<Instruction> children
    .byte UiTag.openNode, "Toolbar", 0, 0, 0
    .for child in .children
        .splice .child
    .endfor
    .byte UiTag.closeNode
.endmacro

Button .macro title, handler
    .byte UiTag.openNode, "Button", 0, .title, 0, .handler, 0, UiTag.closeNode
.endmacro

Status .macro message
    .byte UiTag.openNode, "Status", 0
    .null .message
    .byte 0, UiTag.closeNode
.endmacro

; Inspect the captured instruction without emitting it into the UI data.
CheckMoveInstruction .macro List<Instruction> instructions
    .guard .len(.instructions) == 1
        .error "Expected one captured instruction"
    .endguard
    .for instruction in .instructions
        .guard .instruction.text == "move.l d0,d1"
            .error "Expected move.l d0,d1"
        .endguard
    .endfor
.endmacro

ShowEditor .macro title, statusText
    .CheckMoveInstruction instructions=.block
        move.l d0,d1
    .bend
    .CheckMoveInstruction move.l d0,d1

    .EditorPane .title, children=.block
        .Toolbar children=.Button "Build", "buildProject"
        .Status .statusText
    .bend
.endmacro

    .long uiHeader.magic
    .byte uiHeader.version
    .ShowEditor demoText[0], demoText[1]
.end
