; Experimental structured-body DSL. Produces data, not executable UI code.
.cpu 68000
.org 0

EditorPane .macro title, InstructionList children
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

    .byte 1, "EditorPane", 0, .title, 0, 0
    .splice .primary
    .iflet footer = .status
        .splice .footer
    .endif
    .byte 0
.endmacro

Toolbar .macro InstructionList children
    .byte 1, "Toolbar", 0, 0, 0
    .for child in .children
        .splice .child
    .endfor
    .byte 0
.endmacro

Button .macro title, handler
    .byte 1, "Button", 0, .title, 0, .handler, 0, 0
.endmacro

Status .macro text
    .byte 1, "Status", 0, .text, 0, 0, 0
.endmacro

ShowEditor .macro title, statusText
    .EditorPane .title, children=.block
        .Toolbar children=.Button "Build", "buildProject"
        .Status .statusText
    .bend
.endmacro

    .byte "OFUI1"
    .ShowEditor "opForge IDE", "Ready"
.end
