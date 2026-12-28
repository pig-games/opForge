/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <stdio.h>
#include <string.h>

static int check_fragment(const char *text, size_t len, uint32_t state) {
    opforge_asm_report *r = opforge_asm_encode_68080_instruction(text, len);
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    int ok = r && view.state == state;
    if (state == OPFORGE_FRAGMENT_COMPLETE) {
        ok = ok && opforge_asm_report_status(r) == OPFORGE_STATUS_OK
            && view.len == 2 && view.data && !memcmp(view.data, "\xd0\x81", 2);
    } else {
        ok = ok && !view.data && !view.len && opforge_asm_report_message(r);
        if (!text || !len || len > 256 || (unsigned char)text[0] == 0xff)
            ok = ok && opforge_asm_report_status(r) == OPFORGE_STATUS_INVALID_REQUEST;
        else
            ok = ok && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR
                && opforge_asm_report_error_kind(r)
                && opforge_diag_count_from_asm_report(r) == 1
                && opforge_diag_code_from_asm_report(r, 0)
                && opforge_diag_line_from_asm_report(r, 0) == 1
                && opforge_diag_column_from_asm_report(r, 0) != 0;
    }
    opforge_asm_report_free(r);
    return ok;
}

static int check_fixup(const char *source, uint16_t opcode, uint32_t addend) {
    char text[257];
    size_t len = strlen(source);
    if (len >= sizeof text) return 0;
    memcpy(text, source, len);
    opforge_asm_report *r = opforge_asm_encode_68080_fragment(text, len);
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
    int ok;
    memset(text, 0, sizeof text);
    ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_OK
        && view.state == OPFORGE_FRAGMENT_RELOCATABLE && view.len == 6
        && view.data && view.data[0] == opcode >> 8 && view.data[1] == (opcode & 0xff)
        && !memcmp(view.data + 2, "\0\0\0\0", 4)
        && field.kind == OPFORGE_FIXUP_ABS32_BE && field.offset == 2 && field.addend == addend
        && field.symbol && !strcmp(field.symbol, "_External");
    opforge_asm_report_free(r);
    return ok;
}

static int check_pc_fragment(void) {
    char text[] = "lea _Table-4(pc),a0";
    opforge_asm_report *r = opforge_asm_encode_68080_fragment(text, sizeof text - 1);
    int ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR
        && !opforge_asm_report_fragment(r).data
        && opforge_asm_report_fragment_fixup(r).kind == OPFORGE_FIXUP_NONE;
    opforge_asm_report_free(r);
    r = opforge_asm_encode_68080_relaxable_fragment(text, sizeof text - 1);
    memset(text, 0, sizeof text);
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
    ok = ok && r && opforge_asm_report_status(r) == OPFORGE_STATUS_OK
        && view.state == OPFORGE_FRAGMENT_RELOCATABLE && view.len == 4
        && view.data && !memcmp(view.data, "\x41\xfa\0\0", 4)
        && field.kind == OPFORGE_FIXUP_PC16_BE && field.offset == 2
        && field.addend == 0xfffffffcU && field.symbol && !strcmp(field.symbol, "_Table");
    opforge_asm_report_free(r);
    return ok;
}

static int check_symbolic_fragment(void) {
    const char invalid[] = "move.l #_External+2147483648,d0";
    opforge_asm_report *r = opforge_asm_encode_68080_fragment(invalid, sizeof invalid - 1);
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
    int ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR
        && !view.data && !view.len && !field.symbol && field.kind == OPFORGE_FIXUP_NONE;
    opforge_asm_report_free(r);
    return ok && check_pc_fragment()
        && check_fixup("move.l #_External,d0", 0x203c, 0)
        && check_fixup("move.l #_External+4,d0", 0x203c, 4)
        && check_fixup("move.l #4+_External,d0", 0x203c, 4)
        && check_fixup("move.l #_External-4,d0", 0x203c, 0xfffffffcU)
        && check_fixup("move.l #-4+_External,d0", 0x203c, 0xfffffffcU)
        && check_fixup("move.l 4+_External,d0", 0x2039, 4)
        && check_fixup("move.l d1,_External-4", 0x23c1, 0xfffffffcU)
        && check_fixup("movea.l #_External,a1", 0x227c, 0)
        && check_fixup("movea.l _External,a1", 0x2279, 0)
        && check_fixup("lea _External+4,a1", 0x43f9, 4);
}

int main(int argc, char **argv) {
    opforge_asm_request req;
    opforge_asm_report *report;
    const char *aliases[] = {"SHORT_BEQ=BEQ"};
    const char *bins[] = {"out.bin"};
    int ok;
    if (argc != 4) return 2;
    if (opforge_asm_report_fragment(NULL).state != OPFORGE_FRAGMENT_INVALID
        || opforge_asm_report_fragment_fixup(NULL).kind != OPFORGE_FIXUP_NONE
        || !check_symbolic_fragment()
        || !check_fragment("move.l #_External,d0", 20, OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL)
        || !check_fragment(NULL, 1, OPFORGE_FRAGMENT_INVALID)
        || !check_fragment("", 0, OPFORGE_FRAGMENT_INVALID)
        || !check_fragment("\xff", 1, OPFORGE_FRAGMENT_INVALID)
        || !check_fragment("nop\0nop", 7, OPFORGE_FRAGMENT_INVALID)
        || !check_fragment("bra target", 10, OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL)
        || !check_fragment("bra 4", 5, OPFORGE_FRAGMENT_NEEDS_LAYOUT)
        || !check_fragment("add.l d1,d0!", 11, OPFORGE_FRAGMENT_COMPLETE))
        return 3;
    if (opforge_asm_request_init(&req, sizeof(req)) != OPFORGE_STATUS_OK) return 1;
    req.source.root_path = argv[1];
    req.output.out_dir = argv[2];
    req.execution.cpu_override = "68080";
    req.source.syntax = OPFORGE_SYNTAX_MOT;
    if (strcmp(argv[3], "object") == 0) {
        req.output.emit_outputs = OPFORGE_DEFAULT_OUTPUTS_DISABLE;
        req.output.hunk_object_name_override = "out.o";
    } else {
        req.source.syntax_aliases.items = aliases;
        req.source.syntax_aliases.count = 1;
        if (strcmp(argv[3], "executable") == 0) {
            req.output.hunk_name_override = "out.hunk";
        } else {
            req.output.bin_specs.items = bins;
            req.output.bin_specs.count = 1;
            req.output.srec_name_override = "out.srec";
        }
    }
    report = opforge_asm_assemble(&req);
    if (!report) return 3;
    ok = opforge_asm_report_status(report) == OPFORGE_STATUS_OK;
    if (!ok) fprintf(stderr, "%s\n", opforge_asm_report_message(report));
    opforge_asm_report_free(report);
    return ok ? 0 : 1;
}
