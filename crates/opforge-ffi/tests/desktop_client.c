/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <stdio.h>
#include <string.h>

static int check_request(const char *cpu, uint32_t mode, const char *source,
                         opforge_status expected, uint32_t widths) {
    opforge_asm_report *r = opforge_asm_encode_fragment(cpu, mode, source, strlen(source));
    int ok = r && opforge_asm_report_status(r) == expected
        && opforge_asm_report_fragment_widths(r) == widths;
    if (expected != OPFORGE_STATUS_OK)
        ok = ok && !opforge_asm_report_fragment(r).data && !opforge_asm_report_fragment_fixup(r).symbol;
    opforge_asm_report_free(r);
    return ok;
}

static int check_fixed(const char *text, size_t len, const char *expected, size_t size) {
    const uint32_t modes[] = {OPFORGE_FRAGMENT_FIXED, OPFORGE_FRAGMENT_ABSOLUTE, OPFORGE_FRAGMENT_RELAXABLE};
    for (size_t i = 0; i < sizeof modes / sizeof modes[0]; ++i) {
        opforge_asm_report *r = opforge_asm_encode_fragment("68080", modes[i], text, len);
        opforge_fragment_view view = opforge_asm_report_fragment(r);
        opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
        int ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_OK
            && view.state == OPFORGE_FRAGMENT_COMPLETE && view.len == size
            && !opforge_asm_report_fragment_widths(r)
            && view.data && !memcmp(view.data, expected, size)
            && field.kind == OPFORGE_FIXUP_NONE && !field.symbol;
        opforge_asm_report_free(r);
        if (!ok) return 0;
    }
    return 1;
}

static int check_rejected(const char *text, size_t len, uint32_t state) {
    opforge_asm_report *r = opforge_asm_encode_fragment("68080", OPFORGE_FRAGMENT_FIXED, text, len);
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
    int ok = r && view.state == state && !view.data && !view.len
        && field.kind == OPFORGE_FIXUP_NONE && !field.symbol && opforge_asm_report_message(r);
    if (!text || !len || len > 256 || (unsigned char)text[0] == 0xff)
        ok = ok && opforge_asm_report_status(r) == OPFORGE_STATUS_INVALID_REQUEST;
    else
        ok = ok && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR
            && opforge_asm_report_error_kind(r)
            && opforge_diag_count_from_asm_report(r) == 1
            && opforge_diag_code_from_asm_report(r, 0)
            && opforge_diag_line_from_asm_report(r, 0) == 1
            && opforge_diag_column_from_asm_report(r, 0) != 0;
    opforge_asm_report_free(r);
    return ok;
}

static int check_absolute(const char *source, const void *expected, size_t size,
                          uint32_t offset, uint32_t addend) {
    const uint32_t modes[] = {OPFORGE_FRAGMENT_ABSOLUTE, OPFORGE_FRAGMENT_RELAXABLE};
    char text[257];
    size_t len = strlen(source);
    if (len >= sizeof text) return 0;
    for (size_t i = 0; i < sizeof modes / sizeof modes[0]; ++i) {
        memcpy(text, source, len);
        opforge_asm_report *r = opforge_asm_encode_fragment("68080", modes[i], text, len);
        memset(text, 0, sizeof text);
        opforge_fragment_view view = opforge_asm_report_fragment(r);
        opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
        int ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_OK
            && view.state == OPFORGE_FRAGMENT_RELOCATABLE && view.len == size
            && view.data && !memcmp(view.data, expected, size)
            && (opforge_asm_report_fragment_widths(r) & 4)
            && field.kind == OPFORGE_FIXUP_ABS32_BE && field.offset == offset
            && field.addend == addend && field.symbol && !strcmp(field.symbol, "_External");
        opforge_asm_report_free(r);
        if (!ok) return 0;
    }
    return 1;
}

static int check_fixup(const char *source, uint16_t opcode, uint32_t addend) {
    const uint8_t bytes[6] = {(uint8_t)(opcode >> 8), (uint8_t)opcode, 0, 0, 0, 0};
    return check_absolute(source, bytes, sizeof bytes, 2, addend);
}

static int check_relaxable(const char *source, const void *expected, size_t size,
                           uint32_t kind, const char *symbol, uint32_t offset, uint32_t addend) {
    char text[257];
    size_t len = strlen(source);
    if (len >= sizeof text || !check_rejected(source, len, OPFORGE_FRAGMENT_NEEDS_LAYOUT))
        return 0;
    memcpy(text, source, len);
    opforge_asm_report *r = opforge_asm_encode_fragment("68080", OPFORGE_FRAGMENT_ABSOLUTE, text, len);
    int ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR
        && !opforge_asm_report_fragment(r).data
        && opforge_asm_report_fragment_fixup(r).kind == OPFORGE_FIXUP_NONE;
    opforge_asm_report_free(r);
    r = opforge_asm_encode_fragment("68080", OPFORGE_FRAGMENT_RELAXABLE, text, len);
    memset(text, 0, sizeof text);
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
    ok = ok && r && opforge_asm_report_status(r) == OPFORGE_STATUS_OK
        && view.state == OPFORGE_FRAGMENT_RELOCATABLE && view.len == size
        && view.data && !memcmp(view.data, expected, size)
        && field.kind == kind && field.offset == offset
        && field.addend == addend && field.symbol && !strcmp(field.symbol, symbol);
    opforge_asm_report_free(r);
    return ok;
}

static int check_pc_fragment(const char *source, const void *expected, size_t size,
                             uint32_t offset, uint32_t addend) {
    return check_relaxable(source, expected, size, OPFORGE_FIXUP_PC16_BE, "_Table", offset, addend);
}

static int check_branch(void) {
    const char *invalid = "bne .L2+2147483648";
    opforge_asm_report *r = opforge_asm_encode_fragment("68080", OPFORGE_FRAGMENT_RELAXABLE, invalid, strlen(invalid));
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
    int ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR
        && view.state == OPFORGE_FRAGMENT_INVALID && !view.data && !view.len
        && field.kind == OPFORGE_FIXUP_NONE && !field.symbol
        && opforge_diag_column_from_asm_report(r, 0) == 9;
    opforge_asm_report_free(r);
    return ok && check_relaxable("bne .L2-4", "\x66\0\0\0", 4,
                                 OPFORGE_FIXUP_BRANCH_BE, ".L2", 2, 0xfffffffcU)
        && check_relaxable("bsr 8+.L12", "\x61\0\0\0", 4,
                           OPFORGE_FIXUP_BRANCH_BE, ".L12", 2, 8)
        && check_relaxable("bra.s 1b", "\x60\0", 2,
                           OPFORGE_FIXUP_BRANCH_FIXED_BE, "1b", 1, 0)
        && check_relaxable("dbra d3,12b+2", "\x51\xcb\0\0", 4,
                           OPFORGE_FIXUP_COUNTER_BE, "12b", 2, 2)
        && check_relaxable("fbne .L3", "\xf2\x8e\0\0", 4,
                           OPFORGE_FIXUP_BRANCH_WL_BE, ".L3", 2, 0)
        && check_relaxable("fdbne.l d1,1b", "\xf2\x49\0\x0e\0\1", 6,
                           OPFORGE_FIXUP_COUNTER_FIXED_BE, "1b", 4, 0);
}

static int check_invalid_absolute(const char *invalid) {
    opforge_asm_report *r = opforge_asm_encode_fragment("68080", OPFORGE_FRAGMENT_ABSOLUTE, invalid, strlen(invalid));
    opforge_fragment_view view = opforge_asm_report_fragment(r);
    opforge_fragment_fixup_view field = opforge_asm_report_fragment_fixup(r);
    int ok = r && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR
        && !view.data && !view.len && !field.symbol && field.kind == OPFORGE_FIXUP_NONE;
    opforge_asm_report_free(r);
    return ok;
}

static int check_symbolic_fragment(void) {
    return check_pc_fragment("lea _Table-4(pc),a0", "\x41\xfa\0\0", 4, 2, 0xfffffffcU)
        && check_pc_fragment("movem.l _Table(pc),d0/d2/a0-a1", "\x4c\xfa\x03\x05\0\0", 6, 4, 0)
        && check_pc_fragment("jsr _Table(pc)", "\x4e\xba\0\0", 4, 2, 0)
        && check_pc_fragment("movem.l 4+_Table(pc),d0-d3", "\x4c\xfa\0\x0f\0\0", 6, 4, 4)
        && check_pc_fragment("move.l _Table-8(pc),-12(a1)", "\x23\x7a\0\0\xff\xf4", 6, 2, 0xfffffff8U)
        && check_pc_fragment("move.w _Table(pc),0(a3)", "\x37\x7a\0\0\0\0", 6, 2, 0)
        && check_invalid_absolute("move.l #_External+2147483648,d0")
        && check_invalid_absolute("move.l #_External,_Other")
        && check_invalid_absolute("move.l _External,_External")
        && check_invalid_absolute("move.w #_External,d1")
        && check_invalid_absolute("move.l (a0),#_External")
        && check_invalid_absolute("move.l 4(pc),_External")
        && check_absolute("movem.l d0-d3,_External+8", "\x48\xf9\0\x0f\0\0\0\0", 8, 4, 8)
        && check_absolute("move.l 4+_External,([4,sp],8)",
                          "\x2f\xb9\0\0\0\0\x01\x62\0\x04\0\x08", 12, 2, 4)
        && check_absolute("move.w ([4,sp],8),_External-4",
                          "\x33\xf7\x01\x62\0\x04\0\x08\0\0\0\0", 12, 8, 0xfffffffcU)
        && check_absolute("move.l #_External,8(a0,d0.l*4)",
                          "\x21\xbc\0\0\0\0\x0c\x08", 8, 2, 0)
        && check_absolute("move.l 4(a0),_External-4", "\x23\xe8\0\x04\0\0\0\0", 8, 4, 0xfffffffcU)
        && check_absolute("move.l #0,_External", "\x23\xfc\0\0\0\0\0\0\0\0", 10, 6, 0)
        && check_absolute("and.l #0xff,_External+4", "\x02\xb9\0\0\0\xff\0\0\0\0", 10, 6, 4)
        && check_absolute("btst #7,_External", "\x08\x39\0\x07\0\0\0\0", 8, 4, 0)
        && check_fixup("add.l #2,_External", 0x54b9, 0)
        && check_absolute("move.l -8+_External,12(a1)", "\x23\x79\0\0\0\0\0\x0c", 8, 2, 0xfffffff8U)
        && check_fixup("add.l _External,d0", 0xd0b9, 0)
        && check_fixup("jsr _External", 0x4eb9, 0)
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
        || !check_request(NULL, OPFORGE_FRAGMENT_FIXED, "nop", OPFORGE_STATUS_INVALID_REQUEST, 0)
        || !check_request("68000", OPFORGE_FRAGMENT_FIXED, "nop", OPFORGE_STATUS_INVALID_REQUEST, 0)
        || !check_request("68080", 99, "nop", OPFORGE_STATUS_INVALID_REQUEST, 0)
        || !check_request("m68080", OPFORGE_FRAGMENT_RELAXABLE, "bra x", OPFORGE_STATUS_OK, 7)
        || !check_request("68080", OPFORGE_FRAGMENT_RELAXABLE, "bra.b x", OPFORGE_STATUS_OK, 1)
        || !check_request("68080", OPFORGE_FRAGMENT_RELAXABLE, "movel _X.123,d0", OPFORGE_STATUS_OK, 6)
        || !check_request("68080", OPFORGE_FRAGMENT_RELAXABLE, "move.l d0,_X", OPFORGE_STATUS_OK, 4)
        || !check_symbolic_fragment() || !check_branch()
        || !check_rejected("move.l #_External,d0", 20, OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL)
        || !check_rejected(NULL, 1, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("", 0, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("\xff", 1, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("nop\0nop", 7, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("bra target", 10, OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL)
        || !check_rejected("bra 4", 5, OPFORGE_FRAGMENT_NEEDS_LAYOUT)
        || !check_rejected("move.l x(a0),d1", 15, OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL)
        || !check_rejected("lea 0(pc),a0", 12, OPFORGE_FRAGMENT_NEEDS_LAYOUT)
        || !check_rejected("move.l 32768(a0),d1", 19, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("move.l ([4,pc]),d0", 18, OPFORGE_FRAGMENT_NEEDS_LAYOUT)
        || !check_rejected("move.l ([_x,sp]),d0", 19, OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL)
        || !check_rejected("move.l ([4,sp],),d0", 19, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("move.l (a0,d0.l*3),d1", 21, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("move.l (pc,d0.l*4),d1", 21, OPFORGE_FRAGMENT_NEEDS_LAYOUT)
        || !check_rejected("padd.b d0,d1,d2", 15, OPFORGE_FRAGMENT_INVALID)
        || !check_rejected("lsl.l #9,d0", 11, OPFORGE_FRAGMENT_INVALID)
        || !check_fixed("mulu.l d0,d1:d2", 15, "\x4c\x00\x24\x01", 4)
        || !check_fixed("movem.l d2-d4/a2-a3,-(sp)", 25, "\x48\xe7\x38\x30", 4)
        || !check_fixed("move.l d0,a0", 12, "\x20\x40", 2)
        || !check_fixed("move.l #12345,d0", 16, "\x20\x3c\0\0\x30\x39", 6)
        || !check_fixed("and.l #0xff,d0", 14, "\x02\x80\0\0\0\xff", 6)
        || !check_fixed("add.l #2,d0", 11, "\x54\x80", 2)
        || !check_fixed("vadd.b v0,v1,v2", 15, "\xfe\x00\x12\x10", 4)
        || !check_fixed("vmove16 v2,(a1)+", 16, "\x0e\xc2\x54\x19", 4)
        || !check_fixed("muls.l d1,d2", 12, "\x4c\x01\x28\x00", 4)
        || !check_fixed("mulu.l d1,d2", 12, "\x4c\x01\x20\x00", 4)
        || !check_fixed("add.l d1,d0!", 11, "\xd0\x81", 2)
        || !check_fixed("move.l (a1)+,-(sp)", 18, "\x2f\x19", 2)
        || !check_fixed("add.l ([8,sp]),d0", 17, "\xd0\xb7\x01\x61\x00\x08", 6)
        || !check_fixed("move.l (a0,d0.l*4),d1", 21, "\x22\x30\x0c\x00", 4)
        || !check_fixed("move.l 128(a0,d1.l*4),d1", 24, "\x22\x30\x1d\x20\x00\x80", 6)
        || !check_fixed("move.l ([sp,d0.l*4],8),d0", 25, "\x20\x37\x0d\x12\x00\x08", 6)
        || !check_fixed("move.l d0,([4,sp],8)", 20, "\x2f\x80\x01\x62\x00\x04\x00\x08", 8)
        || !check_fixed("move.l ([8,sp],d0.l*4),([4,sp],8)", 33,
                        "\x2f\xb7\x0d\x25\x00\x08\x01\x62\x00\x04\x00\x08", 12)
        || !check_fixed("move.l 4(a0),-8(a1)", 19, "\x23\x68\x00\x04\xff\xf8", 6))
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
