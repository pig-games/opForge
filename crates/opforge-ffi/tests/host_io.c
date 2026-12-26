/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <assert.h>
#include <stdio.h>
#include <string.h>

typedef struct host {
    size_t writes, reads;
    int bad_source, fail_read, reject, malformed, preview;
} host;

static const uint8_t expected[] = {7, 0, 255};
static const char *const files[] = {
    "/virtual/main.asm", "/virtual/dep.asm", "/virtual/leaf.inc", "/virtual/raw.dat"
};
static const char *const contents[] = {
    ".module main\n.use dep (VALUE)\n.include \"leaf.inc\"\nstart:\n.byte VALUE+EXTRA\n.incbin \"raw.dat\"\n.endmodule\n",
    ".module dep\n.pub\nVALUE .const 5\n.priv\n.endmodule\n",
    "EXTRA .const 2\n",
    NULL
};

static int same_path(const char *a, const char *b) {
    while (*a && *b) {
        if ((*a == '\\' ? '/' : *a) != *b) return 0;
        ++a;
        ++b;
    }
    return *a == *b;
}

static uint32_t source(uint32_t op, const char *path, opforge_source_reply *out, void *ctx) {
    host *h = (host *)ctx;
    size_t i;
    const char *text;
    if (same_path(path, "/virtual")) {
        if (op == OPFORGE_SOURCE_STAT) return OPFORGE_SOURCE_DIRECTORY;
        if (op == OPFORGE_SOURCE_LIST) {
            out->entries.items = files;
            out->entries.count = 4;
            return OPFORGE_SOURCE_OK;
        }
        if (op != OPFORGE_SOURCE_CANONICALIZE) return OPFORGE_SOURCE_ERROR;
        text = "/virtual";
    } else {
        for (i = 0; i < 4 && !same_path(path, files[i]); ++i) {}
        if (i == 4) return OPFORGE_SOURCE_MISSING;
        if (op == OPFORGE_SOURCE_STAT) return OPFORGE_SOURCE_OK;
        text = files[i];
        if (op == OPFORGE_SOURCE_READ) {
            h->reads++;
            if (h->fail_read) return OPFORGE_SOURCE_ERROR;
            if (h->malformed) { out->len = 8; return OPFORGE_SOURCE_OK; }
            if (i == 3) {
                out->data = expected + 1;
                out->len = 2;
                return OPFORGE_SOURCE_OK;
            }
            if (i == 0 && h->preview) {
                text = " XDEF _Answer\n_Answer:\n moveq #42,d0\n rts\n";
            } else text = (i == 2 && h->bad_source) ? "EXTRA .const 2\n.byte unknown_name\n" : contents[i];
        } else if (op != OPFORGE_SOURCE_CANONICALIZE) return OPFORGE_SOURCE_MISSING;
    }
    out->data = (const uint8_t *)text;
    out->len = strlen(text);
    return OPFORGE_SOURCE_OK;
}

static uint8_t write_file(const char *path, const uint8_t *bytes, size_t len, void *ctx) {
    host *h = (host *)ctx;
    ++h->writes;
    if (strstr(path, "image.bin")) {
        assert(len == sizeof expected && !memcmp(bytes, expected, len));
    }
    return (uint8_t)!h->reject;
}

static void ok(const opforge_asm_report *r) {
    size_t i;
    assert(r);
    if (opforge_asm_report_status(r) != OPFORGE_STATUS_OK) {
        fprintf(stderr, "%s\n", opforge_asm_report_message(r));
        for (i = 0; i < opforge_diag_count_from_asm_report(r); ++i)
            fprintf(stderr, "%s\n", opforge_diag_message_from_asm_report(r, i));
    }
    assert(opforge_asm_report_status(r) == OPFORGE_STATUS_OK && !opforge_asm_report_code(r));
}

static void failed(opforge_asm_report *r) {
    assert(r && opforge_asm_report_status(r) != OPFORGE_STATUS_OK);
    assert(opforge_asm_report_message(r) && opforge_asm_report_code(r));
    opforge_asm_report_free(r);
}

static void verify(const opforge_asm_report *r) {
    size_t i;
    int found = 0;
    ok(r);
    assert(opforge_asm_report_output_count(r) == 5);
    assert(opforge_asm_report_source_line_count(r) && opforge_asm_report_source_line(r, 0));
    assert(opforge_asm_report_dependency_count(r) >= 4);
    for (i = 0; i < opforge_asm_report_dependency_count(r); ++i)
        if (strstr(opforge_asm_report_dependency(r, i), "raw.dat")) found |= 1;
    for (i = 0; i < opforge_asm_report_symbol_count(r); ++i) {
        opforge_symbol_view_v2 s = opforge_asm_report_symbol(r, i);
        if (strstr(s.name, "VALUE") && s.value == 5 && s.is_public) found |= 2;
    }
    for (i = 0; i < opforge_asm_report_output_count(r); ++i) {
        opforge_output_view_v2 file = opforge_asm_report_output(r, i);
        if (strstr(file.path, "image.bin") && file.len == sizeof expected &&
            !memcmp(file.data, expected, file.len)) found |= 4;
        if (strstr(file.path, "listing.lst")) found |= 8;
        if (strstr(file.path, "image.hex")) found |= 16;
        if (strstr(file.path, "symbols.lbl")) found |= 32;
        if (strstr(file.path, "image.d")) found |= 64;
    }
    assert(found == 127);
    assert(!opforge_asm_report_output(r, SIZE_MAX).path);
    assert(!opforge_asm_report_symbol(r, SIZE_MAX).name);
    assert(opforge_asm_report_trace_count(r) > 0);
    assert(opforge_asm_report_trace(r, 0).trace);
    assert(opforge_lockstep_report_match_count(opforge_asm_report_lockstep(r)) ==
           opforge_asm_report_lockstep_match_count(r));
}

int main(void) {
    host h = {0};
    const char *bins[] = {"image.bin"};
    opforge_output_callbacks sink = {NULL, write_file, &h};
    opforge_asm_request_v2 q;
    opforge_asm_session *s = NULL;
    opforge_prepared_asm_session *p;
    opforge_asm_report *r, *saved;
    size_t before;
    opforge_asm_request_v2_init(&q);
    q.base.source.root_path = files[0];
    q.base.execution.cpu_override = "6502";
    q.base.output.bin_specs.items = bins;
    q.base.output.bin_specs.count = 1;
    q.base.output.list_name_override = "listing.lst";
    q.base.output.hex_name_override = "image.hex";
    q.base.output.labels_file = "symbols.lbl";
    q.base.output.dependency_output_path = "image.d";
    q.base.output.dependency_make_phony = 1;
    q.source = source;
    q.source_user_data = &h;
    q.outputs = &sink;
    q.capture_outputs = 1;
    saved = opforge_asm_assemble_v2(&q);
    verify(saved);
    assert(h.writes == 5);
    r = opforge_asm_check_v2(&q);
    ok(r);
    assert(!opforge_asm_report_output_count(r) && h.writes == 5);
    opforge_asm_report_free(r);
    r = opforge_asm_session_create_v2(&q, &s);
    ok(r);
    opforge_asm_report_free(r);
    sink.write_file = NULL; /* The session owns its callback table copy. */
    r = opforge_asm_session_assemble(s);
    verify(r);
    opforge_asm_report_free(r);
    p = opforge_asm_session_prepare(s);
    assert(p && !opforge_prepared_error(p));
    assert(!strcmp(opforge_prepared_root_module_id(p), "main"));
    assert(opforge_prepared_root_path(p) && opforge_prepared_cpu_name(p));
    assert(opforge_prepared_dependency_count(p) && opforge_prepared_dependency(p, 0));
    assert(opforge_prepared_origin_count(p) && opforge_prepared_origin(p, 0).line);
    assert(opforge_prepared_file_count(p) && opforge_prepared_file_path(p, 0));
    assert(opforge_prepared_file_line_count(p, 0) && opforge_prepared_file_line(p, 0, 0));
    opforge_asm_session_free(s);
    before = h.writes;
    r = opforge_prepared_asm_session_check(p);
    ok(r);
    assert(!opforge_asm_report_output_count(r) && h.writes == before);
    opforge_asm_report_free(r);
    h.reject = 1;
    failed(opforge_prepared_asm_session_assemble(p));
    assert(h.writes == before + 1);
    h.reject = 0;
    r = opforge_prepared_asm_session_assemble(p);
    verify(r);
    opforge_asm_report_free(r);
    opforge_prepared_asm_session_free(p);
    verify(saved);
    opforge_asm_report_free(saved);

    failed(opforge_asm_assemble_v2(&q)); /* missing write callback */
    sink.write_file = write_file;
    before = h.writes;
    h.bad_source = 1;
    r = opforge_asm_assemble_v2(&q);
    assert(opforge_diag_count_from_asm_report(r) > 0);
    assert(opforge_diag_severity_from_asm_report(r, 0) == OPFORGE_DIAGNOSTIC_ERROR);
    assert(opforge_diag_code_from_asm_report(r, 0) && opforge_diag_line_from_asm_report(r, 0) == 2);
    assert(strstr(opforge_diag_file_from_asm_report(r, 0), "leaf.inc"));
    assert(strstr(opforge_diag_source_from_asm_report(r, 0), "unknown_name"));
    failed(r);
    h.bad_source = 0;
    h.fail_read = 1;
    failed(opforge_asm_assemble_v2(&q));
    r = opforge_asm_session_create_v2(&q, &s);
    ok(r);
    opforge_asm_report_free(r);
    p = opforge_asm_session_prepare(s);
    assert(p && opforge_prepared_error(p) && !opforge_prepared_root_path(p));
    opforge_prepared_asm_session_free(p);
    opforge_asm_session_free(s);
    h.fail_read = 0;
    h.malformed = 1;
    failed(opforge_asm_assemble_v2(&q));
    h.malformed = 0;
    q.base.output.no_outputs = 1;
    q.disable_runtime_traces = 1;
    r = opforge_asm_assemble_v2(&q);
    ok(r);
    assert(!opforge_asm_report_trace_count(r) && !opforge_asm_report_output_count(r));
    opforge_asm_report_free(r);
    assert(h.writes == before && h.reads > 0);
    q.base.execution.execution_mode = OPFORGE_EXECUTION_MODE_LOCKSTEP_VM;
    q.disable_runtime_traces = 0;
    r = opforge_asm_check_v2(&q);
    ok(r);
    assert(opforge_asm_report_lockstep_match_count(r) > 0);
    assert(opforge_lockstep_report_match_request_text(opforge_asm_report_lockstep(r), 0));
    opforge_asm_report_free(r);
    h.preview = 1;
    opforge_asm_request_v2_init(&q);
    q.base.source.root_path = files[0];
    q.base.execution.cpu_override = "68000";
    q.base.output.emit_outputs = OPFORGE_DEFAULT_OUTPUTS_DISABLE;
    q.syntax = OPFORGE_SYNTAX_MOT;
    q.hunk_object_name_override = "answer.o";
    q.source = source;
    q.source_user_data = &h;
    q.outputs = &sink;
    q.capture_outputs = 1;
    q.base.execution.execution_mode = OPFORGE_EXECUTION_MODE_VM;
    r = opforge_asm_session_create_v2(&q, &s);
    ok(r);
    opforge_asm_report_free(r);
    p = opforge_asm_session_prepare(s);
    assert(p && !opforge_prepared_error(p));
    {
        const uint32_t line = 1;
        r = opforge_prepared_preview_statements(p, &line, 1);
        ok(r);
        assert(opforge_asm_report_expansion_count(r) == 1);
        assert(strstr(opforge_asm_report_expansion(r, 0).replacement, ".export _Answer"));
        opforge_asm_report_free(r);
        failed(opforge_prepared_preview_statements(p, NULL, 1));
        r = opforge_prepared_asm_session_assemble(p);
        ok(r);
        assert(opforge_asm_report_output_count(r) == 1);
        assert(strstr(opforge_asm_report_output(r, 0).path, "answer.o"));
        assert(opforge_asm_report_output(r, 0).len > 4);
        assert(h.writes == before + 1);
        opforge_asm_report_free(r);
    }
    opforge_prepared_asm_session_free(p);
    opforge_asm_session_free(s);
    q.syntax = 99;
    failed(opforge_asm_session_create_v2(&q, &s));
    assert(!s);
    q.syntax = OPFORGE_SYNTAX_OPFORGE;
    q.syntax_aliases.count = SIZE_MAX;
    q.syntax_aliases.items = bins;
    failed(opforge_asm_assemble_v2(&q));
    failed(opforge_asm_check_v2(NULL));
    {
        opforge_opasm_process_config cfg = {" lda #1", 1, OPFORGE_EXECUTION_MODE_VM, "6502", NULL};
        opforge_opasm_tokenize_report *tokens = opforge_opasm_tokenize_with_config(&cfg);
        opforge_opasm_parse_report *parsed = opforge_opasm_parse_with_config(&cfg);
        assert(tokens && opforge_opasm_tokenize_report_token_count(tokens) > 0);
        assert(parsed && opforge_opasm_parse_report_kind(parsed) == OPFORGE_LINE_STATEMENT);
        opforge_opasm_tokenize_report_free(tokens);
        opforge_opasm_parse_report_free(parsed);
    }
    {
        opforge_formatter_config_v1 config;
        opforge_service_report_v1 *service;
        assert(opforge_formatter_config_init_v1(&config) == OPFORGE_STATUS_OK);
        config.mnemonic_case = 1;
        service = opforge_formatter_format_source_v1("    lda #1\n", &config);
        assert(service && strstr(opforge_service_report_text_v1(service), "LDA"));
        opforge_service_report_free_v1(service);
        service = opforge_registry_resolve_target_v1("6502");
        assert(service && !strcmp(opforge_service_report_text_v1(service), "m6502"));
        opforge_service_report_free_v1(service);
    }
    return 0;
}
