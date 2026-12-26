/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <stdio.h>
#include <string.h>

/* A single-file virtual filesystem with static reply storage. */
static uint32_t source(uint32_t op, const char *path, opforge_source_reply *reply, void *user) {
    static const char name[] = "answer.s";
    static const char program[] = " moveq #42,d0\n rts\n";
    static const char *const entries[] = {name};
    (void)user;
    if (strcmp(path, ".") == 0) {
        if (op == OPFORGE_SOURCE_STAT) return OPFORGE_SOURCE_DIRECTORY;
        if (op == OPFORGE_SOURCE_LIST) {
            reply->entries.items = entries;
            reply->entries.count = 1;
            return OPFORGE_SOURCE_OK;
        }
    }
    if (strcmp(path, name) != 0) return OPFORGE_SOURCE_MISSING;
    if (op == OPFORGE_SOURCE_STAT) return OPFORGE_SOURCE_OK;
    if (op == OPFORGE_SOURCE_READ || op == OPFORGE_SOURCE_CANONICALIZE) {
        const char *text = op == OPFORGE_SOURCE_READ ? program : name;
        reply->data = (const uint8_t *)text;
        reply->len = strlen(text);
        return OPFORGE_SOURCE_OK;
    }
    return OPFORGE_SOURCE_MISSING;
}

int main(void) {
    opforge_asm_request_v2 request;
    opforge_asm_request_v2_init(&request);
    request.base.source.root_path = "answer.s";
    request.base.execution.cpu_override = "68000";
    request.base.output.emit_outputs = OPFORGE_DEFAULT_OUTPUTS_DISABLE;
    request.syntax = OPFORGE_SYNTAX_MOT;
    request.hunk_object_name_override = "answer.o";
    request.source = source;
    request.capture_outputs = 1;

    opforge_asm_report *report = opforge_asm_assemble_v2(&request);
    if (!report) return 1;
    int success = opforge_asm_report_status(report) == OPFORGE_STATUS_OK;
    if (success) {
        opforge_output_view_v2 object = opforge_asm_report_output(report, 0);
        success = object.path && object.len >= 4;
        if (success) printf("%s (%zu bytes)\n", object.path, object.len);
        /* Consume object.data[0..object.len) before releasing the report. */
    } else {
        fprintf(stderr, "%s\n", opforge_asm_report_message(report));
    }
    opforge_asm_report_free(report);
    return success ? 0 : 1;
}
