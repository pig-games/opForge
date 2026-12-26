/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <stdio.h>

int main(void) {
    opforge_asm_request request;
    if (opforge_asm_request_init(&request, sizeof(request)) != OPFORGE_STATUS_OK) return 1;
    request.source.root_path = "answer.s";
    request.execution.cpu_override = "68000";
    request.output.emit_outputs = OPFORGE_DEFAULT_OUTPUTS_DISABLE;
    request.source.syntax = OPFORGE_SYNTAX_MOT;
    request.output.hunk_object_name_override = "answer.o";
    request.source.text = " moveq #42,d0\n rts\n";
    request.output.capture_outputs = 1;

    opforge_asm_report *report = opforge_asm_assemble(&request);
    if (!report) return 1;
    int success = opforge_asm_report_status(report) == OPFORGE_STATUS_OK;
    if (success) {
        opforge_output_view object = opforge_asm_report_output(report, 0);
        success = object.path && object.len >= 4;
        if (success) printf("%s (%zu bytes)\n", object.path, object.len);
        /* Consume object.data[0..object.len) before releasing the report. */
    } else {
        fprintf(stderr, "%s\n", opforge_asm_report_message(report));
    }
    opforge_asm_report_free(report);
    return success ? 0 : 1;
}
