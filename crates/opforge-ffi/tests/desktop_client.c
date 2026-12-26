/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <stdio.h>
#include <string.h>

int main(int argc, char **argv) {
    opforge_asm_request_v2 req;
    opforge_asm_report *report;
    const char *aliases[] = {"SHORT_BEQ=BEQ"};
    const char *bins[] = {"out.bin"};
    int ok;
    if (argc != 4) return 2;
    opforge_asm_request_v2_init(&req);
    req.base.source.root_path = argv[1];
    req.base.output.out_dir = argv[2];
    req.base.execution.cpu_override = "68080";
    req.syntax = OPFORGE_SYNTAX_MOT;
    if (strcmp(argv[3], "object") == 0) {
        req.base.output.emit_outputs = OPFORGE_DEFAULT_OUTPUTS_DISABLE;
        req.hunk_object_name_override = "out.o";
    } else {
        req.syntax_aliases.items = aliases;
        req.syntax_aliases.count = 1;
        if (strcmp(argv[3], "executable") == 0) {
            req.hunk_name_override = "out.hunk";
        } else {
            req.base.output.bin_specs.items = bins;
            req.base.output.bin_specs.count = 1;
            req.srec_name_override = "out.srec";
        }
    }
    report = opforge_asm_assemble_v2(&req);
    if (!report) return 3;
    ok = opforge_asm_report_status(report) == OPFORGE_STATUS_OK;
    if (!ok) fprintf(stderr, "%s\n", opforge_asm_report_message(report));
    opforge_asm_report_free(report);
    return ok ? 0 : 1;
}
