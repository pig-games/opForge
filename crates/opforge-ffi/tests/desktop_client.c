/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <stdio.h>
#include <string.h>

int main(int argc, char **argv) {
    opforge_asm_request req;
    opforge_asm_report *report;
    const char *aliases[] = {"SHORT_BEQ=BEQ"};
    const char *bins[] = {"out.bin"};
    int ok;
    if (argc != 4) return 2;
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
