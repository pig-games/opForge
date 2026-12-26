/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "opforge.h"
#include <assert.h>
#include <string.h>

/* This symbol only exists in a test build. */
extern void opforge_test_force_next_assemble_panic(void);

int main(void) {
    opforge_asm_request request;
    if (opforge_asm_request_init(&request, sizeof(request)) != OPFORGE_STATUS_OK) return 1;
    opforge_test_force_next_assemble_panic();
    opforge_asm_report *r = opforge_asm_assemble(&request);
    assert(r && opforge_asm_report_status(r) == OPFORGE_STATUS_ASSEMBLE_ERROR);
    assert(!strcmp(opforge_asm_report_code(r), "asm.workflow.internal"));
    assert(strstr(opforge_asm_report_message(r), "opforge_asm_assemble"));
    opforge_asm_report_free(r);
    r = opforge_asm_assemble(&request);
    assert(r && opforge_asm_report_status(r) == OPFORGE_STATUS_INVALID_REQUEST);
    opforge_asm_report_free(r);
    return 0;
}
