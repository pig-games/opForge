; SPDX-License-Identifier: GPL-3.0-or-later
.module amigaos.library.output
.pub
resident .segment name, output_section, version, revision, vectors
    .namespace .{output_section}
    .include "exec_library.i"
    .section .{output_section}, kind=code
        .exec_library_header .name, .version, .revision
        .byte .name, " "
        .exec_library_decimal .version
        .byte "."
        .exec_library_decimal .revision
        .byte 0
        .exec_library_init .version, .revision
        .long .vectors
        .exec_library_end
    .endsection
    .endnamespace
.endsegment
.endmodule
