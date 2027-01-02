// SPDX-License-Identifier: GPL-3.0-or-later

#ifndef OPFORGE_FFI_OPFORGE_H
#define OPFORGE_FFI_OPFORGE_H

#include <stddef.h>
#include <stdint.h>

#define OPFORGE_ABI_VERSION 1

#ifdef __cplusplus
extern "C" {
#endif

/*
 * This header is maintained manually alongside crates/opforge-ffi/src/.
 * Update it in the same change as any ABI adjustment and keep
 * crates/opforge-ffi/tests/abi_contract.rs green to catch contract drift.
 */

enum {
    OPFORGE_EXECUTION_MODE_DEFAULT = 0,
    OPFORGE_EXECUTION_MODE_RUST = 1,
    OPFORGE_EXECUTION_MODE_VM = 2,
    OPFORGE_EXECUTION_MODE_LOCKSTEP_RUST = 3,
    OPFORGE_EXECUTION_MODE_LOCKSTEP_VM = 4,
    OPFORGE_OUTPUT_FORMAT_TEXT = 0,
    OPFORGE_OUTPUT_FORMAT_JSON = 1,
    OPFORGE_DEFAULT_OUTPUTS_DEFAULT = 0,
    OPFORGE_DEFAULT_OUTPUTS_DISABLE = 1,
    OPFORGE_DEFAULT_OUTPUTS_ENABLE = 2,
    /* Use the stable Rust facade default label rendering. */
    OPFORGE_LABEL_OUTPUT_FORMAT_DEFAULT = 0,
    OPFORGE_LABEL_OUTPUT_FORMAT_VICE = 1,
    OPFORGE_LABEL_OUTPUT_FORMAT_CTAGS = 2,
    /* Plain name/value labels or JSON with OPFORGE_OUTPUT_FORMAT_JSON. */
    OPFORGE_LABEL_OUTPUT_FORMAT_NATIVE = 3,
};

typedef enum opforge_status {
    OPFORGE_STATUS_OK = 0,
    OPFORGE_STATUS_INVALID_REQUEST = 1,
    OPFORGE_STATUS_ASSEMBLE_ERROR = 2,
} opforge_status;

typedef enum opforge_diagnostic_severity {
    OPFORGE_DIAGNOSTIC_WARNING = 0,
    OPFORGE_DIAGNOSTIC_ERROR = 1,
    OPFORGE_DIAGNOSTIC_INVALID = 255,
} opforge_diagnostic_severity;

typedef enum opforge_processor_status {
    OPFORGE_PROCESSOR_STATUS_OK = 0,
    OPFORGE_PROCESSOR_STATUS_INVALID_REQUEST = 1,
    OPFORGE_PROCESSOR_STATUS_TOKENIZE_ERROR = 2,
    OPFORGE_PROCESSOR_STATUS_PARSE_ERROR = 3,
    OPFORGE_PROCESSOR_STATUS_RETURNED = 4,
} opforge_processor_status;

typedef enum opforge_token_kind {
    OPFORGE_TOKEN_IDENTIFIER = 0,
    OPFORGE_TOKEN_REGISTER = 1,
    OPFORGE_TOKEN_NUMBER = 2,
    OPFORGE_TOKEN_STRING = 3,
    OPFORGE_TOKEN_COMMA = 4,
    OPFORGE_TOKEN_COLON = 5,
    OPFORGE_TOKEN_DOLLAR = 6,
    OPFORGE_TOKEN_DOT = 7,
    OPFORGE_TOKEN_HASH = 8,
    OPFORGE_TOKEN_QUESTION = 9,
    OPFORGE_TOKEN_OPEN_BRACKET = 10,
    OPFORGE_TOKEN_CLOSE_BRACKET = 11,
    OPFORGE_TOKEN_OPEN_BRACE = 12,
    OPFORGE_TOKEN_CLOSE_BRACE = 13,
    OPFORGE_TOKEN_OPEN_PAREN = 14,
    OPFORGE_TOKEN_CLOSE_PAREN = 15,
    OPFORGE_TOKEN_OPERATOR = 16,
    OPFORGE_TOKEN_END = 17,
    OPFORGE_TOKEN_AT = 40,
    OPFORGE_TOKEN_INVALID = 255,
} opforge_token_kind;

typedef enum opforge_expr_node_kind {
    OPFORGE_EXPR_NUMBER = 0,
    OPFORGE_EXPR_IDENTIFIER = 1,
    OPFORGE_EXPR_REGISTER = 2,
    OPFORGE_EXPR_LIST = 3,
    OPFORGE_EXPR_INDEX = 4,
    OPFORGE_EXPR_MEMBER = 5,
    OPFORGE_EXPR_STRUCT_LITERAL = 6,
    OPFORGE_EXPR_CALL = 7,
    OPFORGE_EXPR_PLACEHOLDER = 8,
    OPFORGE_EXPR_INDIRECT = 9,
    OPFORGE_EXPR_DOLLAR = 10,
    OPFORGE_EXPR_STRING = 11,
    OPFORGE_EXPR_IMMEDIATE = 12,
    OPFORGE_EXPR_INDIRECT_LONG = 13,
    OPFORGE_EXPR_TUPLE = 14,
    OPFORGE_EXPR_ERROR = 15,
    OPFORGE_EXPR_TERNARY = 16,
    OPFORGE_EXPR_UNARY = 17,
    OPFORGE_EXPR_BINARY = 18,
    OPFORGE_EXPR_RANGE = 19,
    OPFORGE_EXPR_INVALID = 255,
} opforge_expr_node_kind;

typedef enum opforge_line_ast_kind {
    OPFORGE_LINE_EMPTY = 0,
    OPFORGE_LINE_CONDITIONAL = 1,
    OPFORGE_LINE_PLACE = 2,
    OPFORGE_LINE_PACK = 3,
    OPFORGE_LINE_USE = 4,
    OPFORGE_LINE_STATEMENT_DEF = 5,
    OPFORGE_LINE_STATEMENT_END = 6,
    OPFORGE_LINE_ASSIGNMENT = 7,
    OPFORGE_LINE_STATEMENT = 8,
    OPFORGE_LINE_INVALID = 255,
} opforge_line_ast_kind;

typedef struct opforge_string_list {
    const char *const *items;
    size_t count;
} opforge_string_list;

typedef uint8_t (*opforge_create_dir_callback)(const char *path, void *user_data);
typedef uint8_t (*opforge_write_file_callback)(
    const char *path,
    const uint8_t *data,
    size_t len,
    void *user_data
);

typedef struct opforge_output_callbacks {
    opforge_create_dir_callback create_dir;
    opforge_write_file_callback write_file;
    void *user_data;
} opforge_output_callbacks;

/*
 * Strings are NUL-terminated UTF-8. List counts are element counts. All inputs
 * must remain valid through the call. Session creation copies options, lists and
 * callback tables. Keep callback functions and user_data alive through the last
 * related session or prepared handle. Free each returned handle exactly once
 * using its matching free function. Prepared handles may outlive their session.
 *
 * Calls are synchronous. Serialize calls using a session and its descendants,
 * including destruction. Independent sessions may run concurrently. Callbacks
 * must be safe on the calling thread, must not reenter related handles, throw,
 * unwind or longjmp, and must synchronize shared state across independent calls.
 * Query handles only while live. Do not free borrowed pointers.
 * Never pass dangling, unaligned or undersized storage, including callback data.
 * A nonempty string list needs count non-NULL strings in a contiguous pointer
 * array. Counted buffers must fit in PTRDIFF_MAX bytes. Text excludes the NUL.
 * Build with release-ffi for unwind containment. Invalid pointers, exceptions
 * crossing a callback boundary and process aborts are outside this contract.
 */
enum {
    OPFORGE_SYNTAX_OPFORGE = 0,
    OPFORGE_SYNTAX_MOT = 1,
    OPFORGE_SOURCE_READ = 1,
    OPFORGE_SOURCE_STAT = 2,
    OPFORGE_SOURCE_LIST = 3,
    OPFORGE_SOURCE_CANONICALIZE = 4,
    OPFORGE_SOURCE_MISSING = 0,
    OPFORGE_SOURCE_OK = 1,
    OPFORGE_SOURCE_DIRECTORY = 2,
    OPFORGE_SOURCE_ERROR = 3
};

/*
 * Return MISSING for absent paths, ERROR for I/O failure. For STAT return OK
 * for a file or DIRECTORY for a directory. For other successful operations
 * return OK and fill the zero-initialized reply. READ supplies raw bytes,
 * including binary assets. CANONICALIZE supplies a stable UTF-8 path in data.
 * len counts bytes and excludes any terminator. NULL data requires len == 0.
 * LIST supplies full child paths in entries. The library copies reply buffers
 * before the next callback or API return. Keep them alive until then. Never
 * retain the library's path or reply pointer. A provider replaces filesystem
 * source lookup completely. Explicit runtime package paths are still on disk.
 */
typedef struct opforge_source_reply {
    const uint8_t *data;
    size_t len;
    opforge_string_list entries;
} opforge_source_reply;
typedef uint32_t (*opforge_source_callback)(
    uint32_t operation, const char *path, opforge_source_reply *reply, void *user_data
);

typedef struct opforge_asm_source_options {
    const char *root_path;
    const char *output_base;
    opforge_string_list defines;
    opforge_string_list include_paths;
    opforge_string_list module_paths;
    size_t pp_macro_depth;
    uint32_t syntax;
    opforge_string_list syntax_aliases; /* HELPER=NAME */
    /* Set text for a UTF-8 root with filesystem dependencies, or provider
     * for a complete host filesystem. Leave both NULL for disk input. */
    const char *text;
    opforge_source_callback provider;
    void *user_data;
} opforge_asm_source_options;

typedef struct opforge_asm_execution_options {
    uint32_t execution_mode;
    const char *cpu_override;
    uint32_t max_loop_iterations;
    const char *opasm_package_path;
    uint8_t disable_runtime_traces;
} opforge_asm_execution_options;

typedef struct opforge_asm_output_options {
    const char *out_dir;
    /* One of OPFORGE_DEFAULT_OUTPUTS_*; zero keeps the stable Rust facade default. */
    uint8_t emit_outputs;
    uint32_t output_format;
    const char *go_addr;
    opforge_string_list bin_specs;
    uint8_t fill_byte;
    uint8_t fill_byte_set;
    const char *labels_file;
    uint32_t label_output_format;
    const char *dependency_output_path;
    uint8_t dependency_append;
    uint8_t dependency_make_phony;
    const char *outfile_override;
    const char *list_name_override;
    const char *hex_name_override;
    const char *srec_name_override;
    const char *hunk_name_override;
    const char *hunk_object_name_override;
    const char *header_title;
    uint8_t no_outputs;
    const opforge_output_callbacks *callbacks;
    uint8_t capture_outputs;
} opforge_asm_output_options;

typedef struct opforge_asm_diagnostics_options {
    uint8_t debug_conditionals;
    size_t tab_size;
} opforge_asm_diagnostics_options;

typedef struct opforge_asm_request {
    size_t struct_size;
    opforge_asm_source_options source;
    opforge_asm_execution_options execution;
    opforge_asm_output_options output;
    opforge_asm_diagnostics_options diagnostics;
} opforge_asm_request;

typedef struct opforge_asm_report opforge_asm_report;
typedef struct opforge_asm_session opforge_asm_session;
typedef struct opforge_prepared_asm_session opforge_prepared_asm_session;
typedef struct opforge_opcore_tokenize_report opforge_opcore_tokenize_report;
typedef struct opforge_opasm_tokenize_report opforge_opasm_tokenize_report;
typedef struct opforge_opasm_parse_report opforge_opasm_parse_report;
typedef struct opforge_opasm_process_report opforge_opasm_process_report;
typedef struct opforge_processing_trace opforge_processing_trace;
typedef struct opforge_lockstep_report opforge_lockstep_report;
typedef struct opforge_registry opforge_registry;
typedef struct opforge_registry_cpu_view opforge_registry_cpu_view;
typedef struct opforge_opcore_expr_report opforge_opcore_expr_report;
typedef struct opforge_opcore_module_item_report opforge_opcore_module_item_report;

/*
 * Pass sizeof(*request) to init. A size mismatch returns INVALID_REQUEST
 * without writing. Set source.root_path even for memory input.
 * Set output.callbacks to receive files, output.capture_outputs to retain them
 * in the report, or both. With neither set, file input uses filesystem output.
 * Memory inputs require a destination when producing files.
 * write_file is required for delivery, create_dir optional. Return nonzero on
 * success. Paths and counted bytes are borrowed during each callback only.
 * Delivery follows successful assembly, directories then files in path order.
 * Rejection stops delivery and fails the report. Earlier callbacks cannot be
 * rolled back. Dependency append supplies this run's bytes for the host to append.
 * Check and no_outputs suppress writes. emit_outputs controls defaults only.
 * Non-NULL names select formats. Empty list, hex, S-record and executable
 * names derive a filename. Objects require an explicit name. Hunk executable and
 * object selection are mutually exclusive. No directives are injected.
 *
 * Assemble, check and session_create return owned reports, including on
 * invalid input, I/O errors or caught Rust panics. Inspect status, code and
 * message, then call opforge_asm_report_free. Creation clears out_session
 * on failure and transfers ownership on success. Free sessions and prepared
 * sessions using the matching *_free functions. Preparation errors are borrowed.
 */
opforge_status opforge_asm_request_init(opforge_asm_request *request, size_t size);
opforge_asm_report *opforge_asm_assemble(const opforge_asm_request *request);
opforge_asm_report *opforge_asm_check(const opforge_asm_request *request);
opforge_asm_report *opforge_asm_session_create(
    const opforge_asm_request *request, opforge_asm_session **out_session
);

typedef struct opforge_opasm_process_config {
    const char *line;
    uint32_t line_num;
    uint32_t execution_mode;
    const char *cpu_id;
    const char *dialect_override;
} opforge_opasm_process_config;

opforge_prepared_asm_session *opforge_asm_session_prepare(const opforge_asm_session *session);
opforge_asm_report *opforge_asm_session_assemble(const opforge_asm_session *session);
opforge_asm_report *opforge_asm_session_check(const opforge_asm_session *session);
opforge_asm_report *opforge_prepared_asm_session_assemble(
    const opforge_prepared_asm_session *prepared
);
opforge_asm_report *opforge_prepared_asm_session_check(
    const opforge_prepared_asm_session *prepared
);
void opforge_asm_session_free(opforge_asm_session *session);
void opforge_prepared_asm_session_free(opforge_prepared_asm_session *prepared);
enum {
    OPFORGE_FRAGMENT_FIXED = 0,
    OPFORGE_FRAGMENT_ABSOLUTE = 1,
    OPFORGE_FRAGMENT_RELAXABLE = 2
};
/* Encode one instruction. cpu is a borrowed NUL-terminated UTF-8 registry
 * name (currently 68080, m68080 or mc68080). An unsupported CPU or mode
 * returns INVALID_REQUEST. FIXED requires a self-contained instruction.
 * For ABSOLUTE and RELAXABLE see the additional rules below. source must
 * point to len readable bytes for this call (1..256 ASCII bytes, no NUL,
 * newline, label definitions, comments or directives). No terminator
 * needed. No I/O.
 * Independent calls may run concurrently. Inspect status and opforge_diag_*
 * on the returned report, then release it with opforge_asm_report_free.
 * All three modes return COMPLETE with no fixup for fixed forms using
 * D0-D7, A0-A7, (An), (An)+, -(An) or signed literal d16(An), including SP.
 * MOVE, ADD, SUB and CMP to An select the address form for .W or .L
 * unless ADD or SUB selects a quick literal. LEA.L is accepted as LEA.
 * MOVEM takes a slash-separated list of D0-D7 and A0-A7, including SP
 * and ascending same-class ranges, e.g. MOVEM.L D2-D4/A2-A3,-(SP).
 * Use a colon for register pairs, e.g. MULU.L D0,D1:D2. Fixed forms
 * accept package-defined extended registers where the encoder allows.
 * Fixed scalar forms also accept (An,Xn.L*4), d(An,Xn.L*4) and
 * (d,An,Xn.L*4). Signed byte offsets use a brief extension. Larger
 * signed 32-bit literals use a word or long displacement. Use .W or .L
 * on a data or address index and an optional scale of 1, 2, 4 or 8.
 * The index and its displacement must be fixed. No PC base.
 * Scalar instructions can access memory through a pointer at ([bd,An],od).
 * One optional Xn.W or Xn.L index (Dn or An, optional *1, *2, *4 or *8)
 * goes after An inside the brackets to index a pointer table, or after
 * the brackets before od to index the loaded pointer. Either signed
 * 32-bit literal displacement can be omitted. No symbols or PC here.
 * Fixed 128-bit AMMX instructions may also use V0-V31 directly.
 * Vector operands cannot be combined with symbolic fixups.
 * opForge checks each combination. 0(An) retains its displacement.
 * Scalar integer sources accept a literal after #, including 0x and $
 * hexadecimal notation. MOVE.L to Dn uses MOVEQ for signed byte values.
 * ADD and SUB use quick forms for 1..8. Explicit ADDI and SUBI keep
 * their extension. No shortening depends on a host symbol or address.
 * See documentation/libopforge-c-api.md for supported operations. */
opforge_asm_report *opforge_asm_encode_fragment(
    const char *cpu, uint32_t mode, const char *source, size_t len);

enum {
    OPFORGE_FRAGMENT_INVALID = 0,
    OPFORGE_FRAGMENT_COMPLETE = 1,
    OPFORGE_FRAGMENT_UNRESOLVED_SYMBOL = 2,
    OPFORGE_FRAGMENT_NEEDS_LAYOUT = 3,
    OPFORGE_FRAGMENT_NEEDS_FIXUP = 4,
    OPFORGE_FRAGMENT_RELOCATABLE = 5,
    /* Package and VM failures must never trigger host fallback. */
    OPFORGE_FRAGMENT_INTERNAL_ERROR = 6
};
typedef struct opforge_fragment_view {
    const uint8_t *data;
    size_t len;
    uint32_t state;
} opforge_fragment_view;

/* ABSOLUTE permits one symbolic ABS32 operand X, where X is name, name+N,
 * name-N, N+name or -N+name with a single literal and signed 32-bit
 * byte offset. Use X as a memory address or #X as a long immediate
 * source. Names can include GCC locals such as .LC0 and private symbols
 * such as _count.1234. Other operands must be fixed, including a register list
 * for MOVEM. MOVE can pair X on either side with a fixed indexed or
 * memory-indirect operand. A long immediate #X can also precede such
 * a destination, e.g. MOVE.L #X,([4,SP],8) or ADD.L #X,(A0,D0.L*4).
 * The encoder must emit exactly one absolute 32-bit
 * field, even for a nearby local symbol. Examples include ADD.L X,Dn,
 * MOVEM.L D0-D3,X and MOVE.L X,4(A0). MOVE.L to An and LEA.L are
 * aliases for MOVEA.L and LEA. Same input and ownership rules
 * as FIXED, which still rejects symbols.
 * On success inspect the fragment state before using its bytes. */

/* RELAXABLE includes ABSOLUTE and also accepts one symbolic
 * d16(PC) effective address X(PC) as the first or sole operand with
 * package-supported encodings such as LEA X(PC),An, PEA X(PC),
 * MOVEM.L X(PC),D0-D3 and MOVE.L X(PC),4(A0). Other operands must
 * be fixed. Branches accept one direct target with a signed addend.
 * BRA, BSR and Bcc allow .S/.B, .W or .L. FBcc allows .W or .L.
 * DBcc and FDBcc allow .W or .L for the counter. Unsuffixed forms
 * are described below. Host labels include .L[A-Za-z0-9_]+ and decimal
 * directional names such as 1f and 12b. Resolve the next (f) or previous
 * (b) definition in the host, never in the fragment. Use this API only
 * if the host owns layout, relaxation and final signed range checks. */

/* COMPLETE supplies exactly len final bytes. RELOCATABLE supplies len
 * unpadded bytes with one placeholder that the host MUST fix up. Both
 * are borrowed until report destruction. Other states return NULL and
 * zero bytes. NULL and non-fragment reports yield INVALID. Hosts may
 * retry source rejections only for ASSEMBLE_ERROR of kind "instruction".
 * Never retry an internal, invalid request or opaque resolver failure. */
opforge_fragment_view opforge_asm_report_fragment(const opforge_asm_report *report);

/* Bit mask of permitted displacement widths in bytes (1, 2 and/or 4).
 * Zero means no field. For ABS32, bit 2 permits converting the low EA to
 * d16(PC) when placement allows. For counters, 4 permits a long branch
 * expansion. A fixed counter always has a 2-byte field. */
uint32_t opforge_asm_report_fragment_widths(const opforge_asm_report *report);

enum {
    OPFORGE_FIXUP_NONE = 0,
    OPFORGE_FIXUP_ABS32_BE = 1,
    OPFORGE_FIXUP_PC16_BE = 2,
    OPFORGE_FIXUP_BRANCH_BE = 3,
    OPFORGE_FIXUP_BRANCH_WL_BE = 4,
    OPFORGE_FIXUP_BRANCH_FIXED_BE = 5,
    OPFORGE_FIXUP_COUNTER_BE = 6,
    OPFORGE_FIXUP_COUNTER_FIXED_BE = 7
};
typedef struct opforge_fragment_fixup_view {
    const char *symbol;
    uint32_t kind;
    uint32_t offset;
    uint32_t addend;
} opforge_fragment_fixup_view;

/* RELOCATABLE has exactly one field. For ABS32_BE replace four zero bytes at
 * the instruction-relative byte offset with the absolute symbol address
 * plus addend modulo 2^32, big endian, with no PC adjustment. Use offset
 * and len from the report. Other extension words may precede or follow
 * this field. Preserve every byte outside [offset, offset + 4).
 * For PC16_BE the two zero bytes at the reported offset represent a
 * signed big-endian displacement. After layout compute symbol + signed
 * addend - (instruction start + offset) in wide arithmetic. A mask may
 * precede the field and a destination word may follow it. If outside
 * [-32768, 32767], relax and recheck layout or reject. When widening,
 * keep the same PC base and move any trailing bytes past the new field.
 * For BRANCH_BE the four bytes are the package opcode followed by three
 * zero bytes. The provisional displacement word and PC base are at offset
 * 2. Resolve a same-section symbol with the same signed arithmetic as
 * PC16_BE. Preserve the opcode byte. Select a signed byte in byte 1
 * (except 0 and -1), a zero marker and signed 16-bit word, or a 0xff
 * marker and signed 32-bit long, big endian. Recheck after layout changes.
 * BRANCH_WL_BE is an unsized FBcc. Use the same PC base at offset 2.
 * Keep the word or set bit 6 of byte 1 and use a signed 32-bit field.
 * BRANCH_FIXED_BE has a zero field of len - offset bytes. Use the same
 * PC base at byte 2 even when offset is 1. Reject byte values 0 and -1.
 * Keep the exact width for both integer and floating-point branches.
 * COUNTER_BE and COUNTER_FIXED_BE have a signed 16-bit field at offset
 * 2 or 4. Use this offset as PC base. Require an even displacement,
 * then OR in bit zero of the template word (1 for a long counter).
 * Only COUNTER_BE (unsuffixed integer DBcc) permits host expansion to
 * a loop and long branch sequence. Check reach from the new branch PC.
 * Reject unsupported kinds, out-of-range values and unbound targets.
 * Never infer the offset from len or truncate a displacement. The addend
 * contains the two's-complement bits of the offset (-4 is 0xfffffffc).
 * A host recording a relocation passes this offset exactly once. The
 * case-sensitive ASCII symbol is NUL-terminated and borrowed until report
 * destruction. Do not free views or race their use with report destruction.
 * All other reports, including NULL, yield NONE with NULL symbol and zeros. */
opforge_fragment_fixup_view opforge_asm_report_fragment_fixup(const opforge_asm_report *report);

opforge_status opforge_asm_report_status(const opforge_asm_report *report);
size_t opforge_asm_report_error_count(const opforge_asm_report *report);
size_t opforge_asm_report_warning_count(const opforge_asm_report *report);
size_t opforge_asm_report_lockstep_match_count(const opforge_asm_report *report);
size_t opforge_asm_report_lockstep_divergence_count(const opforge_asm_report *report);
/*
 * Returned string is borrowed from opforge_asm_report and remains valid until
 * opforge_asm_report_free(report). Do not free it.
 */
const char *opforge_asm_report_message(const opforge_asm_report *report);
void opforge_asm_report_free(opforge_asm_report *report);

/*
 * All views, strings, counted bytes, traces, lockstep details and preparation
 * errors below are borrowed from the queried handle. Do not free them. They
 * remain valid until that handle is freed, even after another assembly.
 * Index from zero. Invalid indices return zero-filled views, zero or NULL.
 * Lines in source locations are one-based. Text is UTF-8 with embedded NUL
 * replaced by space. Artifact data is binary, has exactly len bytes and has
 * no terminator. An empty artifact still has a non-NULL path.
 */
typedef struct opforge_output_view {
    const char *path;
    const uint8_t *data;
    size_t len;
} opforge_output_view;
typedef struct opforge_symbol_view {
    const char *name;
    const char *module_id;
    uint32_t value;
    uint8_t is_variable;
    uint8_t is_public;
    uint8_t updated;
} opforge_symbol_view;
typedef struct opforge_origin_view {
    const char *file;
    const char *unexpanded;
    uint32_t line;
    uint32_t syntax;
    uint8_t generated;
    uint8_t continuation;
    uint8_t macro_scope;
    uint8_t caller_relative;
    const char *template_owner;
    uint8_t search_binary_roots;
    uint8_t has_reviewed_statement;
    uint32_t reviewed_syntax; /* available when has_reviewed_statement is nonzero */
} opforge_origin_view;
typedef struct opforge_trace_view {
    const opforge_processing_trace *trace;
    uint32_t line;
    uint8_t pass;
} opforge_trace_view;

typedef struct opforge_parser_error_view {
    const char *message;
    const char *file;
    uint32_t line;
    size_t col_start;
    size_t col_end;
} opforge_parser_error_view;

/* Error kinds are assembler, cli, conditional, directive, expression,
 * instruction, io, parser, preprocess or symbol. NULL means unavailable.
 * The run's kind is present only for an underlying AsmRunError. A missing
 * parser attachment yields a zeroed view with NULL message. */
const char *opforge_asm_report_error_kind(const opforge_asm_report *report);
const char *opforge_diag_kind_from_asm_report(const opforge_asm_report *report, size_t index);
opforge_parser_error_view opforge_diag_parser_error_from_asm_report(
    const opforge_asm_report *report, size_t index
);
/* Workflow code is NULL on success. A diagnostic source is optional. */
const char *opforge_asm_report_code(const opforge_asm_report *report);
const char *opforge_diag_source_from_asm_report(const opforge_asm_report *report, size_t index);
size_t opforge_asm_report_source_line_count(const opforge_asm_report *report);
const char *opforge_asm_report_source_line(const opforge_asm_report *report, size_t index);
size_t opforge_asm_report_output_count(const opforge_asm_report *report);
opforge_output_view opforge_asm_report_output(const opforge_asm_report *report, size_t index);
/* Successful runs include completed symbols and dependencies, including active binary assets. */
size_t opforge_asm_report_symbol_count(const opforge_asm_report *report);
opforge_symbol_view opforge_asm_report_symbol(const opforge_asm_report *report, size_t index);
size_t opforge_asm_report_dependency_count(const opforge_asm_report *report);
const char *opforge_asm_report_dependency(const opforge_asm_report *report, size_t index);
size_t opforge_asm_report_trace_count(const opforge_asm_report *report);
opforge_trace_view opforge_asm_report_trace(const opforge_asm_report *report, size_t index);
const opforge_lockstep_report *opforge_asm_report_lockstep(const opforge_asm_report *report);

/* Preparation can return a failure handle. Inspect its borrowed error before
 * querying metadata. Preparation precedes execution-time include/asset reads.
 * Origin index i describes expanded line i+1. Source files are sorted by path. */
const opforge_asm_report *opforge_prepared_error(const opforge_prepared_asm_session *prepared);
const char *opforge_prepared_root_path(const opforge_prepared_asm_session *prepared);
const char *opforge_prepared_root_module_id(const opforge_prepared_asm_session *prepared);
const char *opforge_prepared_cpu_name(const opforge_prepared_asm_session *prepared);
const char *opforge_prepared_root_file(const opforge_prepared_asm_session *prepared);
uint32_t opforge_prepared_default_syntax(const opforge_prepared_asm_session *prepared);
size_t opforge_prepared_source_max_depth(const opforge_prepared_asm_session *prepared);
size_t opforge_prepared_define_count(const opforge_prepared_asm_session *prepared);
const char *opforge_prepared_define(const opforge_prepared_asm_session *prepared, size_t index);
size_t opforge_prepared_dependency_count(const opforge_prepared_asm_session *prepared);
const char *opforge_prepared_dependency(const opforge_prepared_asm_session *prepared, size_t index);
size_t opforge_prepared_origin_count(const opforge_prepared_asm_session *prepared);
opforge_origin_view opforge_prepared_origin(const opforge_prepared_asm_session *prepared, size_t index);
size_t opforge_prepared_file_count(const opforge_prepared_asm_session *prepared);
const char *opforge_prepared_file_path(const opforge_prepared_asm_session *prepared, size_t index);
size_t opforge_prepared_file_line_count(const opforge_prepared_asm_session *prepared, size_t index);
const char *opforge_prepared_file_line(const opforge_prepared_asm_session *prepared, size_t file_index, size_t line_index);

/* Preview direct statement calls with one check and no output. Supply count > 0
 * one-based root lines. The owned report contains all expansions in input order
 * or zero when no stable preview exists. Definition is a path, or the embedded
 * source itself when bundled is nonzero. Strings borrow the report. */
typedef struct opforge_expansion_view {
    const char *definition;
    const char *replacement;
    uint32_t body_line;
    uint8_t bundled;
} opforge_expansion_view;
opforge_asm_report *opforge_prepared_preview_statements(
    const opforge_prepared_asm_session *prepared, const uint32_t *lines, size_t count
);
size_t opforge_asm_report_expansion_count(const opforge_asm_report *report);
opforge_expansion_view opforge_asm_report_expansion(const opforge_asm_report *report, size_t index);

enum {
    OPFORGE_REGISTRY_CPU_SUPPORT = 0,
    OPFORGE_REGISTRY_CAPABILITIES = 1,
    OPFORGE_CASE_KEEP = 0,
    OPFORGE_CASE_UPPER = 1,
    OPFORGE_CASE_LOWER = 2,
    OPFORGE_LABEL_CASE_LOWER_CAMEL = 3,
    OPFORGE_LABEL_CASE_UPPER_CAMEL = 4,
    OPFORGE_LABEL_CASE_UPPER_SNAKE = 5,
    OPFORGE_INDENT_SPACE = 0,
    OPFORGE_INDENT_TAB = 1,
    OPFORGE_COLON_KEEP = 0,
    OPFORGE_COLON_WITH = 1,
    OPFORGE_COLON_WITHOUT = 2
};

/* In-memory host services. All strings are NUL-terminated UTF-8.
 * Call opforge_formatter_config_init(&config, sizeof(config)) before use.
 * struct_size must equal sizeof(opforge_formatter_config).
 * Boolean settings accept 0/1. indent_char: 0 space, 1 tab.
 * Case settings: 0 keep, 1 upper, 2 lower. Label cases additionally accept
 * 3 lowerCamel, 4 UpperCamel, 5 UPPER_SNAKE. label_colon_style:
 * 0 keep, 1 with, 2 without. label_alignment_column must be positive.
 * Null config uses defaults. No filesystem I/O occurs.
 */
typedef struct opforge_formatter_config {
    size_t struct_size;
    uint8_t preserve_line_endings;
    uint8_t preserve_final_newline;
    uint8_t align_unlabeled_instructions;
    uint8_t split_long_label_instructions;
    size_t label_alignment_column;
    size_t max_consecutive_blank_lines;
    uint32_t indent_char;
    uint32_t label_colon_style;
    uint32_t directive_case;
    uint32_t mnemonic_case;
    uint32_t register_case;
    uint32_t hex_literal_case;
    uint32_t label_case;
    uint32_t routine_label_case;
    uint32_t data_label_case;
    uint32_t constant_label_case;
} opforge_formatter_config;
typedef struct opforge_service_report opforge_service_report;
opforge_status opforge_formatter_config_init(opforge_formatter_config *config, size_t size);
opforge_service_report *opforge_formatter_format_source(const char *source, const opforge_formatter_config *config);
/* Use OPFORGE_REGISTRY_* and OPFORGE_OUTPUT_FORMAT_* constants. */
opforge_service_report *opforge_registry_report(uint32_t kind, uint32_t format);
/* Null name resolves the facade default CPU; aliases resolve to canonical IDs. */
opforge_service_report *opforge_registry_resolve_target(const char *name);
/* Scan a list of source lines for CPU transitions. Return the canonical CPU
 * for the given one-based line. NULL default_cpu selects the facade default. */
opforge_service_report *opforge_registry_cpu_for_line(
    opforge_string_list lines, uint32_t line, const char *default_cpu
);
/* Route through the default editor runtime; use the existing opasm process
 * report accessors and opforge_opasm_process_report_free for this result. */
opforge_opasm_process_report *opforge_editor_route_line(const char *line, uint32_t line_num);
/* Returned strings are borrowed until report_free; text is always present for
 * a live report, message is null on success. Null reports return invalid status,
 * null strings and zero counts. Diagnostics are formatter fallback warnings;
 * line numbers are 1-based. Invalid indexes return zero/null. */
opforge_status opforge_service_report_status(const opforge_service_report *report);
const char *opforge_service_report_text(const opforge_service_report *report);
const char *opforge_service_report_message(const opforge_service_report *report);
size_t opforge_service_report_diagnostic_count(const opforge_service_report *report);
size_t opforge_service_report_diagnostic_line(const opforge_service_report *report, size_t index);
const char *opforge_service_report_diagnostic_message(const opforge_service_report *report, size_t index);
void opforge_service_report_free(opforge_service_report *report);

/*
 * Stable registry query surface over the hardened Rust API.
 * Returned strings are borrowed from opforge_registry or
 * opforge_registry_cpu_view and remain valid until that owner is freed.
 */
opforge_registry *opforge_registry_default(void);
size_t opforge_registry_alias_count(const opforge_registry *registry);
const char *opforge_registry_alias(const opforge_registry *registry, size_t index);
size_t opforge_registry_cpu_count(const opforge_registry *registry);
const char *opforge_registry_cpu_id(const opforge_registry *registry, size_t index);
size_t opforge_registry_family_count(const opforge_registry *registry);
const char *opforge_registry_family_id(const opforge_registry *registry, size_t index);
size_t opforge_registry_dialect_count(const opforge_registry *registry);
const char *opforge_registry_dialect_id(const opforge_registry *registry, size_t index);
size_t opforge_registry_directive_keyword_count(const opforge_registry *registry);
const char *opforge_registry_directive_keyword(
    const opforge_registry *registry,
    size_t index
);
opforge_registry_cpu_view *opforge_registry_cpu_view_lookup(
    const opforge_registry *registry,
    const char *cpu_id
);
const char *opforge_registry_cpu_view_family_id(const opforge_registry_cpu_view *view);
const char *opforge_registry_cpu_view_dialect_id(const opforge_registry_cpu_view *view);
size_t opforge_registry_cpu_view_mnemonic_count(const opforge_registry_cpu_view *view);
const char *opforge_registry_cpu_view_mnemonic(
    const opforge_registry_cpu_view *view,
    size_t index
);
size_t opforge_registry_cpu_view_register_count(const opforge_registry_cpu_view *view);
const char *opforge_registry_cpu_view_register(
    const opforge_registry_cpu_view *view,
    size_t index
);
size_t opforge_registry_cpu_view_runtime_directive_count(
    const opforge_registry_cpu_view *view
);
const char *opforge_registry_cpu_view_runtime_directive(
    const opforge_registry_cpu_view *view,
    size_t index
);
void opforge_registry_free(opforge_registry *registry);
void opforge_registry_cpu_view_free(opforge_registry_cpu_view *view);

/*
 * Read-only diagnostics enumeration over an opforge_asm_report.
 * Returned strings are borrowed from the report and remain valid until the
 * report is freed.
 */
size_t opforge_diag_count_from_asm_report(const opforge_asm_report *report);
opforge_diagnostic_severity opforge_diag_severity_from_asm_report(
    const opforge_asm_report *report,
    size_t index
);
uint32_t opforge_diag_line_from_asm_report(const opforge_asm_report *report, size_t index);
size_t opforge_diag_column_from_asm_report(const opforge_asm_report *report, size_t index);
size_t opforge_diag_col_end_from_asm_report(const opforge_asm_report *report, size_t index);
const char *opforge_diag_message_from_asm_report(
    const opforge_asm_report *report,
    size_t index
);
const char *opforge_diag_code_from_asm_report(
    const opforge_asm_report *report,
    size_t index
);
const char *opforge_diag_file_from_asm_report(
    const opforge_asm_report *report,
    size_t index
);
size_t opforge_diag_related_span_count_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index
);
const char *opforge_diag_related_span_file_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t span_index
);
uint32_t opforge_diag_related_span_line_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t span_index
);
size_t opforge_diag_related_span_col_start_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t span_index
);
size_t opforge_diag_related_span_col_end_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t span_index
);
const char *opforge_diag_related_span_label_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t span_index
);
uint8_t opforge_diag_related_span_is_primary_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t span_index
);
size_t opforge_diag_note_count_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index
);
const char *opforge_diag_note_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t note_index
);
size_t opforge_diag_help_count_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index
);
const char *opforge_diag_help_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t help_index
);
size_t opforge_diag_fixit_count_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index
);
const char *opforge_diag_fixit_file_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t fixit_index
);
uint32_t opforge_diag_fixit_line_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t fixit_index
);
size_t opforge_diag_fixit_col_start_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t fixit_index
);
size_t opforge_diag_fixit_col_end_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t fixit_index
);
const char *opforge_diag_fixit_replacement_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t fixit_index
);
const char *opforge_diag_fixit_applicability_from_asm_report(
    const opforge_asm_report *report,
    size_t diag_index,
    size_t fixit_index
);

/*
 * Read-only token enumeration over an opforge_opcore tokenization report.
 * Returned strings are borrowed from the report and remain valid until the
 * report is freed.
 */
opforge_opcore_tokenize_report *opforge_opcore_tokenize_line(
    const char *line,
    uint32_t line_num
);
opforge_processor_status opforge_opcore_tokenize_report_status(
    const opforge_opcore_tokenize_report *report
);
size_t opforge_opcore_tokenize_report_token_count(
    const opforge_opcore_tokenize_report *report
);
opforge_token_kind opforge_opcore_tokenize_report_token_kind(
    const opforge_opcore_tokenize_report *report,
    size_t index
);
const char *opforge_opcore_tokenize_report_token_text(
    const opforge_opcore_tokenize_report *report,
    size_t index
);
uint32_t opforge_opcore_tokenize_report_token_line(
    const opforge_opcore_tokenize_report *report,
    size_t index
);
size_t opforge_opcore_tokenize_report_token_col_start(
    const opforge_opcore_tokenize_report *report,
    size_t index
);
size_t opforge_opcore_tokenize_report_token_col_end(
    const opforge_opcore_tokenize_report *report,
    size_t index
);
const char *opforge_opcore_tokenize_report_error_message(
    const opforge_opcore_tokenize_report *report
);
uint32_t opforge_opcore_tokenize_report_error_line(
    const opforge_opcore_tokenize_report *report
);
size_t opforge_opcore_tokenize_report_error_col_start(
    const opforge_opcore_tokenize_report *report
);
size_t opforge_opcore_tokenize_report_error_col_end(
    const opforge_opcore_tokenize_report *report
);
void opforge_opcore_tokenize_report_free(opforge_opcore_tokenize_report *report);

/*
 * Read-only token enumeration over an opforge_opasm statement-tokenization report.
 * Returned strings are borrowed from the report and remain valid until the
 * report is freed.
 */
opforge_opasm_tokenize_report *opforge_opasm_tokenize_statement(
    const char *line,
    uint32_t line_num
);
opforge_processor_status opforge_opasm_tokenize_report_status(
    const opforge_opasm_tokenize_report *report
);
size_t opforge_opasm_tokenize_report_token_count(
    const opforge_opasm_tokenize_report *report
);
opforge_token_kind opforge_opasm_tokenize_report_token_kind(
    const opforge_opasm_tokenize_report *report,
    size_t index
);
const char *opforge_opasm_tokenize_report_token_text(
    const opforge_opasm_tokenize_report *report,
    size_t index
);
uint32_t opforge_opasm_tokenize_report_token_line(
    const opforge_opasm_tokenize_report *report,
    size_t index
);
size_t opforge_opasm_tokenize_report_token_col_start(
    const opforge_opasm_tokenize_report *report,
    size_t index
);
size_t opforge_opasm_tokenize_report_token_col_end(
    const opforge_opasm_tokenize_report *report,
    size_t index
);
const char *opforge_opasm_tokenize_report_error_message(
    const opforge_opasm_tokenize_report *report
);
uint32_t opforge_opasm_tokenize_report_error_line(
    const opforge_opasm_tokenize_report *report
);
size_t opforge_opasm_tokenize_report_error_col_start(
    const opforge_opasm_tokenize_report *report
);
size_t opforge_opasm_tokenize_report_error_col_end(
    const opforge_opasm_tokenize_report *report
);
void opforge_opasm_tokenize_report_free(opforge_opasm_tokenize_report *report);

/*
 * Read-only parsed line enumeration over an opforge_opasm statement-parse report.
 * Returned strings are borrowed from the report and remain valid until the
 * report is freed.
 */
opforge_opasm_parse_report *opforge_opasm_parse_statement(
    const char *line,
    uint32_t line_num
);
opforge_processor_status opforge_opasm_parse_report_status(
    const opforge_opasm_parse_report *report
);
opforge_line_ast_kind opforge_opasm_parse_report_kind(
    const opforge_opasm_parse_report *report
);
const char *opforge_opasm_parse_report_use_module_id(
    const opforge_opasm_parse_report *report
);
const char *opforge_opasm_parse_report_use_alias(
    const opforge_opasm_parse_report *report
);
size_t opforge_opasm_parse_report_use_item_count(
    const opforge_opasm_parse_report *report
);
const char *opforge_opasm_parse_report_use_item_name(
    const opforge_opasm_parse_report *report,
    size_t index
);
const char *opforge_opasm_parse_report_statement_mnemonic(
    const opforge_opasm_parse_report *report
);
size_t opforge_opasm_parse_report_statement_operand_count(
    const opforge_opasm_parse_report *report
);
const char *opforge_opasm_parse_report_statement_operand_text(
    const opforge_opasm_parse_report *report,
    size_t index
);
const char *opforge_opasm_parse_report_error_message(
    const opforge_opasm_parse_report *report
);
uint32_t opforge_opasm_parse_report_error_line(
    const opforge_opasm_parse_report *report
);
size_t opforge_opasm_parse_report_error_col_start(
    const opforge_opasm_parse_report *report
);
size_t opforge_opasm_parse_report_error_col_end(
    const opforge_opasm_parse_report *report
);
void opforge_opasm_parse_report_free(opforge_opasm_parse_report *report);

/*
 * Read-only processed line enumeration over an opforge_opasm processing report.
 * Returned strings are borrowed from the report and remain valid until the
 * report is freed.
 */
/* These calls share CPU, dialect and mode selection. Use the corresponding
 * tokenize/parse/process report free function. Lower-level processor and
 * registry constructors can return NULL on a caught panic. */
opforge_opasm_tokenize_report *opforge_opasm_tokenize_with_config(const opforge_opasm_process_config *request);
opforge_opasm_parse_report *opforge_opasm_parse_with_config(const opforge_opasm_process_config *request);
opforge_opasm_process_report *opforge_opasm_process_statement(
    const opforge_opasm_process_config *request
);
opforge_processor_status opforge_opasm_process_report_status(
    const opforge_opasm_process_report *report
);
opforge_line_ast_kind opforge_opasm_process_report_kind(
    const opforge_opasm_process_report *report
);
const char *opforge_opasm_process_report_use_module_id(
    const opforge_opasm_process_report *report
);
const char *opforge_opasm_process_report_use_alias(
    const opforge_opasm_process_report *report
);
size_t opforge_opasm_process_report_use_item_count(
    const opforge_opasm_process_report *report
);
const char *opforge_opasm_process_report_use_item_name(
    const opforge_opasm_process_report *report,
    size_t index
);
const char *opforge_opasm_process_report_statement_mnemonic(
    const opforge_opasm_process_report *report
);
size_t opforge_opasm_process_report_statement_operand_count(
    const opforge_opasm_process_report *report
);
const char *opforge_opasm_process_report_statement_operand_text(
    const opforge_opasm_process_report *report,
    size_t index
);
size_t opforge_opasm_process_report_trace_request_count(
    const opforge_opasm_process_report *report
);
opforge_processing_trace *opforge_opasm_process_report_processing_trace(
    const opforge_opasm_process_report *report
);
/*
 * Returned strings are borrowed from opforge_processing_trace and remain valid
 * until that owner is freed.
 */
size_t opforge_processing_trace_request_count(
    const opforge_processing_trace *trace
);
const char *opforge_processing_trace_request_text(
    const opforge_processing_trace *trace,
    size_t index
);
size_t opforge_opasm_process_report_lockstep_match_count(
    const opforge_opasm_process_report *report
);
opforge_lockstep_report *opforge_opasm_process_report_lockstep_report(
    const opforge_opasm_process_report *report
);
size_t opforge_opasm_process_report_lockstep_divergence_count(
    const opforge_opasm_process_report *report
);
/*
 * Returned strings are borrowed from opforge_lockstep_report and remain valid
 * until that owner is freed.
 */
size_t opforge_lockstep_report_match_count(const opforge_lockstep_report *report);
size_t opforge_lockstep_report_divergence_count(const opforge_lockstep_report *report);
const char *opforge_lockstep_report_match_stage_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_match_request_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_match_category_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_stage_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_request_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_processor_domain(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_continuation_head(
    const opforge_lockstep_report *report,
    size_t index
);
uint32_t opforge_lockstep_report_divergence_source_line(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_active_cpu(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_active_dialect(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_left_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_right_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_category_text(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_lockstep_report_divergence_reason_code(
    const opforge_lockstep_report *report,
    size_t index
);
const char *opforge_opasm_process_report_error_message(
    const opforge_opasm_process_report *report
);
uint32_t opforge_opasm_process_report_error_line(
    const opforge_opasm_process_report *report
);
size_t opforge_opasm_process_report_error_col_start(
    const opforge_opasm_process_report *report
);
size_t opforge_opasm_process_report_error_col_end(
    const opforge_opasm_process_report *report
);
void opforge_opasm_process_report_free(opforge_opasm_process_report *report);
void opforge_processing_trace_free(opforge_processing_trace *trace);
void opforge_lockstep_report_free(opforge_lockstep_report *report);

/*
 * Read-only expression tree enumeration over an opforge_opcore expression report.
 * Returned strings are borrowed from the report and remain valid until the
 * report is freed.
 */
opforge_opcore_expr_report *opforge_opcore_parse_expression(
    const char *line,
    uint32_t line_num
);
opforge_processor_status opforge_opcore_expr_report_status(
    const opforge_opcore_expr_report *report
);
size_t opforge_opcore_expr_report_node_count(
    const opforge_opcore_expr_report *report
);
opforge_expr_node_kind opforge_opcore_expr_report_node_kind(
    const opforge_opcore_expr_report *report,
    size_t index
);
const char *opforge_opcore_expr_report_node_text(
    const opforge_opcore_expr_report *report,
    size_t index
);
uint32_t opforge_opcore_expr_report_node_line(
    const opforge_opcore_expr_report *report,
    size_t index
);
size_t opforge_opcore_expr_report_node_col_start(
    const opforge_opcore_expr_report *report,
    size_t index
);
size_t opforge_opcore_expr_report_node_col_end(
    const opforge_opcore_expr_report *report,
    size_t index
);
size_t opforge_opcore_expr_report_node_child_count(
    const opforge_opcore_expr_report *report,
    size_t index
);
size_t opforge_opcore_expr_report_node_child(
    const opforge_opcore_expr_report *report,
    size_t index,
    size_t child_index
);
const char *opforge_opcore_expr_report_node_child_label(
    const opforge_opcore_expr_report *report,
    size_t index,
    size_t child_index
);
const char *opforge_opcore_expr_report_error_message(
    const opforge_opcore_expr_report *report
);
uint32_t opforge_opcore_expr_report_error_line(
    const opforge_opcore_expr_report *report
);
size_t opforge_opcore_expr_report_error_col_start(
    const opforge_opcore_expr_report *report
);
size_t opforge_opcore_expr_report_error_col_end(
    const opforge_opcore_expr_report *report
);
void opforge_opcore_expr_report_free(opforge_opcore_expr_report *report);

/*
 * Read-only module-item processing report over an opforge_opcore module-item report.
 * Returned strings are borrowed from the report and remain valid until the
 * report is freed.
 */
opforge_opcore_module_item_report *opforge_opcore_process_module_item(
    const char *line,
    uint32_t line_num
);
opforge_processor_status opforge_opcore_module_item_report_status(
    const opforge_opcore_module_item_report *report
);
opforge_line_ast_kind opforge_opcore_module_item_report_kind(
    const opforge_opcore_module_item_report *report
);
const char *opforge_opcore_module_item_report_use_module_id(
    const opforge_opcore_module_item_report *report
);
const char *opforge_opcore_module_item_report_use_alias(
    const opforge_opcore_module_item_report *report
);
size_t opforge_opcore_module_item_report_use_item_count(
    const opforge_opcore_module_item_report *report
);
const char *opforge_opcore_module_item_report_use_item_name(
    const opforge_opcore_module_item_report *report,
    size_t index
);
const char *opforge_opcore_module_item_report_statement_mnemonic(
    const opforge_opcore_module_item_report *report
);
size_t opforge_opcore_module_item_report_statement_operand_count(
    const opforge_opcore_module_item_report *report
);
const char *opforge_opcore_module_item_report_statement_operand_text(
    const opforge_opcore_module_item_report *report,
    size_t index
);
const char *opforge_opcore_module_item_report_error_message(
    const opforge_opcore_module_item_report *report
);
uint32_t opforge_opcore_module_item_report_error_line(
    const opforge_opcore_module_item_report *report
);
size_t opforge_opcore_module_item_report_error_col_start(
    const opforge_opcore_module_item_report *report
);
size_t opforge_opcore_module_item_report_error_col_end(
    const opforge_opcore_module_item_report *report
);
void opforge_opcore_module_item_report_free(opforge_opcore_module_item_report *report);

#ifdef __cplusplus
}
#endif

#endif
