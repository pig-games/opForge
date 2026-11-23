//! Assemble the public lexical ABI independently of tokenizer implementation code.
use super::*;

#[test]
fn tkvm_abi_assembled_wire_values_and_packed_token_collisions() {
    let kinds = [
        ("IDENTIFIER", 0),
        ("REGISTER", 1),
        ("NUMBER", 2),
        ("STRING", 3),
        ("COMMA", 4),
        ("COLON", 5),
        ("DOLLAR", 6),
        ("DOT", 7),
        ("HASH", 8),
        ("QUESTION", 9),
        ("OPEN_BRACKET", 10),
        ("CLOSE_BRACKET", 11),
        ("OPEN_BRACE", 12),
        ("CLOSE_BRACE", 13),
        ("OPEN_PAREN", 14),
        ("CLOSE_PAREN", 15),
        ("OP_RANGE", 16),
        ("OP_RANGE_INCLUSIVE", 17),
        ("OP_PLUS", 18),
        ("OP_MINUS", 19),
        ("OP_MULTIPLY", 20),
        ("OP_POWER", 21),
        ("OP_DIVIDE", 22),
        ("OP_MOD", 23),
        ("OP_SHL", 24),
        ("OP_SHR", 25),
        ("OP_BIT_NOT", 26),
        ("OP_LOGIC_NOT", 27),
        ("OP_BIT_AND", 28),
        ("OP_BIT_OR", 29),
        ("OP_BIT_XOR", 30),
        ("OP_LOGIC_AND", 31),
        ("OP_LOGIC_OR", 32),
        ("OP_LOGIC_XOR", 33),
        ("OP_EQ", 34),
        ("OP_NE", 35),
        ("OP_GE", 36),
        ("OP_GT", 37),
        ("OP_LE", 38),
        ("OP_LT", 39),
        ("AT", 40),
    ];
    let statuses = [
        ("SUCCESS", 0),
        ("NEWLINE_UNSUPPORTED", 1),
        ("TOKEN_OVERFLOW", 2),
        ("LEXEME_OVERFLOW", 3),
        ("VM_FAILURE", 4),
        ("INVALID_ARGUMENT", 5),
        ("INVALID_PROGRAM", 6),
        ("STEP_LIMIT_EXCEEDED", 7),
    ];
    let failures = [("NONE", 0), ("FAIL", 1), ("EMIT_DIAG", 2)];
    let cases = [("LOWER", 0), ("PRESERVE", 1), ("UPPER", 2)];
    let opcodes = [
        ("END", 0),
        ("READ_CHAR", 1),
        ("ADVANCE", 2),
        ("START_LEXEME", 3),
        ("PUSH_CHAR", 4),
        ("EMIT_TOKEN", 5),
        ("SET_STATE", 6),
        ("JUMP", 7),
        ("JUMP_IF_EOL", 8),
        ("JUMP_IF_BYTE_EQ", 9),
        ("JUMP_IF_CLASS", 10),
        ("FAIL", 11),
        ("EMIT_DIAG", 12),
        ("DELEGATE_CORE", 13),
        ("SCAN_CORE", 14),
        ("SCAN_IDENTIFIER", 15),
        ("SCAN_NUMBER", 16),
        ("SCAN_STRING", 17),
        ("SCAN_SYMBOL", 18),
        ("NORMALIZE_NUMBERS", 19),
        ("COMPOSE_NAMES", 20),
    ];
    let classes = [
        ("WHITESPACE", 1),
        ("IDENTIFIER_START", 2),
        ("IDENTIFIER_CONTINUE", 3),
        ("DIGIT", 4),
        ("QUOTE", 5),
    ];
    let mut source = String::from(
        ".module tkvm_wire\n.cpu 68020\n.use opforge.vm.tkvm.abi as lexical\n.use opforge.vm.prvm.abi as packed\n.section data,kind=data\n",
    );
    let mut expected = Vec::<u8>::new();
    for (prefix, values) in [
        ("KIND", kinds.as_slice()),
        ("STATUS", statuses.as_slice()),
        ("FAILURE", failures.as_slice()),
        ("OP", opcodes.as_slice()),
        ("CLASS", classes.as_slice()),
        ("CASE", cases.as_slice()),
    ] {
        for (name, value) in values {
            source.push_str(&format!(".byte lexical.{prefix}_{name}\n"));
            expected.push(*value);
        }
    }
    // These bytes coincide numerically but the owning contracts give them
    // different meanings: lexical dollar/question versus packed equal/operator.
    source.push_str(
        ".byte lexical.KIND_COMMA,lexical.KIND_DOLLAR,lexical.KIND_QUESTION\n.byte packed.PRVM_TOKEN_KIND_COMMA,packed.PRVM_TOKEN_KIND_EQUAL,packed.PRVM_TOKEN_KIND_OPERATOR\n.endsection\n.region ram,0,$ffff\n.place data in ram\n.output \"wire.bin\",format=bin,sections=data\n.endmodule\n",
    );
    expected.extend([4, 6, 9, 4, 6, 9]);
    let dir = create_temp_dir("tkvm-abi-wire");
    let path = dir.join("wire.asm");
    write_file(&path, &source);
    let modules = workspace_root().join("native/motorola68000/amigaos");
    let cli = Cli::parse_from([
        "opforge",
        path.to_str().unwrap(),
        "-M",
        modules.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.clone());
    run_with_validated_cli_with_context(&cli, &config).expect("assemble public TKVM ABI");
    assert_eq!(fs::read(dir.join("wire.bin")).unwrap(), expected);
}
