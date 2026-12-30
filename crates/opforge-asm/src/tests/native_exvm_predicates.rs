//! Check step accounting and token-cache behavior on deliberately small EXVM programs.
use super::{
    assemble, failure, numeric, pack_batch, run_native_batch, success, tk_constants,
    workspace_root, Case, SYNTAX_MODE, TYPED_MODE,
};
use package::{ExvmOpcode as Op, ExvmOperatorKind as Operator, ExvmTokenKind as Kind};

const PROGRAM: u32 = 2;
const DEPTH: u32 = 4;
const STEPS: u32 = 5;

fn after_peek(cases: &mut Vec<Case>) {
    let number = numeric("1").0;
    for (op, selector, token) in [
        (Op::PeekKind, Kind::Number as u8, number.clone()),
        (Op::PeekKind, Kind::Identifier as u8, number.clone()),
        (Op::PeekOperator, Operator::Plus as u8, numeric("+").0),
        (Op::PeekOperator, Operator::Minus as u8, numeric("+").0),
    ] {
        let jump = Op::JumpIfTrue as u8;
        // Native charges the fetch before checking the buffer. With no
        // successor Rust instead reports a missing End at either limit.
        // Even a false predicate must validate a complete branch target.
        for tail in [
            &[][..],
            &[255],
            &[jump],
            &[jump, 0],
            &[jump, 5, 0],
            &[jump, 255, 255],
        ] {
            let mut program = vec![op as u8, selector];
            program.extend_from_slice(tail);
            for (limit, status) in [(1, STEPS), (2, PROGRAM)] {
                cases.push(failure(
                    token.clone(),
                    program.clone(),
                    2048,
                    limit,
                    status,
                    0,
                ));
            }
        }
        // Both paths reach reserved opcodes. Only the exact limit may fail
        // before the third fetch, even when the low word wraps to zero.
        for budget in [2, 3, 65536, 65537, 65538, u32::MAX] {
            let program = vec![op as u8, selector, jump, 6, 0, 255, 254];
            let status = if budget == 2 { STEPS } else { PROGRAM };
            cases.push(failure(token.clone(), program, 2048, budget, status, 0));
        }
        // A legal successor can also be something other than a branch.
        // On numeric input only PeekKind(Number) must skip the invalid byte.
        let mut case = success("1");
        case.program = vec![op as u8, selector];
        let value = [Op::BuildNumber as u8, Op::Advance as u8, Op::End as u8];
        case.program.extend(value);
        case.steps = 4;
        cases.push(case);
        let mut case = success("1");
        case.program = vec![op as u8, selector, jump, 6, 0];
        if op == Op::PeekKind && selector == Kind::Number as u8 {
            case.program.push(255);
        }
        case.program.extend(value);
        case.steps = 5;
        cases.push(case);
    }
}

fn cached_kind(cases: &mut Vec<Case>) {
    // Prime with a false predicate. Only a hit loops on JumpIfTrue until
    // exhaustion. A miss reaches the invalid byte directly.
    let mut check = |token, op: Op, selector, mode, matches: bool| {
        let program = vec![
            Op::PeekOperator as u8,
            Operator::Minus as u8,
            op as u8,
            selector,
            Op::JumpIfTrue as u8,
            4,
            0,
            255,
        ];
        let status = if matches { STEPS } else { PROGRAM };
        let mut case = failure(token, program, 2048, 4, status, 0);
        case.mode = mode;
        cases.push(case);
    };
    let name = Kind::Identifier as u8;
    let mut register = numeric("x").0;
    register[0] = tk_constants()["KIND_REGISTER"];
    check(
        numeric("1").0,
        Op::PeekKind,
        Kind::Number as u8,
        TYPED_MODE,
        true,
    );
    check(numeric("1").0, Op::PeekKind, name, TYPED_MODE, false);
    check(
        numeric("+").0,
        Op::PeekOperator,
        Operator::Plus as u8,
        TYPED_MODE,
        true,
    );
    check(
        numeric("+").0,
        Op::PeekOperator,
        Operator::Minus as u8,
        TYPED_MODE,
        false,
    );
    check(register.clone(), Op::PeekKind, name, TYPED_MODE, true);
    check(register, Op::PeekKind, name, SYNTAX_MODE, false);
    check(numeric("x").0, Op::PeekKind, name, SYNTAX_MODE, true);
}

fn interleaved_calls(cases: &mut Vec<Case>) {
    // Recursion counts active calls to this target. Rotate through distinct
    // targets to cross the scan threshold well before any one is over depth.
    // These are native frame limits. Rust reaches the step budget instead.
    let tokens = numeric("1").0;
    for targets in [2u16, 3, 15, 30, 31] {
        let mut program = vec![Op::Jump as u8, 3, 0];
        for i in 0..targets {
            program.push(Op::Call as u8);
            program.extend((3 + 3 * ((i + 1) % targets)).to_le_bytes());
        }
        let steps = 1 + u32::from((17 * targets).min(512));
        for (limit, status) in [(steps, STEPS), (steps + 1, DEPTH)] {
            cases.push(failure(
                tokens.clone(),
                program.clone(),
                2048,
                limit,
                status,
                0,
            ));
        }
    }
}

fn predicate_batch() -> (Vec<u8>, Vec<u8>) {
    let mut cases = Vec::new();
    after_peek(&mut cases);
    cached_kind(&mut cases);
    interleaved_calls(&mut cases);
    pack_batch(cases)
}

#[test]
fn native_expression_compiler_predicates_host_assembles() {
    let (input, expected) = predicate_batch();
    assert_eq!(u32::from_be_bytes(input[..4].try_into().unwrap()), 97);
    assert!(!expected.is_empty());
    assert!(!assemble(&workspace_root(), &input).1.is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE and a fresh EXVM predicate batch"]
fn native_expression_compiler_predicates_fs_uae() {
    run_native_batch(predicate_batch(), "exvm-predicates");
}
