//! Independent checks of the native EXVM call stack and recursion guards.
use super::{assemble, failure, numeric, pack_batch, run_native_batch, success, workspace_root};
use package::ExvmOpcode as Op;

fn call_batch() -> (Vec<u8>, Vec<u8>) {
    let mut cases = Vec::new();
    let tokens = numeric("1").0;
    // Every four-byte frame calls a distinct target, then returns. The root
    // ends instead. A legal chain produces the live Rust postfix for "1".
    for depth in [1u16, 15, 16, 17, 18, 32, 511, 512, 513] {
        let mut program = Vec::new();
        for n in 1..=depth {
            program.push(Op::Call as u8);
            program.extend((n * 4).to_le_bytes());
            program.push(if n == 1 { Op::End } else { Op::Return } as u8);
        }
        program.extend([Op::BuildNumber as u8, Op::Advance as u8, Op::Return as u8]);
        if depth > 512 {
            cases.push(failure(tokens.clone(), program, 2048, 513, 4, 0));
        } else {
            let mut case = success("1");
            case.program = program;
            case.steps = u32::from(depth) * 2 + 3;
            cases.push(case);
        }
    }

    // Distinct outer calls must not count as repeated entries. The jump
    // starts a self-call loop with no previous calls to that target. The
    // native depth error needs 17 *already active* matches. At 17 calls the
    // step budget expires first, while the 18th must report depth instead.
    for prefix in [0u16, 1, 15, 16, 17, 18, 32] {
        let mut program = Vec::new();
        for n in 1..=prefix {
            program.push(Op::Call as u8);
            program.extend((n * 3).to_le_bytes());
        }
        let target = ((prefix + 1) * 3).to_le_bytes();
        for op in [Op::Jump, Op::Call] {
            program.push(op as u8);
            program.extend(target);
        }
        for (calls, status) in [(16, 5), (17, 5), (18, 4)] {
            let steps = u32::from(prefix) + 1 + calls;
            cases.push(failure(
                tokens.clone(),
                program.clone(),
                2048,
                steps,
                status,
                0,
            ));
        }
    }
    pack_batch(cases)
}

#[test]
fn native_expression_compiler_call_limits_host_assembles() {
    let (input, expected) = call_batch();
    assert_eq!(u32::from_be_bytes(input[..4].try_into().unwrap()), 30);
    assert!(!expected.is_empty());
    assert!(!assemble(&workspace_root(), &input).1.is_empty());
}

#[test]
#[ignore = "requires configured FS-UAE and a fresh EXVM call-depth batch"]
fn native_expression_compiler_call_limits_fs_uae() {
    run_native_batch(call_batch(), "exvm-call-limits");
}
