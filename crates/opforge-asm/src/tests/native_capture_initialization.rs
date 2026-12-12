//! Actual capture constructor on poisoned storage; host assembly is not native execution.
use super::native_iterable_loops::scratch;
use super::*;
use clap::Parser;
use cli_core::{run_with_validated_cli_with_context, validate_cli, Cli};

fn workspace_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}

const ORIGIN: u32 = 0x8765_4321;
const SPELLING: &[u8] = b"macro x ; hi!";

#[derive(Clone, Copy)]
struct Case {
    count: usize,
    lexemes: usize,
    status: u32,
    copy_bytes: usize,
    source_bytes: usize,
    code_end: usize,
    line: u16,
    root: u8,
}
impl Case {
    fn head_bytes(self) -> usize {
        self.code_end.min(5)
    }
    fn copy_start(self) -> usize {
        if self.status == 0 {
            0
        } else {
            self.code_end - self.copy_bytes
        }
    }
    fn recipes(self) -> Vec<u8> {
        if self.status != 0 || self.source_bytes == 0 {
            return Vec::new();
        }
        // Literal PRVM row covers the complete source, including comment spelling.
        [
            13u16.to_be_bytes().to_vec(),
            0u16.to_be_bytes().to_vec(),
            [
                0u32,
                self.count as u32,
                0,
                self.source_bytes as u32,
                0,
                0,
                0,
            ]
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect(),
        ]
        .concat()
    }
}

fn token_rows(count: usize, lexemes: usize) -> Vec<u8> {
    let mut bytes = Vec::new();
    for row in 0..count {
        bytes.extend_from_slice(&(if row % 2 == 0 { 1u16 } else { 40 }).to_be_bytes());
        bytes.extend_from_slice(&(0xa500u16 + row as u16).to_be_bytes());
        for value in [1, 2, 0, lexemes as u32] {
            bytes.extend_from_slice(&value.to_be_bytes());
        }
    }
    bytes
}

fn captured_recipes(case: Case) -> Vec<u8> {
    if case.status != 0 || case.source_bytes == 0 {
        return Vec::new();
    }
    vec![13, case.count as u8, 0, case.source_bytes as u8, 0, 0, 0, 0]
}

fn oracle(case: Case) -> Vec<u8> {
    // Independent explicit wire oracle; Frame.Reserved is never serialized.
    let tokens = token_rows(case.count, case.lexemes);
    let recipes = captured_recipes(case);
    let recipe_offset = (48 + tokens.len() + case.lexemes + 3) & !3;
    let bytes = (recipe_offset + recipes.len() + case.copy_bytes + case.head_bytes() + 3) & !3;
    let mut result = Vec::new();
    for value in [
        0x4243_5033, // BCP3 compact fragment capture contract.
        bytes as u32,
        case.lexemes as u32,
        case.source_bytes as u32,
        ORIGIN,
        (recipes.len() / 8) as u32,
        case.copy_start() as u32,
        case.copy_bytes as u32,
        case.code_end as u32,
        case.status,
        case.head_bytes() as u32,
    ] {
        result.extend_from_slice(&value.to_be_bytes());
    }
    result.extend_from_slice(&case.line.to_be_bytes());
    result.push(case.count as u8);
    result.push(case.root);
    assert_eq!(result.len(), 48);
    result.extend(tokens);
    result.extend((0..case.lexemes).map(|i| 0x31 + i as u8));
    result.resize(recipe_offset, 0);
    result.extend(recipes);
    result.extend_from_slice(&SPELLING[case.copy_start()..case.copy_start() + case.copy_bytes]);
    result.extend_from_slice(&SPELLING[..case.head_bytes()]);
    result.resize(bytes, 0);
    result
}

fn emit_bytes(label: &str, bytes: &[u8]) -> String {
    let mut source = format!("{label}\n");
    for chunk in bytes.chunks(20) {
        source.push_str(" .byte ");
        source.push_str(
            &chunk
                .iter()
                .map(|v| format!("${v:02x}"))
                .collect::<Vec<_>>()
                .join(","),
        );
        source.push('\n');
    }
    source.push_str(" .align 4\n");
    source
}

fn cases() -> Vec<Case> {
    let base = Case {
        count: 2,
        lexemes: 0,
        status: 0,
        copy_bytes: SPELLING.len(),
        source_bytes: SPELLING.len(),
        code_end: 7,
        line: u16::MAX,
        root: 1,
    };
    let mut cases = Vec::new();
    for lexemes in 0..4 {
        cases.push(Case { lexemes, ..base });
        for status in [1, 2] {
            for copy_bytes in 0..4 {
                cases.push(Case {
                    lexemes,
                    status,
                    copy_bytes,
                    ..base
                });
            }
        }
    }
    cases.extend([
        Case {
            count: 0,
            source_bytes: 0,
            code_end: 0,
            copy_bytes: 0,
            line: 0,
            root: 0,
            ..base
        },
        Case {
            count: 64,
            lexemes: 7,
            ..base
        },
        Case {
            line: 0x8000,
            root: 0,
            ..base
        },
    ]);
    cases
}

fn probe_source() -> String {
    let root = workspace_root();
    let writer =
        fs::read_to_string(root.join("native/motorola68000/amigaos/assembler/source/records.asm"))
            .unwrap();
    // The writer implementation brings the whole lowering pipeline. Capture
    // consumes its public Token ABI and line bound; take them from their owner.
    let token_abi = writer.split_once("\nToken\t.struct\n").unwrap().1;
    let token_abi = token_abi.split_once("\t.endstruct").unwrap().0;
    let token_bytes = writer
        .lines()
        .find(|line| line.starts_with("TOKEN_BYTES = "))
        .unwrap();
    let max_line = writer
        .lines()
        .find(|line| line.starts_with("MAX_LINE = "))
        .unwrap();
    let mut checks = String::new();
    let mut data = String::new();
    for (index, case) in cases().into_iter().enumerate() {
        let Case {
            count,
            lexemes,
            line,
            root,
            status,
            source_bytes,
            code_end,
            copy_bytes,
        } = case;
        let expected = oracle(case);
        let recipes = case.recipes();
        data.push_str(&emit_bytes(&format!("Recipes{index}"), &recipes));
        data.push_str(&emit_bytes(
            &format!("Tokens{index}"),
            &token_rows(count, lexemes),
        ));
        data.push_str(&emit_bytes(&format!("Expected{index}"), &expected));
        checks.push_str(&format!(
            r#"
 bsr.w poison
 move.l #{count},capture.Frame.Count+Frame
 move.l #{line},capture.Frame.Line+Frame
 move.w #{root},capture.Frame.RootFile+Frame
 move.l #Tokens{index},capture.Frame.Tokens+Frame
 move.l #{lexemes},capture.Frame.LexemeBytes+Frame
 move.l #Recipes{index},capture.Frame.Recipes+Frame
 move.l #{recipe_count},capture.Frame.RecipeCount+Frame
 move.l #Spelling+{copy_start},capture.Frame.Spelling+Frame
 move.l #{source_bytes},capture.Frame.SourceBytes+Frame
 move.l #{copy_start},capture.Frame.CopyStart+Frame
 move.l #{copy_bytes},capture.Frame.CopyBytes+Frame
 move.l #{code_end},capture.Frame.CodeEnd+Frame
 move.l #{status},capture.Frame.LineStatus+Frame
 move.l #Spelling,capture.Frame.Head+Frame
 move.l #{head_bytes},capture.Frame.HeadBytes+Frame
 move.l #Expected{index},Expected
 move.l #{bytes},RecordBytes
 move.l #1,ExpectedHandle
 move.l #{bytes},ExpectedUsed
 bsr.w checkedCreate
 bne.w bad
 bsr.w compareRecords
 bne.w bad
 move.l #{handle},ExpectedHandle
 move.l #{twice},ExpectedUsed
 bsr.w checkedCreate
 bne.w bad
 bsr.w compareRecords
 bne.w bad
 cmpi.b #$a5,ArenaBytes+{twice}
 bne.w bad
"#,
            head_bytes = case.head_bytes(),
            recipe_count = recipes.len() / 32,
            copy_start = case.copy_start(),
            bytes = expected.len(),
            handle = expected.len() + 1,
            twice = expected.len() * 2
        ));
    }
    // Leave a valid published prefix, then reject every boundary without
    // publishing the next record. LIMIT rejection precedes all payload reads.
    for setup in [
        "move.l #65,capture.Frame.Count+Frame",
        "move.l #65536,capture.Frame.Line+Frame",
        "move.l #$ffffffff,capture.Frame.Line+Frame",
        "move.l #$100,capture.Frame.Count+Frame",
        "move.l #$ffffffff,capture.Frame.Count+Frame",
        "move.w #2,capture.Frame.RootFile+Frame",
        "move.w #$100,capture.Frame.RootFile+Frame",
        "move.w #$ffff,capture.Frame.RootFile+Frame",
        "move.l #InvalidTokens,capture.Frame.Tokens+Frame",
        "move.l #65,capture.Frame.RecipeCount+Frame",
        "move.l #InvalidRecipe,capture.Frame.Recipes+Frame",
        "move.l #WideRecipe,capture.Frame.Recipes+Frame",
        "move.l #GapRecipe,capture.Frame.Recipes+Frame",
        "move.l #BadName,capture.Frame.Recipes+Frame",
        "move.l #3,capture.Frame.LineStatus+Frame",
        "move.l #1,capture.Frame.CopyStart+Frame",
        "move.l #1,capture.Frame.LineStatus+Frame",
        "move.l #256,capture.Frame.HeadBytes+Frame",
        "move.l #8,capture.Frame.HeadBytes+Frame",
        "move.l #99,capture.Frame.CodeEnd+Frame",
        "move.l #$fffffffc,capture.Frame.LexemeBytes+Frame",
        "move.l #memory.LIMIT+1,capture.Frame.LexemeBytes+Frame",
    ] {
        checks.push_str(&format!(
            r#"
 move.l #2,capture.Frame.Count+Frame
 move.l #Tokens0,capture.Frame.Tokens+Frame
 move.l #3,capture.Frame.LexemeBytes+Frame
 move.l #65535,capture.Frame.Line+Frame
 move.w #1,capture.Frame.RootFile+Frame
 move.l #Recipes0,capture.Frame.Recipes+Frame
 move.l #1,capture.Frame.RecipeCount+Frame
 move.l #Spelling,capture.Frame.Spelling+Frame
 move.l #13,capture.Frame.SourceBytes+Frame
 clr.l capture.Frame.CopyStart+Frame
 move.l #13,capture.Frame.CopyBytes+Frame
 move.l #7,capture.Frame.CodeEnd+Frame
 clr.l capture.Frame.LineStatus+Frame
 move.l #Spelling,capture.Frame.Head+Frame
 move.l #5,capture.Frame.HeadBytes+Frame
 {setup}
 move.l memory.Block.Used+Arena,ExpectedUsed
 clr.l ExpectedHandle
 bsr.w checkedCreate
 bne.w bad
 bsr.w compareRecords
 bne.w bad
"#
        ));
    }
    format!(
        r#".module capture.initialization_probe
.cpu 68020
.use opforge.assembler.source.capture as capture
.use opforge.platform.memory as memory
.use opforge.tests.assembler.capture_lifetime_probe as lifetime_probe
.section entry,kind=code
start .block
 movem.l d1-d7/a0-a6,-(sp)
 bsr.w exercise
 movem.l (sp)+,d1-d7/a0-a6
 rts
.bend
exercise .block
{checks}
 bsr.w recipeRoundtrip
 bne.w bad
 jsr lifetime_probe.run
 bne.w bad
 moveq #0,d0
 rts
bad
 moveq #20,d0
 rts
.bend
; Expand all four fragment kinds and check complete VM rows, including
; implicit starts and fields that must be zero after a named reference.
recipeRoundtrip .block
 bsr.w poison
 lea MixedFrame,a0
 jsr capture.create
 bne.w bad
 lea Arena,a0
 jsr capture.resolve
 bne.w bad
 lea Expanded,a2
 jsr capture.expandRecipes
 cmpi.l #4,d0
 bne.w bad
 lea MixedRows,a1
 moveq #31,d0
compare
 move.l (a0)+,d1
 cmp.l (a1)+,d1
 bne.w bad
 dbra d0,compare
 ; A reloaded name cannot point outside its own spelling span.
 move.w #12,ArenaBytes+capture.HEADER_BYTES+8+6
 lea Arena,a0
 moveq #1,d1
 jsr capture.resolve
 beq.w bad
 move.l a1,d0
 bne.w bad
 moveq #0,d0
 rts
bad
 moveq #20,d0
 rts
.bend
; Reuse a preallocated region without invoking AllocMem or freeing static data.
poison .block
 clr.l memory.Block.Used+Arena
 lea ArenaBytes,a0
 move.w #4095,d0
next
 move.b #$a5,(a0)+
 dbra d0,next
 rts
.bend
; Assert actual public register, stack and D0/CCR status ABI on every call.
checkedCreate .block
 movem.l Seeds,d0-d7/a0-a6
 lea Frame,a0
 movem.l d2-d7/a0-a6,Before
 move.l sp,BeforeStack
 move.w #31,ccr
 jsr capture.create
 move.w ccr,AfterCCR
 movem.l d2-d7/a0-a6,After
 cmpa.l BeforeStack,sp
 bne.w bad
 tst.l ExpectedHandle
 beq.w rejected
 tst.l d0
 bne.w bad
 cmp.l ExpectedHandle,d1
 bne.w bad
 moveq #4,d0
 bra.w status
rejected
 tst.l d0
 beq.w bad
 tst.l d1
 bne.w bad
 moveq #0,d0
status
 move.w AfterCCR,d1
 andi.w #15,d1
 cmp.w d0,d1
 bne.w bad
 move.l memory.Block.Used+Arena,d0
 cmp.l ExpectedUsed,d0
 bne.w bad
 lea ArenaBytes,a0
 cmpa.l memory.Block.Pointer+Arena,a0
 bne.w bad
 cmpi.l #4096,memory.Block.Capacity+Arena
 bne.w bad
 lea Before,a0
 lea After,a1
 moveq #12,d0
registers
 move.l (a0)+,d1
 cmp.l (a1)+,d1
 bne.w bad
 dbra d0,registers
 moveq #0,d0
 rts
bad
 moveq #20,d0
 rts
.bend
; Compare both complete records, also preserving the previously published one.
compareRecords .block
 lea ArenaBytes,a0
 move.l ExpectedUsed,d2
nextRecord
 movea.l Expected,a1
 move.l RecordBytes,d0
nextByte
 move.b (a0)+,d1
 cmp.b (a1)+,d1
 bne.w bad
 subq.l #1,d0
 bne.w nextByte
 sub.l RecordBytes,d2
 bne.w nextRecord
 moveq #0,d0
 rts
bad
 moveq #20,d0
 rts
.bend
.endsection
.section data,kind=data
Seeds .long $101,$202,$303,$404,$505,$606,$707,$808
 .long $909,$a0a,$b0b,$c0c,$d0d,$e0e,$f0f
Arena .long ArenaBytes,4096,0
Frame .long Arena,0,0,LexemeBytes,0,13,${ORIGIN:08x},65535
 .word 1,$beef
 .long 0,0,0,0,0,0,0,Spelling,0
LexemeBytes .byte $31,$32,$33,$34,$35,$36,$37
Spelling .byte "macro x ; hi!"
 .align 4
MixedFrame .long Arena,0,0,0,0,13,1,1
 .word 1,0
 .long MixedRows,4,Spelling,0,13,13,0,0,0
MixedRows .word 13,0
 .long 0,0,0,3,0,0,0
 .word 15,0
 .long 0,0,3,9,4,9,0
 .word 14,0
 .long 0,0,9,11,7,0,0
 .word 16,0
 .long 0,0,11,13,0,0,0
WideRecipe .word 13,0
 .long 0,2,0,13,65536,0,0
GapRecipe .word 13,0
 .long 0,2,1,13,0,0,0
BadName .word 15,0
 .long 0,2,0,13,1,14,0
InvalidRecipe .word 12,0
 .long 0,2,0,13,0,0,0
 .align 4
InvalidTokens .word 1,$cdef
 .long 1,2,0,4
 .word 40,$abcd
 .long 1,2,0,0
{data}
.endsection
.section bss,kind=bss
ArenaBytes .res byte,4096
Expanded .res byte,2048
Before .res long,13
After .res long,13
BeforeStack .res long,1
Expected .res long,1
RecordBytes .res long,1
ExpectedHandle .res long,1
ExpectedUsed .res long,1
AfterCCR .res word,1
.endsection
.output "build/capture-initialization-probe",format=hunk,sections=entry,code,data,bss
.endmodule
.module opforge.assembler.source.records
.cpu 68020
.pub
Token .struct
{token_abi}.endstruct
{token_bytes}
{max_line}
.endmodule
.end
"#
    )
}

fn build_probe(dir: &Path) -> (String, Vec<u8>) {
    let source = probe_source();
    let path = dir.join("capture-initialization-probe.asm");
    fs::write(&path, &source).unwrap();
    // Keep production source locations so literal relative includes resolve
    // exactly as they do in the native tree, including nested include bodies.
    let source_root = workspace_root().join("native/motorola68000/amigaos");
    let mut pending = vec![
        source_root.join("assembler/source/capture.asm"),
        source_root.join("platform/memory.asm"),
        source_root.join("assembler/language/macro_plans.asm"),
        source_root.join("tests/assembler/capture_lifetime_probe.asm"),
        source_root.join("debug/capture_lifetime.asm"),
        source_root.join("vm/prvm/abi.asm"),
        source_root.join("platform/libraries/exec.asm"),
    ];
    let mut staged = std::collections::BTreeSet::new();
    while let Some(input) = pending.pop() {
        let input = input.canonicalize().unwrap();
        if !staged.insert(input.clone()) {
            continue;
        }
        let relative = input.strip_prefix(&source_root).unwrap();
        let destination = dir.join(relative);
        fs::create_dir_all(destination.parent().unwrap()).unwrap();
        let text = fs::read_to_string(&input).unwrap();
        fs::write(destination, &text).unwrap();
        for line in text.lines() {
            if let Some(rest) = line.trim().strip_prefix(".include \"") {
                let include = rest.split_once('"').unwrap().0;
                pending.push(input.parent().unwrap().join(include));
            }
        }
    }
    let cli = Cli::parse_from([
        "opForge",
        path.to_str().unwrap(),
        "-M",
        dir.to_str().unwrap(),
    ]);
    let mut config = validate_cli(&cli).unwrap();
    config.out_dir = Some(dir.to_path_buf());
    run_with_validated_cli_with_context(&cli, &config).unwrap_or_else(|error| match error {
        cli_core::CliRunError::Assembler { error, .. } => panic!(
            "constructor probe assembly: {}; {:?}; source: {:?}",
            error.summary(),
            error.diagnostics(),
            error
                .diagnostics()
                .iter()
                .map(|d| source.lines().nth(d.line as usize - 1))
                .collect::<Vec<_>>()
        ),
        error => panic!("constructor probe assembly: {error:?}"),
    });
    let image = fs::read(dir.join("build/capture-initialization-probe")).unwrap();
    (source, image)
}

#[test]
fn native_capture_initialization_rust_oracle_and_actual_probe_host_assembles() {
    for case in cases() {
        let expected = oracle(case);
        assert_eq!(&expected[44..46], &case.line.to_be_bytes());
        assert_eq!(expected[46], case.count as u8);
        assert_eq!(expected[47], case.root);
        assert_eq!(&expected[40..44], &(case.head_bytes() as u32).to_be_bytes());
        assert_eq!(
            &expected[24..40],
            &[
                case.copy_start() as u32,
                case.copy_bytes as u32,
                case.code_end as u32,
                case.status
            ]
            .into_iter()
            .flat_map(u32::to_be_bytes)
            .collect::<Vec<_>>()
        );
        assert_eq!(
            &expected[48..48 + case.count * 20],
            &token_rows(case.count, case.lexemes)
        );
        let end_lexemes = 48 + case.count * 20 + case.lexemes;
        let recipe_start = (end_lexemes + 3) & !3;
        assert!(expected[end_lexemes..recipe_start].iter().all(|&v| v == 0));
        let recipes = captured_recipes(case);
        assert_eq!(
            &expected[recipe_start..recipe_start + recipes.len()],
            &recipes
        );
        let spelling_start = recipe_start + recipes.len();
        assert_eq!(
            &expected[spelling_start..spelling_start + case.copy_bytes],
            &SPELLING[case.copy_start()..case.copy_start() + case.copy_bytes]
        );
        let head_start = spelling_start + case.copy_bytes;
        assert_eq!(
            &expected[head_start..head_start + case.head_bytes()],
            &SPELLING[..case.head_bytes()]
        );
        assert!(expected[head_start + case.head_bytes()..]
            .iter()
            .all(|&v| v == 0));
    }
    let dir = scratch();
    let (_, image) = build_probe(&dir.0);
    assert_eq!(&image[..4], &0x3f3u32.to_be_bytes());
}

#[test]
#[ignore = "requires configured FS-UAE; actual capture constructor poisoned-storage and ABI probe"]
fn native_capture_initialization_poisoned_storage_fs_uae() {
    let dir = scratch();
    let (source, image) = build_probe(&dir.0);
    let case = OpforgeNativeCliParityCase {
        name: "capture-constructor-poisoned-storage-probe",
        cpu_override: "68020",
        extra_assembly_defines: &[],
        source_override: Some(source.as_bytes()),
        command_template: Some(""),
        package_mode: OpforgeNativeCliPackageMode::EmbeddedDefault,
        extra_guest_files: &[],
        proof: OpforgeNativeCliProof::SuccessfulExitWithoutArtifacts(&["Work/out.bin"]),
    };
    let FsUaeSmokeOutcome::Completed { runs } =
        run_prebuilt_compact_cli_case_from_env(&workspace_root(), &case, &image)
            .expect("fresh actual capture constructor probe")
    else {
        panic!("real native execution required")
    };
    assert_eq!(runs.len(), 1);
    assert!(runs[0].protocol_completed && runs[0].success);
    assert_eq!(
        runs[0].exit_code,
        Some(0),
        "every constructor byte, publication and ABI check passed"
    );
}
