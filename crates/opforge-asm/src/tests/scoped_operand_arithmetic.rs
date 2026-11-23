//! Provisional scoped operands defer arithmetic until their binding is available.
use super::*;

struct Cleanup(PathBuf);
impl Drop for Cleanup {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn assemble(divisor: &str, local: &str, parent: i64) -> Result<Vec<u8>, String> {
    let dir = create_temp_dir("scoped-operand-arithmetic");
    let _cleanup = Cleanup(dir.clone());
    let input = dir.join("entry.asm");
    let output = dir.join("output.bin");
    fs::write(
        dir.join("memory.asm"),
        ".module memory\n.pub\nLIMIT=1048576\n.endmodule\n",
    )
    .unwrap();
    fs::write(&input, format!(".module app\n.cpu 68020\n.use memory\nPATH_BYTES={parent}\nState .struct\nRevision .long ?\n.endstruct\nRevision .struct\nOriginSlots .long ?\n.endstruct\nroutine .block\n cmpi.l #memory.LIMIT/{divisor}, State.Revision+Revision.OriginSlots(a0)\n{local}.bend\n.endmodule\n")).unwrap();
    let cli = Cli::parse_from([
        "opforge".to_string(),
        input.to_string_lossy().into_owned(),
        "-M".to_string(),
        dir.to_string_lossy().into_owned(),
        "--bin".to_string(),
        output.to_string_lossy().into_owned(),
    ]);
    let config = validate_cli(&cli).unwrap();
    run_with_validated_cli_with_context(&cli, &config).map_err(|error| format!("{error:?}"))?;
    fs::read(output).map_err(|error| error.to_string())
}

#[test]
fn scoped_operand_arithmetic_named_parent_matches_literal_and_qualified() {
    let expected = [0x0c, 0xa8, 0, 0, 0x10, 0, 0, 0];
    for divisor in ["256", "app.PATH_BYTES", "PATH_BYTES"] {
        assert_eq!(assemble(divisor, "", 256).unwrap(), expected, "{divisor}");
    }
}

#[test]
fn scoped_operand_arithmetic_forward_local_shadows_parent() {
    assert_eq!(
        assemble("PATH_BYTES", "PATH_BYTES=512\n", 256).unwrap(),
        [0x0c, 0xa8, 0, 0, 8, 0, 0, 0]
    );
}

#[test]
fn scoped_operand_arithmetic_zero_and_missing_remain_errors() {
    for (divisor, local, parent) in [
        ("0", "", 256),
        ("PATH_BYTES", "", 0),
        ("PATH_BYTES", "PATH_BYTES=0\n", 256),
        ("missing", "", 256),
    ] {
        assert!(
            assemble(divisor, local, parent).is_err(),
            "accepted {divisor}, {local:?}, {parent}"
        );
    }
}
