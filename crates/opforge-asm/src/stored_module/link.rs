//! Link an already assembled fragment using explicit placement and resolution.
//!
//! Shared data recipes are implemented here. Instruction patch programs are
//! opaque: the caller supplies a compatible package executor. There is no CPU
//! dispatch, source parsing, reachability inference or implicit placement here.
use super::image::{
    BlockId, Image, Target, ABSOLUTE, DATA_DELTA_BE, DATA_DELTA_LE, SIGNED_DELTA_BE,
    SIGNED_DELTA_LE,
};
use super::{invalid, Error};

/// Final address plus global section identity; local section numbers are not comparable across objects.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Address {
    pub value: u32,
    pub section: u32,
}
/// All address inputs to an opaque package patch, after resolving its target.
#[derive(Clone, Copy, Debug)]
pub struct Patch {
    pub program: u32,
    pub arguments: u32,
    pub span: u32,
    pub field_address: u32,
    pub target_address: u32,
}

/// Construct one initialized fragment payload without mutating the stored image.
/// Resolver identities are local to `image`. On any error no output is returned.
/// BSS returns an empty payload; its allocation extent remains in the block row.
pub fn fragment(
    image: &Image<'_>,
    id: BlockId,
    placement: Address,
    mut resolve: impl FnMut(Target) -> Result<Address, Error>,
    mut patch: impl FnMut(Patch) -> Result<Vec<u8>, Error>,
) -> Result<Vec<u8>, Error> {
    let block = image.block(id).ok_or_else(|| invalid("fragment absent"))?;
    if placement.value % block.alignment != block.alignment_offset {
        return Err(invalid("fragment placement violates alignment"));
    }
    placement
        .value
        .checked_add(block.extent)
        .ok_or_else(|| invalid("fragment address overflow"))?;
    let mut output = image.payload(id)?.to_vec();
    for relocation in image.relocations().filter(|row| row.block == id) {
        let target = resolve(relocation.target)?;
        // Native runtime.resolve requires section-stable movement for every
        // relative recipe, including package-owned instruction patches.
        if relocation.program != ABSOLUTE && target.section != placement.section {
            return Err(invalid(
                "relative target belongs to a different placed section",
            ));
        }
        let value = target
            .value
            .checked_add(relocation.addend)
            .ok_or_else(|| invalid("relocation address overflow"))?;
        let field = placement.value + relocation.offset;
        let span = relocation.span as usize;
        let replacement = match relocation.program {
            ABSOLUTE => value.to_be_bytes().to_vec(),
            DATA_DELTA_BE | DATA_DELTA_LE | SIGNED_DELTA_BE | SIGNED_DELTA_LE => {
                let signed = matches!(relocation.program, SIGNED_DELTA_BE | SIGNED_DELTA_LE);
                let delta = if signed {
                    let difference = i32::try_from(i64::from(value) - i64::from(field))
                        .map_err(|_| invalid("signed address difference overflow"))?;
                    let adjusted = difference
                        .checked_add(relocation.arguments as i32)
                        .ok_or_else(|| invalid("signed delta adjustment overflow"))?;
                    let bits = span * 8;
                    if bits < 32
                        && (i64::from(adjusted) < -(1i64 << (bits - 1))
                            || i64::from(adjusted) >= 1i64 << (bits - 1))
                    {
                        return Err(invalid("signed delta does not fit patch"));
                    }
                    adjusted as u32
                } else {
                    value.wrapping_sub(field).wrapping_add(relocation.arguments)
                };
                if matches!(relocation.program, DATA_DELTA_LE | SIGNED_DELTA_LE) {
                    delta.to_le_bytes()[..span].to_vec()
                } else {
                    delta.to_be_bytes()[4 - span..].to_vec()
                }
            }
            _ => patch(Patch {
                program: relocation.program,
                arguments: relocation.arguments,
                span: relocation.span,
                field_address: field,
                target_address: value,
            })?,
        };
        if replacement.len() != span {
            return Err(invalid("package patch returned incorrect span"));
        }
        let offset = relocation.offset as usize;
        output[offset..offset + span].copy_from_slice(&replacement);
    }
    Ok(output)
}

/// Use when inspecting/linking a data-only object without a package executor.
pub fn unsupported_patch(patch: Patch) -> Result<Vec<u8>, Error> {
    Err(invalid(format!(
        "package patch program {} requires a compatible executor",
        patch.program
    )))
}
