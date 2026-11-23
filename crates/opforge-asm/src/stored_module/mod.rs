//! Borrowed readers and explicit linking for native stored module objects.
//!
//! Objects carry offsets and local identities, never process pointers. Parsing
//! checks their structure; interpreting package programs remains package-owned.
//! The ordinary source assembler remains an independent behavioral oracle.
pub mod image;
pub mod interface;
pub mod link;
pub mod ofma;
pub mod semantics;
pub mod templates;

#[cfg(test)]
mod metadata_tests;
#[cfg(test)]
mod ofma_tests;
#[cfg(test)]
mod tests;

/// Invalid stored structure or an unresolved/unsupported linking operation.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Error(pub String);
impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}
impl std::error::Error for Error {}
pub(crate) fn invalid(message: impl Into<String>) -> Error {
    Error(message.into())
}
pub(crate) fn region(bytes: &[u8], offset: usize, length: usize) -> Result<&[u8], Error> {
    let end = offset
        .checked_add(length)
        .ok_or_else(|| invalid("region overflow"))?;
    bytes
        .get(offset..end)
        .ok_or_else(|| invalid("region outside object"))
}
pub(crate) fn read_u32(bytes: &[u8], offset: usize) -> Result<u32, Error> {
    Ok(u32::from_be_bytes(
        region(bytes, offset, 4)?.try_into().unwrap(),
    ))
}
pub(crate) fn align8(value: usize) -> Result<usize, Error> {
    value
        .checked_add(7)
        .map(|n| n & !7)
        .ok_or_else(|| invalid("alignment overflow"))
}
pub(crate) fn zero_padding(bytes: &[u8], start: usize, end: usize) -> Result<(), Error> {
    let length = end
        .checked_sub(start)
        .ok_or_else(|| invalid("reversed region"))?;
    if region(bytes, start, length)?.iter().any(|b| *b != 0) {
        return Err(invalid("nonzero padding"));
    }
    Ok(())
}
