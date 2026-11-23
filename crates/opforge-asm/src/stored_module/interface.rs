//! The flat interface directory stored in each finalized OFMI image tail.
//! Geometry and transport envelopes are checked without interpreting value or VM programs.
use super::{
    align8, invalid, ofma, region, semantics::Semantics, templates::Templates, zero_padding, Error,
};

const LIMIT: usize = 1_048_576;

#[derive(Clone, Copy, Debug)]
pub struct Interface<'a> {
    header: ofma::Header<'a>,
    values: Semantics<'a>,
    templates: Templates<'a>,
}
impl<'a> Interface<'a> {
    /// Validate the complete, latest flat interface; no nested format is accepted.
    pub fn read(bytes: &'a [u8]) -> Result<Self, Error> {
        let h = ofma::Header::read(bytes)?;
        if bytes.len() > LIMIT
            || h.magic() != ofma::MAGIC
            || h.bytes() as usize != bytes.len()
            || h.dependency_count() > 65535
            || h.import_count() > 65535
        {
            return Err(invalid("interface identity, extent or directory count"));
        }
        let mut cursor = ofma::HEADER_BYTES;
        for (offset, count, width, limit) in [
            (
                h.dependencies(),
                h.dependency_count(),
                ofma::DEPENDENCY_BYTES,
                65536,
            ),
            (h.imports(), h.import_count(), ofma::IMPORT_BYTES, 65536),
            (h.exports(), h.export_count(), ofma::EXPORT_BYTES, 65536),
            (h.members(), h.member_count(), ofma::MEMBER_BYTES, 65536),
            (h.bindings(), h.binding_count(), ofma::BINDING_BYTES, 65536),
            (
                h.templates(),
                h.template_count(),
                ofma::TEMPLATE_BYTES,
                65536,
            ),
        ] {
            if count > limit || offset as usize != cursor {
                return Err(invalid("noncanonical interface directory"));
            }
            cursor = cursor
                .checked_add(
                    (count as usize)
                        .checked_mul(width)
                        .ok_or_else(|| invalid("interface table overflow"))?,
                )
                .ok_or_else(|| invalid("interface table overflow"))?;
            region(bytes, 0, cursor)?;
        }
        if h.symbols() != 0 || h.symbol_count() != 0 {
            if h.symbols() as usize != cursor {
                return Err(invalid("noncanonical interface symbol directory"));
            }
            cursor += h.symbols_region()?.len();
        }
        if h.names() as usize != cursor {
            return Err(invalid("noncanonical interface names arena"));
        }
        let names_end = cursor
            .checked_add(h.name_bytes() as usize)
            .ok_or_else(|| invalid("interface names overflow"))?;
        let arena = align8(names_end)?;
        let arena_end = arena
            .checked_add(h.arena_bytes() as usize)
            .ok_or_else(|| invalid("interface value arena overflow"))?;
        let data = arena_end
            .checked_add(3)
            .map(|end| end & !3)
            .ok_or_else(|| invalid("interface data alignment overflow"))?;
        if h.arena() as usize != arena
            || h.data() as usize != data
            || data.checked_add(h.data_bytes() as usize) != Some(bytes.len())
        {
            return Err(invalid("noncanonical interface payload arenas"));
        }
        h.names_region()?;
        h.arena_region()?;
        h.data_region()?;
        zero_padding(bytes, names_end, arena)?;
        zero_padding(bytes, arena_end, data)?;
        for index in 0..h.dependency_count() {
            let filename = h.dependency_name(index)?;
            if filename.is_empty()
                || filename.len() > 30
                || !filename
                    .iter()
                    .all(|c| c.is_ascii_alphanumeric() || b"._-".contains(c))
            {
                return Err(invalid("invalid dependency filename"));
            }
        }
        for index in 0..h.import_count() {
            let row = h.import(index)?;
            if row.dependency() >= h.dependency_count() || row.entity() > 65535 {
                return Err(invalid("invalid imported entity"));
            }
        }
        for index in 0..h.symbol_count() {
            let row = h.symbol(index)?;
            if row.visibility() > ofma::SYMBOL_PUBLIC
                || !matches!(
                    (row.kind(), row.fragment()),
                    (ofma::SYMBOL_ABSOLUTE, 0) | (ofma::SYMBOL_FRAGMENT_RELATIVE, 1..)
                )
            {
                return Err(invalid("invalid output symbol projection"));
            }
            name(h, row.name_offset(), row.name_bytes(), false)?;
        }
        Ok(Self {
            header: h,
            values: Semantics::read(h)?,
            templates: Templates::read(h)?,
        })
    }
    pub fn header(self) -> ofma::Header<'a> {
        self.header
    }
    pub fn values(self) -> Semantics<'a> {
        self.values
    }
    pub fn templates(self) -> Templates<'a> {
        self.templates
    }
}

pub fn validate(bytes: &[u8]) -> Result<Interface<'_>, Error> {
    Interface::read(bytes)
}

pub(super) fn name(
    h: ofma::Header<'_>,
    offset: u32,
    length: u32,
    private: bool,
) -> Result<&[u8], Error> {
    if length == 0 {
        return if private && offset == 0 {
            Ok(&[])
        } else {
            Err(invalid("interface missing name"))
        };
    }
    let end = offset
        .checked_add(length)
        .ok_or_else(|| invalid("interface name overflow"))?;
    let names_end = h
        .names()
        .checked_add(h.name_bytes())
        .ok_or_else(|| invalid("interface names overflow"))?;
    if length > 255 || offset < h.names() || end > names_end {
        return Err(invalid("interface name outside names arena"));
    }
    let name = region(
        h.names_region()?,
        (offset - h.names()) as usize,
        length as usize,
    )?;
    if name.contains(&0) {
        return Err(invalid("interface NUL in name"));
    }
    Ok(name)
}
