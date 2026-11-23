//! Borrowed flat interface export/member metadata and raw value descriptors.
//!
//! This reader checks container geometry, IDs, names, scalar/address tags and
//! descriptor extents. It does not validate compound cells, range semantics,
//! nominal/member closure, or execute any value program. Native `values.copyRecord`
//! and `semantic_exports.validate` remain the authorities for those operations.
use super::{align8, image, invalid, ofma, read_u32, region, Error};

pub const SCALAR: u32 = 0;
pub const FRAGMENT_ADDRESS: u32 = 0x100;
pub const FORWARDED_ENTITY: u32 = 0x101;
const LIMIT: usize = 1_048_576;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Export<'a> {
    pub id: u32,
    /// Empty for a private closure entity; no UTF-8 assumption is imposed.
    pub name: &'a [u8],
    pub kind: u32,
    /// Scalar low word, arena-relative descriptor offset, address addend, or dependency ordinal.
    pub low: u32,
    /// Scalar high word, address fragment ID, or provider-local forwarded entity.
    pub high: u32,
    pub provenance: u32,
    /// Bounded transport bytes, not a claim that their values are valid.
    pub descriptor: Option<&'a [u8]>,
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Member<'a> {
    pub id: u32,
    pub name: &'a [u8],
}
#[derive(Clone, Copy, Debug)]
pub struct Semantics<'a> {
    header: ofma::Header<'a>,
    arena: &'a [u8],
}
impl<'a> Semantics<'a> {
    pub(super) fn read(header: ofma::Header<'a>) -> Result<Self, Error> {
        let result = Self {
            header,
            arena: header.arena_region()?,
        };
        let mut previous = None;
        for index in 0..header.export_count() as usize {
            let export = result.export_at(index)?;
            if export.id > 65535 || previous.is_some_and(|id| id >= export.id) {
                return Err(invalid("interface export identity ordering"));
            }
            if export.kind == FORWARDED_ENTITY && export.low >= header.dependency_count() {
                return Err(invalid("forwarded export dependency outside directory"));
            }
            previous = Some(export.id);
        }
        previous = None;
        for index in 0..header.member_count() as usize {
            let member = result.member_at(index)?;
            if member.id > 65535
                || previous.is_some_and(|id| id >= member.id)
                || member.name.contains(&b'.')
            {
                return Err(invalid("interface member identity or bare name"));
            }
            previous = Some(member.id);
        }
        Ok(result)
    }
    pub fn export_count(self) -> u32 {
        self.header.export_count()
    }
    pub fn member_count(self) -> u32 {
        self.header.member_count()
    }
    pub fn arena(self) -> &'a [u8] {
        self.arena
    }
    pub fn exports(self) -> impl Iterator<Item = Export<'a>> {
        (0..self.header.export_count() as usize)
            .map(move |index| self.export_at(index).expect("validated interface export"))
    }
    pub fn members(self) -> impl Iterator<Item = Member<'a>> {
        (0..self.header.member_count() as usize)
            .map(move |index| self.member_at(index).expect("validated interface member"))
    }
    pub fn export(self, id: u32) -> Option<Export<'a>> {
        let (mut start, mut end) = (0, self.header.export_count() as usize);
        while start < end {
            let middle = start + (end - start) / 2;
            let row = self.export_at(middle).expect("validated interface export");
            match row.id.cmp(&id) {
                std::cmp::Ordering::Less => start = middle + 1,
                std::cmp::Ordering::Greater => end = middle,
                std::cmp::Ordering::Equal => return Some(row),
            }
        }
        None
    }
    fn export_at(self, index: usize) -> Result<Export<'a>, Error> {
        let row = self.header.export(index as u32)?;
        let id = row.id();
        let name = super::interface::name(self.header, row.name_offset(), row.name_bytes(), true)?;
        let kind = row.kind();
        let low = row.low();
        let high = row.high();
        let provenance = row.provenance();
        let descriptor = match kind {
            SCALAR
                if provenance <= image::SECTION_LIMIT as u32 && (provenance == 0 || high == 0) =>
            {
                None
            }
            FRAGMENT_ADDRESS
                if provenance == 0 && (1..=65535).contains(&high) && low as usize <= LIMIT =>
            {
                None
            }
            FORWARDED_ENTITY if provenance == 0 && low <= 65535 && high <= 65535 => None,
            1..=6 if high == 0 && provenance == 0 => Some(descriptor(self.arena, low, kind)?),
            _ => return Err(invalid("interface export tag or provenance")),
        };
        Ok(Export {
            id,
            name,
            kind,
            low,
            high,
            provenance,
            descriptor,
        })
    }
    fn member_at(self, index: usize) -> Result<Member<'a>, Error> {
        let row = self.header.member(index as u32)?;
        Ok(Member {
            id: row.id(),
            name: super::interface::name(self.header, row.name_offset(), row.name_bytes(), false)?,
        })
    }
}

// Decode the transport extent only, matching values.descriptorBytes. Cells and
// ranges remain opaque; a bounded byte span is not native value validation.
fn descriptor(arena: &[u8], offset: u32, kind: u32) -> Result<&[u8], Error> {
    if offset & 7 != 0 {
        return Err(invalid("interface descriptor alignment"));
    }
    let head = region(arena, offset as usize, 8)?;
    if read_u32(head, 0)? != kind {
        return Err(invalid("interface descriptor kind disagreement"));
    }
    let count = read_u32(head, 4)? as usize;
    let (base, element, aligned) = match kind {
        1 => (8usize, 8usize, false),
        2 => return region(arena, offset as usize, 32),
        3 => (8, 16, false),
        4 => (24, 20, true),
        5 => (16, 12, true),
        6 => (16, 20, true),
        _ => return Err(invalid("interface unknown descriptor kind")),
    };
    let size = base
        .checked_add(
            count
                .checked_mul(element)
                .ok_or_else(|| invalid("interface descriptor size overflow"))?,
        )
        .ok_or_else(|| invalid("interface descriptor size overflow"))?;
    let size = if aligned { align8(size)? } else { size };
    if size > LIMIT {
        return Err(invalid("interface descriptor exceeds native limit"));
    }
    region(arena, offset as usize, size)
}
