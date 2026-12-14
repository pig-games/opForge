//! OFMI object geometry. The native owner is `assembler.modules.image`.
//! Parsing borrows the image; linking returns a new payload and never mutates it.
use super::{align8, invalid, read_u32, region, zero_padding, Error};

pub const HEADER_BYTES: usize = 48;
/// Active section rows carry a bounded native path name and placement metadata.
pub const SECTION_NAME_CAPACITY: usize = 256;
pub const SECTION_BYTES: usize = SECTION_NAME_CAPACITY + 12;
pub const SECTION_LIMIT: usize = 32;
pub const BLOCK_BYTES: usize = 32;
pub const RELOC_BYTES: usize = 28;
pub const ABSOLUTE: u32 = u32::MAX;
pub const DATA_DELTA_BE: u32 = u32::MAX - 1;
pub const DATA_DELTA_LE: u32 = u32::MAX - 2;
pub const SIGNED_DELTA_BE: u32 = u32::MAX - 3;
pub const SIGNED_DELTA_LE: u32 = u32::MAX - 4;
const PATCH_CAPACITY: u32 = 4096;
const MAGIC: u32 = 0x4f464d49;
const LIBRARY_TARGET: u32 = 0x8001_0000;
const LIBRARY_LAYOUT: u8 = 16;
const LIBRARY_RECORD: u8 = 31;
const LIBRARY_LIMIT: u32 = 127;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Section<'a> {
    pub name: &'a [u8],
    pub alignment: u32,
    pub kind: u32,
}

/// Fragment identity within this object, not its lexical whole-block owner.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct BlockId(pub u32);
/// Zero-based ordinal in this object's interface import directory.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ImportOrdinal(pub u32);
/// Zero-based binding ordinal in this object's packed library declarations.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct LibraryOrdinal(pub u16);
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Target {
    Local(BlockId),
    Import(ImportOrdinal),
    Library(LibraryOrdinal),
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Block {
    pub id: BlockId,
    pub offset: u32,
    pub bytes: u32,
    pub owner: u32,
    pub section: u32,
    pub kind: u32,
    pub alignment: u32,
    pub alignment_offset: u32,
    /// None leaves a gap. Some(0) requests initialized zero padding.
    pub alignment_fill: Option<u8>,
    pub extent: u32,
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Relocation {
    pub block: BlockId,
    pub offset: u32,
    pub target: Target,
    pub addend: u32,
    pub span: u32,
    pub program: u32,
    pub arguments: u32,
}
#[derive(Clone, Copy, Debug)]
pub struct Image<'a> {
    bytes: &'a [u8],
    sections: usize,
    blocks: usize,
    block_offset: usize,
    relocs: usize,
    reloc_offset: usize,
    interface: Option<super::interface::Interface<'a>>,
}
impl<'a> Image<'a> {
    /// Check canonical geometry, nonoverlapping patches and the interface envelope.
    /// Value and template transport are checked through the same flat interface directory.
    pub fn read(bytes: &'a [u8]) -> Result<Self, Error> {
        region(bytes, 0, HEADER_BYTES)?;
        if read_u32(bytes, 0)? != MAGIC || read_u32(bytes, 4)? as usize != bytes.len() {
            return Err(invalid("OFMI magic or exact extent"));
        }
        let sections = read_u32(bytes, 40)? as usize;
        if read_u32(bytes, 36)? as usize != HEADER_BYTES
            || sections > SECTION_LIMIT
            || read_u32(bytes, 44)? > 1
        {
            return Err(invalid("invalid OFMI section directory or reset"));
        }
        let blocks = read_u32(bytes, 8)? as usize;
        let reloc_offset = read_u32(bytes, 20)? as usize;
        let relocs = read_u32(bytes, 16)? as usize;
        let block_offset = read_u32(bytes, 12)? as usize;
        if block_offset != HEADER_BYTES + sections * SECTION_BYTES {
            return Err(invalid("noncanonical OFMI sections"));
        }
        region(bytes, HEADER_BYTES, sections * SECTION_BYTES)?;
        for index in 0..sections {
            let row = &bytes[HEADER_BYTES + index * SECTION_BYTES..][..SECTION_BYTES];
            let length = read_u32(row, SECTION_NAME_CAPACITY)? as usize;
            let alignment = read_u32(row, SECTION_NAME_CAPACITY + 4)?;
            let kind = read_u32(row, SECTION_NAME_CAPACITY + 8)?;
            if length == 0
                || length >= SECTION_NAME_CAPACITY
                || row[length] != 0
                || row[..length].contains(&0)
                || !alignment.is_power_of_two()
                || !(1..=3).contains(&kind)
            {
                return Err(invalid("invalid OFMI section metadata"));
            }
        }
        let block_end = block_offset
            .checked_add(
                blocks
                    .checked_mul(BLOCK_BYTES)
                    .ok_or_else(|| invalid("block table overflow"))?,
            )
            .ok_or_else(|| invalid("block table overflow"))?;
        let library_start = reloc_offset
            .checked_add(
                relocs
                    .checked_mul(RELOC_BYTES)
                    .ok_or_else(|| invalid("relocation table overflow"))?,
            )
            .ok_or_else(|| invalid("relocation table overflow"))?;
        let payload = read_u32(bytes, 24)? as usize;
        if reloc_offset != block_end || payload < library_start {
            return Err(invalid("noncanonical OFMI tables"));
        }
        region(bytes, 0, payload)?;
        let library_bindings = library_count(&bytes[library_start..payload])?;
        let mut result = Self {
            bytes,
            sections,
            blocks,
            block_offset,
            relocs,
            reloc_offset,
            interface: None,
        };
        let mut cursor = payload;
        let mut previous = None;
        for (index, block) in result.blocks().enumerate() {
            let row = block_offset + index * BLOCK_BYTES;
            match bytes[row + 20] {
                0 if bytes[row + 21] == 0 && block.alignment_offset == 0 => {}
                1 if block.kind != 3 => {}
                _ => return Err(invalid("invalid alignment fill or offset")),
            }
            if !(1..=3).contains(&block.kind)
                || block.alignment_offset >= block.alignment
                || !block.alignment.is_power_of_two()
                || (block.kind == 3 && block.bytes != 0)
                || (block.kind != 3 && block.bytes != block.extent)
                || previous.is_some_and(|id| id >= block.id)
                || block.offset as usize != cursor
            {
                return Err(invalid("invalid block geometry or ordering"));
            }
            if sections != 0
                && result
                    .sections()
                    .nth(block.section as usize)
                    .is_none_or(|section| section.kind != block.kind)
            {
                return Err(invalid("fragment section absent or kind mismatch"));
            }
            previous = Some(block.id);
            cursor = cursor
                .checked_add(block.bytes as usize)
                .ok_or_else(|| invalid("payload overflow"))?;
            region(bytes, 0, cursor)?;
        }
        let semantic_offset = read_u32(bytes, 28)? as usize;
        let semantic_bytes = read_u32(bytes, 32)? as usize;
        if semantic_bytes == 0 {
            if semantic_offset != 0 || cursor != bytes.len() {
                return Err(invalid("unexpected OFMI tail"));
            }
        } else {
            if semantic_offset != align8(cursor)?
                || semantic_offset.checked_add(semantic_bytes) != Some(bytes.len())
            {
                return Err(invalid("invalid interface placement"));
            }
            zero_padding(bytes, cursor, semantic_offset)?;
            let interface = region(bytes, semantic_offset, semantic_bytes)?;
            result.interface = Some(super::interface::validate(interface)?);
            let h = result.interface.unwrap().header();
            for index in 0..h.symbol_count() {
                let symbol = h.symbol(index)?;
                if symbol.fragment() != 0 && result.block(BlockId(symbol.fragment())).is_none() {
                    return Err(invalid("output symbol fragment absent"));
                }
            }
        }
        let mut previous_patch = None;
        for relocation in result.relocations() {
            let block = result
                .block(relocation.block)
                .ok_or_else(|| invalid("patch block absent"))?;
            if relocation.span == 0 || relocation.span > PATCH_CAPACITY {
                return Err(invalid("patch span outside bounded scratch"));
            }
            let end = relocation
                .offset
                .checked_add(relocation.span)
                .ok_or_else(|| invalid("patch overflow"))?;
            if end > block.bytes
                || previous_patch.is_some_and(|(id, end)| {
                    relocation.block < id || (relocation.block == id && relocation.offset < end)
                })
            {
                return Err(invalid("overlapping, unsorted or out-of-payload patch"));
            }
            previous_patch = Some((relocation.block, end));
            if let Target::Import(ImportOrdinal(ordinal)) = relocation.target {
                let header = result
                    .interface()
                    .ok_or_else(|| invalid("import without interface"))?;
                if ordinal >= header.header().import_count() {
                    return Err(invalid("import ordinal outside directory"));
                }
            }
            if let Target::Library(LibraryOrdinal(ordinal)) = relocation.target {
                if u32::from(ordinal) >= library_bindings || relocation.program != ABSOLUTE {
                    return Err(invalid("invalid library relocation"));
                }
            }
            match relocation.program {
                ABSOLUTE if relocation.span != 4 => {
                    return Err(invalid("absolute patch requires four bytes"))
                }
                DATA_DELTA_BE | DATA_DELTA_LE
                    if !matches!(relocation.span, 2 | 4)
                        || !matches!(relocation.target, Target::Local(BlockId(1..))) =>
                {
                    return Err(invalid("invalid data delta recipe"))
                }
                SIGNED_DELTA_BE | SIGNED_DELTA_LE
                    if !matches!(relocation.span, 1 | 2 | 4)
                        || !matches!(relocation.target, Target::Local(BlockId(1..))) =>
                {
                    return Err(invalid("invalid signed delta recipe"))
                }
                _ => {}
            }
        }
        Ok(result)
    }
    pub fn bytes(&self) -> &'a [u8] {
        self.bytes
    }
    /// Exact reset selector admitted by the native package compiler (0 or 1).
    pub fn reset(&self) -> u32 {
        read_u32(self.bytes, 44).unwrap()
    }
    /// Section identities are the zero-based ordinals of these active rows.
    pub fn sections(&self) -> impl ExactSizeIterator<Item = Section<'a>> + '_ {
        (0..self.sections).map(|index| {
            let row = &self.bytes[HEADER_BYTES + index * SECTION_BYTES..][..SECTION_BYTES];
            let length = read_u32(row, SECTION_NAME_CAPACITY).unwrap() as usize;
            Section {
                name: &row[..length],
                alignment: read_u32(row, SECTION_NAME_CAPACITY + 4).unwrap(),
                kind: read_u32(row, SECTION_NAME_CAPACITY + 8).unwrap(),
            }
        })
    }
    pub fn blocks(&self) -> impl ExactSizeIterator<Item = Block> + '_ {
        (0..self.blocks).map(|index| {
            let row = &self.bytes[self.block_offset + index * BLOCK_BYTES..][..BLOCK_BYTES];
            let word = |i: usize| read_u32(row, i * 4).unwrap();
            Block {
                id: BlockId(word(0)),
                offset: word(1),
                bytes: word(2),
                owner: word(3),
                alignment_offset: word(4),
                alignment_fill: (row[20] == 1).then_some(row[21]),
                section: u32::from(row[22]),
                kind: u32::from(row[23]),
                alignment: word(6),
                extent: word(7),
            }
        })
    }
    pub fn block(&self, id: BlockId) -> Option<Block> {
        self.blocks().find(|block| block.id == id)
    }
    pub fn relocations(&self) -> impl ExactSizeIterator<Item = Relocation> + '_ {
        (0..self.relocs).map(|index| {
            let row = &self.bytes[self.reloc_offset + index * RELOC_BYTES..][..RELOC_BYTES];
            let word = |i: usize| read_u32(row, i * 4).unwrap();
            let target = word(2);
            Relocation {
                block: BlockId(word(0)),
                offset: word(1),
                target: if target & 0x80000000 == 0 {
                    Target::Local(BlockId(target))
                } else if target & 0xffff_0000 == LIBRARY_TARGET {
                    Target::Library(LibraryOrdinal(target as u16))
                } else {
                    Target::Import(ImportOrdinal(target & 0x7fffffff))
                },
                addend: word(3),
                span: word(4),
                program: word(5),
                arguments: word(6),
            }
        })
    }
    pub fn payload(&self, id: BlockId) -> Result<&'a [u8], Error> {
        let block = self.block(id).ok_or_else(|| invalid("block absent"))?;
        region(self.bytes, block.offset as usize, block.bytes as usize)
    }
    pub fn interface(&self) -> Option<super::interface::Interface<'a>> {
        self.interface
    }
}

// The linker prefix retains the exact packed declarations produced by Native.
// Lexical IDs in the two leading binding bytes are local to its assembler.
fn library_count(mut bytes: &[u8]) -> Result<u32, Error> {
    let mut count = 0;
    while let Some(&length) = bytes.first() {
        let length = usize::from(length) + 1;
        let [_, flags, _, _, LIBRARY_RECORD, path_bytes, bindings, rest @ ..] =
            region(bytes, 0, length)?
        else {
            return Err(invalid("invalid library declaration"));
        };
        if flags & LIBRARY_LAYOUT == 0 {
            return Err(invalid("invalid library record flags"));
        }
        let (path, mut names) = rest
            .split_at_checked(usize::from(*path_bytes))
            .ok_or_else(|| invalid("truncated library path"))?;
        if path.is_empty() {
            if *bindings == 0 {
                return Err(invalid("empty library continuation"));
            }
        } else if path.len() < 2 || path.last() != Some(&0) || path[..path.len() - 1].contains(&0) {
            return Err(invalid("invalid library path"));
        }
        for _ in 0..*bindings {
            let [_, _, name_length, rest @ ..] = names else {
                return Err(invalid("truncated library binding"));
            };
            let (name, remaining) = rest
                .split_at_checked(usize::from(*name_length))
                .ok_or_else(|| invalid("truncated library name"))?;
            if name.is_empty() || name.contains(&0) {
                return Err(invalid("invalid library name"));
            }
            names = remaining;
        }
        count += u32::from(*bindings);
        if !names.is_empty() || count > LIBRARY_LIMIT {
            return Err(invalid("invalid library binding extent"));
        }
        bytes = &bytes[length..];
    }
    Ok(count)
}
