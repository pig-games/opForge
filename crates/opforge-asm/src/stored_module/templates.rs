//! Borrowed flat interface binding and template metadata with opaque capsules.
//!
//! Structural checks cover canonical directories, names, identity tags, capsule
//! extents and their internal region envelopes. They do not validate or execute
//! packed body tokens, macro plans, PRVM signatures, defaults, or VM programs.
//! Native template/statement owners remain the authorities for those semantics.
use super::{invalid, ofma, read_u32, region, zero_padding, Error};

pub const VALUE_FACET: u32 = 1;
pub const TEMPLATE_FACET: u32 = 2;
pub const TEMPLATE_PUBLIC: u32 = 4;
pub const ABSENT_ENTITY: u32 = u32::MAX;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Binding<'a> {
    pub id: u32,
    pub namespace: u32,
    /// Relative to the complete interface, like every persisted name offset.
    pub name_offset: u32,
    pub name: &'a [u8],
    pub leaf: u32,
    pub register_facets: u32,
    pub value_entity: u32,
    pub template_entity: u32,
    pub facets: u32,
    /// Zero=self; otherwise OFMA dependency ordinal plus one.
    pub value_dependency: u32,
    pub template_dependency: u32,
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Template<'a> {
    /// Capsule-local name identity, not a runtime handle.
    pub name: u32,
    pub entity: u32,
    pub visibility: u32,
    /// Structurally bounded OFMC transport; VM/body semantics remain opaque.
    pub capsule: &'a [u8],
    pub statement: Option<&'a [u8]>,
}
#[derive(Clone, Copy, Debug)]
pub struct Templates<'a> {
    header: ofma::Header<'a>,
    data: &'a [u8],
}
impl<'a> Templates<'a> {
    pub(super) fn read(header: ofma::Header<'a>) -> Result<Self, Error> {
        let base = header.binding_base();
        let bindings = header.binding_count();
        if base > 65535
            || bindings > 65535
            || base.checked_add(bindings).is_none_or(|end| end > 65536)
        {
            return Err(invalid("interface binding identity bounds"));
        }
        let result = Self {
            header,
            data: header.data_region()?,
        };
        for index in 0..bindings as usize {
            let binding = result.binding_at(index)?;
            if binding.id != base + index as u32 {
                return Err(invalid("interface binding identity sequence"));
            }
            validate_binding(binding, base)?;
            if binding.value_dependency > header.dependency_count()
                || binding.template_dependency > header.dependency_count()
            {
                return Err(invalid("template origin outside dependency directory"));
            }
        }
        let mut cursor = 0usize;
        for index in 0..header.template_count() as usize {
            let row = result.row_at(index)?;
            let raw = header.template(index as u32)?;
            if row.visibility > 1 || row.entity > 65535 || raw.offset() as usize != cursor {
                return Err(invalid("interface template identity or data order"));
            }
            let (name, kind) = closed_template(row.capsule)?;
            if name != row.name {
                return Err(invalid("interface capsule name disagreement"));
            }
            cursor = cursor
                .checked_add(row.capsule.len())
                .ok_or_else(|| invalid("interface capsule extent overflow"))?;
            match row.statement {
                None if raw.statement() == 0 && kind <= 1 => {}
                Some(statement) if raw.statement() as usize == cursor && kind == 2 => {
                    statement_envelope(statement)?;
                    cursor = cursor
                        .checked_add(statement.len())
                        .ok_or_else(|| invalid("interface statement extent overflow"))?;
                }
                _ => return Err(invalid("interface statement placement or carrier kind")),
            }
        }
        if cursor != result.data.len() {
            return Err(invalid("interface unused data tail"));
        }
        Ok(result)
    }
    pub fn base(self) -> u32 {
        self.header.binding_base()
    }
    pub fn binding_count(self) -> u32 {
        self.header.binding_count()
    }
    pub fn count(self) -> u32 {
        self.header.template_count()
    }
    pub fn data(self) -> &'a [u8] {
        self.data
    }
    pub fn bindings(self) -> impl Iterator<Item = Binding<'a>> {
        (0..self.header.binding_count() as usize)
            .map(move |index| self.binding_at(index).expect("validated interface binding"))
    }
    pub fn rows(self) -> impl Iterator<Item = Template<'a>> {
        (0..self.header.template_count() as usize)
            .map(move |index| self.row_at(index).expect("validated interface template"))
    }
    fn binding_at(self, index: usize) -> Result<Binding<'a>, Error> {
        let row = self.header.binding(index as u32)?;
        let name_offset = row.name_offset();
        let name = super::interface::name(self.header, name_offset, row.name_bytes(), false)?;
        Ok(Binding {
            id: row.id(),
            namespace: row.namespace(),
            name_offset,
            name,
            leaf: row.leaf(),
            register_facets: row.register_facets(),
            value_entity: row.value_entity(),
            template_entity: row.template_entity(),
            facets: row.facets(),
            value_dependency: row.value_dependency(),
            template_dependency: row.template_dependency(),
        })
    }
    fn row_at(self, index: usize) -> Result<Template<'a>, Error> {
        let row = self.header.template(index as u32)?;
        let capsule = region(self.data, row.offset() as usize, row.bytes() as usize)?;
        let statement = if row.statement_bytes() == 0 {
            None
        } else {
            Some(region(
                self.data,
                row.statement() as usize,
                row.statement_bytes() as usize,
            )?)
        };
        Ok(Template {
            name: row.name(),
            entity: row.entity(),
            visibility: row.visibility(),
            capsule,
            statement,
        })
    }
}

fn validate_binding(row: Binding<'_>, base: u32) -> Result<(), Error> {
    if row.namespace > 1
        || row.name.is_empty()
        || row.name.len() > 255
        || row.name.contains(&0)
        || row.leaf as usize >= row.name.len()
        || row.facets > 7
        || (row.namespace != 0 && row.facets != 0)
        || row.value_dependency > 65535
        || row.template_dependency > 65535
        || row.register_facets & 0xff != 0
        || row.register_facets >> 16 > base
        || (row.register_facets >> 16 == 0 && row.register_facets != 0)
    {
        return Err(invalid(
            "interface binding name, namespace or facet envelope",
        ));
    }
    let value = row.facets & VALUE_FACET != 0;
    let template = row.facets & TEMPLATE_FACET != 0;
    if (value && row.value_entity > 65535)
        || (!value && (row.value_entity != ABSENT_ENTITY || row.value_dependency != 0))
        || (template && row.template_entity > 65535)
        || (!template
            && (row.template_entity != ABSENT_ENTITY
                || row.template_dependency != 0
                || row.facets & TEMPLATE_PUBLIC != 0))
    {
        return Err(invalid("interface binding entity/facet relation"));
    }
    Ok(())
}
fn align4(value: usize) -> Result<usize, Error> {
    value
        .checked_add(3)
        .map(|value| value & !3)
        .ok_or_else(|| invalid("interface alignment overflow"))
}
fn word(bytes: &[u8], offset: usize) -> Result<u32, Error> {
    Ok(u16::from_be_bytes(region(bytes, offset, 2)?.try_into().unwrap()) as u32)
}

// Structural OFMC envelope only: plans and packed tokens remain uninterpreted.
fn closed_template(bytes: &[u8]) -> Result<(u32, u32), Error> {
    const HEADER: usize = 52;
    const DEFINITION: usize = 196;
    region(bytes, 0, HEADER + DEFINITION)?;
    if read_u32(bytes, 0)? != 0x4f464d43
        || read_u32(bytes, 4)? as usize != bytes.len()
        || read_u32(bytes, 8)? as usize != HEADER
    {
        return Err(invalid("OFMC magic or definition geometry"));
    }
    let definition = region(bytes, HEADER, DEFINITION)?;
    let kind = word(definition, 172)?;
    let count = word(definition, 174)? as usize;
    let body = read_u32(definition, 188)? as usize;
    let data = read_u32(definition, 192)?;
    if kind > 2
        || count > 9
        || (body != 0 && body != count)
        || data > 4
        || (data != 0 && (body != 0 || count == 0))
        || read_u32(definition, 184)? != 0
        || read_u32(definition, 164)? != 0
        || read_u32(definition, 168)? != read_u32(bytes, 16)?
    {
        return Err(invalid("OFMC definition envelope"));
    }
    let mut cursor = HEADER + DEFINITION;
    for offset in [12, 20, 28, 36] {
        let start = read_u32(bytes, offset)? as usize;
        let length = read_u32(bytes, offset + 4)? as usize;
        if start != align4(cursor)? {
            return Err(invalid("OFMC noncanonical region"));
        }
        region(bytes, start, length)?;
        cursor = start
            .checked_add(length)
            .ok_or_else(|| invalid("OFMC region overflow"))?;
    }
    let roots = read_u32(bytes, 44)? as usize;
    let roots_bytes = (read_u32(bytes, 48)? as usize)
        .checked_mul(4)
        .ok_or_else(|| invalid("OFMC roots overflow"))?;
    if roots != align4(cursor)? || roots.checked_add(roots_bytes) != Some(bytes.len()) {
        return Err(invalid("OFMC roots geometry"));
    }
    let mut previous = 0;
    for root in region(bytes, roots, roots_bytes)?.chunks_exact(4) {
        let id = u32::from_be_bytes(root.try_into().unwrap());
        if id <= previous {
            return Err(invalid("OFMC root identity ordering"));
        }
        previous = id;
    }
    for index in 0..count {
        for (start, end, extent) in [
            (20, 56, read_u32(bytes, 24)?),
            (92, 128, read_u32(bytes, 32)?),
        ] {
            let start = read_u32(definition, start + index * 4)?;
            let end = read_u32(definition, end + index * 4)?;
            if end.checked_sub(start).is_none_or(|length| length > 192) || end > extent {
                return Err(invalid("OFMC default/text region"));
            }
        }
    }
    Ok((word(definition, 0)?, kind))
}

// The OFMK carrier owns a serialized statement row and signature-program bytes.
// Its PRVM plan/atom semantics are intentionally not validated here.
fn statement_envelope(bytes: &[u8]) -> Result<(), Error> {
    const HEADER: usize = 28;
    const ROW: usize = 36;
    region(bytes, 0, HEADER + ROW + 16)?;
    let plan_bytes = read_u32(bytes, 16)? as usize;
    let keyword = read_u32(bytes, 20)? as usize;
    let keyword_bytes = read_u32(bytes, 24)? as usize;
    if read_u32(bytes, 0)? != 0x4f464d4b
        || read_u32(bytes, 4)? as usize != bytes.len()
        || read_u32(bytes, 8)? as usize != HEADER
        || read_u32(bytes, 12)? as usize != HEADER + ROW
        || plan_bytes < 16
        || (HEADER + ROW).checked_add(plan_bytes) != Some(keyword)
        || keyword_bytes == 0
    {
        return Err(invalid("OFMK statement region envelope"));
    }
    let end = keyword
        .checked_add(keyword_bytes)
        .ok_or_else(|| invalid("OFMK keyword overflow"))?;
    if end.checked_add(1).map(|n| n & !1) != Some(bytes.len()) {
        return Err(invalid("OFMK exact even extent"));
    }
    region(bytes, HEADER + ROW, plan_bytes)?;
    region(bytes, keyword, keyword_bytes)?;
    zero_padding(bytes, end, bytes.len())?;
    let row = region(bytes, HEADER, ROW)?;
    if read_u32(row, 24)? as usize != plan_bytes
        || read_u32(row, 16)? as usize != keyword_bytes
        || read_u32(row, 20)? != 0
        || read_u32(row, 12)? != 0
        || word(row, 34)? > 4
        || (word(row, 34)? != 0 && word(row, 6)? == 0)
        || word(row, 10)? > 1
        || word(row, 6)? > 9
        || word(row, 4)? == 0
    {
        return Err(invalid("OFMK serialized statement row"));
    }
    Ok(())
}
