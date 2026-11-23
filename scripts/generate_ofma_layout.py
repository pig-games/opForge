#!/usr/bin/env python3
"""Generate the flat finalized OFMA wire layout. No native build invokes this script."""
import argparse
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MAGIC = 0x4F464D41
# Native name, Rust name, width, stored domain, structural meaning.
RECORDS = [
    ("Header", "HEADER_BYTES", [
        ("Magic", "magic", 4, "integrity tag", "OFMA, not a contract version"),
        ("Bytes", "bytes", 4, "byte extent", "exact complete interface extent"),
        ("DependencyCount", "dependency_count", 4, "row count", "at most 65535 dependency rows"),
        ("Dependencies", "dependencies", 4, "OFMA-relative offset", "dependency directory follows header"),
        ("ImportCount", "import_count", 4, "row count", "at most 65535 import rows"),
        ("Imports", "imports", 4, "OFMA-relative offset", "import directory follows dependencies"),
        ("ExportCount", "export_count", 4, "row count", "typed value exports, including private closure roots"),
        ("Exports", "exports", 4, "OFMA-relative offset", "export directory follows imports"),
        ("MemberCount", "member_count", 4, "row count", "nominal member identities"),
        ("Members", "members", 4, "OFMA-relative offset", "member directory follows exports"),
        ("BindingBase", "binding_base", 4, "local name identity", "first contiguous template binding ID"),
        ("BindingCount", "binding_count", 4, "row count", "template name bindings"),
        ("Bindings", "bindings", 4, "OFMA-relative offset", "binding directory follows members"),
        ("TemplateCount", "template_count", 4, "row count", "closed templates, including private closure"),
        ("Templates", "templates", 4, "OFMA-relative offset", "template directory follows bindings"),
        ("SymbolCount", "symbol_count", 4, "row count", "byte-bounded output occurrences, independent of export eligibility"),
        ("Symbols", "symbols", 4, "OFMA-relative offset", "symbol directory follows templates; zero with zero rows requests source for traversal-dependent scope numbering"),
        ("Names", "names", 4, "OFMA-relative offset", "shared spelling arena follows symbols"),
        ("NameBytes", "name_bytes", 4, "byte extent", "shared spelling arena extent"),
        ("Arena", "arena", 4, "OFMA-relative offset", "8-byte-aligned compact value arena after names"),
        ("ArenaBytes", "arena_bytes", 4, "byte extent", "compact value arena extent"),
        ("Data", "data", 4, "OFMA-relative offset", "4-byte-aligned closed template data after value arena"),
        ("DataBytes", "data_bytes", 4, "byte extent", "template data extends to exact interface end"),
    ]),
    ("Dependency", "DEPENDENCY_BYTES", [
        ("Name", "name_offset", 4, "OFMA-relative offset", "name must lie in the shared spelling arena"),
        ("NameBytes", "name_bytes", 4, "byte extent", "1..30 bytes of exact object filename"),
    ]),
    ("Import", "IMPORT_BYTES", [
        ("Dependency", "dependency", 4, "dependency ordinal", "zero-based ordinal in this interface"),
        ("Entity", "entity", 4, "provider-local entity ID", "0..65535; zero is legal"),
    ]),
    ("Export", "EXPORT_BYTES", [
        ("Id", "id", 4, "module-local entity ID", "strictly increasing value identity"),
        ("Name", "name_offset", 4, "OFMA-relative offset", "spelling, or zero for private closure roots"),
        ("NameBytes", "name_bytes", 4, "byte extent", "zero only for private closure roots"),
        ("Kind", "kind", 4, "value tag", "scalar, compound, fragment address or forwarded entity"),
        ("Low", "low", 4, "tag-dependent value", "scalar low word, arena-relative descriptor, address addend or dependency ordinal"),
        ("High", "high", 4, "tag-dependent value", "scalar high word, fragment ID or provider entity"),
        ("Provenance", "provenance", 4, "scalar section identity", "zero absolute, otherwise module-local section"),
    ]),
    ("Member", "MEMBER_BYTES", [
        ("Id", "id", 4, "module-local member ID", "strictly increasing member identity"),
        ("Name", "name_offset", 4, "OFMA-relative offset", "bare member spelling in shared arena"),
        ("NameBytes", "name_bytes", 4, "byte extent", "nonempty member spelling"),
    ]),
    ("Binding", "BINDING_BYTES", [
        ("Id", "id", 4, "capsule-local name ID", "BindingBase plus row ordinal"),
        ("Namespace", "namespace", 4, "namespace tag", "zero value, one member"),
        ("Name", "name_offset", 4, "OFMA-relative offset", "qualified binding spelling in shared arena"),
        ("Bytes", "name_bytes", 4, "byte extent", "nonempty binding spelling"),
        ("Leaf", "leaf", 4, "spelling-relative offset", "start of leaf within qualified spelling"),
        ("RegisterFacets", "register_facets", 4, "register facet bits", "register name, qualifier and reserved transport"),
        ("ValueEntity", "value_entity", 4, "provider-local value ID", "all bits set when absent"),
        ("TemplateEntity", "template_entity", 4, "provider-local template origin", "all bits set when absent"),
        ("Facets", "facets", 4, "facet bits", "value, template and public template presence"),
        ("ValueDependency", "value_dependency", 4, "provider selector", "zero self, otherwise dependency ordinal plus one"),
        ("TemplateDependency", "template_dependency", 4, "provider selector", "zero self, otherwise dependency ordinal plus one"),
    ]),
    ("Template", "TEMPLATE_BYTES", [
        ("Offset", "offset", 4, "data-relative offset", "closed template capsule"),
        ("Bytes", "bytes", 4, "byte extent", "closed template capsule extent"),
        ("Name", "name", 4, "capsule-local name ID", "agrees with closed definition name"),
        ("Statement", "statement", 4, "data-relative offset", "optional closed statement metadata"),
        ("StatementBytes", "statement_bytes", 4, "byte extent", "zero when statement metadata absent"),
        ("Entity", "entity", 4, "provider-local template identity", "lexical template origin"),
        ("Visibility", "visibility", 4, "visibility tag", "one public root, zero private closure"),
    ]),
    ("Symbol", "SYMBOL_BYTES", [
        ("Name", "name_offset", 4, "OFMA-relative offset", "complete spelling in the shared name arena"),
        ("NameBytes", "name_bytes", 4, "byte extent", "1..255 non-NUL spelling bytes, including private declarations"),
        ("Visibility", "visibility", 4, "visibility tag", "zero private, one public"),
        ("Owner", "owner", 4, "whole-block owner", "declaration selection owner; zero unconditional; independent of target fragment owner"),
        ("Kind", "kind", 4, "symbol projection", "zero absolute, one fragment-relative"),
        ("Value", "value", 4, "u32 projection or addend", "absolute value or raw u32 fragment addend; no dereference bound"),
        ("Fragment", "fragment", 4, "object-local fragment", "zero for absolute, nonzero for fragment-relative"),
    ]),
]
# Region accessors check arithmetic and containing-slice bounds, not stage semantics.
REGIONS = [
    ("symbols", "symbols", "symbol_count", "SYMBOL_BYTES"),
    ("names", "names", "name_bytes", None),
    ("arena", "arena", "arena_bytes", None),
    ("data", "data", "data_bytes", None),
    ("dependencies", "dependencies", "dependency_count", "DEPENDENCY_BYTES"),
    ("imports", "imports", "import_count", "IMPORT_BYTES"),
    ("exports", "exports", "export_count", "EXPORT_BYTES"),
    ("members", "members", "member_count", "MEMBER_BYTES"),
    ("bindings", "bindings", "binding_count", "BINDING_BYTES"),
    ("templates", "templates", "template_count", "TEMPLATE_BYTES"),
]


def native_text():
    lines = ["; Generated by scripts/generate_ofma_layout.py; do not edit.",
             "; OFMA stored integers are BE32; offsets are interface-relative.",
             "; Row spelling offsets are interface-relative; value/data offsets use their arenas."]
    for name, size, fields in RECORDS:
        lines.append(f"{name}\t.struct")
        for native, _rust, width, _domain, _note in fields:
            assert width == 4
            lines.append(f"{native}\t.long ?")
        lines.extend(["\t.endstruct", f"{size} = {name}.{fields[-1][0]}+{fields[-1][2]}"])
    lines.extend(["SYMBOL_PRIVATE = 0", "SYMBOL_PUBLIC = 1", "SYMBOL_ABSOLUTE = 0", "SYMBOL_FRAGMENT_RELATIVE = 1"])
    lines.append(f"MAGIC = ${MAGIC:08x}; OFMA integrity tag")
    return "\n".join(lines) + "\n"


def rust_text():
    lines = ["// Generated by scripts/generate_ofma_layout.py; do not edit.",
             "//! Bounded OFMA wire views. These do not certify stage semantics.",
             "//! Directory and spelling offsets are interface-relative; descriptors and capsules use arenas.",
             "use super::{invalid, read_u32, region, Error};", "",
             f"pub const MAGIC: u32 = 0x{MAGIC:08x};"]
    lines.extend(["pub const SYMBOL_PRIVATE: u32 = 0;", "pub const SYMBOL_PUBLIC: u32 = 1;", "pub const SYMBOL_ABSOLUTE: u32 = 0;", "pub const SYMBOL_FRAGMENT_RELATIVE: u32 = 1;"])
    for _name, size, fields in RECORDS:
        lines.append(f"pub const {size}: usize = {sum(f[2] for f in fields)};")
    for name, size, fields in RECORDS:
        lines.extend(["", "#[derive(Clone, Copy, Debug)]", f"pub struct {name}<'a> {{", "    bytes: &'a [u8],", "}",
                      f"impl<'a> {name}<'a> {{"])
        offset = 0
        for _native, rust, width, _domain, _note in fields:
            lines.append(f"    pub const {rust.removesuffix('_offset').upper()}_OFFSET: usize = {offset};")
            offset += width
        lines.extend(["", "    /// Check the fixed prefix only; semantic validation remains handwritten.",
                      "    pub fn read(bytes: &'a [u8]) -> Result<Self, Error> {",
                      f"        region(bytes, 0, {size})?;", "        Ok(Self { bytes })", "    }"])
        for _native, rust, _width, domain, note in fields:
            call = f"read_u32(self.bytes, Self::{rust.removesuffix('_offset').upper()}_OFFSET)"
            expect = f'.expect("fixed {name} prefix checked by read")'
            body = [f"        {call}{expect}"] if len(call + expect) + 8 <= 100 else [f"        {call}", f"            {expect}"]
            lines.extend(["", f"    /// {domain}: {note}.", f"    pub fn {rust}(self) -> u32 {{", *body, "    }"])
        if name == "Header":
            lines.extend(header_regions())
        lines.append("}")
    return "\n".join(lines) + "\n"


def header_regions():
    lines = ["", "    fn bounded(self, offset: u32, length: u32) -> Result<&'a [u8], Error> {",
             '        offset', '            .checked_add(length)', '            .ok_or_else(|| invalid("OFMA region wraps"))?;',
             '        let offset =', '            usize::try_from(offset).map_err(|_| invalid("OFMA offset exceeds host size"))?;',
             '        let length =', '            usize::try_from(length).map_err(|_| invalid("OFMA length exceeds host size"))?;',
             "        region(self.bytes, offset, length)", "    }"]
    for name, offset, extent, row in REGIONS:
        lines.extend(["", f"    pub fn {name}_region(self) -> Result<&'a [u8], Error> {{"])
        if row:
            lines.extend(["        let length = self", f"            .{extent}()", f"            .checked_mul({row} as u32)", f'            .ok_or_else(|| invalid("OFMA {name} directory wraps"))?;'])
        else:
            lines.append(f"        let length = self.{extent}();")
        lines.extend([f"        self.bounded(self.{offset}(), length)", "    }"])
    for name, plural, size, count in [("Dependency", "dependencies", "DEPENDENCY_BYTES", "dependency_count"), ("Import", "imports", "IMPORT_BYTES", "import_count"), ("Export", "exports", "EXPORT_BYTES", "export_count"), ("Member", "members", "MEMBER_BYTES", "member_count"), ("Binding", "bindings", "BINDING_BYTES", "binding_count"), ("Template", "templates", "TEMPLATE_BYTES", "template_count"), ("Symbol", "symbols", "SYMBOL_BYTES", "symbol_count")]:
        method = name.lower()
        lines.extend(["", f"    pub fn {method}(self, index: u32) -> Result<{name}<'a>, Error> {{",
                      f"        if index >= self.{count}() {{", f'            return Err(invalid("OFMA {method} index out of range"));', "        }",
                      f"        let rows = self.{plural}_region()?;",
                      "        let offset = index", f"            .checked_mul({size} as u32)", '            .ok_or_else(|| invalid("OFMA row offset wraps"))?;',
                      '        let offset =', '            usize::try_from(offset).map_err(|_| invalid("OFMA row offset exceeds host size"))?;',
                      f"        {name}::read(region(rows, offset, {size})?)", "    }"])
    lines.extend(["", "    pub fn dependency_name(self, index: u32) -> Result<&'a [u8], Error> {",
                  "        self.names_region()?;", "        let row = self.dependency(index)?;",
                  '        let end = row', '            .name_offset()', '            .checked_add(row.name_bytes())', '            .ok_or_else(|| invalid("OFMA dependency name wraps"))?;',
                  '        let arena_end = self', '            .names()', '            .checked_add(self.name_bytes())', '            .ok_or_else(|| invalid("OFMA filename arena wraps"))?;',
                  '        if row.name_offset() < self.names() || end > arena_end {', '            return Err(invalid("OFMA dependency name outside filename arena"));', '        }',
                  "        self.bounded(row.name_offset(), row.name_bytes())", "    }"])
    lines.extend(["", "    pub fn symbol_name(self, index: u32) -> Result<&'a [u8], Error> {",
                  "        self.names_region()?;", "        let row = self.symbol(index)?;",
                  '        let end = row', '            .name_offset()', '            .checked_add(row.name_bytes())', '            .ok_or_else(|| invalid("OFMA symbol name wraps"))?;',
                  '        let arena_end = self', '            .names()', '            .checked_add(self.name_bytes())', '            .ok_or_else(|| invalid("OFMA name arena wraps"))?;',
                  '        if row.name_offset() < self.names() || end > arena_end {', '            return Err(invalid("OFMA symbol name outside name arena"));', '        }',
                  "        self.bounded(row.name_offset(), row.name_bytes())", "    }"])
    return lines


def reference_text():
    lines = ["# OFMA stored layout", "", "Generated by `scripts/generate_ofma_layout.py`; edit its table and regenerate.", "",
             "All stored fields are unsigned 32-bit big-endian integers. Offsets are relative", "to the containing OFMA interface. `OFMA` is an integrity tag, not a version.", "",
             "The flat interface contains seven row directories and three arenas; it has no", "nested value or template image headers. Empty directories and arenas retain their", "canonical offsets. All directory and spelling offsets use the interface base.", "Compound value descriptors use the value arena base; closed template capsules", "and optional statement metadata use the template data base. Template `Name` is", "a capsule-local identity, not a spelling offset.", "", "Canonical order is header, dependencies, imports, exports, members, bindings,", "templates, symbols, spelling arena, padding to eight bytes, value arena, padding to four", "bytes, and template data. Padding is zero. The data end is the exact interface", "extent. Names are emitted in dependency/export/member/binding/symbol order; validators", "check each referenced spelling against the shared arena.", "", "The native compiler finalizes address recipes and nominal forwarding in owned", "rows. The final writer borrows those rows/arenas and rebases spelling offsets once.", "The finalized OFMI image owns this interface tail; consumers borrow it or read it.", "", "Symbols enumerate output occurrences by directory ordinal only; they retain no", "semantic declaration ID or ID-order constraint. Repeated source declarations can", "produce multiple output rows. Counts are bounded by canonical byte arithmetic", "and the interface memory limit, independently of Export and Binding ID limits.", "Symbols do not widen Exports or Bindings.", "Owner records declaration selection membership, independently of the target", "Fragment; constant-only owners need not have physical payload. Relative Value", "is a raw u32 addend for display arithmetic, not a dereference bound. Full OFMI", "validation checks referenced fragment existence; it does not require owner", "equality or constrain the addend to the fragment extent.", ""]
    for name, _size, fields in RECORDS:
        lines.extend([f"## {name} ({sum(f[2] for f in fields)} bytes)", "", "| Field | Offset | Width | Domain | Structural meaning |", "| --- | ---: | ---: | --- | --- |"])
        offset = 0
        for native, _rust, width, domain, note in fields:
            lines.append(f"| {native} | {offset} | {width} | {domain} | {note} |")
            offset += width
        lines.append("")
    lines.extend(["Native interface validation owns canonical ordering, padding, filename validity,", "dependency identity closure, value descriptors and closed template validation.", "Generated Rust views check fixed prefixes and requested region/row bounds,", "including 32-bit arithmetic overflow; reading a header does not certify those", "handwritten rules.", "", "Regenerate with `python3 scripts/generate_ofma_layout.py`; verify checked-in", "outputs with `python3 scripts/generate_ofma_layout.py --check`."])
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="fail if checked-in outputs differ")
    args = parser.parse_args()
    outputs = {
        "native/motorola68000/amigaos/assembler/modules/assembly_interface_layout.i": native_text(),
        "crates/opforge-asm/src/stored_module/ofma.rs": rust_text(),
        "documentation/architecture/native-ofma-layout.md": reference_text(),
    }
    stale = []
    for relative, text in outputs.items():
        path = ROOT / relative
        if args.check:
            if not path.is_file() or path.read_text() != text:
                stale.append(relative)
        else:
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text)
    if stale:
        parser.exit(1, "stale OFMA layout outputs:\n" + "\n".join(stale) + "\n")


if __name__ == "__main__":
    main()
