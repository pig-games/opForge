// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

//! Motorola 68000 family module.

use std::any::Any;

use super::{FamilyOperand, M68KFamilyHandler, Operand};
use opcore::parser::Expr;
use registry::cpu::{CpuFamily, CpuType};
use registry::family::{AssemblerContext, EncodeResult, FamilyHandler, FamilyParseError};
use registry::registry::{
    DialectModule, FamilyHandlerDyn, FamilyModule, FamilyOperandSet, OperandSet,
};

pub(crate) const COMPAT: registry::registry::InlineLibrary = registry::registry::InlineLibrary {
    module: "compat.mot",
    source: include_str!("../../../../support/compat/mot.i"),
    statements: &[
        "EQU",
        "SET",
        "XREF",
        "XDEF",
        "SECTION",
        "INCLUDE",
        "INCBIN",
        "MOVE.L",
        "MOVE.W",
        "SHORT_BEQ",
        "SHORT_BCS",
        "RESTORE_A",
        "WORD_FMUL",
        "MOT_MASK3",
        "SPEED_MOVEQ",
        "SPEED_TSTW",
        "SPEED_ADDIW",
        "SPEED_CMPIW",
        "SPEED_ADDB",
        "SPEED_ADDW",
        "SPEED_ADDL",
        "SPEED_SUBB",
        "SPEED_SUBW",
        "SPEED_SUBL",
        "STRUCTURE",
        "APTR",
        "BYTE",
        "UBYTE",
        "WORD",
        "UWORD",
        "LONG",
        "ULONG",
        "ENUM",
        "EITEM",
        "STRUCT",
        "LABEL",
        "BITDEF",
        "EVEN",
        "CNOP",
        "DC.B",
        "DC.W",
        "DC.L",
        "DCB.B",
        "DCB.W",
        "DCB.L",
        "DS.B",
        "DS.W",
        "DS.L",
    ],
};
pub const DIALECT_MOTOROLA68K: &str = "motorola68k";
pub const FAMILY_ID: CpuFamily = CpuFamily::new("motorola68000");
const FAMILY_CPU_NAME: &str = "68000";
const FAMILY_REGISTER_IDS: &[&str] = &[
    "D0", "D1", "D2", "D3", "D4", "D5", "D6", "D7", "A0", "A1", "A2", "A3", "A4", "A5", "A6", "A7",
    "E0", "E1", "E2", "E3", "E4", "E5", "E6", "E7", "E8", "E9", "E10", "E11", "E12", "E13", "E14",
    "E15", "E16", "E17", "E18", "E19", "E20", "E21", "E22", "E23", "B0", "B1", "B2", "B3", "B4",
    "B5", "B6", "B7", "SP", "PC", "SR", "CCR", "USP", "SSP", "FP0", "FP1", "FP2", "FP3", "FP4",
    "FP5", "FP6", "FP7", "FPCR", "FPSR", "FPIAR",
];

pub struct Motorola68000FamilyModule;

impl FamilyModule for Motorola68000FamilyModule {
    fn external_displacement16<'a>(
        &self,
        mnemonic: &str,
        operands: &'a [Expr],
        bytes: &[u8],
    ) -> Option<(&'a Expr, u32)> {
        // Only the verified address-register library-vector form. PC-relative
        // operands have different arithmetic even when the record tag matches.
        if !mnemonic.eq_ignore_ascii_case("jsr") || !matches!(bytes, [0x4e, 0xae, _, _]) {
            return None;
        }
        let [Expr::Indirect(inner, _)] = operands else {
            return None;
        };
        let Expr::Tuple(fields, _) = inner.as_ref() else {
            return None;
        };
        let [displacement, Expr::Register(base, _)] = fields.as_slice() else {
            return None;
        };
        base.eq_ignore_ascii_case("a6").then_some((displacement, 2))
    }

    fn source_decoder(&self) -> Option<registry::registry::SourceDecoder> {
        Some(super::mot_source::decode)
    }

    fn syntax_aliases(&self) -> &'static [registry::registry::SyntaxAlias] {
        super::mot_helpers::VASM_SPEED
    }

    fn syntax_optimization_aliases(
        &self,
        name: &str,
    ) -> Option<&'static [registry::registry::SyntaxAlias]> {
        name.eq_ignore_ascii_case("vasm-speed")
            .then_some(super::mot_helpers::VASM_SPEED)
    }

    fn source_adapter(
        &self,
        syntax: types::source_map::SourceSyntax,
    ) -> Option<registry::registry::SourceAdapter> {
        match syntax {
            types::source_map::SourceSyntax::Mot => Some(registry::registry::SourceAdapter {
                select_instruction: Some(|mnemonic, operands, previous_size, ctx| {
                    M68KFamilyHandler::new().select_speed_instruction(
                        mnemonic,
                        operands,
                        previous_size,
                        ctx,
                    )
                }),
                pass_local_variables: &["__mot_section_open"],
                implicit_libraries: &[registry::registry::ImplicitLibrary {
                    library: COMPAT,
                    select: super::mot::implicit_statement,
                }],
                inline_libraries: &[COMPAT],
                editor_code: super::mot_source::editor_code,
                include_target: super::mot_source::include_target,
                scan: super::mot::scan,
                translator: super::mot_source::translator,
                validator: opcore::macro_processor::StatementValidator {
                    syntax,
                    check: super::mot::validate_statement,
                    project_preview: super::mot_source::project_preview,
                },
            }),
            _ => None,
        }
    }

    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn family_cpu_id(&self) -> Option<CpuType> {
        Some(crate::m68000::module::CPU_ID)
    }

    fn family_cpu_name(&self) -> Option<&'static str> {
        Some(FAMILY_CPU_NAME)
    }

    fn canonical_dialect(&self) -> &'static str {
        DIALECT_MOTOROLA68K
    }

    fn register_ids(&self) -> &'static [&'static str] {
        FAMILY_REGISTER_IDS
    }

    fn register_encodings(&self) -> Vec<package::RegisterEncodingDescriptor> {
        super::package_programs::register_encodings()
    }

    fn form_mnemonics(&self) -> Vec<String> {
        let mut forms = super::package_programs::instruction_form_mnemonics();
        forms.extend(crate::m68080::package_programs::shared_legacy_rejection_form_mnemonics());
        forms
    }

    fn value_programs(
        &self,
    ) -> Result<Vec<package::ValueProgramDescriptor>, package::OpcpuCodecError> {
        super::package_programs::value_programs()
    }

    fn semantic_programs(
        &self,
    ) -> Result<Vec<package::SemanticProgramDescriptor>, package::OpcpuCodecError> {
        super::package_programs::semantic_programs()
    }

    fn operand_source_forms(
        &self,
    ) -> Result<Vec<package::OperandSourceFormDescriptor>, package::OpcpuCodecError> {
        Ok([
            ("cas2", 0),
            ("cas2", 1),
            ("cas2", 2),
            ("divs", 1),
            ("divu", 1),
            ("divsl", 1),
            ("divul", 1),
        ]
        .into_iter()
        .map(|(mnemonic, operand)| package::OperandSourceFormDescriptor {
            owner: types::hierarchy::ScopedOwner::Family("motorola68000".into()),
            mnemonic: mnemonic.into(),
            qualifier: package::OperandSourceQualifier::Any,
            operand,
            form: package::OperandSourceForm::OuterSeparatedCall {
                separator: 5,
                callee: ".pair".into(),
            },
        })
        .collect())
    }
    fn operand_record_programs(
        &self,
    ) -> Result<Vec<package::OperandRecordProgramDescriptor>, package::OpcpuCodecError> {
        super::package_programs::operand_record_programs()
    }

    fn state_programs(
        &self,
    ) -> Result<Vec<package::StateProgramDescriptor>, package::OpcpuCodecError> {
        super::package_programs::state_programs()
    }

    fn instruction_programs(
        &self,
    ) -> Result<Vec<package::VmProgramDescriptor>, package::OpcpuCodecError> {
        let mut programs = super::package_programs::instruction_programs();
        programs.extend(
            crate::m68080::package_programs::shared_legacy_rejection_instruction_programs(),
        );
        Ok(programs)
    }

    fn mode_selectors(
        &self,
    ) -> Result<Vec<package::ModeSelectorDescriptor>, package::OpcpuCodecError> {
        let mut selectors = super::package_programs::mode_selectors();
        selectors.extend(crate::m68080::package_programs::shared_legacy_rejection_mode_selectors());
        Ok(selectors)
    }

    fn diagnostics(&self) -> Vec<package::DiagnosticDescriptor> {
        super::package_programs::diagnostics()
    }

    fn dialects(&self) -> Vec<Box<dyn DialectModule>> {
        vec![Box::new(CanonicalDialect)]
    }

    fn handler(&self) -> Box<dyn FamilyHandlerDyn> {
        Box::new(M68KFamilyHandler::new())
    }
}

#[derive(Clone)]
pub struct M68KFamilyOperands(pub Vec<FamilyOperand>);

impl FamilyOperandSet for M68KFamilyOperands {
    fn as_any(&self) -> &dyn Any {
        self
    }

    fn clone_box(&self) -> Box<dyn FamilyOperandSet> {
        Box::new(self.clone())
    }
}

#[derive(Clone)]
pub struct M68KOperands(pub Vec<Operand>);

impl OperandSet for M68KOperands {
    fn as_any(&self) -> &dyn Any {
        self
    }

    fn clone_box(&self) -> Box<dyn OperandSet> {
        Box::new(self.clone())
    }
}

struct CanonicalDialect;

impl DialectModule for CanonicalDialect {
    fn directive_aliases(&self) -> &'static [&'static str] {
        &["dc.b", "dc.w", "dc.l"]
    }

    fn dialect_id(&self) -> &'static str {
        DIALECT_MOTOROLA68K
    }

    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn selector_programs(
        &self,
    ) -> Result<Vec<package::SelectorProgramDescriptor>, package::OpcpuCodecError> {
        super::package_programs::selector_programs()
    }

    fn map_mnemonic(
        &self,
        mnemonic: &str,
        operands: &dyn FamilyOperandSet,
    ) -> Option<(String, Box<dyn FamilyOperandSet>)> {
        let m68k_operands = operands.as_any().downcast_ref::<M68KFamilyOperands>()?;
        Some((
            mnemonic.to_string(),
            Box::new(M68KFamilyOperands(m68k_operands.0.clone())),
        ))
    }
}

impl FamilyHandlerDyn for M68KFamilyHandler {
    fn family_id(&self) -> CpuFamily {
        FAMILY_ID
    }

    fn parse_operands(
        &self,
        mnemonic: &str,
        exprs: &[Expr],
    ) -> Result<Box<dyn FamilyOperandSet>, FamilyParseError> {
        <Self as FamilyHandler>::parse_operands(self, mnemonic, exprs)
            .map(|ops| Box::new(M68KFamilyOperands(ops)) as Box<dyn FamilyOperandSet>)
    }

    fn encode_instruction(
        &self,
        mnemonic: &str,
        operands: &dyn OperandSet,
        ctx: &dyn AssemblerContext,
    ) -> EncodeResult<Vec<u8>> {
        let m68k_operands = match operands.as_any().downcast_ref::<M68KOperands>() {
            Some(ops) => ops,
            None => return EncodeResult::error("expected Motorola 68000 operands"),
        };
        <Self as FamilyHandler>::encode_instruction(self, mnemonic, &m68k_operands.0, ctx)
    }

    fn is_register(&self, name: &str) -> bool {
        <Self as FamilyHandler>::is_register(self, name)
    }

    fn is_condition(&self, name: &str) -> bool {
        <Self as FamilyHandler>::is_condition(self, name)
    }
}

#[cfg(test)]
#[test]
fn preview_list_tracks_the_public_compatibility_statements() {
    use std::collections::BTreeSet;
    let names = COMPAT
        .source
        .lines()
        .filter_map(|line| {
            line.trim_start()
                .strip_prefix(".statement ")?
                .split_whitespace()
                .next()
        })
        .collect::<BTreeSet<_>>();
    assert_eq!(names, COMPAT.statements.iter().copied().collect());
}
