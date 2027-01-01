use super::*;
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum OperandSourceQualifier {
    Any,
    Absent,
    Exact(String),
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum OperandSourceForm {
    OuterSeparatedCall { separator: u8, callee: String },
    PostfixDirectionCall { callee: String },
}
impl OperandSourceForm {
    pub(crate) fn separator_and_callee(&self) -> (u8, &str) {
        match self {
            Self::OuterSeparatedCall { separator, callee } => (*separator, callee),
            Self::PostfixDirectionCall { callee } => {
                (types::operand_surface::POSTFIX_DIRECTION, callee)
            }
        }
    }
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OperandSourceFormDescriptor {
    pub owner: ScopedOwner,
    pub mnemonic: String,
    pub qualifier: OperandSourceQualifier,
    pub operand: u8,
    pub form: OperandSourceForm,
}
pub fn canonicalize_operand_source_forms(rows: &mut [OperandSourceFormDescriptor]) {
    for row in rows.iter_mut() {
        row.mnemonic.make_ascii_lowercase();
        if let OperandSourceQualifier::Exact(q) = &mut row.qualifier {
            q.make_ascii_lowercase();
        }
        let callee = match &mut row.form {
            OperandSourceForm::OuterSeparatedCall { callee, .. }
            | OperandSourceForm::PostfixDirectionCall { callee } => callee,
        };
        callee.make_ascii_lowercase();
    }
    rows.sort_by(|a, b| {
        a.owner
            .key_parts_lowercase()
            .cmp(&b.owner.key_parts_lowercase())
            .then(a.mnemonic.cmp(&b.mnemonic))
            .then(a.operand.cmp(&b.operand))
            .then(a.qualifier.cmp(&b.qualifier))
    });
}
pub fn validate_operand_source_forms(
    rows: &[OperandSourceFormDescriptor],
) -> Result<(), OpcpuCodecError> {
    let invalid = |detail: &str| OpcpuCodecError::InvalidChunkFormat {
        chunk: "OSFM".into(),
        detail: detail.into(),
    };
    for (i, row) in rows.iter().enumerate() {
        let (separator, callee) = row.form.separator_and_callee();
        if row.mnemonic.is_empty()
            || row.operand > 2
            || matches!(&row.form, OperandSourceForm::OuterSeparatedCall { .. })
                && separator != types::operand_surface::COLON
            || callee.trim_start_matches('.').is_empty()
            || matches!(&row.qualifier,OperandSourceQualifier::Exact(q) if q.is_empty())
        {
            return Err(invalid("invalid operand source form"));
        }
        if rows[..i].iter().any(|p| {
            p.owner.eq_ignore_ascii_case(&row.owner)
                && p.mnemonic.eq_ignore_ascii_case(&row.mnemonic)
                && p.operand == row.operand
                && match (&p.qualifier, &row.qualifier) {
                    (OperandSourceQualifier::Any, _) | (_, OperandSourceQualifier::Any) => true,
                    (OperandSourceQualifier::Absent, OperandSourceQualifier::Absent) => true,
                    (OperandSourceQualifier::Exact(a), OperandSourceQualifier::Exact(b)) => {
                        a.eq_ignore_ascii_case(b)
                    }
                    _ => false,
                }
        }) {
            return Err(invalid(
                "overlapping operand source selectors in owner scope",
            ));
        }
    }
    Ok(())
}

/// Lower one active owner selection through caller-supplied numeric dictionaries.
/// Qualifier IDs are zero-based; the wire reserves zero for an absent qualifier.
/// Both host routes and seeded native packages use this single lowering.
pub fn lower_operand_source_forms<'a>(
    rows: impl IntoIterator<Item = &'a OperandSourceFormDescriptor>,
    mut name_id: impl FnMut(&str) -> Result<u16, String>,
    mut qualifier_id: impl FnMut(&str) -> Result<u8, String>,
) -> Result<Vec<u8>, String> {
    use types::operand_surface::{self as wire, NumericOperandSourceForm};
    let mut rows = rows.into_iter().cloned().collect::<Vec<_>>();
    canonicalize_operand_source_forms(&mut rows);
    validate_operand_source_forms(&rows).map_err(|e| e.to_string())?;
    let mut numeric = Vec::new();
    for row in &rows {
        let (qualifier, any) = match &row.qualifier {
            OperandSourceQualifier::Any => (0, wire::ANY_QUALIFIER),
            OperandSourceQualifier::Absent => (0, 0),
            OperandSourceQualifier::Exact(q) => (
                qualifier_id(q)?
                    .checked_add(1)
                    .ok_or("operand source qualifier exceeds native encoding")?,
                0,
            ),
        };
        let (separator, callee) = row.form.separator_and_callee();
        let dotted = callee.starts_with('.');
        numeric.push(NumericOperandSourceForm {
            mnemonic: name_id(&row.mnemonic)?,
            qualifier,
            operand: row.operand,
            callee: name_id(callee.strip_prefix('.').unwrap_or(callee))?,
            separator,
            flags: any | if dotted { wire::DOTTED_CALLEE } else { 0 },
        });
    }
    wire::encode_plan(&numeric).map_err(|e| e.to_string())
}
