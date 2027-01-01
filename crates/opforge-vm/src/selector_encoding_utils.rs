// SPDX-License-Identifier: GPL-3.0-or-later

//! Shared selector-encoding utility helpers used by runtime bridge adapters.

use opcore::parser::Expr;
use package::{
    MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX, MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX,
};

/// Numeric projection of a package register index after register-class checks.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct RegisterIndexTransform {
    pub(crate) shift: u8,
    pub(crate) mask: u16,
}

impl RegisterIndexTransform {
    pub(crate) const IDENTITY: Self = Self {
        shift: 0,
        mask: u16::MAX,
    };
}

type RegisterOperand = (usize, u16);

pub(crate) fn parse_register_index(
    spec: &str,
    source: &str,
) -> Result<(RegisterOperand, RegisterIndexTransform), String> {
    let Some((index, class_spec)) = spec.split_once(".class") else {
        return Err(format!(
            "semantic register source '{source}' requires an expected class"
        ));
    };
    let index = index.parse::<usize>().map_err(|_| {
        format!("semantic inputs operand plan has invalid register source '{source}'")
    })?;
    let (class, projection) = parse_register_index_projection(class_spec, source)?;
    Ok(((index, class), projection))
}

/// A register index whose resolved identity may belong to either of two
/// package-declared classes. The classes are alternatives, not an XOR pair.
pub(crate) fn parse_register_class_choice(
    spec: &str,
    source: &str,
) -> Result<(usize, u16, u16, RegisterIndexTransform), String> {
    let bad = || format!("semantic register-class choice source '{source}' has invalid classes");
    let (index, classes) = spec.split_once(".classes").ok_or_else(bad)?;
    let (first, second) = classes.split_once('+').ok_or_else(bad)?;
    let index = index.parse::<usize>().map_err(|_| bad())?;
    let first = first.parse::<u16>().map_err(|_| bad())?;
    let (second, transform) = parse_register_index_projection(second, source)?;
    if first == second || first == u16::MAX || second == u16::MAX {
        return Err(bad());
    }
    Ok((index, first, second, transform))
}

pub(crate) fn parse_register_index_xor(
    spec: &str,
    source: &str,
) -> Result<(RegisterOperand, RegisterOperand, RegisterIndexTransform), String> {
    let Some((left_spec, right_spec)) = spec.split_once(".with") else {
        return Err(format!(
            "semantic register-index XOR source '{source}' requires two registers"
        ));
    };
    let Some((left_index, left_class)) = left_spec.split_once(".class") else {
        return Err(format!(
            "semantic register-index XOR source '{source}' requires a left class"
        ));
    };
    let Some((right_index, right_class_spec)) = right_spec.split_once(".class") else {
        return Err(format!(
            "semantic register-index XOR source '{source}' requires a right class"
        ));
    };
    let left_index = left_index.parse::<usize>().map_err(|_| {
        format!("semantic register-index XOR source '{source}' has an invalid left operand")
    })?;
    let right_index = right_index.parse::<usize>().map_err(|_| {
        format!("semantic register-index XOR source '{source}' has an invalid right operand")
    })?;
    let left_class = left_class.parse::<u16>().map_err(|_| {
        format!("semantic register-index XOR source '{source}' has an invalid left class")
    })?;
    let (right_class, projection) = parse_register_index_projection(right_class_spec, source)?;
    Ok((
        (left_index, left_class),
        (right_index, right_class),
        projection,
    ))
}

pub(crate) fn parse_register_index_projection(
    class_spec: &str,
    source: &str,
) -> Result<(u16, RegisterIndexTransform), String> {
    let (class, shift, mask) = if let Some((class, shift_spec)) =
        class_spec.split_once(MODE_SELECTOR_PLAN_REGISTER_INDEX_SHIFT_SUFFIX)
    {
        let (shift, mask) = shift_spec
            .split_once(MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX)
            .map_or((shift_spec, None), |(shift, mask)| (shift, Some(mask)));
        let shift = shift.parse::<u8>().map_err(|_| {
            format!("semantic register source '{source}' has an invalid right shift")
        })?;
        if shift >= 16 {
            return Err(format!(
                "semantic register source '{source}' right shift exceeds register index width"
            ));
        }
        (class, shift, mask)
    } else if let Some((class, mask)) =
        class_spec.split_once(MODE_SELECTOR_PLAN_REGISTER_INDEX_MASK_SUFFIX)
    {
        (class, 0, Some(mask))
    } else {
        (class_spec, 0, None)
    };
    let mask = match mask {
        Some(mask) => mask.parse::<u16>().map_err(|_| {
            format!("semantic register source '{source}' has an invalid index mask")
        })?,
        None => u16::MAX,
    };
    let class = class.parse::<u16>().map_err(|_| {
        format!("semantic inputs operand plan has invalid register class '{source}'")
    })?;
    Ok((class, RegisterIndexTransform { shift, mask }))
}

pub(crate) fn project_register_index(index: u16, projection: RegisterIndexTransform) -> u16 {
    (index >> projection.shift) & projection.mask
}

pub fn encode_le_bytes(value: u32, byte_count: usize) -> Vec<u8> {
    let mut bytes = Vec::with_capacity(byte_count);
    let mut remaining = value;
    for _ in 0..byte_count {
        bytes.push((remaining & 0xFF) as u8);
        remaining >>= 8;
    }
    bytes
}

pub fn encode_fixed_width_value(
    value: i64,
    byte_count: usize,
    max_value: i64,
    error_message: &str,
) -> Result<Vec<u8>, String> {
    if !(0..=max_value).contains(&value) {
        return Err(error_message.to_string());
    }
    Ok(encode_le_bytes(value as u32, byte_count))
}

pub fn encode_relative_offset(
    offset: i64,
    min_offset: i64,
    max_offset: i64,
    byte_count: usize,
    error_label: &str,
    pass: u8,
) -> Result<Vec<u8>, String> {
    if !(min_offset..=max_offset).contains(&offset) {
        if pass > 1 {
            return Err(format!("{}: offset {}", error_label, offset));
        }
        return Ok(vec![0; byte_count]);
    }
    let mut bytes = Vec::with_capacity(byte_count);
    let mut remaining = offset as i32 as u32;
    for _ in 0..byte_count {
        bytes.push((remaining & 0xFF) as u8);
        remaining >>= 8;
    }
    Ok(bytes)
}

pub fn mode_key_operand_size(mode_key_lower: &str) -> Option<u8> {
    match mode_key_lower {
        "implied" | "accumulator" => Some(0),
        "semantic" => Some(u8::MAX),
        "immediate"
        | "zeropage"
        | "zeropagex"
        | "zeropagey"
        | "indexedindirectx"
        | "indirectindexedy"
        | "relative"
        | "zeropageindirect"
        | "stackrelative"
        | "stackrelativeindirectindexedy"
        | "directpageindirectlongy"
        | "directpageindirectlong"
        | "indirectindexedz"
        | "directpageindirectlongz" => Some(1),
        "absolute"
        | "absolutex"
        | "absolutey"
        | "indirect"
        | "absoluteindexedindirect"
        | "relativelong"
        | "indirectlong"
        | "blockmove" => Some(2),
        "absolutelong" | "absolutelongx" => Some(3),
        _ => None,
    }
}

pub fn expr_has_symbol_references(expr: &Expr) -> bool {
    match expr {
        Expr::Identifier(_, _) | Expr::Register(_, _) => true,
        Expr::Indirect(inner, _) | Expr::Immediate(inner, _) | Expr::IndirectLong(inner, _) => {
            expr_has_symbol_references(inner)
        }
        Expr::List(items, _) => items.iter().any(expr_has_symbol_references),
        Expr::Index { base, index, .. } => {
            expr_has_symbol_references(base) || expr_has_symbol_references(index)
        }
        Expr::Member { base, .. } => expr_has_symbol_references(base),
        Expr::StructLiteral { fields, .. } => fields
            .iter()
            .any(|(_, value)| expr_has_symbol_references(value)),
        Expr::Call { args, .. } => args.iter().any(expr_has_symbol_references),
        Expr::Placeholder(_) => false,
        Expr::Tuple(items, _) => items.iter().any(expr_has_symbol_references),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
            ..
        } => {
            expr_has_symbol_references(cond)
                || expr_has_symbol_references(then_expr)
                || expr_has_symbol_references(else_expr)
        }
        Expr::Unary { expr, .. } => expr_has_symbol_references(expr),
        Expr::Binary { left, right, .. } => {
            expr_has_symbol_references(left) || expr_has_symbol_references(right)
        }
        Expr::Range {
            start, end, step, ..
        } => {
            expr_has_symbol_references(start)
                || expr_has_symbol_references(end)
                || step
                    .as_ref()
                    .is_some_and(|step_expr| expr_has_symbol_references(step_expr))
        }
        Expr::Number(_, _) | Expr::Dollar(_) | Expr::String(_, _) | Expr::Error(_, _) => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use opcore::tokenizer::Span;

    #[test]
    fn expr_symbol_reference_detection_finds_identifiers() {
        let expr = Expr::Identifier("symbol_name".to_string(), Span::default());
        assert!(expr_has_symbol_references(&expr));
    }

    #[test]
    fn expr_symbol_reference_detection_ignores_literal_only_tree() {
        let expr = Expr::Binary {
            op: opcore::parser::BinaryOp::Add,
            left: Box::new(Expr::Number("1".to_string(), Span::default())),
            right: Box::new(Expr::Number("2".to_string(), Span::default())),
            span: Span::default(),
        };
        assert!(!expr_has_symbol_references(&expr));
    }

    #[test]
    fn encode_fixed_width_value_rejects_out_of_range() {
        let err = encode_fixed_width_value(0x1_0000, 2, 0xFFFF, "bad").expect_err("range error");
        assert_eq!(err, "bad");
    }

    #[test]
    fn encode_relative_offset_uses_zero_placeholder_on_pass1_overflow() {
        let bytes =
            encode_relative_offset(300, -128, 127, 1, "range", 1).expect("placeholder bytes");
        assert_eq!(bytes, vec![0]);
    }

    #[test]
    fn mode_key_operand_size_matches_known_values() {
        assert_eq!(mode_key_operand_size("implied"), Some(0));
        assert_eq!(mode_key_operand_size("relative"), Some(1));
        assert_eq!(mode_key_operand_size("absolute"), Some(2));
        assert_eq!(mode_key_operand_size("absolutelong"), Some(3));
        assert_eq!(mode_key_operand_size("unknown"), None);
    }
}

#[cfg(test)]
mod register_index_tests {
    use super::{
        parse_register_index, parse_register_index_projection, parse_register_index_xor,
        project_register_index,
    };

    #[test]
    fn unary_and_pair_register_indices_use_unsigned_projection() {
        let (operand, transform) = parse_register_index("0.class4.shr4.and15", "unary").unwrap();
        assert_eq!(operand, (0, 4));
        assert_eq!(project_register_index(0xfff0, transform), 15);

        let (left, right, transform) =
            parse_register_index_xor("1.class2.with2.class4.shr3.and7", "pair").unwrap();
        assert_eq!((left, right), ((1, 2), (2, 4)));
        assert_eq!(project_register_index(0x0033 ^ 0x0003, transform), 6);
    }

    #[test]
    fn register_index_transform_rejects_out_of_range_values() {
        assert!(
            parse_register_index_projection("4.shr16", "reg0.class4.shr16")
                .unwrap_err()
                .contains("right shift exceeds register index width")
        );
        assert!(
            parse_register_index_projection("4.and65536", "reg0.class4.and65536")
                .unwrap_err()
                .contains("invalid index mask")
        );
    }
}
