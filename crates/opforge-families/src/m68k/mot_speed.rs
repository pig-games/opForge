// SPDX-License-Identifier: GPL-3.0-or-later
//! Resolved-value speed choices kept inside the opt-in Motorola adapter.
use super::mot_operands::register;
use opcore::{expression::expr_span, parser::Expr};
use registry::family::{expr_has_unstable_symbols, AssemblerContext};

pub(super) fn translate(op: &str, operands: &super::mot_operands::Operands<'_>) -> Option<String> {
    let args = operands.text;
    let op = types::hierarchy::lowercase_key(op);
    if matches!(op.as_ref(), "jsr" | "jmp") && super::mot_structure::ident(args.trim()) {
        return Some(format!("{op}.MOTSPEED {args}"));
    }
    let [source, dest] = operands.fields.as_slice() else {
        return None;
    };
    if !source.starts_with('#') || source.contains(['\'', '"']) {
        return None;
    }
    let root = match op.as_ref() {
        "move.l" if register(dest, b'd') => "MOVE",
        "add.l" | "adda.l" | "add.w" | "adda.w" if address_register(dest) => "ADDA",
        "sub.l" | "suba.l" | "sub.w" | "suba.w" if address_register(dest) => "SUBA",
        _ => return None,
    };
    let suffix = if op.ends_with(".w") {
        "MOTSPEEDW"
    } else {
        "MOTSPEED"
    };
    Some(format!("{root}.{suffix} {args}"))
}

fn address_register(name: &str) -> bool {
    register(name, b'a') || name.trim().eq_ignore_ascii_case("sp")
}
fn register_name(expr: &Expr) -> Option<&str> {
    match expr {
        Expr::Identifier(name, _) | Expr::Register(name, _) => Some(name),
        _ => None,
    }
}
fn deferred(expr: &Expr, ctx: &dyn AssemblerContext) -> bool {
    expr_has_unstable_symbols(expr, ctx)
        && (ctx.pass() == 1 || ctx.should_defer_unstable_branch_target())
}
fn numeric(value: i64, like: &Expr) -> Expr {
    Expr::Number(value.to_string(), expr_span(like))
}

pub(super) fn select(
    mnemonic: &str,
    operands: &[Expr],
    ctx: &dyn AssemblerContext,
) -> Result<Option<(String, Vec<Expr>)>, String> {
    let Some((root, suffix)) = mnemonic.rsplit_once('.') else {
        return Ok(None);
    };
    let word = suffix.eq_ignore_ascii_case("MOTSPEEDW");
    if !word && !suffix.eq_ignore_ascii_case("MOTSPEED") {
        return Ok(None);
    }
    let root = root.to_ascii_uppercase();
    if !matches!(root.as_str(), "MOVE" | "ADDA" | "SUBA" | "JSR" | "JMP") {
        return Ok(None);
    }
    if ctx
        .cpu_state_flag(super::state::CPU_IS_68080_KEY)
        .unwrap_or(0)
        == 0
    {
        return Err("resolved speed selection requires m68080".into());
    }
    if word && !matches!(root.as_str(), "ADDA" | "SUBA") {
        return Err("word speed selection requires address arithmetic".into());
    }
    ctx.request_layout_stabilization();
    if matches!(root.as_str(), "JSR" | "JMP") {
        let [target] = operands else {
            return Err(format!("{root} expects one target"));
        };
        let ordinary = (root.clone(), operands.to_vec());
        // The first pass's position-projection API is permissive while section
        // ownership is still being published. Wait for the sizing retries.
        if ctx.pass() == 1
            || !matches!(target, Expr::Identifier(_, _))
            || deferred(target, ctx)
            || ctx.expression_is_absolute_constant(target)
            || !ctx.expression_supports_position_projection(target)
        {
            return Ok(Some(ordinary));
        }
        // A relocation proves section membership. Flat low-address JSR/JMP
        // use absolute-short forms in vasm and retain the ordinary route.
        if ctx.absolute_relocation(target)?.is_none() {
            return Ok(Some(ordinary));
        }
        let offset = ctx.eval_expr(target)? - (i64::from(ctx.current_address()) + 2);
        if (-32768..=32767).contains(&offset) && offset & 1 == 0 {
            // vasm selects these jumps against the current layout and uses
            // ordinary short or word branches, without Apollo extended short.
            let branch = if root == "JSR" { "BSR" } else { "BRA" };
            // Near a following label, zero is the word escape value. Reuse
            // the existing width-aware choice to avoid short/word oscillation.
            if (0..=4).contains(&offset) {
                return Ok(Some((format!("{branch}.AUTO"), operands.to_vec())));
            }
            let size = if offset != 0 && (-128..=126).contains(&offset) {
                "S"
            } else {
                "W"
            };
            return Ok(Some((format!("{branch}.{size}"), operands.to_vec())));
        }
        return Ok(Some(ordinary));
    }
    let [source, dest] = operands else {
        return Err(format!("{root} speed choice expects two operands"));
    };
    let Expr::Immediate(expr, _) = source else {
        return Err(format!("{root} speed choice expects an immediate"));
    };
    let Some(dst) = register_name(dest) else {
        return Err(format!(
            "{root} speed choice expects a register destination"
        ));
    };
    if root == "MOVE" && !register(dst, b'd') || root != "MOVE" && !address_register(dst) {
        return Err(format!("invalid {root} speed choice destination"));
    }
    let size = if word { "W" } else { "L" };
    let ordinary = (format!("{root}.{size}"), operands.to_vec());
    if deferred(expr, ctx) || !ctx.expression_is_absolute_constant(expr) {
        return Ok(Some(ordinary));
    }
    let raw = ctx.eval_expr(expr)?;
    // Word arithmetic sign-extends at execution. Do not copy vasm's unsafe
    // SUBA.W #$8000 -> LEA -32768 rewrite for an unsigned source spelling.
    if word && !(-32768..=32767).contains(&raw) {
        return Ok(Some(ordinary));
    }
    let value = super::M68KFamilyHandler::normalize_wrapped_i32(raw);
    if root == "MOVE" {
        if (-128..=127).contains(&value) {
            return Ok(Some((
                "MOVEQ".into(),
                vec![
                    Expr::Immediate(Box::new(numeric(value, expr)), expr_span(source)),
                    dest.clone(),
                ],
            )));
        }
        return Ok(Some(ordinary));
    }
    let quick = if (1..=8).contains(&value) {
        Some((if root == "ADDA" { "ADDQ.L" } else { "SUBQ.L" }, value))
    } else if root == "ADDA" && (-8..=-1).contains(&value) {
        Some(("SUBQ.L", -value))
    } else {
        None
    };
    if let Some((op, value)) = quick {
        return Ok(Some((
            if word {
                op.replace(".L", ".W")
            } else {
                op.into()
            },
            vec![
                Expr::Immediate(Box::new(numeric(value, expr)), expr_span(source)),
                dest.clone(),
            ],
        )));
    }
    let displacement = if root == "SUBA" {
        value.checked_neg()
    } else {
        Some(value)
    };
    if let Some(value) = displacement.filter(|v| *v != 0 && (-32768..=32767).contains(v)) {
        let span = expr_span(source);
        return Ok(Some((
            "LEA".into(),
            vec![
                Expr::Indirect(
                    Box::new(Expr::Tuple(
                        vec![
                            numeric(value, expr),
                            Expr::Register(dst.into(), expr_span(dest)),
                        ],
                        span,
                    )),
                    span,
                ),
                dest.clone(),
            ],
        )));
    }
    Ok(Some(ordinary))
}
