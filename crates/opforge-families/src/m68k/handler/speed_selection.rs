// SPDX-License-Identifier: GPL-3.0-or-later
//! Address-dependent choices requested explicitly by the compatibility adapter.
use super::*;

impl M68KFamilyHandler {
    pub(crate) fn select_speed_instruction(
        &self,
        mnemonic: &str,
        operands: &[Expr],
        previous_size: Option<usize>,
        ctx: &dyn AssemblerContext,
    ) -> Result<Option<(String, Vec<Expr>)>, String> {
        if let Some(selection) = super::super::mot_speed::select(mnemonic, operands, ctx)? {
            return Ok(Some(selection));
        }
        if let Some((base, suffix)) = mnemonic.rsplit_once('.') {
            if suffix.len() == 7
                && suffix
                    .get(..6)
                    .is_some_and(|s| s.eq_ignore_ascii_case("autopc"))
            {
                if ctx.cpu_state_flag(state::CPU_IS_68080_KEY).unwrap_or(0) == 0 {
                    return Err("automatic PC selection requires m68080".into());
                }
                let mut selected = operands.to_vec();
                let first = selected
                    .first_mut()
                    .ok_or("PC selection requires a source")?;
                ctx.request_layout_stabilization();
                *first = Self::pc_operand(first, ctx)?;
                return Ok(Some((format!("{base}.{}", &suffix[6..]), selected)));
            }
        }
        let short_only = mnemonic
            .rsplit_once('.')
            .is_some_and(|(_, suffix)| suffix.eq_ignore_ascii_case("AUTOSHORT"));
        if !short_only
            && !mnemonic
                .rsplit_once('.')
                .is_some_and(|(_, suffix)| suffix.eq_ignore_ascii_case("AUTO"))
        {
            return Ok(None);
        }
        let Some(parsed) = parse_mnemonic(mnemonic) else {
            return Ok(None);
        };
        if !matches!(
            parsed.kind,
            MnemonicKind::Bra | MnemonicKind::Bsr | MnemonicKind::Bcc(_) | MnemonicKind::Lea
        ) {
            return Ok(None);
        }
        if ctx.cpu_state_flag(state::CPU_IS_68080_KEY).unwrap_or(0) == 0 {
            return Err("automatic speed selection requires m68080".into());
        }
        if short_only && matches!(parsed.kind, MnemonicKind::Lea) {
            return Err("LEA does not support a short branch selector".into());
        }
        ctx.request_layout_stabilization();
        match parsed.kind {
            MnemonicKind::Lea => {
                let [expr, dst] = operands else {
                    return Err("LEA expects two operands".into());
                };
                let selected = Self::pc_operand(expr, ctx)?;
                Ok(Some(("LEA".into(), vec![selected, dst.clone()])))
            }
            _ => {
                let [expr] = operands else {
                    return Err("automatic branch expects one target expression".into());
                };
                let deferred = Self::expr_is_unresolved(expr, ctx)
                    || (ctx.should_defer_unstable_branch_target()
                        && expr_has_unstable_symbols(expr, ctx));
                let suffix = if deferred {
                    if short_only {
                        "S"
                    } else {
                        "L"
                    }
                } else {
                    let target = ctx.eval_expr(expr).map(Self::normalize_wrapped_i32)?;
                    let short = Self::speed_candidate_offset(expr, target, 2, previous_size, ctx);
                    // Short-only branches reserve two bytes. During layout the
                    // forward target still includes previous widths of earlier
                    // instructions. Validate the displacement in the emitting pass.
                    if short_only && ctx.should_defer_unstable_symbols() {
                        return Ok(Some((
                            format!("{}.S", parsed.display_name),
                            vec![Expr::Number(
                                (i64::from(ctx.current_address()) + 4).to_string(),
                                expr_span(expr),
                            )],
                        )));
                    }
                    if short & 1 != 0 {
                        return Err("m68080 branch displacement must be even".into());
                    }
                    if short != 0 && (-128..=126).contains(&short) {
                        "S"
                    } else if Self::encode_m68080_extended_short_displacement(short).is_some() {
                        "S+"
                    } else {
                        if short_only {
                            return Err("explicit short branch displacement out of range".into());
                        }
                        let word =
                            Self::speed_candidate_offset(expr, target, 4, previous_size, ctx);
                        if Self::encode_signed_word(word).is_some() {
                            "W"
                        } else if i32::try_from(Self::speed_candidate_offset(
                            expr,
                            target,
                            6,
                            previous_size,
                            ctx,
                        ))
                        .is_ok()
                        {
                            "L"
                        } else {
                            return Err("branch displacement out of 32-bit signed range".into());
                        }
                    }
                };
                let mut selected = expr.clone();
                if !deferred {
                    let target = ctx.eval_expr(expr).map(Self::normalize_wrapped_i32)?;
                    let size = match suffix {
                        "S" | "S+" => 2,
                        "W" => 4,
                        _ => 6,
                    };
                    let projected =
                        Self::speed_candidate_offset(expr, target, size, previous_size, ctx);
                    let delta = projected - (target - (i64::from(ctx.current_address()) + 2));
                    if delta != 0 {
                        selected = Expr::Binary {
                            op: BinaryOp::Add,
                            left: Box::new(expr.clone()),
                            right: Box::new(Expr::Number(delta.to_string(), expr_span(expr))),
                            span: expr_span(expr),
                        };
                    }
                }
                Ok(Some((
                    format!("{}.{suffix}", parsed.display_name),
                    vec![selected],
                )))
            }
        }
    }

    fn pc_operand(expr: &Expr, ctx: &dyn AssemblerContext) -> Result<Expr, String> {
        // Explicit address sizes and non-absolute EAs stay as written.
        let sized = matches!(expr, Expr::Identifier(name, _) if name.rsplit_once('.').is_some_and(|(_, suffix)| suffix.eq_ignore_ascii_case("l") || suffix.eq_ignore_ascii_case("w")));
        let address = matches!(expr, Expr::Identifier(_, _))
            || matches!(expr, Expr::Binary { op: BinaryOp::Add, left, right, .. }
                        if matches!(left.as_ref(), Expr::Identifier(_, _)) && matches!(right.as_ref(), Expr::Number(_, _)));
        if address
            && ctx.expression_is_absolute_constant(expr)
            && !Self::expr_is_unresolved(expr, ctx)
        {
            let value = ctx.eval_expr(expr).map(Self::normalize_wrapped_i32)?;
            if let Ok(word) = i16::try_from(value) {
                let span = expr_span(expr);
                return Ok(Expr::Member {
                    base: Box::new(Expr::Number((word as u16).to_string(), span)),
                    field: "W".into(),
                    span,
                });
            }
        }
        let selected = if address
            && !sized
            && !Self::expr_is_unresolved(expr, ctx)
            && !ctx.expression_is_absolute_constant(expr)
            && ctx.expression_supports_position_projection(expr)
        {
            let target = ctx.eval_expr(expr).map(Self::normalize_wrapped_i32)?;
            // Match vasm's current-layout LEA decision at the 16-bit boundary.
            let offset = target - (i64::from(ctx.current_address()) + 2);
            if Self::encode_signed_word(offset).is_some() {
                let span = expr_span(expr);
                Expr::Indirect(
                    Box::new(Expr::Tuple(
                        vec![
                            Expr::Number(offset.to_string(), span),
                            Expr::Register("PC".into(), span),
                        ],
                        span,
                    )),
                    span,
                )
            } else {
                expr.clone()
            }
        } else {
            expr.clone()
        };
        Ok(selected)
    }

    fn speed_candidate_offset(
        expr: &Expr,
        target: i64,
        size: usize,
        previous_size: Option<usize>,
        ctx: &dyn AssemblerContext,
    ) -> i64 {
        let offset = target - (i64::from(ctx.current_address()) + 2);
        // A plain forward label moves with this instruction's own width.
        // Constants and compound expressions do not imply this relationship.
        if matches!(expr, Expr::Identifier(_, _))
            && !ctx.expression_is_absolute_constant(expr)
            && target > i64::from(ctx.current_address())
        {
            // Project the previous target from its own layout during sizing.
            // Emission must use the live address even for a forward operand.
            let origin = if expr_has_unstable_symbols(expr, ctx)
                && ctx.expression_supports_position_projection(expr)
            {
                ctx.previous_instruction_address()
                    .filter(|pc| target > i64::from(*pc))
                    .unwrap_or_else(|| ctx.current_address())
            } else {
                ctx.current_address()
            };
            target - (i64::from(origin) + 2) + size as i64 - previous_size.unwrap_or(size) as i64
        } else {
            offset
        }
    }
}
