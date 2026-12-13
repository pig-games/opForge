// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright (C) 2026 Erik van der Tier

use super::*;

impl<'a> AsmLine<'a> {
    pub fn process_directive_ast(&mut self, mnemonic: &str, operands: &[Expr]) -> LineStatus {
        let upper = mnemonic.to_ascii_uppercase();
        let had_dot = upper.starts_with('.');
        let directive = upper.strip_prefix('.').unwrap_or(&upper);
        if !had_dot {
            match directive {
                "DC.B" => return self.store_arg_list_ast(operands, 1, "dc.b"),
                "DC.W" => return self.store_arg_list_ast(operands, 2, "dc.w"),
                "DC.L" => return self.store_arg_list_ast(operands, 4, "dc.l"),
                _ => return LineStatus::NothingDone,
            }
        }
        let layout_status = {
            let _layout_scope = self.pass_layout_scope();
            self.route_layout_directive_ast(directive, operands)
        };
        if let Some(status) = layout_status {
            return status;
        }
        if let Some(status) = self.route_metadata_directive_ast(directive, operands) {
            return status;
        }
        if let Some(status) = self.route_scope_directive_ast(directive, operands) {
            return status;
        }
        if let Some(status) = self.route_data_directive_ast(directive, operands) {
            return status;
        }
        match directive {
            "END" => LineStatus::Ok,
            "ERROR" => self.diagnostic_directive_ast(LineStatus::Error, operands),
            "WARNING" => self.diagnostic_directive_ast(LineStatus::Warning, operands),
            _ => match self.apply_cpu_runtime_directive(directive, operands) {
                Ok(true) => LineStatus::Ok,
                Ok(false) => LineStatus::NothingDone,
                Err(message) => {
                    self.failure(LineStatus::Error, AsmErrorKind::Directive, &message, None)
                }
            },
        }
    }

    fn diagnostic_directive_ast(&mut self, status: LineStatus, operands: &[Expr]) -> LineStatus {
        // Layout can visit a provisional branch before its condition resolves.
        if self.pass == 1 {
            return LineStatus::Ok;
        }
        let [Expr::String(message, span)] = operands else {
            return self.failure(
                LineStatus::Error,
                AsmErrorKind::Directive,
                if status == LineStatus::Warning {
                    ".warning requires one quoted message"
                } else {
                    ".error requires one quoted message"
                },
                None,
            );
        };
        let message = String::from_utf8_lossy(message);
        self.failure_at_span(status, AsmErrorKind::Directive, &message, None, *span)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use families::register_mos6502_family_stack;

    fn build_registry() -> ModuleRegistry {
        let mut registry = ModuleRegistry::new();
        register_mos6502_family_stack(&mut registry);
        registry
    }

    #[test]
    fn process_directive_ast_ignores_non_dot_mnemonics() {
        let mut symbols = SymbolTable::new();
        let registry = build_registry();
        let mut asm = AsmLine::with_cpu(&mut symbols, families::mos6502::module::CPU_ID, &registry);

        let status = asm.process_directive_ast("LDA", &[]);
        assert_eq!(status, LineStatus::NothingDone);
    }

    #[test]
    fn process_directive_ast_rejects_removed_dsection_directive() {
        let mut symbols = SymbolTable::new();
        let registry = build_registry();
        let mut asm = AsmLine::with_cpu(&mut symbols, families::mos6502::module::CPU_ID, &registry);

        let status = asm.process_directive_ast(".dsection", &[]);
        assert_eq!(status, LineStatus::Error);
        assert!(asm.error_message().contains(".dsection has been removed"));
    }
}
