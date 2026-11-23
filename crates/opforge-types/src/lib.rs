// SPDX-License-Identifier: GPL-3.0-or-later

//! Shared foundational types for libopforge.

pub mod artifacts;
pub mod asm_value;
pub mod assembler;
pub mod diagnostics;
pub mod hierarchy;
pub mod image;
pub mod line_ast;
pub mod lockstep;
pub mod operand_surface;
pub mod packed_statement;
pub mod path_display;
pub mod processing;
pub mod source_map;
pub mod statement_invocation;
pub mod symbol;
pub mod symbol_stability;
pub mod target_callbacks;
pub mod text_encoding;

pub mod vm_work;

pub mod binary_resource;
