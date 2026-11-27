// SPDX-License-Identifier: GPL-3.0-or-later

//! VM runtime and bridge interfaces for libopforge.
//!
//! The long-term target is a single `vm` crate with explicit internal
//! partitioning:
//!
//! - [`vm_core`]: shared VM substrate used by both processor domains
//! - [`vm_opcore`]: `.opcore` VM helpers
//! - [`vm_opasm`]: `.opasm` VM helpers
//!
//! Existing top-level modules remain available during migration, but new code
//! should prefer these partition surfaces when choosing ownership.

pub mod binary_source_package;
pub mod branch_vm;
pub mod builder;
pub mod bytecode;
pub mod encoding_vm;
pub mod execution_model;
pub mod expr_vm_compat;
pub(crate) mod exvm_runtime;
pub mod fixup_vm;
pub mod hierarchy;
pub mod intel8080_vm;
mod input_hunk;
mod link_hunk;
pub mod listing;
#[cfg(test)]
mod macro_descriptor_token_tests;
pub mod macro_descriptor_vm;
pub mod macro_fragment_vm;
pub mod name_observation;
pub mod native6502;
pub mod native6502_abi;
pub mod native_prvm;
pub mod operand_record_vm;
pub mod operand_surface_vm;
pub mod output_artifacts;
pub(crate) mod output_components;
pub(crate) mod output_hunk;
mod output_hunk_library;
pub mod output_model;
pub mod packed_branch_vm;
pub mod packed_data_vm;
pub mod packed_declaration_vm;
pub mod packed_file_vm;
pub mod packed_loop_vm;
pub mod packed_metadata_vm;
pub mod packed_source_layout;
pub mod packed_statement_vm;
pub mod packed_text_vm;
pub mod portable_contract;
pub mod prepared_encoding;
pub mod rewrite;
pub mod rollout;
pub mod runtime_bootstrap;
pub mod runtime_bridge;
pub mod runtime_contract_types;
pub mod runtime_diagnostics;
pub mod runtime_error;
pub mod runtime_model_core;
pub mod runtime_model_types;
pub mod runtime_parse_utils;
pub mod runtime_portable_types;
#[cfg(test)]
mod runtime_tests;
pub mod selector_encoding_utils;
pub mod selector_vm;
pub mod state_vm;
pub mod statement_invocation;
pub mod statement_invocation_source;
pub mod structured_encoding_vm;
pub mod target_bootstrap_vm;
mod tokenizer_composite;
pub mod tokenizer_runtime_utils;
pub mod value_vm;
pub mod vm_core;
pub mod vm_opasm;
pub(crate) mod vm_opasm_parse;
pub mod vm_opcore;
