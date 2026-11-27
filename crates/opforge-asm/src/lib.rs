// SPDX-License-Identifier: GPL-3.0-or-later

//! Assembler processing for libopforge.

#[cfg(test)]
mod data_layout_tests;
#[cfg(test)]
mod external_oracle;
#[cfg(test)]
mod fs_uae_smoke;
#[cfg(test)]
mod native_reference_parity;
#[cfg(test)]
mod normalization;
#[cfg(test)]
mod oracle;
#[cfg(test)]
mod prepared_source_experiment_tests;
#[cfg(test)]
mod tests;

mod active_sources;
mod output_prepare;
pub mod engine;
pub mod error;
pub mod expression;
pub mod line;
pub mod listing;
pub mod native_package_build;
pub mod native_runtime_package;
pub mod opasm;
pub mod operand;
pub mod output;
pub mod phase_profile;
mod prepared_line;
pub mod prepared_source_experiment;
pub mod preprocess;
mod repetition_driver;
pub mod runtime_config;
pub mod runtime_model;
pub mod state;
pub mod stored_module;

pub use line::repetition;

mod binary_resources;
