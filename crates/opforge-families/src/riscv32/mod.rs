// SPDX-License-Identifier: GPL-3.0-or-later

//! RISC-V 32-bit family implementation.

mod handler;
pub mod module;
pub mod operand;
mod package_programs;
pub mod table;

#[cfg(test)]
mod tests;
