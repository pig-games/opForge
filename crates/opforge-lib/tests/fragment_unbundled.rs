// SPDX-License-Identifier: GPL-3.0-or-later
#![cfg(feature = "vm-runtime-opasm-unbundled")]

use libopforge::asm::{encode_fragment, FragmentMode, FragmentRequirement};

#[test]
fn missing_package_stops_before_instruction_selection() {
    for source in ["nop", "movem.l d0-d2,-(sp)", "unknown d0"] {
        let error = encode_fragment("68080", FragmentMode::Relaxable, source).unwrap_err();
        assert_eq!(error.requirement, FragmentRequirement::Internal);
        assert_eq!(error.diagnostic.code, "asm.fragment.internal");
        assert_eq!(
            error.diagnostic.message(),
            "instruction package unavailable"
        );
    }
}
