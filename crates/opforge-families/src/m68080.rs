// SPDX-License-Identifier: GPL-3.0-or-later

//! Motorola 68080 CPU implementation.

pub mod module;
pub mod package_programs;

mod handler;

pub use handler::M68080CpuHandler;

// Current MOVE2 extension word: fixed selector bit 10.
const MOVE2_EXTENSION_OPCODE: u16 = 0x0400;
const MOVE2_STORE_BIT: u16 = 1 << 11;
const MOVEH_EXTENSION_OPCODE: u16 = 0x0013;

// AMMX 69/70. EA mode 110, then WIDTH/pixel and independent Y/X nibbles.
const TEXTURE_OPCODE_WORD: u16 = 0xfe30;
const TEXTURE_LOAD_OPCODE: u16 = 0x003e;
const TEXTURE_STORE_OPCODE: u16 = 0x003f;

// Current 128-bit vector register file (separate from scalar and FPU registers).
pub(crate) const CURRENT_VECTOR_CLASS: u16 = 9;
pub(crate) const CURRENT_FP_CLASS: u16 = 2;
// Do not alias the family control-register classes USP=4 and SR=5.
pub(crate) const CURRENT_ADDRESS_BANK_CLASS: u16 = 11;
pub(crate) const CURRENT_DATA_BANK_CLASS: u16 = 12;
pub(crate) fn extended_address_index(name: &str) -> Option<u8> {
    let index = name
        .to_ascii_uppercase()
        .strip_prefix('A')?
        .parse::<u8>()
        .ok()?;
    (8..16).contains(&index).then_some(index)
}
pub(crate) fn extended_fp_index(name: &str) -> Option<u8> {
    let index = name
        .to_ascii_uppercase()
        .strip_prefix("FP")?
        .parse::<u8>()
        .ok()?;
    (8..32).contains(&index).then_some(index)
}
pub(crate) fn extended_data_index(name: &str) -> Option<u8> {
    let index = name
        .to_ascii_uppercase()
        .strip_prefix('D')?
        .parse::<u8>()
        .ok()?;
    (8..32).contains(&index).then_some(index)
}
/// The extended scalar register bank shares E0–E23's historical identity.
pub(crate) fn extended_scalar_bank(name: &str) -> Option<(u16, u16)> {
    let index = if let Some(index) = extended_data_index(name) {
        index
    } else {
        let index = name
            .to_ascii_uppercase()
            .strip_prefix('E')?
            .parse::<u8>()
            .ok()?;
        if index > 23 {
            return None;
        }
        index + 8
    };
    Some((u16::from(index / 8), u16::from(index % 8)))
}
#[derive(Clone, Copy)]
enum MultipleFile {
    Data,
    Address,
    Vector,
}

// Mnemonic, extension opcode, starting register file, store direction.
const CURRENT_MULTIPLE_OPCODES: &[(&str, u16, MultipleFile, bool)] = &[
    ("DATASTM", 0, MultipleFile::Data, true),
    ("DATALDM", 2, MultipleFile::Data, false),
    ("ADDRSTM", 0x80, MultipleFile::Address, true),
    ("ADDRLDM", 0x82, MultipleFile::Address, false),
    ("VLOADM", 3, MultipleFile::Vector, false),
    ("VSTOREM", 5, MultipleFile::Vector, true),
];
pub(crate) const CURRENT_VECTOR_THREE_OPCODES: &[(&str, u16)] = &[
    ("VAND", 0x08),
    ("VOR", 0x09),
    ("VEOR", 0x0a),
    ("VANDN", 0x0b),
    ("VNOR", 0x0c),
    ("VADD.B", 0x10),
    ("VADD.W", 0x11),
    ("VSUB.B", 0x12),
    ("VSUB.W", 0x13),
    ("VADDUS.B", 0x14),
    ("VADDUS.W", 0x15),
    ("VSUBUS.B", 0x16),
    ("VSUBUS.W", 0x17),
    ("VMUL88", 0x18),
    ("VMULA", 0x19),
    ("VMULHW", 0x1a),
    ("VMULLW", 0x1b),
    ("BSEL", 0x0d),
    ("C2P", 0x0e),
    ("P2C", 0x0f),
    ("UNPACKPIX", 0x20),
    ("UNPACKBUSW", 0x21),
    ("MERGEB", 0x22),
    ("MERGEW", 0x23),
    ("MERGEL", 0x24),
    ("VAVG.B", 0x28),
];

const CURRENT_VECTOR_UNARY_OPCODES: &[(&str, u16, u16, bool)] = &[
    ("SPLATB", 1, 4, true),
    ("SPLATW", 1, 12, true),
    ("SPLATL", 1, 8, true),
    ("VLSR1", 0x30, 1, false),
    ("VLSL1", 0x31, 1, false),
];
const CURRENT_VECTOR_MEMORY_OPCODES: &[(&str, u16, bool)] = &[
    ("STOREMASK", 4, true),
    ("PACKUSWB", 6, false),
    ("PACKPIX", 7, false),
];
const RETIRED_AMMX_NAMES: &[&str] = &[
    "LOAD",
    "LOADI",
    "STORE",
    "STOREI",
    "STOREC",
    "STOREILM",
    "STOREM",
    "STOREM3",
    "PADD",
    "PADDB",
    "PADDW",
    "PADDUSB",
    "PADDUSW",
    "PSUB",
    "PSUBB",
    "PSUBW",
    "PSUBUSB",
    "PSUBUSW",
    "PAVGB",
    "PMUL88",
    "PMULH",
    "PMULL",
    "PMULA",
    "PAND",
    "POR",
    "PEOR",
    "PANDN",
    "PCMPEQB",
    "PCMPHIB",
    "PCMPGEB",
    "PCMPGTB",
    "PCMPEQW",
    "PCMPHIW",
    "PCMPGEW",
    "PCMPGTW",
    "PMINSB",
    "PMINSW",
    "PMINUB",
    "PMINUW",
    "PMAXSB",
    "PMAXSW",
    "PMAXUB",
    "PMAXUW",
    "LSLQ",
    "LSRQ",
    "BFLYB",
    "BFLYW",
    "MINTERM",
    "TRANSHI",
    "TRANSLO",
    "PACK3216",
    "PACKUSBW",
    "UNPACK1632",
    "VPERM",
];
fn retired_ammx_name(mnemonic: &str) -> bool {
    let base = mnemonic.split('.').next().unwrap_or(mnemonic);
    RETIRED_AMMX_NAMES
        .iter()
        .any(|name| name.eq_ignore_ascii_case(base))
}
fn unavailable_current_instruction(mnemonic: &str) -> bool {
    mnemonic.eq_ignore_ascii_case("CLR.Q")
        || mnemonic.eq_ignore_ascii_case("TEX.B")
        || mnemonic.eq_ignore_ascii_case("CLR32")
        || mnemonic.split('.').next().is_some_and(|base| {
            ["TOUCH", "MOVZ2", "MOV3Q", "TEX8", "TEX16", "TEX24"]
                .iter()
                .any(|name| base.eq_ignore_ascii_case(name))
        })
}

fn current_pair_opcode(opcode: u16) -> bool {
    (0x20..=0x24).contains(&opcode)
}
// November 2026 PRM coprocessor ID 6 floating-point operations.
const DIRECT_FPU_OPCODES: &[(&str, u16)] = &[
    ("FADD", 0x08),
    ("FSUB", 0x09),
    ("FMUL", 0x0b),
    ("FDIV", 0x0c),
];
const CURRENT_FPU_UNARY_SUBOPS: &[(&str, u16)] = &[
    ("FSQRT", 0),
    ("FNEG", 1),
    ("FABS", 2),
    ("FCMP", 3),
    ("FTST", 4),
    ("FINT", 5),
    ("FINTRZ", 6),
];
/// Retired or superseded F2 forms must never fall back to the classic encoder on this target.
fn superseded_fpu_form(mnemonic: &str) -> bool {
    let base = mnemonic
        .split('.')
        .next()
        .unwrap_or(mnemonic)
        .to_ascii_uppercase();
    matches!(
        base.as_str(),
        "FMOVE" | "FMOVEM" | "FLOADI" | "FSTOREI" | "FMOVERZ" | "FMOVEURZ" | "FRESTORE"
    ) || DIRECT_FPU_OPCODES.iter().any(|&(name, _)| name == base)
        || CURRENT_FPU_UNARY_SUBOPS
            .iter()
            .any(|&(name, _)| name == base)
}
const DIRECT_FPU_SIZES: &[(&str, u16)] = &[("L", 0), ("S", 1), ("D", 2)];
const DIRECT_FPU_FIRST_WORD: u16 = 0xfc00;
// R=1, FF=11 selects a direct floating-point register source.
const DIRECT_FPU_REGISTER_FORMAT: u16 = 0x00e0;

// Development Core 12895 decoder. Keep the two-EA encodings distinct from
// the classic memory-to-memory MOVE16 spelling.
struct DevelopmentMove16 {
    mnemonic: &'static str,
    first_word: u16,
    second_word: u16,
    counted: bool,
}

impl DevelopmentMove16 {
    fn accepts_source_ea(&self, bits: u16) -> bool {
        // Fixed VMOVE8/16: Vn, (An), (An)+, -(An), d16(An), abs.L.
        // The separate counted forms retain their own memory selectors.
        self.counted || matches!(bits, 0x00..=0x07 | 0x10..=0x2f | 0x39)
    }
}

const CURRENT_VMOVE_FORMS: &[DevelopmentMove16] = &[
    DevelopmentMove16 {
        mnemonic: "VMOVE8",
        first_word: 0x0ec0,
        second_word: 0x4400,
        counted: false,
    },
    DevelopmentMove16 {
        mnemonic: "VMOVE16",
        first_word: 0x0ec0,
        second_word: 0x5400,
        counted: false,
    },
    DevelopmentMove16 {
        mnemonic: "VMOVE16.BM",
        first_word: 0x0ec0,
        second_word: 0xc400,
        counted: false,
    },
    DevelopmentMove16 {
        mnemonic: "VMOVE16.WM",
        first_word: 0x0ec0,
        second_word: 0xd400,
        counted: false,
    },
    DevelopmentMove16 {
        mnemonic: "VMOVE16C",
        first_word: 0x04c0,
        second_word: 0x0400,
        counted: true,
    },
    DevelopmentMove16 {
        mnemonic: "VMOVE16C.BM",
        first_word: 0x0ac0,
        second_word: 0x0400,
        counted: true,
    },
    DevelopmentMove16 {
        mnemonic: "VMOVE16C.WM",
        first_word: 0x0cc0,
        second_word: 0x0400,
        counted: true,
    },
];
fn current_vmove_form(mnemonic: &str) -> Option<&'static DevelopmentMove16> {
    CURRENT_VMOVE_FORMS
        .iter()
        .find(|f| f.mnemonic.eq_ignore_ascii_case(mnemonic))
}
const DEVELOPMENT_MOVE16_FORMS: &[DevelopmentMove16] = &[
    DevelopmentMove16 {
        mnemonic: "MOVE16.AMMX",
        first_word: 0x0ec0,
        second_word: 0x5400,
        counted: false,
    },
    DevelopmentMove16 {
        mnemonic: "MOVE16.BM",
        first_word: 0x0ec0,
        second_word: 0xc400,
        counted: false,
    },
    DevelopmentMove16 {
        mnemonic: "MOVE16.WM",
        first_word: 0x0ec0,
        second_word: 0xd400,
        counted: false,
    },
    DevelopmentMove16 {
        mnemonic: "MOV16COUNT",
        first_word: 0x04c0,
        second_word: 0x0400,
        counted: true,
    },
    DevelopmentMove16 {
        mnemonic: "MOV16COUNT.WM",
        first_word: 0x0cc0,
        second_word: 0x0400,
        counted: true,
    },
];
const INDIRECT_EA_MODE: u16 = 0x10;
const MOVE16_COUNT_SHIFT: u8 = 11;

fn development_move16_form(mnemonic: &str) -> Option<&'static DevelopmentMove16> {
    DEVELOPMENT_MOVE16_FORMS
        .iter()
        .find(|form| form.mnemonic.eq_ignore_ascii_case(mnemonic))
}
