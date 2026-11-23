// SPDX-License-Identifier: GPL-3.0-or-later

//! Portable family packages and independently validated CPU payloads.

use super::{
    decode_hierarchy_chunks, encode_hierarchy_chunks_from_chunks, HierarchyChunks, OpcpuCodecError,
    PackageMetaDescriptor, ScopedOwner,
};

const MAGIC: &[u8; 4] = b"CPS1";
// Magic, common fingerprint, OPCP body length, family length, CPU length.
const HEADER_LEN: usize = 18;
const MAX_ID_LEN: usize = 63;

/// Files for one family, with one payload per canonical CPU, including empty payloads.
pub struct CpuSupportPackages {
    pub common: Vec<u8>,
    pub cpus: Vec<(String, Vec<u8>)>,
}

macro_rules! scoped_fields {
    ($apply:ident) => {
        $apply!(token_policies);
        $apply!(tokenizer_vm_programs);
        $apply!(parser_contracts);
        $apply!(parser_vm_programs);
        $apply!(expr_contracts);
        $apply!(expr_parser_contracts);
        $apply!(registers);
        $apply!(register_encodings);
        $apply!(forms);
        $apply!(tables);
        $apply!(semantic_programs);
        $apply!(value_programs);
        $apply!(operand_record_programs);
        $apply!(operand_source_forms);
        $apply!(selector_programs);
        $apply!(state_programs);
        $apply!(selectors);
    };
}

fn retain_scopes(chunks: &mut HierarchyChunks, keep: impl Fn(&ScopedOwner) -> bool) {
    macro_rules! retain {
        ($field:ident) => {
            chunks.$field.retain(|row| keep(&row.owner));
        };
    }
    scoped_fields!(retain);
}

fn scopes_match(chunks: &HierarchyChunks, valid: impl Fn(&ScopedOwner) -> bool) -> bool {
    macro_rules! check {
        ($field:ident) => {
            if !chunks.$field.iter().all(|row| valid(&row.owner)) {
                return false;
            }
        };
    }
    scoped_fields!(check);
    true
}

fn invalid(detail: impl Into<String>) -> OpcpuCodecError {
    OpcpuCodecError::InvalidChunkFormat {
        chunk: "CPS1".into(),
        detail: detail.into(),
    }
}

fn valid_id(id: &str) -> bool {
    !id.is_empty()
        && id.len() <= MAX_ID_LEN
        && id.bytes().all(|byte| {
            byte.is_ascii_lowercase() || byte.is_ascii_digit() || matches!(byte, b'-' | b'_')
        })
}

/// Fingerprint of the exact common package bytes paired with a CPU payload.
pub fn cpu_support_common_identity(common_bytes: &[u8]) -> u64 {
    common_bytes.iter().fold(0xcbf29ce484222325, |hash, &byte| {
        (hash ^ u64::from(byte)).wrapping_mul(0x00000100000001b3)
    })
}

/// Check the routing coordinates and ownership of a decoded common family package.
pub fn validate_cpu_support_common(
    chunks: &HierarchyChunks,
    family: &str,
) -> Result<(), OpcpuCodecError> {
    if !valid_id(family)
        || chunks.families.len() != 1
        || chunks.families[0].id != family
        || chunks.cpus.is_empty()
        || chunks.cpus.iter().any(|cpu| cpu.family_id != family)
        || chunks
            .dialects
            .iter()
            .any(|dialect| dialect.family_id != family)
    {
        return Err(invalid(
            "common package does not describe the expected family",
        ));
    }
    if !scopes_match(chunks, |owner| match owner {
        ScopedOwner::Family(owner) => owner.eq_ignore_ascii_case(family),
        ScopedOwner::Cpu(_) => false,
        ScopedOwner::Dialect(owner) => chunks
            .dialects
            .iter()
            .any(|dialect| dialect.id.eq_ignore_ascii_case(owner)),
    }) {
        return Err(invalid(
            "common package contains rows outside its family or dialect scope",
        ));
    }
    Ok(())
}

/// Split one family's hierarchy into common data and separate canonical CPU payloads.
pub fn encode_cpu_support(
    chunks: &HierarchyChunks,
    family: &str,
) -> Result<CpuSupportPackages, OpcpuCodecError> {
    let mut canonical_cpus: Vec<_> = chunks
        .cpus
        .iter()
        .filter(|cpu| cpu.canonical_cpu_id.is_none())
        .map(|cpu| cpu.id.as_str())
        .collect();
    canonical_cpus.sort_unstable();
    if canonical_cpus.is_empty() || canonical_cpus.iter().any(|cpu| !valid_id(cpu)) {
        return Err(invalid("package must have canonical CPU identifiers"));
    }
    if !scopes_match(chunks, |owner| match owner {
        ScopedOwner::Cpu(owner) => canonical_cpus
            .iter()
            .any(|cpu| cpu.eq_ignore_ascii_case(owner)),
        _ => true,
    }) {
        return Err(invalid("CPU-owned row has no canonical CPU descriptor"));
    }

    let mut common = chunks.clone();
    retain_scopes(&mut common, |owner| !matches!(owner, ScopedOwner::Cpu(_)));
    validate_cpu_support_common(&common, family)?;
    let common = encode_hierarchy_chunks_from_chunks(&common)?;
    let common_identity = cpu_support_common_identity(&common);
    let cpus = canonical_cpus
        .into_iter()
        .map(|cpu| {
            let mut shard = chunks.clone();
            shard.metadata = PackageMetaDescriptor::default();
            shard.strings.clear();
            shard.diagnostics.clear();
            shard.families.clear();
            shard.cpus.clear();
            shard.cpu_execution_properties = None;
            shard.dialects.clear();
            retain_scopes(
                &mut shard,
                |owner| matches!(owner, ScopedOwner::Cpu(id) if id.eq_ignore_ascii_case(cpu)),
            );
            let body = encode_hierarchy_chunks_from_chunks(&shard)?;
            let bytes = wrap_cpu_support_cpu(family, cpu, common_identity, &body)?;
            Ok((cpu.to_owned(), bytes))
        })
        .collect::<Result<_, OpcpuCodecError>>()?;
    Ok(CpuSupportPackages { common, cpus })
}

fn wrap_cpu_support_cpu(
    family: &str,
    cpu: &str,
    common_identity: u64,
    body: &[u8],
) -> Result<Vec<u8>, OpcpuCodecError> {
    let length =
        u32::try_from(body.len()).map_err(|_| invalid("CPU payload exceeds u32 length"))?;
    let mut bytes = Vec::new();
    bytes.extend_from_slice(MAGIC);
    bytes.extend_from_slice(&common_identity.to_le_bytes());
    bytes.extend_from_slice(&length.to_le_bytes());
    bytes.push(family.len() as u8);
    bytes.push(cpu.len() as u8);
    bytes.extend_from_slice(family.as_bytes());
    bytes.extend_from_slice(cpu.as_bytes());
    bytes.extend_from_slice(body);
    Ok(bytes)
}

/// Verify a CPU shard before exposing its rows to the common family model.
pub fn decode_cpu_support_cpu(
    bytes: &[u8],
    expected_family: &str,
    expected_cpu: &str,
    common_identity: u64,
) -> Result<HierarchyChunks, OpcpuCodecError> {
    if !valid_id(expected_family) || !valid_id(expected_cpu) {
        return Err(invalid(
            "expected family and CPU must be canonical identifiers",
        ));
    }
    let header = bytes
        .get(..HEADER_LEN)
        .filter(|header| header.starts_with(MAGIC))
        .ok_or_else(|| invalid("invalid CPU payload header"))?;
    let identity = u64::from_le_bytes(header[4..12].try_into().unwrap());
    if identity != common_identity {
        return Err(invalid("CPU payload belongs to a different common package"));
    }
    let length = u32::from_le_bytes(header[12..16].try_into().unwrap()) as usize;
    let family_end = HEADER_LEN + usize::from(header[16]);
    let cpu_end = family_end + usize::from(header[17]);
    if bytes.get(HEADER_LEN..family_end) != Some(expected_family.as_bytes())
        || bytes.get(family_end..cpu_end) != Some(expected_cpu.as_bytes())
    {
        return Err(invalid(
            "CPU payload does not match the expected family and CPU",
        ));
    }
    let body = bytes
        .get(cpu_end..)
        .filter(|body| body.len() == length)
        .ok_or_else(|| invalid("invalid CPU payload body length"))?;
    let cpu = decode_hierarchy_chunks(body)?;
    if cpu.metadata != PackageMetaDescriptor::default()
        || !cpu.strings.is_empty()
        || !cpu.diagnostics.is_empty()
        || !cpu.families.is_empty()
        || !cpu.cpus.is_empty()
        || cpu.cpu_execution_properties.is_some()
        || !cpu.dialects.is_empty()
    {
        return Err(invalid("CPU payload contains common package data"));
    }
    if !scopes_match(
        &cpu,
        |owner| matches!(owner, ScopedOwner::Cpu(id) if id.eq_ignore_ascii_case(expected_cpu)),
    ) {
        return Err(invalid("CPU payload contains rows outside its CPU scope"));
    }
    Ok(cpu)
}

/// Append only the scoped rows of a payload verified by [decode_cpu_support_cpu].
pub fn append_cpu_support_cpu(common: &mut HierarchyChunks, mut cpu: HierarchyChunks) {
    macro_rules! append {
        ($field:ident) => {
            common.$field.append(&mut cpu.$field);
        };
    }
    scoped_fields!(append);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::encode_hierarchy_chunks;
    use types::hierarchy::{
        CpuDescriptor, DialectDescriptor, FamilyDescriptor, ScopedFormDescriptor,
    };

    fn example() -> HierarchyChunks {
        let family = FamilyDescriptor {
            id: "example".into(),
            canonical_dialect: "dialect".into(),
        };
        let cpus = ["base", "extended"].map(|id| CpuDescriptor {
            id: id.into(),
            family_id: family.id.clone(),
            default_dialect: None,
            canonical_cpu_id: None,
        });
        let dialect = DialectDescriptor {
            id: family.canonical_dialect.clone(),
            family_id: family.id.clone(),
            cpu_allow_list: None,
        };
        let forms = [
            ScopedFormDescriptor {
                owner: ScopedOwner::Family(family.id.clone()),
                mnemonic: "shared".into(),
            },
            ScopedFormDescriptor {
                owner: ScopedOwner::Cpu("extended".into()),
                mnemonic: "extra".into(),
            },
        ];
        decode_hierarchy_chunks(
            &encode_hierarchy_chunks(&[family], &cpus, &[dialect], &[], &forms, &[]).unwrap(),
        )
        .unwrap()
    }

    #[test]
    fn common_and_selected_shards_recompose_scoped_rows() {
        let original = example();
        let files = encode_cpu_support(&original, "example").unwrap();
        let common_identity = cpu_support_common_identity(&files.common);
        let mut common = decode_hierarchy_chunks(&files.common).unwrap();
        validate_cpu_support_common(&common, "example").unwrap();
        assert_eq!(common.cpus, original.cpus);
        assert_eq!(common.forms.len(), 1);
        assert_eq!(files.cpus.len(), 2);

        for (id, bytes) in files.cpus {
            let shard = decode_cpu_support_cpu(&bytes, "example", &id, common_identity).unwrap();
            assert_eq!(shard.forms.len(), usize::from(id == "extended"));
            append_cpu_support_cpu(&mut common, shard);
        }
        assert_eq!(
            encode_hierarchy_chunks_from_chunks(&common).unwrap(),
            encode_hierarchy_chunks_from_chunks(&original).unwrap(),
        );
    }

    #[test]
    fn rejects_mismatched_truncated_and_foreign_payloads() {
        let original = example();
        let files = encode_cpu_support(&original, "example").unwrap();
        let identity = cpu_support_common_identity(&files.common);
        let (id, bytes) = &files.cpus[0];
        assert_eq!(id, "base");
        assert!(decode_cpu_support_cpu(bytes, "other", id, identity).is_err());
        assert!(decode_cpu_support_cpu(bytes, "example", "extended", identity).is_err());
        assert!(decode_cpu_support_cpu(bytes, "example", id, identity ^ 1).is_err());
        for end in 0..bytes.len() {
            assert!(decode_cpu_support_cpu(&bytes[..end], "example", id, identity).is_err());
        }

        let misplaced_scope = wrap_cpu_support_cpu(
            "example",
            id,
            identity,
            &files.cpus[1].1[HEADER_LEN + "example".len() + "extended".len()..],
        )
        .unwrap();
        assert!(decode_cpu_support_cpu(&misplaced_scope, "example", id, identity).is_err());
        let common_as_cpu = wrap_cpu_support_cpu("example", id, identity, &files.common).unwrap();
        assert!(decode_cpu_support_cpu(&common_as_cpu, "example", id, identity).is_err());
        assert!(validate_cpu_support_common(&original, "example").is_err());
    }
}
