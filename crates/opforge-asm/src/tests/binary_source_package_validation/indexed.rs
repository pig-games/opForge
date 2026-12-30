// SPDX-License-Identifier: GPL-3.0-or-later
//! Independent single-field mutations of a complete package for native admission tests.
use super::{inspect, wire};
use crate::native_package_build::{
    checked_archive_capsule, package_targets, test_common_package, test_cpu_package,
};

type Case = (String, Vec<u8>, u32);

pub(super) fn catalog() -> Vec<Case> {
    package_targets(&engine::build_default_asm_registry())
        .unwrap()
        .into_iter()
        .map(|target| {
            let (_, common) = test_common_package(&target.family);
            let (_, archive) = test_cpu_package(&target.family, &target.cpu);
            let key = target.filename.strip_suffix(".bin").unwrap();
            let capsule = checked_archive_capsule(&common, &archive, key);
            (format!("catalog-{key}"), capsule, 0)
        })
        .collect()
}

pub(super) fn fixtures(bytes: &[u8]) -> Vec<Case> {
    let long = |field| inspect::long(bytes, field).unwrap();
    let rows = inspect::rows(bytes).unwrap();
    let detail = |row| inspect::detail(bytes, row).unwrap();
    let find = |test: fn(u8) -> bool| *rows.iter().find(|&&row| test(bytes[row + 3])).unwrap();
    let triple = find(|shape| shape == 11);
    let seq = *rows.iter().find(|&&row| bytes[row + 5] == 9).unwrap();
    let plain = *rows
        .iter()
        .find(|&&row| bytes[row + 5] != 9 && long(row + 8) != 0)
        .unwrap();
    let empty = *rows.iter().find(|&&row| long(row + 8) == 0).unwrap();
    let excluded = *rows
        .iter()
        .find(|&&row| long(detail(row) + 14) != 0)
        .unwrap();
    let stage = inspect::inputs(bytes, seq).unwrap()[0];
    let stages = long(wire::STAGE_LINKS);
    let projections = long(wire::PROJECTION_LINKS);
    let end = long(wire::EXCLUSIONS);
    let mut cases = Vec::new();
    let mut change = |name: &str, at: usize, value: &[u8], status| {
        let mut changed = bytes.to_vec();
        let field = at..at + value.len();
        assert_ne!(&changed[field.clone()], value, "{name}");
        changed[field].copy_from_slice(value);
        cases.push((name.to_owned(), changed, status));
    };
    change("superseded-magic", 0, b"BS54", 1);
    change("stage-kind", stage, &[3], 1);
    change("stage-reserved", stage + 1, &[1], 1);
    for code in [12, 13, 14] {
        change(
            &format!("third-wrapper-{code}"),
            detail(triple) + 22,
            &[code],
            u32::from(code > 13),
        );
    }
    for (name, at, value) in [
        ("detail-id-at-count", rows[0] + 6, long(wire::DETAIL_COUNT)),
        ("stage-id-at-count", long(seq + 8), long(wire::STAGE_COUNT)),
        (
            "projection-id-at-count",
            long(plain + 8),
            long(wire::PROJECTION_COUNT),
        ),
        ("stage-last-id", projections - 2, 65535),
        ("projection-last-id", end - 2, 65535),
        ("sequence-empty", detail(seq) + 4, 0),
        ("sequence-count", detail(seq) + 4, 9),
        ("input-count", detail(plain) + 4, 17),
        ("stage-empty", stage + 4, 0),
        ("stage-count", stage + 4, 17),
        ("stage-padding", stage + 6, 1),
        ("exclusions-empty", long(detail(excluded) + 14), 0),
        ("exclusions-count", long(detail(excluded) + 14), 65535),
        ("emit-header-disagrees", 124, 1),
        ("word-width-disagrees", 126, 3),
        ("fill-program-disagrees", long(128) + 5, 1),
    ] {
        change(name, at, &u16::try_from(value).unwrap().to_be_bytes(), 1);
    }
    for (name, at, value) in [
        ("detail-overlap", wire::DETAILS, long(wire::DETAILS) - 2),
        ("detail-count-overflow", wire::DETAIL_COUNT, 65536),
        ("stage-table-offset", wire::STAGES, long(wire::STAGES) + 1),
        ("stage-count-overflow", wire::STAGE_COUNT, 65536),
        (
            "projection-table-offset",
            wire::PROJECTIONS,
            long(wire::PROJECTIONS) - 2,
        ),
        ("projection-count-overflow", wire::PROJECTION_COUNT, 65536),
        ("stage-links-overlap", wire::STAGE_LINKS, stages - 2),
        (
            "projection-links-reversed",
            wire::PROJECTION_LINKS,
            stages - 2,
        ),
        (
            "projection-links-odd",
            wire::PROJECTION_LINKS,
            projections + 1,
        ),
        ("exclusions-reversed", wire::EXCLUSIONS, projections - 2),
        ("exclusions-odd", wire::EXCLUSIONS, end + 1),
        ("exclusion-end-reversed", wire::EXCLUSION_END, end - 2),
        ("exclusion-end-runtime", wire::EXCLUSION_END, long(72) + 2),
        ("exclusions-cross-pool", detail(excluded) + 14, end - 2),
        (
            "exclusions-missing",
            detail(excluded) + 14,
            long(wire::EXCLUSION_END),
        ),
        ("exclusions-unaligned", detail(excluded) + 14, end + 1),
        ("sequence-unaligned", seq + 8, stages + 1),
        ("sequence-cross-pool", seq + 8, projections),
        ("inputs-cross-pool", plain + 8, stages),
        ("inputs-nonzero-empty", empty + 8, projections),
        ("inputs-missing", plain + 8, 0),
        ("stage-inputs-end", stage + 8, end),
        ("stage-inputs-cross-pool", stage + 8, stages),
        ("stage-inputs-overflow", stage + 8, u32::MAX as usize - 1),
        (
            "program-inside-records",
            long(32) + wire::PROGRAM_OFFSET,
            long(wire::DETAILS),
        ),
    ] {
        change(name, at, &u32::try_from(value).unwrap().to_be_bytes(), 1);
    }
    cases
}

#[test]
fn compact_package_indexed_fixture_contract() {
    let cases = super::fixtures();
    let valid = &cases[0].1;
    let mut names: std::collections::BTreeSet<_> =
        cases.iter().map(|case| case.0.to_owned()).collect();
    assert_eq!(names.len(), cases.len());
    for (name, bytes, status) in fixtures(valid) {
        assert!(names.insert(name.clone()));
        let mut changed = bytes
            .iter()
            .zip(valid)
            .enumerate()
            .filter_map(|(i, (a, b))| (a != b).then_some(i));
        let first = changed.next().unwrap();
        assert!(changed.all(|at| at < first + 4), "{name}");
        assert_eq!(bytes.len(), valid.len());
        assert_eq!(
            status == 0,
            matches!(name.as_str(), "third-wrapper-12" | "third-wrapper-13")
        );
    }
    let packages = catalog();
    assert!(!packages.is_empty());
    for (name, bytes, status) in packages {
        assert!(names.insert(name.clone()));
        assert_eq!(status, 0);
        for row in inspect::rows(&bytes).unwrap() {
            inspect::roles(&bytes, row).unwrap();
            inspect::exclusions(&bytes, row).unwrap();
            let inputs = inspect::inputs(&bytes, row).unwrap();
            if bytes[row + 5] == 9 {
                for stage in inputs {
                    inspect::stage_inputs(&bytes, stage).unwrap();
                }
            }
        }
    }
}
