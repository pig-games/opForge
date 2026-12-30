#!/usr/bin/env python3
"""Run the prepared compact self-host bundle from macOS Terminal via acp/ash.

The export selects a release or instrumented bootstrap and a release oracle.
Transfers are outside the timing window.
Each invocation keeps its own local results and Development: directory.
"""

import argparse
import hashlib
import ipaddress
import json
import math
from pathlib import Path
import re
import shutil
import struct
import subprocess
import tempfile
import time
import uuid

from memory_telemetry import decode_memory_telemetry
from capture_telemetry import (capture_record_header_bytes, decode_capture_telemetry,
                               decode_capture_store_telemetry, decode_ordered_record_telemetry,
                               decode_record_growth_telemetry)
from growth_telemetry import decode_growth_telemetry
from hotspot_telemetry import decode_hotspot_telemetry

INSTRUMENTATION_DEFINES = {
    "OPFORGE_DEBUG_CONTRACTS", "OPFORGE_MEMORY_TELEMETRY",
    "OPFORGE_TOKEN_DETAIL_TELEMETRY", "OPFORGE_PREPARATION_PROGRESS",
    "OPFORGE_BINDING_DETAIL_TELEMETRY", "OPFORGE_TEMPLATE_WORK_TELEMETRY",
    "OPFORGE_INPUT_TELEMETRY", "OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT",
    "OPFORGE_CAPTURE_TELEMETRY",
    "OPFORGE_HOTSPOT_TELEMETRY", "OPFORGE_GROWTH_TELEMETRY",
}
DENSE_TELEMETRY_DEFINES = {
    "OPFORGE_TOKEN_DETAIL_TELEMETRY", "OPFORGE_BINDING_DETAIL_TELEMETRY",
    "OPFORGE_TEMPLATE_WORK_TELEMETRY", "OPFORGE_INPUT_TELEMETRY",
}
PACKAGE_HEADER_BYTES = 310
PACKAGE_MAGIC = b"BS55"
MAX_CAPSULE_BYTES = 2_097_152
MAX_COMPACT_CAPSULE_BYTES = MAX_CAPSULE_BYTES - 8
SELF_HOST_TARGET = "m68020--motorola68k"
CPU_SUPPORT_DIR = "cpu-support"
SELF_HOST_ARCHIVE = f"{CPU_SUPPORT_DIR}/motorola68000/m68020.opn"
SELF_HOST_COMMON = f"{CPU_SUPPORT_DIR}/motorola68000/common.opn"
SELF_HOST_EXTERNAL_ASSETS = (SELF_HOST_ARCHIVE, SELF_HOST_COMMON)
SELF_HOST_EMBEDDED_ASSET = "embedded/" + SELF_HOST_TARGET + ".bin"
DECLARATION_PLAN_BYTES = 116  # prvm_packed_declaration.PLAN_BYTES
BUILTIN_SPLIT_NAME_OFFSET = 174
BUILTIN_LEN_NAME_OFFSET = 192
BRANCH_PLAN_OFFSET = 204
BRANCH_PLAN_BYTES_OFFSET = 208
# Mirrors packed_branch_program in opforge-package, including guard/endguard.
BRANCH_EXPRESSION_FLAGS = (1, 1, 0, 0, 1, 1, 0, 0, 1, 0)
BRANCH_PLAN_BYTES = 2 + 4 * len(BRANCH_EXPRESSION_FLAGS) + 2
TEXT_PLAN_OFFSET = 212
TEXT_PLAN_BYTES_OFFSET = 216
TEXT_PLAN_BYTES = 34
NAMED_DS_DIRECTIVE_OFFSET = 220
STATEMENT_COMPILE_OFFSET = 222
STATEMENT_MATCH_OFFSET = 230
STATEMENT_HEAD_OFFSET = 238


def hotspot_configuration(defines):
    """Validate the two bounded bootstrap parameters; return flags and config."""
    flags = set()
    config = {"sampling_period": 128, "phase_seed": 0}
    seen = set()
    for define in defines:
        name, separator, value = define.partition("=")
        if name not in ("OPFORGE_HOTSPOT_SAMPLE_PERIOD", "OPFORGE_HOTSPOT_PHASE_SEED"):
            flags.add(define)
            continue
        if name in seen or not separator or not re.fullmatch(r"0|[1-9][0-9]*", value):
            raise ValueError("Malformed or duplicate hotspot numeric define")
        seen.add(name)
        number = int(value)
        if name == "OPFORGE_HOTSPOT_SAMPLE_PERIOD":
            if number not in (64, 128, 256):
                raise ValueError("Hotspot sample period must be 64, 128 or 256")
            config["sampling_period"] = number
        else:
            if not 0 <= number <= 255:
                raise ValueError("Hotspot phase seed must be between 0 and 255")
            config["phase_seed"] = number
    if seen and "OPFORGE_HOTSPOT_TELEMETRY" not in flags:
        raise ValueError("Hotspot numeric defines require OPFORGE_HOTSPOT_TELEMETRY")
    return flags, config


def fnv(data):
    value = 0xCBF29CE484222325
    for byte in data:
        value = ((value ^ byte) * 0x100000001B3) & 0xFFFFFFFFFFFFFFFF
    return f"fnv1a64:{value:016x}"


def has_m68020_entry_preamble(entry):
    statements = []
    for line in entry.splitlines():
        statement = line.partition(b";")[0].strip()
        if statement:
            statements.append(statement)
            if len(statements) == 2:
                break
    return (
        len(statements) == 2
        and re.fullmatch(rb"\.module\s+main", statements[0], re.IGNORECASE) is not None
        and re.fullmatch(rb"\.cpu\s+(?:68020|m68020)", statements[1], re.IGNORECASE) is not None
    )


def checked_native_output_file(value):
    if value not in ("output.hunk", "build/opforge"):
        raise ValueError(f"Unsupported native output file: {value!r}")
    return value


def native_validation_status(manifest):
    validation = manifest.get("native_validation", "not_run")
    if validation in (None, "not_run"):
        return "Host-validated candidate; no native qualification."
    if validation == "fresh_fs_uae_failure_capture":
        return "Native failed candidate (fresh FS-UAE capture)."
    if validation == "fresh_fs_uae_exact_hunk":
        elapsed = manifest.get("native_start_to_done_host_seconds")
        if (manifest.get("native_protocol_completed") is not True
                or type(manifest.get("native_assembler_exit_code")) is not int
                or manifest["native_assembler_exit_code"] != 0
                or isinstance(elapsed, bool)
                or not isinstance(elapsed, (int, float))
                or not math.isfinite(elapsed) or elapsed < 0):
            raise ValueError("Inconsistent fresh FS-UAE exact-hunk native validation claim")
        return ("Qualified on FS-UAE for this exact bundle; physical A6000 validation pending.")
    raise ValueError(f"Unknown native validation claim: {validation}")


def native_dictionary_digest(contents):
    hi, lo = 0x811c9dc5, 0x9e3779b9
    for byte in contents:
        hi = ((hi ^ byte) * 16777619) & 0xffffffff
        lo ^= byte
        lo = (((lo >> 5) | (lo << 27)) + hi) & 0xffffffff
    return hi, lo


DICTIONARY_PREPARATION_OFFSETS = (40, 80, 88, 100, 116, 136, 222, 230, 238)


def raw_archive_capsule(capsule, common):
    if not PACKAGE_HEADER_BYTES <= len(capsule) <= MAX_COMPACT_CAPSULE_BYTES:
        raise ValueError("Invalid compact capsule size")
    start, count = struct.unpack_from(">II", capsule, 8)
    runtime_bytes = struct.unpack_from(">I", capsule, 72)[0]
    if (start != (runtime_bytes | 0x80000000)
            or runtime_bytes < PACKAGE_HEADER_BYTES or runtime_bytes & 1):
        raise ValueError("Invalid compact dictionary offset")
    start = runtime_bytes
    refs_start = start + 16
    local_start = refs_start + count * 2
    if local_start > len(capsule):
        raise ValueError("Invalid compact dictionary extent")
    size, hi, lo, local_size = struct.unpack_from(">IIII", capsule, start)
    local_end = local_start + local_size
    if ((size, hi, lo) != struct.unpack_from(">III", common, 4)
            or local_size > 32768 or local_size & 1 or local_end > len(capsule)):
        raise ValueError("Invalid compact and common dictionary pairing")
    arenas = [capsule[local_start:local_end], common[16:]]
    cursors = [0, 0]
    raw = bytearray(capsule[:start])
    for (reference,) in struct.iter_unpack(">H", capsule[refs_start:local_start]):
        arena = reference >> 15
        cursor = cursors[arena]
        contents = arenas[arena]
        if reference & 0x7fff != cursor or len(contents) - cursor < 6:
            raise ValueError("Invalid ordered dictionary reference")
        length = struct.unpack_from(">H", contents, cursor)[0]
        end = cursor + ((6 + length + 1) & ~1)
        if not length or end > len(contents):
            raise ValueError("Invalid compact dictionary cell")
        raw.extend(contents[cursor:end])
        cursors[arena] = end
    if cursors != list(map(len, arenas)):
        raise ValueError("Unused compact dictionary cells")
    raw_end = len(raw)
    raw.extend(capsule[local_end:])
    if len(raw) > MAX_CAPSULE_BYTES:
        raise ValueError("Invalid raw capsule size")
    struct.pack_into(">II", raw, 4, len(raw), start)
    for offset in DICTIONARY_PREPARATION_OFFSETS:
        address = struct.unpack_from(">I", capsule, offset)[0]
        if not local_end <= address < len(capsule):
            raise ValueError("Invalid compact preparation offset")
        if offset == 40 and address != local_end:
            raise ValueError("Invalid compact tokenizer offset")
        struct.pack_into(">I", raw, offset, raw_end + address - local_end)
    return bytes(raw)


def checked_archive_capsule(common, archive, target=SELF_HOST_TARGET):
    if (not 16 <= len(common) <= 32784 or common[:4] != b"BCM1"
            or len(common) & 1):
        raise ValueError("Invalid family common dictionary header")
    size, hi, lo = struct.unpack_from(">III", common, 4)
    if size != len(common) - 16 or native_dictionary_digest(common[16:]) != (hi, lo):
        raise ValueError("Invalid family common dictionary digest")

    if not 8 <= len(archive) <= 0x7fffffff or archive[:4] != b"BFA2" or archive[6:8] != b"\0\0":
        raise ValueError("Invalid family archive header")
    count = int.from_bytes(archive[4:6], "big")
    cursor = 8 + count * 8
    if count == 0 or cursor > len(archive):
        raise ValueError("Invalid family archive index")
    selected = None
    for row in range(8, cursor, 8):
        offset = int.from_bytes(archive[row:row + 4], "big")
        size = int.from_bytes(archive[row + 4:row + 8], "big")
        if (offset != cursor or not PACKAGE_HEADER_BYTES <= size <= MAX_COMPACT_CAPSULE_BYTES
                or size > len(archive) - offset):
            raise ValueError("Invalid family archive capsule range")
        cursor = offset + size
        capsule = archive[offset:cursor]
        if capsule[:4] != PACKAGE_MAGIC or int.from_bytes(capsule[4:8], "big") != size:
            raise ValueError("Invalid family archive capsule header")
        key = int.from_bytes(capsule[108:112], "big")
        key_size = int.from_bytes(capsule[112:114], "big")
        runtime_bytes = int.from_bytes(capsule[72:76], "big")
        if (not PACKAGE_HEADER_BYTES <= key < key + key_size <= runtime_bytes <= size
                or key_size > 26):
            raise ValueError("Invalid family archive capsule key")
        if capsule[key:key + key_size] == target.encode("ascii"):
            if selected is not None:
                raise ValueError("Duplicate named m68020 runtime package")
            selected = capsule
    if cursor != len(archive):
        raise ValueError("Unexpected family archive trailing bytes")
    if selected is None:
        raise ValueError("Require the named m68020 runtime package in its family archive")
    return raw_archive_capsule(selected, common)


def load_cpu_support_files(bundle, rows):
    files = {}
    folded_names = set()
    for row in rows:
        name = row["path"]
        if (not isinstance(name, str)
                or not re.fullmatch(r"cpu-support/[A-Za-z0-9_-]{1,26}/[A-Za-z0-9_-]{1,26}\.opn", name)
                or name.lower() in folded_names):
            raise ValueError(f"Invalid or duplicate CPU-support path: {name}")
        folded_names.add(name.lower())
        data = (bundle / name).read_bytes()
        magic = b"BCM1" if name.endswith("/common.opn") else b"BFA2"
        if (not data.startswith(magic)
                or len(data) != row["bytes"] or fnv(data) != row["digest"]):
            raise ValueError(f"CPU-support file mismatch: {name}")
        files[name] = data
    return files


def check_candidate_storage(package, runtime_bytes):
    """Check BS55 storage boundaries before staging a self-host workload."""
    # The tables precede the dictionary. Archive reconstruction keeps all
    # their offsets, including the two separate link streams, unchanged.
    cursor = None
    for label, field, stride in (
        ("candidate", 16, 16), ("register", 24, 6), ("program", 32, 12),
        ("detail", 270, 30), ("stage", 278, 12), ("projection", 286, 12),
    ):
        offset, count = struct.unpack_from(">II", package, field)
        if (offset < PACKAGE_HEADER_BYTES or offset % 2 or count > 65535
                or (cursor is not None and offset != cursor)
                or offset + count * stride > runtime_bytes):
            raise ValueError(f"Invalid {label} table region")
        cursor = offset + count * stride
    stages, projections, exclusions, end = struct.unpack_from(">IIII", package, 294)
    if (cursor != stages or (projections | exclusions | end) & 1
            or not stages <= projections <= exclusions <= end <= runtime_bytes):
        raise ValueError("Invalid candidate link/exclusion regions")
    diagnostics = struct.unpack_from(">I", package, 160)[0]
    if diagnostics and (diagnostics != end or diagnostics + 2 > runtime_bytes):
        raise ValueError("Invalid candidate diagnostic pool")
    for label, start, stop, count_field in (
        ("stage", stages, projections, 282),
        ("projection", projections, exclusions, 290),
    ):
        count = struct.unpack_from(">I", package, count_field)[0]
        if any(index >= count for index, in struct.iter_unpack(">H", package[start:stop])):
            raise ValueError(f"Invalid {label} link ID")


def load_bundle(bundle):
    manifest = json.loads((bundle / "manifest.json").read_text())
    native_validation_status(manifest)
    output_storage = manifest.get("output_package_storage", "external")
    filename_mappings = {"identity; source include literals are unchanged"}
    if output_storage == "embedded":
        filename_mappings.add("identity; generated inputs have explicit origins")
    if manifest["release_defines"] or manifest["filename_mapping"] not in filename_mappings:
        raise ValueError("Require unchanged source filenames and a release output oracle")
    defines, _hotspot_config = hotspot_configuration(manifest.get("bootstrap_defines", []))
    storage = manifest.get("bootstrap_package_storage", "external")
    embedded_packages = manifest.get("embedded_packages", [])
    output_packages = manifest.get("output_embedded_packages", [])
    if storage not in ("external", "embedded") or (
        storage == "external" and embedded_packages
    ) or output_storage not in ("external", "embedded") or (
        output_storage == "external" and output_packages
    ) or (output_storage == "embedded" and storage != "embedded"):
        raise ValueError("Unsupported self-host package storage")
    if defines:
        required = {"OPFORGE_DEBUG_CONTRACTS", "OPFORGE_MEMORY_TELEMETRY",
                    "OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT"}
        if not required <= defines or not defines <= INSTRUMENTATION_DEFINES:
            raise ValueError("Unsupported bootstrap instrumentation defines")
        if "OPFORGE_GROWTH_TELEMETRY" in defines and defines != required | {"OPFORGE_GROWTH_TELEMETRY"}:
            raise ValueError("Growth timing requires an isolated memory profile")
        if "OPFORGE_CAPTURE_TELEMETRY" in defines and "OPFORGE_PREPARATION_PROGRESS" not in defines:
            raise ValueError("Capture accounting requires preparation progress for its report")
        if "OPFORGE_HOTSPOT_TELEMETRY" in defines:
            if "OPFORGE_PREPARATION_PROGRESS" not in defines:
                raise ValueError("Hotspot telemetry requires preparation progress for its report")
            if defines & DENSE_TELEMETRY_DEFINES:
                raise ValueError("Hotspot telemetry requires zero dense detail telemetry flags")
        if manifest.get("telemetry_file") != "memory.bin":
            raise ValueError("Instrumented export must write local memory.bin")
    elif manifest.get("telemetry_file"):
        raise ValueError("Release export must not require telemetry")
    if not manifest["classic_filename_compatible"]:
        raise ValueError("Bundle has filenames over 30 bytes; regenerate the corrected export")
    files = {}
    identity = bytearray()
    origins = {}
    mapped_paths = set()
    for row in manifest["source_mapping"]:
        path = Path(row["staged_path"])
        logical = Path(row["logical_path"])
        if path != Path("src") / logical or logical.is_absolute() or ".." in logical.parts:
            raise ValueError("Invalid source mapping")
        data = (bundle / path).read_bytes()
        if len(data) != row["bytes"] or fnv(data) != row["digest"]:
            raise ValueError(f"Export source changed: {path}")
        origin = row.get("origin", "native")
        folded_path = path.as_posix().lower()
        if folded_path in mapped_paths:
            raise ValueError("Duplicate source mapping")
        mapped_paths.add(folded_path)
        if origin == "native":
            expected = (Path(manifest["source_root"]) / logical).read_bytes()
        elif output_storage == "embedded" and origin in (
            "configured_entry", "generated_catalog", "package_asset"
        ):
            if origin in origins:
                raise ValueError("Duplicate embedded source origin")
            origins[origin] = (logical.as_posix(), data)
            if origin == "configured_entry":
                if logical.as_posix() != "main.asm":
                    raise ValueError("Invalid configured entry mapping")
                original = (Path(manifest["source_root"]) / logical).read_bytes()
                literal = b'.include "packages/catalog.i"'
                if original.count(literal) != 1:
                    raise ValueError("Configured entry requires exactly one catalog include")
                expected = original.replace(literal, b'.include "catalog.i"')
            else:
                expected = data
        else:
            raise ValueError("Invalid source mapping origin")
        if data != expected:
            raise ValueError(f"Current source differs; regenerate the export: {logical}")
        files[path.as_posix()] = data
        identity.extend(logical.as_posix().encode() + b"\0" + data + b"\0")
    if fnv(identity) != manifest["source_manifest_digest"]:
        raise ValueError("Source manifest mismatch")
    oracle = (bundle / "oracle.hunk").read_bytes()
    bootstrap = (bundle / "opforge").read_bytes()
    package_file = manifest.get("runtime_package_file", "p.bin")
    if not isinstance(package_file, str) or not (
        package_file == "src/" + SELF_HOST_EMBEDDED_ASSET
        or re.fullmatch(r"(?:cpu-support/[A-Za-z0-9_-]+/[A-Za-z0-9_-]+\.opn|[A-Za-z0-9_-]+\.bin)", package_file)
    ):
        raise ValueError("Unsafe runtime package filename")
    asset_data = (bundle / package_file).read_bytes()
    archive = asset_data if package_file == SELF_HOST_ARCHIVE else None
    if archive is not None:
        if (len(archive) != manifest.get("runtime_archive_bytes")
                or fnv(archive) != manifest.get("runtime_archive_digest")):
            raise ValueError("Runtime family archive package mismatch")
        if manifest.get("runtime_common_file") != SELF_HOST_COMMON:
            raise ValueError("Require the named family common dictionary")
        common = (bundle / SELF_HOST_COMMON).read_bytes()
        if (len(common) != manifest.get("runtime_common_bytes")
                or fnv(common) != manifest.get("runtime_common_digest")):
            raise ValueError("Runtime family common dictionary mismatch")
        package = checked_archive_capsule(common, archive)
    else:
        package = asset_data
    if (archive is not None or "runtime_package_bytes" in manifest) and (
        len(package) != manifest.get("runtime_package_bytes")
    ):
        raise ValueError("Runtime package size mismatch")
    if fnv(oracle) != manifest["release_hunk_digest"]:
        raise ValueError("Release oracle mismatch")
    if fnv(bootstrap) != manifest.get("bootstrap_hunk_digest", manifest["release_hunk_digest"]):
        raise ValueError("Bootstrap digest mismatch")
    if not defines and (storage == "external" or output_storage == "embedded") and bootstrap != oracle:
        raise ValueError("Release bootstrap/oracle mismatch")
    # Only the current package contract is supported. This transport verifies
    # assets and header regions; the native runtime interprets VM opcodes.
    if fnv(package) != manifest["runtime_package_digest"] or package[:4] != PACKAGE_MAGIC:
        raise ValueError("Runtime package mismatch")
    if (not PACKAGE_HEADER_BYTES <= len(package) <= MAX_CAPSULE_BYTES
            or int.from_bytes(package[4:8], "big") != len(package)):
        raise ValueError("Invalid runtime package header")
    runtime_bytes = int.from_bytes(package[72:76], "big")
    if not PACKAGE_HEADER_BYTES <= runtime_bytes <= len(package) or runtime_bytes % 2:
        raise ValueError("Invalid runtime package region")
    check_candidate_storage(package, runtime_bytes)
    bindings_offset = int.from_bytes(package[144:148], "big")
    bindings_count = int.from_bytes(package[148:152], "big")
    bindings_end = bindings_offset + bindings_count * 8
    if (bindings_offset < PACKAGE_HEADER_BYTES or bindings_offset % 2
            or bindings_count > 65535 or bindings_end > runtime_bytes):
        raise ValueError("Invalid member-binding table region")
    if any(package[offset + 6:offset + 8] != b"\0\0"
           for offset in range(bindings_offset, bindings_end, 8)):
        raise ValueError("Invalid member-binding reserved field")
    for label, header_offset, expected_size in (
        ("head-policy", 152, 4), ("declaration", 164, DECLARATION_PLAN_BYTES)
    ):
        offset = int.from_bytes(package[header_offset:header_offset + 4], "big")
        size = int.from_bytes(package[header_offset + 4:header_offset + 8], "big")
        if (offset < PACKAGE_HEADER_BYTES or offset % 2 or size != expected_size
                or offset + size > runtime_bytes):
            raise ValueError(f"Invalid {label} program header")
    expression_offset = int.from_bytes(package[184:188], "big")
    expression_size = int.from_bytes(package[188:192], "big")
    if (expression_offset < PACKAGE_HEADER_BYTES or expression_offset % 2
            or not 1 <= expression_size <= 65535
            or expression_offset + expression_size > runtime_bytes):
        raise ValueError("Invalid expression program region")
    loop_offset = int.from_bytes(package[196:200], "big")
    loop_size = int.from_bytes(package[200:204], "big")
    if (loop_offset < PACKAGE_HEADER_BYTES or loop_offset % 2
            or loop_size != 17 or loop_offset + loop_size > runtime_bytes):
        raise ValueError("Invalid loop-plan program region")
    loop = package[loop_offset:loop_offset + loop_size]
    name_count = int.from_bytes(package[62:64], "big")
    builtin_len = int.from_bytes(package[BUILTIN_LEN_NAME_OFFSET:BUILTIN_LEN_NAME_OFFSET + 2], "big")
    builtin_split = int.from_bytes(package[BUILTIN_SPLIT_NAME_OFFSET:BUILTIN_SPLIT_NAME_OFFSET + 2], "big")
    if builtin_len == builtin_split or max(builtin_len, builtin_split) >= name_count:
        raise ValueError("Invalid expression builtin IDs")
    ds_directive_id = int.from_bytes(
        package[NAMED_DS_DIRECTIVE_OFFSET:NAMED_DS_DIRECTIVE_OFFSET + 2], "big"
    )
    if ds_directive_id >= name_count:
        raise ValueError("Invalid named DS directive ID")
    loop_names = [int.from_bytes(loop[offset:offset + 2], "big")
                  for offset in (1, 3, 5, 7, 9, 11, 13)]
    if (loop[0] != 0x99 or loop[15:] != b"\x83\0"
            or loop_names[0] != int.from_bytes(package[66:68], "big")
            or loop_names[2] != int.from_bytes(package[98:100], "big")
            or any(name >= name_count for name in loop_names)):
        raise ValueError("Invalid loop-plan program")
    branch_offset = int.from_bytes(
        package[BRANCH_PLAN_OFFSET:BRANCH_PLAN_OFFSET + 4], "big"
    )
    branch_size = int.from_bytes(
        package[BRANCH_PLAN_BYTES_OFFSET:BRANCH_PLAN_BYTES_OFFSET + 4], "big"
    )
    if (branch_offset < PACKAGE_HEADER_BYTES or branch_offset % 2
            or branch_size != BRANCH_PLAN_BYTES or branch_offset + branch_size > runtime_bytes):
        raise ValueError("Invalid branch-plan program region")
    branch = package[branch_offset:branch_offset + branch_size]
    name_count = int.from_bytes(package[62:64], "big")
    if branch[:2] != bytes((0x9A, len(BRANCH_EXPRESSION_FLAGS))) or branch[-2:] != b"\x83\0":
        raise ValueError("Invalid branch-plan program")
    for index, flag in enumerate(BRANCH_EXPRESSION_FLAGS):
        row = branch[2 + index * 4:6 + index * 4]
        if (int.from_bytes(row[:2], "big") >= name_count
                or row[2] != index + 1 or row[3] != flag):
            raise ValueError("Invalid branch-plan program")
    text_offset = int.from_bytes(
        package[TEXT_PLAN_OFFSET:TEXT_PLAN_OFFSET + 4], "big"
    )
    text_size = int.from_bytes(
        package[TEXT_PLAN_BYTES_OFFSET:TEXT_PLAN_BYTES_OFFSET + 4], "big"
    )
    if (text_offset < PACKAGE_HEADER_BYTES or text_offset % 2
            or text_size != TEXT_PLAN_BYTES or text_offset + text_size > runtime_bytes):
        raise ValueError("Invalid text-plan program region")
    for label, header_offset in (
        ("statement-compile", STATEMENT_COMPILE_OFFSET),
        ("statement-match", STATEMENT_MATCH_OFFSET),
        ("statement-head", STATEMENT_HEAD_OFFSET),
    ):
        offset = int.from_bytes(package[header_offset:header_offset + 4], "big")
        size = int.from_bytes(package[header_offset + 4:header_offset + 8], "big")
        if (offset < PACKAGE_HEADER_BYTES or offset % 2 or size == 0
                or offset + size > len(package)):
            raise ValueError(f"Invalid {label} program region")
    files["opforge"] = bootstrap
    if storage == "embedded":
        offset = int.from_bytes(package[108:112], "big")
        size = int.from_bytes(package[112:114], "big")
        if offset < PACKAGE_HEADER_BYTES or not 1 <= size <= 26 or offset + size > runtime_bytes:
            raise ValueError("Invalid embedded package identity")
        target = package[offset:offset + size].decode("ascii")
        if target != "m68020--motorola68k" or embedded_packages != [target + ".bin"]:
            raise ValueError("Require exactly the self-host m68020 package embedded")
        if package_file not in (target + ".bin", "src/" + SELF_HOST_EMBEDDED_ASSET, SELF_HOST_ARCHIVE):
            raise ValueError("Embedded package filename must identify its target")
        if bootstrap.count(package) != 1:
            raise ValueError("Embedded bootstrap must contain the exact package once")
    if storage == "external" or archive is not None:
        files[package_file] = asset_data
    if archive is not None:
        files[SELF_HOST_COMMON] = common
    if output_storage == "embedded":
        if output_packages != [SELF_HOST_TARGET + ".bin"] or set(origins) != {
            "configured_entry", "generated_catalog", "package_asset"
        }:
            raise ValueError("Require exactly the embedded output package and source origins")
        catalog_path, catalog = origins["generated_catalog"]
        asset_path, asset = origins["package_asset"]
        if catalog_path != "catalog.i" or asset_path != SELF_HOST_EMBEDDED_ASSET:
            raise ValueError("Invalid embedded source mapping")
        if asset != package:
            raise ValueError("Embedded source package asset mismatch")
        incbins = re.findall(rb'(?im)^\s*(?:[A-Za-z_][A-Za-z0-9_]*:\s*)?\.incbin\b([^\r\n]*)', catalog)
        if [operand.strip() for operand in incbins] != [f'"{SELF_HOST_EMBEDDED_ASSET}"'.encode()]:
            raise ValueError("Embedded catalog must include exactly its package asset")
        if oracle.count(package) != 1:
            raise ValueError("Embedded release oracle must contain the exact package once")
    command = manifest["command"]
    if command != (bundle / "command.txt").read_text().strip():
        raise ValueError("Assembly command mismatch")
    if not re.fullmatch(r"[A-Za-z0-9_./ -]+", command):
        raise ValueError("Unsafe assembly command")
    capture_mode = manifest.get("capture_mode", "resident")
    if capture_mode not in ("resident", "disk"):
        raise ValueError(f"Unknown capture mode: {capture_mode}")
    default_capture = "default_capture_directory" in manifest
    if default_capture and (
        manifest["default_capture_directory"] != "build/scratch"
        or command != "opforge src" or capture_mode != "disk"
        or any(manifest.get(key) != ["src"] for key in ("module_roots", "include_roots"))
    ):
        raise ValueError("Default disk capture requires exact opforge src, build/scratch and default src search roots")
    validated_command = command
    capture_suffix = " --capture-dir scratch"
    if capture_mode == "disk" and not default_capture:
        if not command.endswith(capture_suffix):
            raise ValueError("Disk capture requires the exact '--capture-dir scratch' command suffix")
        validated_command = command[:-len(capture_suffix)]
        if "--capture-dir" in validated_command:
            raise ValueError("Capture directory override is not allowed")
    elif "--capture-dir" in command:
        raise ValueError("Resident capture cannot use a capture directory")
    manifest["capture_mode"] = capture_mode
    native_output_file = checked_native_output_file(
        manifest.get("native_output_file", "output.hunk"))
    source_directed_output = validated_command in (
        "opforge src", "opforge -i src/main.asm -M src -I src/debug")
    if source_directed_output:
        if validated_command == "opforge src" and any(
            manifest.get(key, ["src"]) != ["src"]
            for key in ("module_roots", "include_roots")
        ):
            raise ValueError("Directory shorthand requires the default src search roots")
        entry_path = "src/main.asm"
        entry = files.get(entry_path)
        if (native_output_file != "build/opforge"
                or manifest.get("entry") != entry_path or entry is None
                or not has_m68020_entry_preamble(entry)):
            raise ValueError("Source-directed output requires the mapped m68020 entry and explicit build output")
        if output_storage == "embedded":
            if storage != "embedded" or origins.get("configured_entry", (None, None))[0] != "main.asm":
                raise ValueError("Source-directed embedded output requires its configured entry")
        else:
            if origins or b'.include "packages/catalog.i"' not in entry:
                raise ValueError("Source-directed external output requires the unchanged native entry and catalog")
            catalog = files.get("src/packages/catalog.i")
            if catalog is None or re.search(rb"(?im)^\s*\.incbin\b", catalog):
                raise ValueError("Source-directed external output requires the native external package catalog")
            if archive is None:
                raise ValueError("Source-directed external self-host requires the named m68020 runtime package family archive")
    elif storage == "embedded":
        search_options = r"(?: -(?:M|I) src(?:/[A-Za-z0-9_./-]+)?)*"
        command_tail = r"-i (src/[A-Za-z0-9_./-]+) --hunk output\.hunk" + search_options
        explicit_cpu = re.fullmatch(r"opforge --cpu 68020 " + command_tail, validated_command)
        source_cpu = re.fullmatch(r"opforge " + command_tail, validated_command)
        if not explicit_cpu and not source_cpu:
            raise ValueError("Embedded test cannot override package selection or search")
        if source_cpu:
            entry_path = source_cpu.group(1)
            entry = files.get(entry_path)
            if (manifest.get("entry") != entry_path or entry is None
                    or not has_m68020_entry_preamble(entry)):
                raise ValueError("Source-selected embedded test requires the mapped m68020 entry preamble")
        if native_output_file != "output.hunk":
            raise ValueError("Build output is allowed only for the mapped source-directed self-host command")
    elif (not validated_command.startswith("opforge --runtime-package p.bin -i ")
          or package_file != "p.bin" or native_output_file != "output.hunk"):
        raise ValueError("External-package test requires the named runtime package and Hunk output")
    cpu_support = load_cpu_support_files(bundle, manifest.get("cpu_support_files", []))
    if cpu_support and archive is not None and any(
        cpu_support.get(name) != files[name] for name in SELF_HOST_EXTERNAL_ASSETS
    ):
        raise ValueError("CPU-support inventory must include the checked self-host files")
    files.update(cpu_support)
    self_host_assets = SELF_HOST_EXTERNAL_ASSETS if archive is not None else ()
    for name in sorted(cpu_support) or self_host_assets:
        identity.extend(b"\0runtime-package-input\0" + name.encode() + b"\0" + files[name] + b"\0")
    identity.extend(b"m68020\0" + command.encode() + b"\0" + package + b"\0" + oracle)
    identity.extend(b"\0output-package-storage\0" + output_storage.encode() + b"\0")
    if native_output_file != "output.hunk":
        identity.extend(b"\0native-output-file\0" + native_output_file.encode() + b"\0")
    if default_capture:
        identity.extend(b"\0default-capture-directory\0build/scratch\0")
    if defines:
        identity.extend(b"\0instrumented-bootstrap\0" + bootstrap)
    if storage == "embedded":
        identity.extend(b"\0embedded-bootstrap\0" + bootstrap)
    # Bind accounting to this executable's validated source before a comparison
    # replaces the workload files with a frozen baseline.
    capture_source = files.get("src/assembler/source/capture.asm")
    manifest["_validated_capture_record_header_bytes"] = (
        capture_record_header_bytes(capture_source.decode("utf-8"))
        if "OPFORGE_CAPTURE_TELEMETRY" in defines and capture_source is not None else None)
    return manifest, files, oracle, hashlib.sha256(identity).hexdigest()


def guest_script(remote, marker, command, *, capture_mode="resident"):
    # Save RC immediately; ash's Execute status alone is not assembly completion.
    executable, arguments = command.split(" ", 1)
    capture_setup = "MakeDir scratch\n" if capture_mode == "disk" and command.endswith(" --capture-dir scratch") else ""
    script = (
        f"FailAt 10\nCD {remote}\nStack 65536\nProtect opforge +e\n"
        "C:Version >environment.txt\nIf EXISTS C:CPU\nC:CPU >>environment.txt\nEndIf\n"
        "C:Avail >>environment.txt\nStack >>environment.txt\n"
        + capture_setup
        + f'Echo "START {marker}" >start.marker\nC:Date >start.time\n'
        "FailAt 999\n"
        # OS 3.1 lacks *>; put ordinary output redirection immediately after
        # the executable, which also works with the Shell's oldredirect mode.
        f"{executable} >assembly.stdout {arguments}\n"
        "Echo $RC >exitcode\nC:Date >end.time\n"
        f'Echo "DONE {marker}" >done.marker\n'
    )
    if max(map(len, script.splitlines())) > 255:
        raise ValueError("Amiga Shell command exceeds 255 bytes")
    return script


def verify_files(root, files):
    for name, data in files.items():
        path = root / name
        if not path.is_file() or path.read_bytes() != data:
            raise ValueError(f"Remote copy differs or is missing: {name}")
    if "opforge" in files:
        if "p.bin" not in files and (root / "p.bin").exists():
            raise ValueError("Unexpected external package: p.bin")
        if (root / "packages").exists():
            raise ValueError("Unexpected external package: packages")
        package_root = root / CPU_SUPPORT_DIR
        expected_packages = {name for name in files if name.startswith(CPU_SUPPORT_DIR + "/")}
        if package_root.exists():
            if not expected_packages or not package_root.is_dir():
                raise ValueError(f"Unexpected external package: {CPU_SUPPORT_DIR}")
            for path in package_root.rglob("*"):
                if path.is_file() and path.relative_to(root).as_posix() not in expected_packages:
                    raise ValueError(f"Unexpected external package: {path.relative_to(root)}")


def verify_fresh_directory(root, native_output_file="output.hunk"):
    checked_native_output_file(native_output_file)
    for name in ("output.hunk", "build/opforge", "memory.bin",
                 "start.marker", "done.marker", "exitcode"):
        if (root / name).exists():
            raise ValueError(f"Pre-run directory contains an old result: {name}")


def guest_seconds(start, end, host_seconds):
    # OS 3.1 Date has no portable LFORMAT option. Keep its raw output too.
    def seconds(text):
        match = re.search(r"\b(\d{1,2}):(\d{2}):(\d{2})\b", text)
        if not match:
            return None
        h, m, s = map(int, match.groups())
        return h * 3600 + m * 60 + s if h < 24 and m < 60 and s < 60 else None

    first, last = seconds(start), seconds(end)
    if first is None or last is None or host_seconds >= 86400:
        return None
    elapsed = (last - first) % 86400
    # A changed guest clock must not silently become a plausible measurement.
    return elapsed if elapsed <= host_seconds + 2 else None


def inspect_result(root, files, oracle, marker, host_seconds, *,
                   native_output_file="output.hunk"):
    native_output_file = checked_native_output_file(native_output_file)
    verify_files(root, files)
    for name, expected in (("start.marker", f"START {marker}"), ("done.marker", f"DONE {marker}")):
        if (root / name).read_text().strip() != expected:
            raise ValueError(f"Missing or wrong fresh completion evidence: {name}")
    rc = int((root / "exitcode").read_text().strip())
    start = (root / "start.time").read_text().strip()
    end = (root / "end.time").read_text().strip()
    output = root / native_output_file
    matched = output.is_file() and output.read_bytes() == oracle
    return {
        "guest_protocol_completed": True,
        "assembler_exit_code": rc,
        "exact_rust_match": matched,
        "output_file": native_output_file,
        "output_bytes": output.stat().st_size if output.is_file() else None,
        "guest_start": start,
        "guest_end": end,
        "guest_overall_seconds": guest_seconds(start, end, host_seconds),
        "guest_clock_resolution_seconds": 1,
        "host_command_seconds_including_connection": host_seconds,
        "success": rc == 0 and matched,
    }


def add_telemetry(result, root, manifest, files=None, *, record_header_bytes=None):
    defines = manifest.get("bootstrap_defines", [])
    result.update({"measurement_mode": "instrumented" if defines else "release",
                   "capture_mode": manifest.get("capture_mode", "resident"),
                   "bootstrap_defines": defines,
                   "bootstrap_package_storage": manifest.get("bootstrap_package_storage", "external"),
                   "embedded_packages": manifest.get("embedded_packages", []),
                   "output_package_storage": manifest.get("output_package_storage", "external"),
                   "output_embedded_packages": manifest.get("output_embedded_packages", []),
                   "bundle_prior_native_validation": native_validation_status(manifest)})
    if not defines:
        return
    result["assembly_success"] = result["success"]
    try:
        memory = decode_memory_telemetry((root / "memory.bin").read_bytes())
    except (OSError, ValueError) as error:
        result.update({"instrumented_memory": None, "telemetry_completed": False,
                       "telemetry_error": str(error), "success": False})
        return
    diagnostics = memory["diagnostics"]
    if memory["allocation_failure_count"]:
        diagnostics.append("allocation failures recorded")
    preparation = memory["instrumented_preparation_seconds"]
    assembly = memory["instrumented_assembly_seconds"]
    if preparation is None or assembly is None:
        diagnostics.append("missing or invalid phase clocks")
    stages = memory["preparation_stage_seconds"]
    if preparation is not None and stages is not None and abs(stages - preparation) > 0.040001:
        diagnostics.append("exclusive stage clocks disagree with preparation by more than 40 ms")
    if "OPFORGE_CAPTURE_TELEMETRY" in defines:
        try:
            source_path = "src/assembler/source/capture.asm"
            header_bytes = record_header_bytes
            if header_bytes is None:
                if files is None or source_path not in files:
                    raise ValueError("capture telemetry requires validated bundled capture source")
                header_bytes = capture_record_header_bytes(files[source_path].decode("utf-8"))
            capture = decode_capture_telemetry(
                (root / "assembly.stdout").read_text(), record_header_bytes=header_bytes)
            summary = capture["capture_summary"]
            if summary is None:
                raise ValueError("missing capture ownership summary")
            if result["assembly_success"] and summary["boundary_mask"] != 7:
                raise ValueError("successful assembly lacks capture ownership boundaries")
            result["capture_ownership"] = summary
            result["capture_store"] = decode_capture_store_telemetry(
                (root / "assembly.stdout").read_text())
            result["ordered_records"] = decode_ordered_record_telemetry(
                (root / "assembly.stdout").read_text())
            result["record_growth"] = decode_record_growth_telemetry(
                (root / "assembly.stdout").read_text())
        except (OSError, ValueError) as error:
            result["capture_ownership"] = None
            diagnostics.append(str(error))
    if "OPFORGE_GROWTH_TELEMETRY" in defines:
        try:
            result["growth_summary"] = decode_growth_telemetry(
                (root / "assembly.stdout").read_text(),
                terminal_complete=result["assembly_success"], memory=memory)
        except (OSError, ValueError) as error:
            diagnostics.append(str(error))
    if "OPFORGE_HOTSPOT_TELEMETRY" in defines:
        try:
            _, config = hotspot_configuration(defines)
            summary = decode_hotspot_telemetry(
                (root / "assembly.stdout").read_text(),
                terminal_complete=result["assembly_success"],
            )["hotspot_summary"]
            if summary is None:
                raise ValueError("missing hotspot summary")
            if summary["eclock_hz"] != memory["eclock_hz"]:
                raise ValueError("hotspot E-clock frequency differs from MEMD")
            if any(summary[key] != config[key] for key in config):
                raise ValueError("hotspot sampling configuration differs from bundle manifest")
            result["hotspot_summary"] = summary
        except (OSError, ValueError) as error:
            result["hotspot_summary"] = None
            diagnostics.append(str(error))
    result.update({"instrumented_memory": memory, "telemetry_completed": not diagnostics,
                   "success": result["success"] and not diagnostics})


def run_case(args, bundle, manifest, files, oracle, case_digest, *,
             run_kind="self-host", metadata=None, before_execute=None,
             guest_script_builder=None, result_inspector=None, manual_commands=None):
    """Transfer a validated case; optional protocols share its verified transport."""
    script_builder = guest_script_builder or guest_script
    inspect_capture = result_inspector or inspect_result
    run_id = uuid.uuid4().hex
    name = f"opforge-{run_id[:12]}"
    remote = f"{args.volume}:{name}"
    marker = f"{run_id} {case_digest}"
    local = Path(tempfile.mkdtemp(prefix="opforge-a6000-result-"))
    stage = local / name
    stage.mkdir()
    for path, data in files.items():
        target = stage / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)
    (stage / "run-selfhost").write_text(script_builder(
        remote, marker, manifest["command"], capture_mode=manifest.get("capture_mode", "resident")))
    print(f"Run: {run_kind}\nBundle: {bundle}\nLocal results: {local}\nRemote directory: {remote}", flush=True)
    print("Bundle prior native validation: " + native_validation_status(manifest), flush=True)
    if manifest["over_classic_limit_components"]:
        print("Exact filenames required: " + ", ".join(manifest["over_classic_limit_components"]), flush=True)
    if args.dry_run:
        print("Prepared only; no network access or native execution.")
        return None, local
    acp, ash = shutil.which("acp"), shutil.which("ash")
    if not acp or not ash:
        raise ValueError("acp and ash must be installed and available in PATH")

    if getattr(args, "remote_host", None) is None:
        host_name, host_address = resolve_host(args.host, ash)
        args.host = host_address
        args.remote_host = host_address
        args.remote_host_name = host_name
        print(f"Remote host: {host_name} ({host_address})", flush=True)

    def run(command, timeout=300):
        print("Running: " + " ".join(command), flush=True)
        subprocess.run(command, check=True, timeout=timeout)

    run([ash, args.host, f"Info {args.volume}:"], 30)
    run([acp, "-r", str(stage), f"{args.host}:{args.volume}"])
    copied = local / "copy-check"
    copied.mkdir()
    run([acp, "-r", f"{args.host}:{args.volume}/{name}", str(copied)])
    try:
        verify_files(copied / name, files)
        verify_files(copied / name, {"run-selfhost": (stage / "run-selfhost").read_bytes()})
        verify_fresh_directory(copied / name,
                               manifest.get("native_output_file", "output.hunk"))
    except (OSError, ValueError) as error:
        raise ValueError(f"Pre-run transfer verification failed; assembly was not started: {error}") from error
    if getattr(args, "copy_only", False):
        print("Copy verified; assembly has not been started. No completion or parity claim.", flush=True)
        capture_setup = ("MakeDir scratch\n" if manifest.get("capture_mode") == "disk"
                         and manifest["command"].endswith(" --capture-dir scratch") else "")
        print("Run manually on the A6000:\n" + f"CD {remote}\nStack 65536\nProtect opforge +e\n"
              + capture_setup
              + "\n".join(manual_commands or [manifest["command"]]), flush=True)
        print("Optionally run 'Execute run-selfhost' from that directory to retain guest timing and report files.",
              flush=True)
        return None, local
    print(f"Remote source, package, bootstrap and script verified. Starting native {run_kind}.", flush=True)
    if before_execute is not None:
        before_execute({"remote_directory": remote, "run_uuid": run_id,
                        "local_results": str(local), "case_sha256": case_digest,
                        "remote_host": args.remote_host,
                        "remote_host_name": args.remote_host_name})
    started = time.monotonic()
    try:
        run([ash, args.host, f"Execute {remote}/run-selfhost"], args.timeout)
    except (subprocess.TimeoutExpired, subprocess.CalledProcessError, KeyboardInterrupt):
        print(f"No completion claim. The guest may still be running in {remote}; do not start an overlapping retry.", flush=True)
        raise
    elapsed = time.monotonic() - started
    captured = local / "captured"
    captured.mkdir()
    run([acp, "-r", f"{args.host}:{args.volume}/{name}", str(captured)])
    try:
        result = inspect_capture(
            captured / name, files, oracle, marker, elapsed,
            native_output_file=manifest.get("native_output_file", "output.hunk"))
    except (OSError, ValueError) as error:
        raise ValueError(f"Post-run capture validation failed; execution returned but the hardware result is unverified: {error}") from error
    add_telemetry(result, captured / name, manifest,
                  record_header_bytes=manifest.get("_validated_capture_record_header_bytes"))
    if not result["success"]:
        diagnostic = captured / name / "assembly.stdout"
        if diagnostic.is_file():
            print("Native diagnostic:\n" + diagnostic.read_text(errors="replace"), flush=True)
    result.update({"case_sha256": case_digest, "remote_directory": remote,
                   "remote_host": args.remote_host, "source_files": manifest["source_files"],
                   "source_bytes": manifest["source_bytes"]})
    result.update(metadata or {})
    (local / "result.json").write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result, indent=2), flush=True)
    print(f"Results retained at {local}; remote files retained at {remote}.")
    return result, local


_HOST_ROW = re.compile(r"^\s*(.*?)\s+((?:\d{1,3}\.){3}\d{1,3})\s*$")
_HOST_TOKEN = re.compile(r"[A-Za-z0-9.-]+\Z")


def valid_host(host):
    if not isinstance(host, str) or _HOST_TOKEN.fullmatch(host) is None:
        return False
    if re.fullmatch(r"(?:\d{1,3}\.){3}\d{1,3}", host):
        try:
            ipaddress.IPv4Address(host)
        except ipaddress.AddressValueError:
            return False
    return True


def parse_host_discovery(text):
    """Return the unique (display name, IPv4 address) from `ash -l` output."""
    hosts = []
    for line in text.splitlines():
        match = _HOST_ROW.fullmatch(line)
        if match is None:
            continue
        name, address = match.groups()
        if not name.strip():
            raise ValueError(f"Invalid host discovery row {line!r}; use --host to override")
        try:
            canonical = str(ipaddress.IPv4Address(address))
        except ipaddress.AddressValueError as error:
            raise ValueError(
                f"Invalid IPv4 address in host discovery row {line!r}; use --host to override"
            ) from error
        hosts.append((name.strip(), canonical))
    if not hosts:
        raise ValueError("No A6000 hosts found by `ash -l`; use --host to override")
    addresses = {address for _, address in hosts}
    if len(addresses) != 1:
        choices = ", ".join(sorted(addresses))
        raise ValueError(f"Ambiguous A6000 hosts found ({choices}); use --host to override")
    return hosts[0]


def resolve_host(host, ash):
    """Validate an explicit host or discover the single listed A6000 host."""
    if host is not None:
        if not valid_host(host):
            raise ValueError("Host must be a plain hostname or IPv4 address")
        return host, host
    discovered = subprocess.run([ash, "-l"], check=True, capture_output=True,
                                text=True, timeout=30)
    return parse_host_discovery(discovered.stdout)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    current = Path("/tmp/opforge-a6000-current")
    default_bundle = current if current.is_dir() else Path("/tmp/opforge-a6000-compact-export")
    parser.add_argument("--bundle", type=Path, default=default_bundle,
                        help="bundle directory; defaults to the current export when available")
    parser.add_argument("--host", default=None, help="A6000 address; defaults to unique `ash -l` discovery")
    parser.add_argument("--volume", default="Development")
    parser.add_argument("--timeout", type=int, default=3600, help="assembly timeout in seconds")
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--dry-run", action="store_true", help="prepare locally without connecting")
    mode.add_argument("--copy-only", action="store_true", help="upload and verify files for manual assembly without executing")
    args = parser.parse_args(argv)
    if (args.host is not None and not valid_host(args.host)) or not re.fullmatch(r"[A-Za-z0-9_-]+", args.volume):
        parser.error("Host and volume must be plain names; omit the volume colon")
    if not 1 <= args.timeout < 86400:
        parser.error("Timeout must be between 1 and 86399 seconds")
    manifest, files, oracle, case_digest = load_bundle(args.bundle.resolve())
    result, _ = run_case(args, args.bundle.resolve(), manifest, files, oracle, case_digest)
    return 0 if result is None or result["success"] else 1


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except (ValueError, OSError, subprocess.SubprocessError) as error:
        raise SystemExit(f"Stopped: {error}. No successful hardware self-host claim.")
