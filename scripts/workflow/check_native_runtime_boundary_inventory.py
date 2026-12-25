#!/usr/bin/env python3
"""Fail closed when the runtime inventory drifts from its audited sources."""

from __future__ import annotations

import argparse
from dataclasses import dataclass
import hashlib
import re
import sys
from pathlib import Path


ROOT = Path(__file__).resolve().parents[2]
INVENTORY = ROOT / "documentation/architecture/native-runtime-boundary-inventory-v0_1.md"
TARGETS = {
    'opforge.assembler.driver': (
        'native/motorola68000/amigaos/assembler/driver.asm',
        'assemble',
        (
            'opforge.assembler.symbols.lexical_store',
            'opforge.assembler.modules.bindings',
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.language.statement_execution',
            'opforge.assembler.source.capture',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.layout.assembly',
            'opforge.assembler.layout.sections',
            'opforge.assembler.layout.section_claims',
            'opforge.assembler.prepare.section_selection',
            'opforge.assembler.output.plan',
            'opforge.assembler.output.records',
            'opforge.assembler.output.spans',
            'opforge.assembler.prepare.metadata',
            'opforge.packages.format',
            'opforge.packages.loader',
            'opforge.assembler.api',
            'opforge.platform.files',
            'opforge.platform.memory',
            'opforge.assembler.source.records',
            'opforge.assembler.symbols.storage',
            'opforge.assembler.values.values',
            'opforge.assembler.modules.graph',
            'opforge.assembler.source.record_view',
            'opforge.assembler.layout.block_index',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.modules.compiler',
            'opforge.assembler.modules.templates',
            'opforge.assembler.modules.image',
            'opforge.assembler.modules.registry',
            'opforge.assembler.modules.object_store',
            'opforge.assembler.modules.assembly_interface',
            'opforge.assembler.modules.admission',
            'opforge.assembler.prepare.sections',
            'opforge.assembler.symbols.imports',
            'opforge.assembler.language.repeat_activation',
            'opforge.assembler.language.branches',
            'opforge.assembler.language.repetition',
            'opforge.assembler.symbols.scalar_observations',
            'opforge.assembler.layout.encoding',
            'opforge.assembler.source.control',
            'opforge.assembler.symbols.binding_records',
            'amigaos.exec',
            'amigaos.dos.interface',
            'opforge.assembler.source.captures',
            'opforge.assembler.source.replay',
            'opforge.assembler.source.record_sink',
            'opforge.assembler.output.artifacts',
            'opforge.assembler.output.hunk_debug',
            'opforge.assembler.modules.incremental',
            'opforge.assembler.source.paths',
            'opforge.assembler.language.templates',
            'opforge.assembler.language.statements',
            'opforge.assembler.modules.statement_image',
            'opforge.assembler.modules.interfaces',
            'opforge.assembler.modules.producer',
            'opforge.assembler.source.acquisition',
            'opforge.assembler.source.program',
            'opforge.assembler.modules.records',
            'opforge.platform.paged_store',
            'opforge.assembler.source.listing_rows',
        ),
    ),
    'opforge.assembler.prepare.frontend': (
        'native/motorola68000/amigaos/assembler/prepare/frontend.asm',
        'captureStatementRole',
        (
            'opforge.assembler.symbols.preparation_values',
            'opforge.assembler.symbols.lexical_store',
            'opforge.packages.format',
            'opforge.assembler.source.records',
            'opforge.assembler.symbols.members',
            'opforge.assembler.prepare.member_syntax',
            'opforge.assembler.prepare.prepare',
            'opforge.assembler.prepare.operand_binding',
            'opforge.assembler.prepare.operand_surface',
            'opforge.assembler.prepare.expression',
            'opforge.assembler.prepare.data',
            'opforge.assembler.prepare.metadata',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.binding_records',
            'opforge.assembler.language.structs',
            'opforge.assembler.language.conditionals',
            'opforge.assembler.language.templates',
            'opforge.assembler.source.capture',
            'opforge.assembler.language.macro_plans',
            'opforge.assembler.language.statement_heads',
            'opforge.assembler.language.statement_session',
            'opforge.assembler.language.statement_execution',
            'opforge.assembler.language.statements',
            'opforge.assembler.symbols.imports',
            'opforge.assembler.layout.block_index',
            'opforge.assembler.modules.bindings',
            'opforge.platform.memory',
            'opforge.vm.tkvm.runtime',
            'opforge.vm.tkvm.abi',
            'opforge.vm.tkvm.fragments',
            'opforge.assembler.language.macro_fragments',
            'opforge.vm.tkvm.control',
            'opforge.assembler.prepare.tokenizer_capsule',
            'opforge.vm.prvm.macro_runtime',
            'opforge.vm.prvm.packed_file',
            'opforge.assembler.language.declaration',
            'opforge.vm.prvm.packed_declaration',
            'opforge.vm.prvm.packed_loop',
            'opforge.vm.prvm.runtime',
            'opforge.vm.prvm.abi',
            'opforge.assembler.language.text_names',
            'opforge.vm.prvm.packed_text',
        ),
    ),
    'opforge.assembler.prepare.prepare': (
        'native/motorola68000/amigaos/assembler/prepare/prepare.asm',
        'line',
        (
            'opforge.packages.format',
            'opforge.assembler.layout.state',
            'opforge.assembler.source.records',
            'opforge.assembler.prepare.expression',
            'opforge.assembler.prepare.operand_wrappers',
            'opforge.assembler.prepare.products',
            'opforge.assembler.prepare.nested_operands',
            'opforge.vm.prvm.packed_loop',
            'opforge.vm.prvm.abi',
            'opforge.vm.prvm.packed_branch',
            'opforge.vm.prvm.packed_text',
            'opforge.vm.prvm.macro_runtime',
        ),
    ),
    'opforge.assembler.prepare.operand_binding': (
        'native/motorola68000/amigaos/assembler/prepare/operand_binding.asm',
        'line',
        (
            'opforge.packages.format',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.source.records',
            'opforge.assembler.prepare.nested_operands',
            'opforge.assembler.prepare.register_mask',
            'opforge.assembler.prepare.expression',
            'opforge.vm.prvm.abi',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.assembler.prepare.expression': (
        'native/motorola68000/amigaos/assembler/prepare/expression.asm',
        'configure',
        (
            'opforge.vm.exprvm.runtime',
            'opforge.assembler.prepare.fold',
            'opforge.vm.exvm.runtime',
            'opforge.vm.exprvm.values_runtime',
            'opforge.assembler.values.values',
            'opforge.assembler.values.records',
            'opforge.assembler.values.structs',
            'opforge.assembler.symbols.bindings',
            'opforge.platform.memory',
            'opforge.assembler.source.records',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.assembler.symbols.preparation_values': (
        'native/motorola68000/amigaos/assembler/symbols/preparation_values.asm',
        'begin',
        (
            'opforge.platform.memory',
            'opforge.assembler.values.values',
            'opforge.assembler.values.structs',
            'opforge.assembler.prepare.expression',
            'opforge.packages.format',
            'opforge.vm.exprvm.runtime',
        ),
    ),
    'opforge.assembler.symbols.imports': (
        'native/motorola68000/amigaos/assembler/symbols/imports.asm',
        'resolve',
        (
            'opforge.assembler.symbols.preparation_values',
            'opforge.assembler.symbols.binding_records',
            'opforge.platform.memory',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.lexical_store',
            'opforge.assembler.modules.bindings',
            'opforge.assembler.prepare.sections',
            'opforge.assembler.prepare.expression',
            'opforge.packages.format',
            'opforge.assembler.source.records',
            'opforge.assembler.symbols.bindings',
            'opforge.assembler.values.values',
            'opforge.assembler.values.structs',
            'opforge.vm.exprvm.assignment',
            'opforge.debug.runtime_profile',
            'opforge.debug.binding_diagnostic',
            'opforge.debug.hotspot_profile',
        ),
    ),
    'opforge.assembler.prepare.data': (
        'native/motorola68000/amigaos/assembler/prepare/data.asm',
        'check',
        (
            'opforge.assembler.symbols.lexical_store',
            'opforge.packages.format',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.binding_records',
            'opforge.assembler.symbols.imports',
            'opforge.vm.prvm.abi',
            'opforge.vm.prvm.macro_runtime',
            'opforge.assembler.source.records',
        ),
    ),
    'opforge.assembler.layout.assembly': (
        'native/motorola68000/amigaos/assembler/layout/assembly.asm',
        'beginSizing',
        (
            'opforge.packages.candidate_ranges',
            'opforge.packages.format',
            'opforge.assembler.modules.geometry',
            'opforge.assembler.layout.session',
            'opforge.assembler.values.values',
            'opforge.assembler.symbols.parameters',
            'opforge.assembler.layout.state',
            'opforge.assembler.prepare.expression',
            'opforge.vm.exprvm.runtime',
            'opforge.vm.prvm.abi',
            'opforge.vm.prvm.macro_runtime',
            'opforge.assembler.layout.encoding',
            'opforge.vm.encoding.runtime',
            'opforge.assembler.layout.dependencies',
            'opforge.assembler.symbols.scalar_observations',
            'opforge.assembler.symbols.mutable',
            'opforge.assembler.symbols.constants',
            'opforge.assembler.source.records',
            'opforge.assembler.source.payload_bounds',
            'opforge.assembler.layout.sections',
            'opforge.assembler.layout.hunk_mapping',
            'opforge.assembler.layout.hunk_placement',
            'opforge.assembler.layout.hunk_references',
            'opforge.assembler.language.repetition',
            'opforge.assembler.language.branches',
            'opforge.assembler.values.guards',
            'opforge.assembler.language.repeat_inventory',
            'opforge.assembler.language.text_execution',
            'opforge.assembler.language.text',
            'opforge.assembler.language.text_layout',
            'opforge.assembler.language.string_provider',
            'opforge.platform.memory',
            'opforge.assembler.modules.records',
            'opforge.assembler.modules.registry',
            'opforge.assembler.modules.image',
            'opforge.assembler.modules.interface_store',
            'opforge.assembler.source.listing_rows',
        ),
    ),
    'opforge.assembler.layout.encoding': (
        'native/motorola68000/amigaos/assembler/layout/encoding.asm',
        'encode',
        (
            'opforge.platform.memory',
            'opforge.packages.candidate_ranges',
            'opforge.packages.format',
            'opforge.assembler.layout.state',
            'opforge.assembler.source.records',
            'opforge.assembler.prepare.shapes',
            'opforge.assembler.prepare.operand_wrappers',
            'opforge.assembler.prepare.tuples',
            'opforge.assembler.prepare.products',
            'opforge.assembler.prepare.operand_paths',
            'opforge.assembler.layout.dependencies',
            'opforge.assembler.symbols.mutable',
            'opforge.assembler.layout.hunk_references',
            'opforge.assembler.prepare.register_mask',
            'opforge.assembler.prepare.expression',
            'opforge.vm.exprvm.runtime',
            'opforge.vm.encoding.runtime',
            'opforge.vm.value.runtime',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.assembler.layout.dependencies': (
        'native/motorola68000/amigaos/assembler/layout/dependencies.asm',
        'resolve',
        (
            'opforge.packages.format',
            'opforge.platform.memory',
            'opforge.assembler.values.values',
            'opforge.assembler.symbols.bindings',
            'opforge.assembler.prepare.expression',
            'opforge.vm.exprvm.runtime',
            'opforge.assembler.source.records',
            'opforge.assembler.language.repeat_inventory',
            'opforge.assembler.language.repeat_dependencies',
            'opforge.assembler.language.repeat_activation',
            'opforge.assembler.layout.dependency_layout',
            'opforge.vm.prvm.packed_branch',
            'opforge.vm.prvm.packed_loop',
            'opforge.vm.prvm.abi',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.assembler.layout.sections': (
        'native/motorola68000/amigaos/assembler/layout/sections.asm',
        'scan',
        (
            'opforge.packages.format',
            'opforge.assembler.source.records',
            'opforge.assembler.modules.records',
            'opforge.assembler.modules.registry',
            'opforge.assembler.modules.image',
        ),
    ),
    'opforge.assembler.source.control': (
        'native/motorola68000/amigaos/assembler/source/control.asm',
        'begin',
        (
            'opforge.assembler.symbols.preparation_values',
            'opforge.assembler.prepare.frontend',
            'opforge.packages.format',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.language.conditionals',
            'opforge.assembler.language.declaration',
            'opforge.assembler.symbols.imports',
            'opforge.assembler.values.values',
            'opforge.assembler.source.records',
            'opforge.assembler.symbols.materialized_scope',
            'opforge.vm.prvm.packed_loop',
            'opforge.vm.prvm.abi',
        ),
    ),
    'opforge.assembler.language.statement_execution': (
        'native/motorola68000/amigaos/assembler/language/statement_execution.asm',
        'begin',
        (
            'opforge.platform.memory',
            'opforge.packages.format',
            'opforge.assembler.source.records',
            'opforge.assembler.language.statements',
            'opforge.assembler.language.statement_session',
            'opforge.assembler.language.statement_call',
            'opforge.assembler.language.statement_tail',
            'opforge.assembler.language.statement_arguments',
            'opforge.assembler.language.templates',
            'opforge.assembler.prepare.tokenizer_capsule',
            'opforge.vm.prvm.statement_abi',
        ),
    ),
    'opforge.assembler.modules.provider': (
        'native/motorola68000/amigaos/assembler/modules/provider.asm',
        'begin',
        (
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.lexical_store',
            'opforge.assembler.symbols.binding_records',
            'opforge.assembler.modules.interface_store',
            'opforge.assembler.modules.semantic_exports',
            'opforge.assembler.modules.scope',
            'opforge.platform.memory',
            'opforge.assembler.values.values',
            'opforge.assembler.layout.assembly',
            'opforge.packages.format',
            'opforge.assembler.layout.dependencies',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.modules.remap',
            'opforge.assembler.modules.templates',
            'opforge.assembler.modules.template_names',
            'opforge.vm.exprvm.runtime',
            'opforge.debug.hotspot_profile',
        ),
    ),
    'opforge.assembler.output.plan': (
        'native/motorola68000/amigaos/assembler/output/plan.asm',
        'next',
        (
            'opforge.assembler.layout.sections',
            'opforge.assembler.output.providers',
        ),
    ),
    'opforge.assembler.output.hunk_image': (
        'native/motorola68000/amigaos/assembler/output/hunk_image.asm',
        'validate',
        (
        ),
    ),
    'opforge.packages.loader': (
        'native/motorola68000/amigaos/packages/loader.asm',
        'acquire',
        (
            'opforge.packages.catalog',
            'opforge.packages.format',
            'opforge.packages.validation',
            'opforge.platform.memory',
        ),
    ),
    'opforge.packages.validation': (
        'native/motorola68000/amigaos/packages/validation.asm',
        'validate',
        (
            'opforge.packages.format',
            'opforge.assembler.layout.state',
            'opforge.platform.memory',
            'opforge.vm.prvm.abi',
            'opforge.vm.prvm.packed_branch',
            'opforge.vm.prvm.packed_declaration',
            'opforge.vm.prvm.packed_text',
            'opforge.vm.prvm.packed_metadata',
            'opforge.vm.prvm.statement_abi',
            'opforge.vm.prvm.statement_compile',
            'opforge.vm.prvm.statement_match',
            'opforge.vm.prvm.statement_head',
            'opforge.vm.prvm.operand_surface',
        ),
    ),
    'opforge.vm.exvm.runtime': (
        'native/motorola68000/amigaos/vm/exvm/runtime.asm',
        'compile',
        (
            'opforge.vm.tkvm.abi',
            'opforge.assembler.source.records',
            'opforge.vm.exprvm.runtime',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.vm.exprvm.runtime': (
        'native/motorola68000/amigaos/vm/exprvm/runtime.asm',
        'configureStringProvider',
        (
            'opforge.vm.exprvm.i64_math',
        ),
    ),
    'opforge.vm.exprvm.values_runtime': (
        'native/motorola68000/amigaos/vm/exprvm/values_runtime.asm',
        'evaluate',
        (
            'opforge.assembler.values.values',
            'opforge.assembler.values.records',
            'opforge.assembler.values.structs',
            'opforge.assembler.symbols.bindings',
            'opforge.platform.memory',
            'opforge.vm.exprvm.runtime',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.vm.exprvm.i64_math': (
        'native/motorola68000/amigaos/vm/exprvm/i64_math.asm',
        'multiplyV1',
        (
        ),
    ),
    'opforge.vm.prvm.runtime': (
        'native/motorola68000/amigaos/vm/prvm/runtime.asm',
        'prvmRun68000',
        (
            'opforge.vm.prvm.abi',
            'opforge.vm.prvm.request',
            'opforge.vm.prvm.macro_runtime',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.vm.tkvm.runtime': (
        'native/motorola68000/amigaos/vm/tkvm/runtime.asm',
        'tkvmRun68000',
        (
            'opforge.vm.tkvm.abi',
            'opforge.vm.tkvm.state',
            'opforge.vm.tkvm.char_predicates',
            'opforge.vm.tkvm.scanner',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.vm.encoding.runtime': (
        'native/motorola68000/amigaos/vm/encoding/runtime.asm',
        'semantic',
        (
            'opforge.packages.format',
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.vm.value.runtime': (
        'native/motorola68000/amigaos/vm/value/runtime.asm',
        'execute',
        (
            'opforge.debug.runtime_profile',
        ),
    ),
    'opforge.cli.entry': (
        'native/motorola68000/amigaos/cli/entry.asm',
        'start',
        (
            'opforge.assembler.api',
            'opforge.cli.arguments',
            'opforge.cli.input',
            'opforge.cli.environment',
            'opforge.cli.target',
            'opforge.library.interface',
        ),
    ),
    'opforge.assembler.symbols.lexical_store': (
        'native/motorola68000/amigaos/assembler/symbols/lexical_store.asm',
        'configure',
        (
            'opforge.platform.memory',
            'opforge.assembler.symbols.binding_records',
            'opforge.platform.paged_store',
            'opforge.assembler.symbols.name_paths',
        ),
    ),
    'opforge.assembler.symbols.name_paths': (
        'native/motorola68000/amigaos/assembler/symbols/name_paths.asm',
        'resolveBelow',
        (
            'opforge.assembler.symbols.binding_records',
            'opforge.platform.memory',
            'opforge.platform.paged_store',
        ),
    ),
    'opforge.assembler.output.artifacts': (
        'native/motorola68000/amigaos/assembler/output/artifacts.asm',
        'configure',
        (
            'opforge.assembler.layout.assembly',
            'opforge.assembler.layout.sections',
            'opforge.assembler.output.hunk_image',
            'opforge.assembler.output.hunk_stream',
            'opforge.assembler.output.hunk_debug',
            'opforge.assembler.output.hunk_library',
            'opforge.assembler.output.destinations',
            'opforge.assembler.output.map_geometry',
            'opforge.assembler.output.map_text',
            'opforge.assembler.prepare.geometry_names',
            'opforge.assembler.output.plan',
            'opforge.assembler.output.io',
            'opforge.assembler.output.records',
            'opforge.assembler.output.spans',
            'opforge.assembler.output.flat',
            'opforge.assembler.prepare.metadata',
            'opforge.assembler.output.metadata',
            'opforge.platform.files',
            'opforge.platform.memory',
            'opforge.debug.memory_profile',
            'opforge.assembler.output.listing_text',
            'opforge.assembler.output.ordinal_sort',
            'opforge.assembler.source.listing_rows',
            'opforge.platform.paged_store',
        ),
    ),
    'opforge.assembler.modules.interfaces': (
        'native/motorola68000/amigaos/assembler/modules/interfaces.asm',
        'beginRoot',
        (
            'opforge.platform.memory',
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.modules.provider',
            'opforge.assembler.modules.registry',
            'opforge.assembler.modules.interface_store',
            'opforge.assembler.modules.object_store',
            'opforge.assembler.modules.assembly_interface',
            'opforge.assembler.modules.semantic_exports',
            'opforge.assembler.modules.templates',
            'opforge.assembler.modules.template_names',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.values.values',
        ),
    ),
    'opforge.assembler.modules.incremental': (
        'native/motorola68000/amigaos/assembler/modules/incremental.asm',
        'begin',
        (
            'opforge.assembler.symbols.preparation_values',
            'opforge.platform.memory',
            'opforge.platform.files',
            'opforge.assembler.modules.registry',
            'opforge.assembler.modules.object_store',
            'opforge.assembler.modules.image',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.prepare.sections',
            'opforge.assembler.values.values',
            'opforge.packages.format',
            'opforge.assembler.source.paths',
        ),
    ),
    'opforge.assembler.source.paths': (
        'native/motorola68000/amigaos/assembler/source/paths.asm',
        'resolve',
        (
        ),
    ),
    'opforge.assembler.source.captures': (
        'native/motorola68000/amigaos/assembler/source/captures.asm',
        'append',
        (
            'opforge.assembler.source.capture',
            'opforge.assembler.prepare.frontend',
            'opforge.platform.memory',
            'opforge.platform.paged_store',
        ),
    ),
    'opforge.assembler.source.record_sink': (
        'native/motorola68000/amigaos/assembler/source/record_sink.asm',
        'append',
        (
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.source.records',
            'opforge.platform.memory',
            'opforge.platform.paged_store',
        ),
    ),
    'opforge.assembler.source.replay': (
        'native/motorola68000/amigaos/assembler/source/replay.asm',
        'span',
        (
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.source.captures',
            'opforge.assembler.source.capture',
            'opforge.assembler.source.control',
            'opforge.assembler.source.record_sink',
            'opforge.vm.prvm.abi',
            'opforge.platform.memory',
            'opforge.debug.memory_profile',
            'opforge.assembler.source.listing_rows',
        ),
    ),
    'opforge.assembler.modules.producer': (
        'native/motorola68000/amigaos/assembler/modules/producer.asm',
        'compile',
        (
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.source.replay',
            'opforge.assembler.source.acquisition',
            'opforge.assembler.source.record_sink',
            'opforge.assembler.modules.compiler',
            'opforge.assembler.modules.interfaces',
            'opforge.assembler.modules.image',
            'opforge.assembler.modules.registry',
            'opforge.assembler.modules.admission',
            'opforge.assembler.modules.bindings',
            'opforge.assembler.modules.assembly_interface',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.imports',
            'opforge.assembler.symbols.lexical_store',
            'opforge.assembler.symbols.binding_records',
            'opforge.assembler.layout.sections',
            'opforge.assembler.prepare.sections',
            'opforge.assembler.source.records',
            'opforge.assembler.source.captures',
            'opforge.assembler.source.paths',
            'opforge.platform.memory',
            'opforge.packages.format',
            'opforge.vm.prvm.abi',
            'opforge.assembler.modules.interface_store',
            'opforge.assembler.modules.provider',
            'opforge.assembler.modules.records',
        ),
    ),
    'opforge.assembler.source.acquisition': (
        'native/motorola68000/amigaos/assembler/source/acquisition.asm',
        'readSelected',
        (
            'opforge.assembler.source.captures',
            'opforge.assembler.source.records',
            'opforge.assembler.source.capture',
            'opforge.assembler.source.line_input',
            'opforge.assembler.source.paths',
            'opforge.assembler.source.file_data',
            'opforge.assembler.source.declarations',
            'opforge.assembler.source.replay',
            'opforge.assembler.source.record_sink',
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.modules.configuration',
            'opforge.assembler.language.conditionals',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.symbols.scope_layout',
            'opforge.packages.format',
            'opforge.vm.prvm.abi',
            'opforge.vm.prvm.macro_runtime',
            'amigaos.dos.interface',
            'opforge.platform.memory',
        ),
    ),
    'opforge.assembler.source.program': (
        'native/motorola68000/amigaos/assembler/source/program.asm',
        'run',
        (
            'opforge.platform.memory',
            'opforge.assembler.prepare.frontend',
            'opforge.assembler.modules.graph',
            'opforge.assembler.modules.configuration',
            'opforge.assembler.source.acquisition',
            'opforge.assembler.source.captures',
            'opforge.assembler.source.capture',
            'opforge.assembler.source.declarations',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.lexical_store',
            'opforge.assembler.symbols.binding_records',
            'amigaos.dos.interface',
            'opforge.assembler.symbols.imports',
        ),
    ),
    'opforge.assembler.modules.configuration': (
        'native/motorola68000/amigaos/assembler/modules/configuration.asm',
        'captureRole',
        (
            'opforge.assembler.symbols.preparation_values',
            'opforge.assembler.source.capture',
            'opforge.assembler.source.records',
            'opforge.assembler.symbols.scope_layout',
            'opforge.assembler.symbols.scopes',
            'opforge.assembler.language.conditionals',
            'opforge.assembler.modules.graph',
            'opforge.assembler.symbols.imports',
            'opforge.assembler.modules.bindings',
            'opforge.platform.memory',
            'opforge.vm.prvm.abi',
            'opforge.vm.prvm.statement_abi',
        ),
    ),
    'opforge.assembler.modules.template_format': (
        'native/motorola68000/amigaos/assembler/modules/template_format.asm',
        'validate',
        (
            'opforge.assembler.language.templates',
            'opforge.assembler.modules.template_names',
            'opforge.assembler.modules.statement_image',
            'opforge.platform.memory',
            'opforge.assembler.modules.semantic_exports',
        ),
    ),
    'opforge.vm.prvm.operand_surface': ('native/motorola68000/amigaos/vm/prvm/operand_surface.asm', 'run', ('opforge.vm.prvm.abi', 'opforge.vm.prvm.request')),
    'opforge.assembler.prepare.operand_surface': ('native/motorola68000/amigaos/assembler/prepare/operand_surface.asm', 'line', ('opforge.packages.format', 'opforge.assembler.source.records', 'opforge.assembler.prepare.operand_binding', 'opforge.assembler.prepare.nested_operands', 'opforge.vm.prvm.abi', 'opforge.vm.prvm.operand_surface')),
}
# Reviewed source closures, not an automatically accepted refresh baseline.
# Each digest covers the ordered repository-relative file names and full texts.
# Counts summarize static definitions; all gates are included, macros unexpanded.
SNAPSHOTS = {'opforge.assembler.symbols.preparation_values': ('17b654f8d87e9685a939ca5497083e1d2ae4e86d24263d5110e283f6e908fc2f', 18, 6, ('front_code', 'code'), 15),
 'opforge.assembler.driver': ('8869e915ecd065884790e968774bcf8c531956bfcfb63626c57c161273f72975', 109, 83, ('code', 'data', 'bss', 'bss', 'data', 'code'), 232),
 'opforge.assembler.prepare.frontend': ('95b3560e8243532ab7d2db62d6b48d7749fb3561f1165753ed08b1ef6945033b', 210, 62, ('bss', 'front_code', 'code', 'data', 'bss', 'data'), 235),
 'opforge.assembler.prepare.prepare': ('56dc23ed515216b139d5775cf41aaaf5779a3922a3771c3e2ce550395a9e0250', 15, 12, ('front_code', 'code', 'bss'), 7),
 'opforge.assembler.prepare.operand_binding': ('a238dab6f73ff681a008e36ef125035787658dfbcefc4aa95bfd9f506283f3ab', 31, 10, ('code',), 78),
 'opforge.assembler.prepare.expression': ('8bfb7c208cd697441d4cfd13a675ff3e13a8f3c70899ad7661a62b117359782e', 31, 14, ('front_code', 'code', 'bss'), 75),
 'opforge.assembler.symbols.imports': ('6daeb0ab6faacdac3b27e2d6cdc1896f0e4f4655aba2c0de5e9bda630a51f722', 89, 17, ('front_code', 'code', 'data'), 91),
 'opforge.assembler.prepare.data': ('7c922fd4b6cc1649a0767c506d36e6f015c625fbbab54410a03dec039a177cc2',
                                    1,
                                    8,
                                    ('front_code', 'code', 'bss'),
                                    1),
 'opforge.assembler.layout.assembly': ('85c076db4db09a028869d92d12c485c39211bcb04eef59f803097b0c1c4b98ee', 77, 43, ('bss', 'code'), 102),
 'opforge.assembler.layout.encoding': ('f894e4830270ba124c1a117da387e3d4b084fccc18ef9cdfd4dc34150bd874fa', 72, 23, ('bss', 'code'), 82),
 'opforge.assembler.layout.dependencies': ('b6572bf5abc7f4ef67e6587440cd14c45e47bb40d7cc442822dd89309e9f85e3', 17, 17, ('bss', 'code'), 17),
 'opforge.assembler.layout.sections': ('05baaa06f92a0041b5a4d4493f9d4cd71d7cb633507559e3e997534c8d870a44', 18, 6, ('code',), 10),
 'opforge.assembler.source.control': ('210cd3560bc1e21ec9a26221347cb9bdddc768e1bd8b01ea3cb2d4c8cceb32a5', 27, 15, ('front_code', 'code'), 14),
 'opforge.assembler.language.statement_execution': ('2533b30ae41ab3b2322c9ebe29dd51b703bf5cc5987f965abb6605051fa6ce00', 11, 14, ('bss', 'front_code', 'code'), 19),
 'opforge.assembler.modules.provider': ('f02cf23edf9929ee7b3524adee41dcbce1a9200993bb50ac666c23f0fa6262c2', 31, 18, ('code',), 23),
 'opforge.assembler.output.plan': ('7a48c48825a75d694308d1886149b79387b472f1d2b08473dfe776b638e89a1a', 3, 5, ('code',), 5),
 'opforge.assembler.output.hunk_image': ('1256749b9f1246960896cbb85c9cc4825e3c8032bc80d338374a9f5b6de52d91', 6, 0, ('code', 'hunk_image_code', 'code'), 12),
 'opforge.packages.loader': ('324a923ac1366385af4626cde4ffa758668eea3848f4d3572babf1819daf2bbb', 10, 8, ('code', 'bss'), 27),
 'opforge.packages.validation': ('783f4a244497fc6b371f321d56e51a15c251c472352d9c11e5ead77b75a448a6', 8, 15, ('code',), 13),
 'opforge.vm.exvm.runtime': ('31fc864105d4d29a9b87ff41d60b58ac1316c1bf96492771a957716fa4a98611', 36, 4, ('code', 'data'), 158),
 'opforge.vm.exprvm.runtime': ('6a1b2e6bdf245b267cb1dee0c213fe916c31bd617d6f0b9c451cf9774059e06c', 5, 1, ('code', 'bss'), 2),
 'opforge.vm.exprvm.i64_math': ('4687693b54bb682fe512ced3f588b5fa689a2f3ae27b629e90a66636f7949269',
                                4,
                                0,
                                ('code',),
                                0),
 'opforge.vm.prvm.runtime': ('50cbe5af5088dd5a17e46977a0b81bbaee546c78c046b9add95864edb6b0b5b1', 26, 4, ('data', 'code'), 33),
 'opforge.vm.tkvm.runtime': ('97b8639620cd125b09e95533bdbc9f4983d9256d56df8a165fc7a18f572a54da', 8, 6, ('code',), 35),
 'opforge.vm.encoding.runtime': ('61443c9ccc4f3f1c0ace67484212126b3bec184ef95a139982509adf0ee43e67', 25, 2, ('data', 'code'), 17),
 'opforge.vm.value.runtime': ('166c482c99d0e880a146f082833c423987bf040cf826d6e35592dcfb88133def', 5, 1, ('code',), 4),
 'opforge.cli.entry': ('f4e983fe3437bf41f16e5573bdb0132d73d3fb5b7fc6eeec9c86d75733dc92c9', 2, 9, ('code', 'data', 'bss'), 21),
 'opforge.assembler.symbols.lexical_store': ('c11b0a7f9cb041e90d1d87696a7acc1918cd22f5f5e820f18c2fb2b210bab126', 30, 4, ('front_code', 'code'), 29),
 'opforge.assembler.symbols.name_paths': ('4fb145de4330207dd3fc1635ba6e5120480d4db4612edc70bc5606c264ba1e22', 23, 3, ('front_code', 'code'), 18),
 'opforge.assembler.output.artifacts': ('334d69622c951246b4db1252ccb3c4e908fc15dda3464f98a1dfa3d9ff1681fc', 55, 30, ('code',), 74),
 'opforge.assembler.modules.interfaces': ('ba69183e0a9d62a980cc0389515abe95c15eba1fc3d12bea35ae02fe3c5829b0', 25, 13, ('code',), 17),
 'opforge.assembler.modules.incremental': ('08cc179639b64702a89bb49aa2fa3f0213df2da5f8e95acbd7c597f576078219', 82, 21, ('code', 'data'), 40),
 'opforge.assembler.source.paths': ('592ca573bd4e5ffb7d5a284c17a74f26249bddb8d9f1671d309792684a97e693',
                                    10,
                                    0,
                                    ('front_code', 'code'),
                                    0),
 'opforge.assembler.source.captures': ('be8a06afe66b74aba95a55c24ffb36b9bf83df1158c7fd6dc6171c672270e2c6', 15, 4, ('front_code', 'code'), 13),
 'opforge.assembler.source.record_sink': ('68df042adba3a349cffadb280a28b564ea8b80a9773d88a3abf5ea9b32403b0a', 10, 6, ('front_code', 'code'), 37),
 'opforge.assembler.source.replay': ('f53f8c611212e09e4b2c23084be4e4dfd1c8c6d7bc66b5f96137210366fcc110', 63, 17, ('front_code', 'code'), 58),
 'opforge.assembler.modules.producer': ('e9781958f463d03f3e8871c942ae65f67032e6a627902b9da03536b22717396b', 23, 27, ('code',), 10),
 'opforge.assembler.source.acquisition': ('5ae0278ced2904e4c679519db100c7e321c48d7e33a96664ddf32679c1dd99b7', 67, 33, ('front_code', 'code', 'data'), 64),
 'opforge.assembler.source.program': ('ffc8389fce2d46df306373993354ef95e8e9c9b4e59b9f9469cf2dd3e63ea6c5', 61, 19, ('front_code', 'code'), 32),
 'opforge.assembler.modules.template_format': ('9b7341975c7ade5b6a9b166ab8b06605725044f7d9729aba3d6a94967536ef2a', 1, 5, ('code',), 1),
 'opforge.vm.exprvm.values_runtime': ('48f766823f302cc8b6c57ec9326c06149d13f314e6000d55a2c04c774009f08c', 32, 7, ('code', 'data'), 79),
 'opforge.assembler.modules.configuration': ('23ab99e35dc6a6888014ee792c543601de4b4530107e814ae166df5be541a84e', 23, 14, ('code',), 17),
 'opforge.vm.prvm.operand_surface': ('a3db2cac9daf2e36df08c88a4545cd158921252ef3122c769952e5999adb5837', 4, 3, ('code',), 20),
 'opforge.assembler.prepare.operand_surface': ('a7a9ee050c1084fdd29ad47e12e8937b872e8dab40488b628c14fce8e5325cdf', 4, 6, ('front_code', 'code'), 2)}


@dataclass
class SourceSurface:
    """Unique literal source files owned by one module, in traversal order."""

    sources: dict[str, str]
    blocks: list[str]
    imports: list[str]
    sections: list[str]
    diagnostics: list[str]

    def snapshot(self) -> tuple[str, int, int, tuple[str, ...], int]:
        digest = hashlib.sha256()
        for path, text in self.sources.items():
            digest.update(path.encode() + b"\0" + text.encode() + b"\0")
        return (digest.hexdigest(), len(self.blocks), len(self.imports),
                tuple(self.sections), len(self.diagnostics))


def extract_inventory(source_text: str) -> tuple[list[str], list[str], list[str], list[str]]:
    """Static definitions, including both conditional arms; not assembled output.

    Macro bodies are hashed but are not module routines/imports/sections. Their
    dependencies are covered by the source hash, not simulated expansion.
    Diagnostic matches are lexical review hints, not reachable error paths.
    """
    blocks, imports, sections, diagnostics = [], [], [], []
    macro_depth = 0
    for number, line in enumerate(source_text.splitlines(), 1):
        if re.search(r"(?:diag|debug|error|event|status)", line, re.IGNORECASE):
            diagnostics.append(f"{number}: {line.strip()}")
        if re.match(r"^\s*[A-Za-z_][A-Za-z0-9_]*\s+\.macro\b", line, re.IGNORECASE):
            macro_depth += 1
        elif re.match(r"^\s*\.endmacro\b", line, re.IGNORECASE):
            macro_depth -= 1
            if macro_depth < 0:
                raise ValueError("unmatched .endmacro")
        elif not macro_depth:
            match = re.match(r"^([A-Za-z_][A-Za-z0-9_]*)\s+\.block\b", line, re.IGNORECASE)
            if match:
                blocks.append(match[1])
            match = re.match(r"^\s*\.use\s+([^\s;]+)", line, re.IGNORECASE)
            if match:
                imports.append(match[1])
            match = re.match(r"^\s*\.section\s+([^,\s]+)", line, re.IGNORECASE)
            if match:
                sections.append(match[1])
    if macro_depth:
        raise ValueError("unclosed .macro")
    return blocks, imports, sections, diagnostics


def source_surface(relative: str, root: Path = ROOT) -> SourceSurface:
    """Follow literal includes relative to their including file, fail closed.

    Both conditional arms are covered; template-local includes require review.
    Files are inventoried once per module; this describes ownership, not include
    execution counts. Dynamic includes need an explicit audit design, not a
    silent omission. Imported modules retain their own ownership boundaries.
    """
    surface = SourceSurface({}, [], [], [], [])
    active: list[str] = []
    root = root.resolve()

    def visit(path: Path) -> None:
        path = path.resolve()
        try:
            name = path.relative_to(root).as_posix()
        except ValueError as error:
            raise ValueError(f"include outside repository: {path}") from error
        if name in active:
            raise ValueError("include cycle: " + " -> ".join(active + [name]))
        if name in surface.sources:
            return
        if not path.is_file():
            raise ValueError(f"missing source/include: {name}")
        text = path.read_text(encoding="utf-8")
        surface.sources[name] = text
        blocks, imports, sections, diagnostics = extract_inventory(text)
        surface.blocks.extend(blocks)
        surface.imports.extend(imports)
        surface.sections.extend(sections)
        surface.diagnostics.extend(f"{name}:{item}" for item in diagnostics)
        active.append(name)
        macro_depth = 0
        for number, line in enumerate(text.splitlines(), 1):
            if re.match(r"^\s*[A-Za-z_][A-Za-z0-9_]*\s+\.macro\b", line, re.IGNORECASE):
                macro_depth += 1
            elif re.match(r"^\s*\.endmacro\b", line, re.IGNORECASE):
                macro_depth -= 1
            if not re.match(r"^\s*\.include\b", line, re.IGNORECASE):
                continue
            if macro_depth:
                raise ValueError(f"{name}:{number}: template-local include needs explicit audit")
            match = re.fullmatch(r'\s*\.include\s+"([^"\n]+)"\s*(?:;.*)?', line, re.IGNORECASE)
            if not match:
                raise ValueError(f"{name}:{number}: unsupported nonliteral include")
            visit(path.parent / match[1])
        active.pop()

    visit(root / relative)
    surface.imports = list(dict.fromkeys(surface.imports))
    return surface


def inventory_section(module: str, relative: str, entry: str, surface: SourceSurface) -> str:
    """Canonical reviewed facts; prose about responsibilities stays in the intro."""
    def names(items: list[str]) -> str:
        return ", ".join(f"`{item}`" for item in items) if items else "(none)"

    includes = list(surface.sources)[1:]
    return (f"## `{module}`\n\nSource: `{relative}`\n\n"
            f"Entry: `{entry}`. Static routines: {len(surface.blocks)}. "
            f"Possible imports: {len(surface.imports)}. "
            f"Section declarations: {names(surface.sections)}.\n\n"
            f"Literal include closure ({len(includes)} files): {names(includes)}.\n\n"
            f"Routines: {names(surface.blocks)}.\n\n"
            f"Imports: {names(surface.imports)}.\n")


def validate(root: Path = ROOT) -> list[str]:
    inventory = root / INVENTORY.relative_to(ROOT)
    errors: list[str] = []
    if not inventory.exists():
        return [f"missing inventory: {inventory.relative_to(root)}"]
    inventory_text = inventory.read_text(encoding="utf-8")
    sections = re.findall(r"^## `([^`]+)`\n(.*?)(?=^## |\Z)",
                          inventory_text, re.MULTILINE | re.DOTALL)
    documented = {module: f"## `{module}`\n{body}" for module, body in sections}
    if len(documented) != len(sections):
        errors.append("duplicate inventory module section")
    for module, (relative, entry, imports) in TARGETS.items():
        try:
            surface = source_surface(relative, root)
        except ValueError as error:
            errors.append(f"{module}: {error}")
            continue
        source_text = surface.sources[relative]
        declarations = re.findall(r"^\s*\.module\s+([^\s;]+)", source_text, re.MULTILINE)
        if declarations != [module]:
            errors.append(f"{module}: source module declaration missing or mismatched")
        if entry not in surface.blocks:
            errors.append(f"{module}: representative routine `{entry}` missing")
        if documented.get(module, "").strip() != inventory_section(module, relative, entry, surface).strip():
            errors.append(f"{module}: documented source surface drifted")
        for imported in imports:
            if imported not in surface.imports:
                errors.append(f"{module}: expected import `{imported}` missing")
        actual = surface.snapshot()
        expected = SNAPSHOTS[module]
        if actual[0] != expected[0]:
            errors.append(f"{module}: source/include changed; review before refreshing the inventory")
        if actual[1:] != expected[1:]:
            errors.append(f"{module}: routine/import/state/diagnostic inventory drifted")
    if set(documented) != set(TARGETS):
        errors.append("inventory module set differs from audited targets")
    return errors


def report(root: Path = ROOT) -> None:
    """Print the checked inventory and file-qualified diagnostic review hints."""
    for module, (relative, entry, _imports) in TARGETS.items():
        surface = source_surface(relative, root)
        print(inventory_section(module, relative, entry, surface))
        print("Lexical diagnostic mentions:")
        for diagnostic in surface.diagnostics:
            print(f"- {diagnostic}")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--staged", action="store_true", help="Accepted for gate composition; the complete inventory is always checked.")
    parser.add_argument("--report", action="store_true", help="print the complete source inventory after validation")
    args = parser.parse_args()
    errors = validate(args.root)
    if errors:
        print("native runtime boundary inventory: FAIL")
        for error in errors:
            print(f"  - {error}")
        return 1
    print("native runtime boundary inventory: PASS")
    if args.report:
        report(args.root)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
