// SPDX-License-Identifier: GPL-3.0-or-later
//! Inspect native .ofm structure. This does not execute source, VMs or templates.
use asm::stored_module::image::{Image, Target};
use clap::Parser;
use serde_json::{json, Value};
use std::path::PathBuf;

#[derive(Parser)]
struct Args {
    /// Native OFMI file. The companion incremental metadata is not interpreted.
    input: PathBuf,
}
fn main() {
    if let Err(error) = run(Args::parse()) {
        eprintln!("{error}");
        std::process::exit(1);
    }
}
fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}
fn run(args: Args) -> Result<(), Box<dyn std::error::Error>> {
    let bytes = std::fs::read(&args.input)?;
    let image = Image::read(&bytes)?;
    let sections: Vec<_> = image
        .sections()
        .enumerate()
        .map(|(ordinal, section)| {
            json!({
                "local_section":ordinal,"name":text(section.name),
                "alignment":section.alignment,"kind":section.kind,
            })
        })
        .collect();
    let fragments: Vec<_> = image
        .blocks()
        .map(|block| {
            json!({
                "local_fragment":block.id.0, "object_offset":block.offset,
                "initialized_bytes":block.bytes, "allocation_extent":block.extent,
                "lexical_owner":block.owner,"local_section":block.section,
                "kind":block.kind,"alignment":block.alignment,
                "alignment_offset":block.alignment_offset,"alignment_fill":block.alignment_fill,
            })
        })
        .collect();
    let fixups: Vec<_> = image
        .relocations()
        .map(|row| {
            let target = match row.target {
                Target::Local(id) => json!({"local_fragment":id.0}),
                Target::Import(id) => json!({"interface_import_ordinal":id.0}),
                Target::Library(id) => json!({"library_import_ordinal":id.0}),
            };
            json!({"fragment":row.block.0,"fragment_offset":row.offset,
            "target":target,"unsigned_addend":row.addend,"span":row.span,
            "program":row.program,"arguments":row.arguments})
        })
        .collect();
    let mut interface = Value::Null;
    if let Some(stored_interface) = image.interface() {
        let h = stored_interface.header();
        let mut dependencies = Vec::new();
        for ordinal in 0..h.dependency_count() {
            dependencies.push(
                json!({"ordinal":ordinal,"object_filename":text(h.dependency_name(ordinal)?)}),
            );
        }
        let mut imports = Vec::new();
        for ordinal in 0..h.import_count() {
            let row = h.import(ordinal)?;
            imports.push(json!({"ordinal":ordinal,"dependency_ordinal":row.dependency(),"provider_entity":row.entity()}));
        }
        let values = stored_interface.values();
        let exports: Vec<_> = values
            .exports()
            .map(|row| {
                json!({
                    "provider_entity":row.id,"name":text(row.name),"kind":row.kind,
                    "low":row.low,"high":row.high,"provenance":row.provenance,
                })
            })
            .collect();
        let members: Vec<_> = values
            .members()
            .map(|row| json!({"local_member":row.id,"name":text(row.name)}))
            .collect();
        let mut templates = Value::Null;
        if h.binding_count() != 0 || h.template_count() != 0 {
            let stored = stored_interface.templates();
            let bindings: Vec<_> = stored.bindings().map(|row| json!({
                "capsule_local_id":row.id,"namespace":row.namespace,"name":text(row.name),
                "value_entity":row.value_entity,"template_entity":row.template_entity,
                "value_origin":row.value_dependency,"template_origin":row.template_dependency,
            })).collect();
            let rows: Vec<_> = stored
                .rows()
                .map(|row| {
                    json!({
                        "capsule_local_name":row.name,"provider_entity":row.entity,
                        "visibility":row.visibility,"capsule_bytes":row.capsule.len(),
                        "statement_bytes":row.statement.map_or(0, |s| s.len()),
                    })
                })
                .collect();
            templates = json!({"declaration_base":stored.base(),"origin_domain":"0=self; n=dependency ordinal n-1", "bindings":bindings,"templates":rows});
        }
        interface = json!({"dependencies":dependencies,"imports":imports,"exports":exports,
            "members":members,"value_arena_bytes":values.arena().len(),"templates":templates});
    }
    println!(
        "{}",
        serde_json::to_string_pretty(&json!({
            "file":args.input,"format":"OFMI","bytes":bytes.len(),
            "validation":"bounded structural reader; value cells and VM/template programs are not executed or fully validated",
            "module_identity":"not persisted as a qualified name in OFMI; filename is a storage locator",
            "configuration_identity":"unavailable here; kept by the companion incremental metadata",
            "reachability_reasons":"unavailable; not retained in this object",
            "ownership":"views borrow this file buffer; linked payloads are separately owned",
            "reset_selector":image.reset(),"sections":sections,
            "fragments":fragments,"fixups":fixups,"interface":interface,
        }))?
    );
    Ok(())
}
