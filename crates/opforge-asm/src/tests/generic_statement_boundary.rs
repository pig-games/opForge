use super::*;
use types::target_callbacks::{self as audit, Mode};

#[test]
fn generic_directive_resets_line_state_on_fresh_cached_and_prepared_routes() {
    let mut symbols = SymbolTable::new();
    let registry = default_registry();
    let mut asm = AsmLine::with_cpu(&mut symbols, m6502_cpu_id, &registry);
    asm.set_runtime_parse_cache(Some(Default::default()));
    asm.set_collect_runtime_traces(true);
    let source = ".byte $2a";

    for (addr, prepared) in [(0x1000, false), (0x1001, false), (0x1002, true)] {
        assert_eq!(
            asm.process(".byte \"unterminated", 7, 0, 1),
            LineStatus::Error
        );
        assert!(asm.parser_error_ref().is_some(), "{:?}", asm.error());
        assert!(asm.bytes().is_empty());
        let status = if prepared {
            let parsed = crate::repetition::parse_line_for_repetition(&asm, source, 8).unwrap();
            asm.process_cached_runtime_parse(source, 8, addr, 2, parsed, None)
        } else {
            asm.process(source, 8, addr, 2)
        };
        assert_eq!(status, LineStatus::Ok);
        assert_eq!(asm.start_addr(), addr);
        assert_eq!(asm.current_source_text(), Some(source));
        assert_eq!(asm.bytes(), [0x2a]);
        assert!(asm.error().is_none());
        assert!(asm.error_column().is_none());
        assert!(asm.parser_error_ref().is_none());
        let traces = asm.take_runtime_processing_traces();
        assert_eq!(traces.len(), 2);
        assert_eq!((traces[0].0, traces[1].0), (7, 8));
        assert_partitioned_line_trace(&traces[1].1);
    }
}

#[test]
fn runtime_parse_reuse_separates_line_source_cpu_route_and_trace_policy() {
    use crate::line::RuntimeParseCache;
    use crate::repetition::parse_line_for_repetition as parse;
    let cache = Rc::new(std::cell::RefCell::new(RuntimeParseCache::default()));
    let registry = default_registry();
    let mut symbols = SymbolTable::new();
    let mut asm = AsmLine::with_cpu(&mut symbols, m6502_cpu_id, &registry);
    asm.set_runtime_parse_cache(Some(cache.clone()));
    asm.set_collect_runtime_traces(false);
    let source = ".byte $33";
    let first = parse(&asm, source, 8).unwrap();
    let reused = |asm: &AsmLine<'_>| Rc::ptr_eq(&first, &parse(asm, source, 8).unwrap());
    assert_eq!(reused(&asm), RuntimeParseCache::enabled());
    assert!(!Rc::ptr_eq(&first, &parse(&asm, source, 9).unwrap()));
    assert!(!Rc::ptr_eq(&first, &parse(&asm, ".byte $44", 8).unwrap()));

    asm.set_collect_runtime_traces(true);
    let traced = parse(&asm, source, 8).unwrap();
    assert!(!Rc::ptr_eq(&first, &traced));
    assert!(traced.processing_trace.is_some());
    asm.set_collect_runtime_traces(false);
    asm.set_runtime_line_router(Some(make_test_runtime_line_router(ExecutionMode::Vm)));
    assert!(!reused(&asm));
    asm.set_runtime_line_router(None);
    assert_eq!(reused(&asm), RuntimeParseCache::enabled());

    let mut other_symbols = SymbolTable::new();
    let mut other = AsmLine::with_cpu(&mut other_symbols, z80_cpu_id, &registry);
    other.set_runtime_parse_cache(Some(cache.clone()));
    other.set_collect_runtime_traces(false);
    assert!(!reused(&other));
    assert_eq!(reused(&asm), RuntimeParseCache::enabled());
    cache.borrow_mut().clear();
    assert!(!reused(&asm));
}

#[test]
fn runtime_parse_reuse_keeps_lockstep_reports_independent_of_trace_collection() {
    use crate::line::{RuntimeLineParseResult, RuntimeLineRouter};
    use types::lockstep::{
        LockstepCheckpoint, LockstepComparisonCategory, LockstepDivergence, LockstepMatch,
        LockstepStage,
    };
    struct Router;
    impl RuntimeLineRouter for Router {
        fn cache_key(&self) -> Option<String> {
            Some("parse-with-observations".into())
        }

        fn parse_line(
            &self,
            _: &vm::vm_opasm::HierarchyExecutionModel,
            _: &str,
            _: &str,
            line_num: u32,
            _: &RegisterChecker,
            collect: bool,
        ) -> Result<RuntimeLineParseResult, opcore::parser::ParseError> {
            let mut report = LockstepReport::default();
            let request =
                ProcessingRequestKind::Opcore(types::processing::OpcoreRequestKind::Statement);
            let stage = LockstepStage::OpasmStatementParse;
            let category = LockstepComparisonCategory::Ast;
            report.push_match(LockstepMatch {
                stage,
                request: request.clone(),
                category,
            });
            report.push_divergence(LockstepDivergence {
                stage,
                processor_domain: "asm".into(),
                request,
                continuation_head: ContinuationHead::Vm,
                source_line: Some(line_num),
                active_cpu: None,
                active_dialect: None,
                left: LockstepCheckpoint::PortableLineAst {
                    normalized: "left".into(),
                },
                right: LockstepCheckpoint::PortableLineAst {
                    normalized: "right".into(),
                },
                category,
                reason_code: "test".into(),
            });
            Ok((
                opcore::parser::LineAst::Empty,
                opcore::tokenizer::Span::default(),
                None,
                collect.then(LineProcessingTrace::default),
                Some(report),
            ))
        }
    }

    let registry = default_registry();
    let mut symbols = SymbolTable::new();
    let mut asm = AsmLine::with_cpu(&mut symbols, m6502_cpu_id, &registry);
    asm.set_runtime_parse_cache(Some(Default::default()));
    asm.set_runtime_line_router(Some(Rc::new(Router)));
    for collect in [false, true] {
        asm.set_collect_runtime_traces(collect);
        let parsed = crate::repetition::parse_line_for_repetition(&asm, "", 8).unwrap();
        assert!(asm.can_process_cached_runtime_parse(&parsed));
        for pass in [1, 2] {
            asm.process_cached_runtime_parse("", 8, 0, pass, parsed.clone(), None);
            let report = asm.take_runtime_lockstep_report();
            assert_eq!(report.matches().len(), 1);
            assert_eq!(report.divergences().len(), 1);
            assert_eq!(report.divergences()[0].source_line, Some(8));
            assert_eq!(
                asm.take_runtime_processing_traces().len(),
                usize::from(collect)
            );
        }
    }
}

#[test]
fn prepared_statement_replays_with_current_address_and_loop_value() {
    let mut symbols = SymbolTable::new();
    let registry = default_registry();
    let mut asm = AsmLine::with_cpu(&mut symbols, m6502_cpu_id, &registry);
    asm.set_runtime_parse_cache(Some(Default::default()));
    asm.set_collect_runtime_traces(true);
    let source = ".word $ + iteration";
    let parsed = crate::repetition::parse_line_for_repetition(&asm, source, 8).unwrap();

    for (addr, value, expected) in [(0x1200, 3, [3, 0x12]), (0x1600, 5, [5, 0x16])] {
        asm.push_loop_var("iteration", value);
        let status = asm.process_cached_runtime_parse(source, 8, addr, 2, parsed.clone(), None);
        asm.pop_loop_var();
        assert_eq!(status, LineStatus::Ok, "{:?}", asm.error());
        assert_eq!(asm.bytes(), expected);
        let traces = asm.take_runtime_processing_traces();
        assert_eq!(traces.len(), 1);
        assert_eq!(traces[0].0, 8);
        assert_partitioned_line_trace(&traces[0].1);
    }
}

#[test]
fn unknown_dot_statements_never_fall_through_to_cpu_processing() {
    for cpu in [m6502_cpu_id, z80_cpu_id, m68000_cpu_id] {
        for source in [".not_a_directive (1+2)", ".lda 1", ".move (1+2)"] {
            let _audit = audit::install(Mode::Refuse);
            let (status, diagnostic) =
                assemble_line_diagnostic_with_runtime_mode(cpu, source, true);
            assert_eq!(status, LineStatus::Error);
            let diagnostic = diagnostic.expect("shared directive diagnostic");
            assert!(
                diagnostic.message().contains("Unknown directive"),
                "{diagnostic:?}"
            );
            assert!(diagnostic.fixits().is_empty());
            audit::check().unwrap();
            assert!(audit::snapshot().unwrap()["attempts"]
                .as_array()
                .unwrap()
                .is_empty());
        }
    }
}

#[test]
fn generic_directive_expressions_agree_in_rust_vm_lockstep() {
    for cpu in [m6502_cpu_id, z80_cpu_id, m68000_cpu_id] {
        for source in [".byte (1+2)", ".byte #1", ".word (1+2)*3"] {
            let _audit = audit::install(Mode::Refuse);
            let (status, diagnostic) =
                assemble_line_diagnostic_with_runtime_mode(cpu, source, true);
            assert_eq!(status, LineStatus::Ok, "{source}: {diagnostic:?}");
            audit::check().unwrap();
            assert!(audit::snapshot().unwrap()["attempts"]
                .as_array()
                .unwrap()
                .is_empty());
        }
    }
}
