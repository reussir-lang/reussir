//! Source kernels must lower exclusively to tensor SSA and StableHLO control flow.
use std::sync::Arc;

use reussir_backend::melior::ir::operation::{OperationLike, OperationRef, WalkOrder, WalkResult};
use reussir_backend::pipeline::{LoweringOptions, run_lowering_pipeline};
use reussir_codegen::lower::{LinkagePolicy, lower_program};
use reussir_codegen::source::SourceCache;
use reussir_core::full::mono::monomorphize;
use reussir_core::semi::{ctxt::PackageFile, elaborate, elaborate_package};
use reussir_core::{in_arena, surface};
use reussir_syntax::Interner;
#[path = "../src/testing.rs"]
mod testing;

fn lower(source: &str) -> Result<String, String> {
    let context = testing::context();
    in_arena(|tcx| {
        let interner = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
        let parse = reussir_syntax::parse_with_interner(source, interner.clone());
        assert!(parse.ok(), "parse errors: {:?}", parse.errors);
        let program = surface::program(&parse.root);
        let elab = elaborate(tcx, &program, &interner);
        assert!(!elab.has_errors(), "elaboration errors: {:?}", elab.reports);
        let (program, reports) = monomorphize(&elab.mono_input());
        assert!(reports.is_empty(), "mono errors: {reports:?}");
        let module = lower_program(&context, tcx, &program, None, None, LinkagePolicy::Jit, &[])
            .map_err(|e| e.to_string())?;
        assert!(
            module.as_operation().verify(),
            "invalid kernel IR: {}",
            module.as_operation()
        );
        Ok(module.as_operation().to_string())
    })
}
fn enabled() -> bool {
    reussir_backend::features::enabled("openxla")
}

#[test]
fn outlines_launches_and_preserves_configuration() {
    let source = include_str!("../../../tests/integration/frontend/kernel_launch.rr");
    let result = lower(source);
    if !enabled() {
        assert!(result.unwrap_err().contains("the `openxla` feature"));
        return;
    }
    let text = result.unwrap();
    for expected in [
        "ifrt.Call",
        "reussir.array.to_ifrt",
        "reussir.array.from_ifrt",
        "reussir.disable_donation",
        "reussir.backend_optimization_level",
        "reussir.constant_inputs = array<i32: 2>",
        "tensor<ui64>",
    ] {
        assert!(text.contains(expected), "missing {expected}: {text}");
    }
    assert_eq!(text.matches("module @_reussir_launch_").count(), 4);
    assert_eq!(text.matches("ifrt.Call").count(), 7);
}

#[test]
fn deduplicates_launches_by_callee_and_sharding_with_callee_locations() {
    if !enabled() {
        return;
    }
    let caller = "\
pub mod kernels;
#[placement(devices = \"0\")] #[launch(donation = \"none\")] pub struct [value] NoDonate {}
#[placement(devices = \"0,1\", sharding = \"#ifrt.sharding_param<1 to [0] on 2>\")] pub struct [value] Rep {}
#[placement(devices = \"0,1\", sharding = \"#ifrt.sharding_param<2 to [0] on 2>\")] pub struct [value] Shd {}
pub fn a(x: DevArray<[i64; 4]>) -> DevArray<[i64; 4]> { core::intrinsic::pjrt::launch(kernels::bump, x) }
pub fn b(x: DevArray<[i64; 4]>) -> DevArray<[i64; 4], NoDonate> { core::intrinsic::pjrt::launch<NoDonate>(kernels::bump, x) }
pub fn c(x: DevArray<[i64; 4], Rep>) -> DevArray<[i64; 4], Rep> { core::intrinsic::pjrt::launch<Rep>(kernels::bump, x) }
pub fn d(x: DevArray<[i64; 4], Shd>) -> DevArray<[i64; 4], Shd> { core::intrinsic::pjrt::launch<Shd>(kernels::bump, x) }
";
    let kernels = "\
#[kernel] fn helper(x: Tensor<[i64; 4]>) -> Tensor<[i64; 4]> { x + x }

#[kernel] pub fn bump(x: Tensor<[i64; 4]>) -> Tensor<[i64; 4]> { helper(x) }
";
    let context = testing::context();
    let mut module = in_arena(|tcx| {
        let interner = Arc::new(reussir_syntax::new_threaded_interner());
        let mut keys = interner.clone();
        let pkg = Interner::get_or_intern(&mut keys, "pkg");
        let kmod = Interner::get_or_intern(&mut keys, "kernels");
        let mut src = SourceCache::new();
        let p0 = reussir_syntax::parse_with_interner(caller, interner.clone());
        let p1 = reussir_syntax::parse_with_interner(kernels, interner.clone());
        assert!(p0.ok() && p1.ok(), "{:?} {:?}", p0.errors, p1.errors);
        let (s0, s1) = (surface::program(&p0.root), surface::program(&p1.root));
        let pf = |file, module, program| PackageFile {
            file,
            module,
            program,
        };
        let files = [
            pf(src.add_file("caller.rr", caller), vec![pkg], &s0),
            pf(src.add_file("kernels.rr", kernels), vec![pkg, kmod], &s1),
        ];
        let elab = elaborate_package(tcx, &files, &interner);
        assert!(!elab.has_errors(), "{:?}", elab.reports);
        let (full, reports) = monomorphize(&elab.mono_input());
        assert!(reports.is_empty(), "{reports:?}");
        let link = LinkagePolicy::Jit;
        lower_program(&context, tcx, &full, Some(&src), None, link, &[]).unwrap()
    });
    let root = module.as_operation();
    assert!(root.verify(), "invalid lowered IR: {root}");
    let attr = |op: OperationRef, k| op.attribute(k).ok().map(|a| a.to_string());
    let (mut outlined, mut calls) = (Vec::new(), Vec::new());
    root.walk(WalkOrder::PreOrder, |op| {
        let sym = attr(op, "sym_name");
        match op.name().as_string_ref().as_str() {
            Ok("builtin.module")
                if sym
                    .as_deref()
                    .is_some_and(|s| s.starts_with("\"_reussir_launch_")) =>
            {
                outlined.push(op.location().to_string());
                op.walk(WalkOrder::PreOrder, |inner| {
                    let loc = inner.location().to_string();
                    assert!(!loc.contains("caller.rr"), "leaked caller loc: {loc}");
                    if inner.name().as_string_ref().as_str() == Ok("func.func")
                        && attr(inner, "sym_name").as_deref() == Some("\"main\"")
                    {
                        inner.walk(WalkOrder::PreOrder, |m| {
                            let ml = m.location().to_string();
                            assert!(ml.contains("\"kernels.rr\":3:"), "bad @main loc: {ml}");
                            WalkResult::Advance
                        });
                    }
                    WalkResult::Advance
                });
            }
            Ok("ifrt.Call") => calls.push((
                attr(op, "callee").unwrap(),
                op.location().to_string(),
                op.attribute("reussir.disable_donation").is_ok(),
            )),
            _ => {}
        }
        WalkResult::Advance
    });
    assert_eq!(outlined.len(), 3, "{root}");
    assert!(outlined.iter().all(|l| l.contains("\"kernels.rr\":3:")));
    assert_eq!(calls.len(), 4, "{calls:?}");
    let at = |n| {
        calls
            .iter()
            .find(|c| c.1.contains(&format!("\"caller.rr\":{n}:")))
            .unwrap()
    };
    let (a, b, c, d) = (at(5), at(6), at(7), at(8));
    assert_eq!(a.0, b.0, "unsharded launches must share module");
    assert!(!a.2 && b.2, "donation attr must stay per call");
    assert!(a.0 != c.0 && a.0 != d.0 && c.0 != d.0, "{calls:?}");
    run_lowering_pipeline(&context, &mut module, &LoweringOptions::default()).unwrap();
}
