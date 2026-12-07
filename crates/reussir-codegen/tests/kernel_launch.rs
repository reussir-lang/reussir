//! Source kernels must lower exclusively to tensor SSA and StableHLO control flow.
use reussir_backend::melior::ir::operation::OperationLike;
use reussir_codegen::lower::{CodegenUnit, LinkagePolicy, lower_program, lower_unit};
use reussir_core::full::{mir::build::parse_program, mono::monomorphize};
use reussir_core::{in_arena, semi::elaborate, surface};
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
}

#[test]
fn validates_generic_and_mir_launch_constants() {
    let ok = "\
#[placement(devices = \"0\")] #[launch(constants = \"0\")] pub struct [value] C0 {}
#[kernel] fn take<T>(n: T) -> Tensor<[i64; 4]> { core::intrinsic::tensor::fill(0) }
pub fn ok(n: DevArray<i64>) -> DevArray<[i64; 4], C0> { core::intrinsic::pjrt::launch<C0>(take<i64>, n) }";
    if enabled() {
        assert!(
            lower(ok)
                .unwrap()
                .contains("reussir.constant_inputs = array<i32: 0>")
        );
    }
    let bad = "\
#[placement(devices = \"0\")] #[launch(constants = \"0\")] pub struct [value] C0 {}
#[placement(devices = \"0\")] #[launch(constants = \"5\")] pub struct [value] C5 {}
#[kernel] fn id(x: Tensor<f32>) -> Tensor<f32> { x }
fn wrap<P>(x: DevArray<f32, P>) -> DevArray<f32, P> { core::intrinsic::pjrt::launch<P>(id, x) }
pub fn a(x: DevArray<f32, C0>) -> DevArray<f32, C0> { wrap<C0>(x) }
pub fn b(x: DevArray<f32, C5>) -> DevArray<f32, C5> { wrap<C5>(x) }";
    let (ctx, link) = (testing::context(), LinkagePolicy::Jit);
    in_arena(|tcx| {
        let i = std::sync::Arc::new(reussir_syntax::new_threaded_interner());
        let p = reussir_syntax::parse_with_interner(bad, i.clone());
        let elab = elaborate(tcx, &surface::program(&p.root), &i);
        assert!(p.ok() && !elab.has_errors(), "{:?}", elab.reports);
        let (_, reps) = monomorphize(&elab.mono_input());
        assert!(reps.iter().any(|r| r.message.contains("argument 0")));
        assert!(reps.iter().any(|r| r.message.contains("argument 5")));
        for (pos, param, arg) in [
            (5, "Tensor<f32>", "DevArray<f32, #Bad>"),
            (0, "Tensor<i64>", "DevArray<i64, #Bad>"),
            (0, "()", "()"),
        ] {
            let mir = format!(
                "record @Bad: value placement \"#reussir.target<devices = [0]>\" launch \"optimization=default,donation=auto,constants={pos}\" struct #Bad {{ }};\n\
                 #[kernel] fn @k(v0 (x): {param}) -> Tensor<f32> {{ tensor#fill(0.0 : f32) : Tensor<f32> }}\n\
                 pub fn @h(v1 (x): {arg}) -> DevArray<f32, #Bad> {{ launch(@k, v1 : {arg}) : DevArray<f32, #Bad> }}"
            );
            let parsed = parse_program(tcx, &mir).expect("MIR parses");
            let err = lower_program(&ctx, tcx, &parsed.program, None, None, link, &[]).unwrap_err();
            assert!(err.to_string().contains("constant launch argument"));
        }
        if !enabled() {
            return;
        }
        let split = "\
#[kernel] fn id(x: Tensor<f32>) -> Tensor<f32> { x }
pub fn launch_host(x: DevArray<f32>) -> DevArray<f32> { core::intrinsic::pjrt::launch(id, x) }
pub fn plain_host(x: DevArray<f32>) -> DevArray<f32> { launch_host(x) }";
        let p = reussir_syntax::parse_with_interner(split, i.clone());
        let elab = elaborate(tcx, &surface::program(&p.root), &i);
        let (prog, reports) = monomorphize(&elab.mono_input());
        assert!(p.ok() && !elab.has_errors() && reports.is_empty());
        let mut calls = 0;
        for index in 0..2 {
            let u = CodegenUnit { index, count: 2 };
            let m = lower_unit(&ctx, tcx, &prog, None, None, u, link, &[]).unwrap();
            assert!(m.as_operation().verify());
            let s = m.as_operation().to_string();
            assert_eq!(s.contains("ifrt.Call"), s.contains("ifrt.function"), "{s}");
            calls += usize::from(s.contains("ifrt.Call"));
        }
        assert_eq!(calls, 1);
    });
}
