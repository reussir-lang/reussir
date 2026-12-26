//! Source kernels must lower exclusively to tensor SSA and StableHLO control flow.
use reussir_backend::melior::ir::operation::OperationLike;
use reussir_codegen::lower::{LinkagePolicy, lower_program};
use reussir_core::full::mono::monomorphize;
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

/// The outlined module of a launch belongs to the function that has the launch.
#[test]
fn a_call_to_a_body_with_a_launch_stays() {
    let result = lower(
        r#"
        #[kernel] fn identity(x: Tensor<f32>) -> Tensor<f32> { x }
        #[inline(substitution)] fn start(x: DevArray<f32>) -> DevArray<f32> {
            core::intrinsic::pjrt::launch(identity, x)
        }
        pub fn restart(x: DevArray<f32>) -> DevArray<f32> { start(start(x)) }
    "#,
    );
    if !enabled() {
        assert!(result.unwrap_err().contains("the `openxla` feature"));
        return;
    }
    let text = result.unwrap();
    assert_eq!(text.matches("call @_RC5start(").count(), 2, "{text}");
}
