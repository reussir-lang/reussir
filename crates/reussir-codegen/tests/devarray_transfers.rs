//! Rank-zero scalar PJRT transfers use entry-block stack `memref.alloca` slots.
use reussir_backend::melior::ir::operation::OperationLike;
use reussir_backend::pipeline::{LoweringOptions, run_lowering_pipeline};
use reussir_codegen::lower::{LinkagePolicy, lower_program};
use reussir_core::full::mono::monomorphize;
use reussir_core::{in_arena, semi::elaborate, surface};
#[path = "../src/testing.rs"]
mod testing;

fn lower_both(source: &str) -> (String, String) {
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
        let mut module =
            lower_program(&context, tcx, &program, None, None, LinkagePolicy::Jit, &[])
                .expect("lowering succeeds");
        assert!(module.as_operation().verify(), "{}", module.as_operation());
        let high = module.as_operation().to_string();
        run_lowering_pipeline(&context, &mut module, &LoweringOptions::default())
            .expect("LLVM lowering pipeline succeeds");
        assert!(module.as_operation().verify(), "{}", module.as_operation());
        (high, module.as_operation().to_string())
    })
}

#[test]
fn scalar_upload_download_and_alloc_use_entry_stack_alloca() {
    let source = r#"
        import core::intrinsic::pjrt;
        pub fn roundtrip(x: u64) -> u64 { pjrt::download(pjrt::upload(x)) }
        pub fn scalar_alloc(x: bfloat16) -> DevArray<bfloat16> { pjrt::alloc<DevArray<bfloat16>>(x) }
        pub fn flag(x: bool) -> bool { pjrt::download(pjrt::upload(x)) }
        pub fn in_loop(n: i64, x: f32) -> f32 {
            while [i = 0, acc = x] (i < n) {
                let d = pjrt::alloc<DevArray<f32>>(acc);
                (i + 1, pjrt::download(d))
            }.1
        }
        pub fn in_closure(x: f32) -> f32 {
            let f = |v: f32| pjrt::download(pjrt::upload(v));
            f(x)
        }
    "#;
    let (high, llvm) = lower_both(source);
    for ty in ["memref<i64>", "memref<bf16>", "memref<i1>", "memref<f32>"] {
        assert!(
            high.contains(&format!("memref.alloca() : {ty}")),
            "missing stack alloca for {ty}:\n{high}"
        );
    }
    assert!(
        !high.contains("reussir.array.create"),
        "scalar transfers should not heap-allocate host arrays:\n{high}"
    );
    // Entry-block hoisting keeps `memref.alloca` before `scf.while`.
    let loop_fn = high
        .split("func.func @_RC7in_loop")
        .nth(1)
        .expect("in_loop function");
    let loop_fn = loop_fn.split("func.func ").next().unwrap_or(loop_fn);
    let while_pos = loop_fn.find("scf.while").expect("scf.while in in_loop");
    assert_eq!(
        loop_fn[..while_pos].matches("memref.alloca").count(),
        2,
        "{loop_fn}"
    );
    assert!(!loop_fn[while_pos..].contains("memref.alloca"), "{loop_fn}");
    assert!(llvm.contains("__reussir_pjrt_array_from_host"), "{llvm}");
    assert!(llvm.contains("__reussir_pjrt_array_to_host"), "{llvm}");
}

#[test]
fn devarray_transfers_fixture_lowers_through_llvm_pipeline() {
    let source = include_str!("../../../tests/integration/frontend/devarray_transfers.rr");
    let (high, _llvm) = lower_both(source);
    assert!(high.contains("memref.alloca() : memref<i64>"), "{high}");
    assert!(high.contains("memref.alloca() : memref<f32>"), "{high}");
    assert!(high.contains("memref.alloca() : memref<i1>"), "{high}");
}
