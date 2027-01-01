//! Reads damaged binary IR files.
//!
//! A read gives an error or a value. The binary form of a value must give the
//! same value again. The seeds are `.hir`, `.rri` and `.mir` files from `rrc`:
//!
//! ```text
//! cargo fuzz run ir_binary SEED_DIRECTORY
//! ```

#![no_main]

use std::sync::Arc;

use libfuzzer_sys::{fuzz_mutator, fuzz_target, fuzzer_mutate};
use reussir_core::full::mir;
use reussir_core::in_arena;
use reussir_core::ir_binary::{self, Error, Form};
use reussir_core::ir_table::Entries;
use reussir_core::semi::ctxt::Elaborator;
use reussir_core::semi::externs::ExternPackage;
use reussir_core::semi::hir;
use reussir_core::semi::hir::interface::{self, Interface, Loaded};

fuzz_target!(|file: &[u8]| {
    let Ok((header, body)) = ir_binary::decode(file) else {
        return;
    };
    match header.form {
        Form::Interface | Form::Hir => {
            check_lookups(body);
            check(body, read_hir, interface::write);
            check_load(&header.package.unwrap_or_default(), body);
        }
        Form::Mir => check(body, mir::raw::Program::read, |p| Ok(p.write())),
    }
});

fn read_hir(body: &[u8]) -> Result<hir::raw::Program, Error> {
    Interface::new(body)?.program()
}

fn check<T>(
    body: &[u8],
    read: fn(&[u8]) -> Result<T, Error>,
    write: fn(&T) -> Result<Vec<u8>, String>,
) {
    // `body` can use more bytes for a number than necessary, so the comparison is
    // between two bodies from `write`.
    let Some(first) = read(body).ok().and_then(|program| write(&program).ok()) else {
        return;
    };
    let program = read(&first).expect("read a complete body");
    assert!(write(&program).expect("write the same program") == first);
}

/// A wrong index gives an error or no item.
fn check_lookups(body: &[u8]) {
    let Ok(interface) = Interface::new(body) else {
        return;
    };
    let _ = interface.members().count();
    let _ = interface.lang_items().count();
    let Ok(program) = interface.program() else {
        return;
    };
    let text = |path| program.tables.path(path).unwrap_or_default();
    for record in &program.records {
        let _ = interface.record(&text(record.path));
    }
    for item in &program.traits {
        let _ = interface.trait_item(&text(item.path));
    }
    for func in &program.funcs {
        let _ = interface.func(&text(func.path));
    }
    for item in &program.impls {
        let _ = interface.impls(&text(item.trait_path), "");
    }
}

/// A wrong item gives an error when the compiler makes it.
fn check_load(name: &str, body: &[u8]) {
    let load = |loaded: Result<Loaded<'_>, String>| {
        let Ok(loaded) = loaded else {
            return;
        };
        in_arena(|tcx| {
            let interner = Arc::new(reussir_syntax::new_threaded_interner());
            let mut elab = Elaborator::new(tcx, &interner);
            elab.declare_extern_packages(&[ExternPackage {
                name,
                interface: &loaded,
                files: &[],
            }]);
            let _ = hir::trait_texts(&elab.traits, &elab.defs, elab.resolver);
        });
    };
    load(Loaded::from_binary(None, body));
    // This makes all items, as the load of a text interface.
    if let Ok(program) = read_hir(body) {
        load(Loaded::from_program(program));
    }
}

// Change only the body, and write a correct length and checksum. Without this,
// the checksum refuses almost all inputs.
fuzz_mutator!(
    |file: &mut [u8], size: usize, max_size: usize, _seed: u32| {
        let Ok(header) = ir_binary::read_header(&file[..size]) else {
            return fuzzer_mutate(file, size, max_size);
        };
        let start = ir_binary::encode(&header, &[]).len();
        if !(start..max_size).contains(&size) {
            return fuzzer_mutate(file, size, max_size);
        }
        let body_size = fuzzer_mutate(&mut file[start..], size - start, max_size - start);
        let changed = ir_binary::encode(&header, &file[start..start + body_size]);
        file[..changed.len()].copy_from_slice(&changed);
        changed.len()
    }
);
