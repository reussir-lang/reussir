//! Reads damaged binary IR files.
//!
//! A read gives an error or a value. The binary form of a value must give the
//! same value again. The seeds are files from `rrc --ir-format binary`:
//!
//! ```text
//! cargo fuzz run ir_binary SEED_DIRECTORY
//! ```

#![no_main]

use libfuzzer_sys::{fuzz_mutator, fuzz_target, fuzzer_mutate};
use reussir_core::full::mir;
use reussir_core::ir_binary::{self, Error, Form};
use reussir_core::semi::hir;
use reussir_core::semi::hir::interface::{self, Interface};

fuzz_target!(|file: &[u8]| {
    let Ok((header, body)) = ir_binary::decode(file) else {
        return;
    };
    match header.form {
        Form::Interface | Form::Hir => {
            check_lookups(body);
            check(body, read_hir, interface::write);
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
