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
use reussir_core::ir_binary::{self, Form};
use reussir_core::semi::hir;
use serde::de::DeserializeOwned;
use serde::ser::{Serialize, SerializeTuple, Serializer};

fuzz_target!(|file: &[u8]| {
    let Ok(header) = ir_binary::read_header(file) else {
        return;
    };
    match header.form {
        Form::Interface | Form::Hir => check::<hir::raw::Program>(file),
        Form::Mir => check::<mir::raw::Program>(file),
    }
});

fn check<T: Serialize + DeserializeOwned>(file: &[u8]) {
    // `file` can use more bytes for a number than necessary, so the comparison
    // is between two files from `encode`.
    if let Ok((header, program)) = ir_binary::decode::<T>(file) {
        let first = ir_binary::encode(&header, &program);
        let (header, program) = ir_binary::decode::<T>(&first).expect("read a complete file");
        assert!(ir_binary::encode(&header, &program) == first);
    }
}

// Change only the body, and write a correct length and checksum. Without this,
// the checksum refuses almost all inputs.
fuzz_mutator!(
    |file: &mut [u8], size: usize, max_size: usize, _seed: u32| {
        let Ok(header) = ir_binary::read_header(&file[..size]) else {
            return fuzzer_mutate(file, size, max_size);
        };
        let start = ir_binary::encode(&header, &()).len();
        if !(start..max_size).contains(&size) {
            return fuzzer_mutate(file, size, max_size);
        }
        let body_size = fuzzer_mutate(&mut file[start..], size - start, max_size - start);
        let changed = ir_binary::encode(&header, &Body(&file[start..start + body_size]));
        file[..changed.len()].copy_from_slice(&changed);
        changed.len()
    }
);

/// Bytes that are a body already.
struct Body<'a>(&'a [u8]);

impl Serialize for Body<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut tuple = serializer.serialize_tuple(self.0.len())?;
        for byte in self.0 {
            tuple.serialize_element(byte)?;
        }
        tuple.end()
    }
}
