//! The files of the serialized stages (`hir`, `rri`, `mir`): text, or the
//! binary form of the same content (*agentic-note*: design-ir-binary).

use std::sync::LazyLock;

use reussir_core::full::{interface::RRI_FORMAT, mir};
use reussir_core::ir_binary::{self, Form, Header, SOURCE_HASH};
use reussir_core::semi::hir;
use reussir_core::semi::hir::interface::{self, Interface, Loaded};
use reussir_core::semi::hir::raw::InterfaceHeader;
use zstd::zstd_safe::{self, DCtx, InBuffer, OutBuffer};

/// The name of this compiler in the files that it writes. The version is equal
/// for all builds between two releases, but the hash is not.
pub static PRODUCER: LazyLock<String> =
    LazyLock::new(|| format!("rrc {} ({SOURCE_HASH})", env!("CARGO_PKG_VERSION")));

/// The first bytes of a Zstandard frame. No text and no binary form starts with
/// them.
const ZSTD_MAGIC: [u8; 4] = zstd_safe::MAGICNUMBER.to_le_bytes();

pub fn is_compressed(bytes: &[u8]) -> bool {
    bytes.starts_with(&ZSTD_MAGIC)
}

/// Compress the content of a file. Equal contents give equal bytes.
pub fn compress(content: &[u8]) -> Result<Vec<u8>, String> {
    zstd::bulk::compress(content, zstd::DEFAULT_COMPRESSION_LEVEL)
        .map_err(|e| format!("cannot compress the file: {e}"))
}

/// Decompresses files. All files of one compile use the same context.
#[derive(Default)]
pub struct Decompressor(Option<DCtx<'static>>);

impl Decompressor {
    /// The content of a file, which can be compressed.
    pub fn content(&mut self, bytes: Vec<u8>) -> Result<Vec<u8>, String> {
        if !is_compressed(&bytes) {
            return Ok(bytes);
        }
        let content = self.decompress(&bytes)?;
        if is_compressed(&content) {
            return Err("the compressed file contains a different compressed file".to_owned());
        }
        Ok(content)
    }

    fn decompress(&mut self, bytes: &[u8]) -> Result<Vec<u8>, String> {
        let context = self.0.get_or_insert_with(DCtx::create);
        let mut input = InBuffer::around(bytes);
        let mut content = Vec::new();
        // With space for all the content, one step is sufficient. A tool that
        // compresses a stream does not write the size.
        let size = zstd_safe::get_frame_content_size(bytes);
        if let Ok(Some(size)) = size {
            let size = usize::try_from(size).unwrap_or(usize::MAX);
            let result = content.try_reserve_exact(size);
            result.map_err(|e| format!("cannot decompress the file: {e}"))?;
        }
        loop {
            if content.len() == content.capacity() {
                content.reserve(DCtx::out_size());
            }
            let start = content.len();
            let mut output = OutBuffer::around_pos(&mut content, start);
            let rest = context
                .decompress_stream(&mut output, &mut input)
                .map_err(|code| {
                    let error = zstd_safe::get_error_name(code);
                    format!("cannot decompress the file: {error}")
                })?;
            if input.pos() < bytes.len() {
                continue;
            }
            if rest == 0 {
                return Ok(content);
            }
            if content.len() < content.capacity() {
                return Err("the compressed file is not complete".to_owned());
            }
        }
    }
}

/// The content of a file, which shows the form that the file has.
#[derive(Clone, Copy)]
pub enum Content<'a> {
    Text(&'a str),
    Binary(&'a [u8]),
}

impl<'a> Content<'a> {
    pub fn new(bytes: &'a [u8]) -> Result<Self, String> {
        if ir_binary::is_binary(bytes) {
            return Ok(Content::Binary(bytes));
        }
        std::str::from_utf8(bytes)
            .map(Content::Text)
            .map_err(|_| "the file is not valid UTF-8 text".to_owned())
    }
}

/// Load the interface of a dependency from a file in the binary form.
pub fn load_binary_interface(bytes: &[u8]) -> Result<Loaded<'_>, String> {
    let (header, body) = decode(bytes, &[Form::Interface])?;
    Loaded::from_binary(interface_header(header), body)
}

/// Read a HIR program or a package interface.
pub fn read_hir(content: Content<'_>) -> Result<hir::raw::Program, String> {
    match content {
        Content::Text(text) => hir::build::parse_raw(text),
        Content::Binary(bytes) => {
            let (header, body) = decode(bytes, &[Form::Hir, Form::Interface])?;
            let program = Interface::new(body).and_then(|file| file.program());
            let mut program = program.map_err(|e| e.to_string())?;
            program.header = interface_header(header);
            Ok(program)
        }
    }
}

/// Read a MIR program.
pub fn read_mir(content: Content<'_>) -> Result<mir::raw::Program, String> {
    match content {
        Content::Text(text) => mir::build::parse_raw(text),
        Content::Binary(bytes) => {
            let (_, body) = decode(bytes, &[Form::Mir])?;
            mir::raw::Program::read(body).map_err(|e| e.to_string())
        }
    }
}

/// The binary form of the text of a HIR program or a package interface.
pub fn hir_to_binary(text: &str) -> Result<Vec<u8>, String> {
    let program = hir::build::parse_raw(text)?;
    let package = program.header.as_ref().map(|h| h.package.clone());
    let header = Header {
        form: package.as_ref().map_or(Form::Hir, |_| Form::Interface),
        package,
        producer: PRODUCER.clone(),
    };
    Ok(ir_binary::encode(&header, &interface::write(&program)?))
}

/// The binary form of the text of a MIR program.
pub fn mir_to_binary(text: &str) -> Result<Vec<u8>, String> {
    let program = mir::build::parse_raw(text)?;
    let header = Header {
        form: Form::Mir,
        package: None,
        producer: PRODUCER.clone(),
    };
    Ok(ir_binary::encode(&header, &program.write()))
}

/// The header of a package interface. A HIR program has no package.
fn interface_header(header: Header) -> Option<InterfaceHeader> {
    Some(InterfaceHeader {
        format: RRI_FORMAT,
        package: header.package?,
        producer: header.producer,
    })
}

/// Read the body of a program in one of `forms`. An interface describes an object
/// file, and two compilers can compile the same item differently, so it must be
/// from this compiler.
fn decode<'a>(bytes: &'a [u8], forms: &[Form]) -> Result<(Header, &'a [u8]), String> {
    let header = ir_binary::read_header(bytes).map_err(|e| e.to_string())?;
    if header.form == Form::Interface && header.producer != *PRODUCER {
        return Err(format!(
            "the binary interface is from {}, but this compiler is {}; \
             write the file again with this compiler",
            header.producer, *PRODUCER
        ));
    }
    if !forms.contains(&header.form) {
        return Err(format!(
            "the binary file contains {}, not {}",
            header.form, forms[0]
        ));
    }
    ir_binary::decode(bytes).map_err(|e| e.to_string())
}

#[cfg(test)]
mod tests {
    use std::io::Write;

    use super::*;

    /// Compress as the `zstd` tool does: with a checksum, and with the size of the
    /// content only if the tool knows it.
    fn frame(content: &[u8], level: i32, with_size: bool) -> Vec<u8> {
        let mut encoder = zstd::Encoder::new(Vec::new(), level).unwrap();
        encoder.include_checksum(true).unwrap();
        if with_size {
            encoder
                .set_pledged_src_size(Some(content.len() as u64))
                .unwrap();
        }
        encoder.write_all(content).unwrap();
        encoder.finish().unwrap()
    }

    /// More than one block, with parts that do not repeat.
    fn large_content() -> Vec<u8> {
        let lines = (0..60_000u64).map(|n| format!("v{n}: {:x};\n", n.wrapping_mul(n << 20)));
        lines.collect::<String>().into_bytes()
    }

    #[test]
    fn a_frame_of_each_level_has_its_content() {
        let large = large_content();
        let mut decompressor = Decompressor::default();
        let mut check = |bytes: Vec<u8>, content: &[u8]| {
            assert!(decompressor.content(bytes).unwrap() == content);
        };
        for with_size in [false, true] {
            for level in zstd::compression_level_range().filter(|&level| level >= -5) {
                check(frame(b"interface", level, with_size), b"interface");
            }
            for level in [1, 3, 19] {
                check(frame(&large, level, with_size), &large);
            }
            check(frame(b"", 3, with_size), b"");
            let two = [frame(b"one ", 3, with_size), frame(b"two", 3, with_size)];
            check(two.concat(), b"one two");
        }
        check(compress(&large).unwrap(), &large);
        check(b"fn f();".to_vec(), b"fn f();");
    }

    #[test]
    fn a_damaged_frame_is_an_error() {
        let content = &large_content()[..2000];
        for with_size in [false, true] {
            let good = frame(content, 3, with_size);
            for length in ZSTD_MAGIC.len()..good.len() {
                let result = Decompressor::default().content(good[..length].to_vec());
                assert!(result.is_err(), "{length} of {} bytes", good.len());
            }
            for bit in ZSTD_MAGIC.len() * 8..good.len() * 8 {
                let mut bytes = good.clone();
                bytes[bit / 8] ^= 1 << (bit % 8);
                // Some bits in the head of the frame have no effect.
                if let Ok(result) = Decompressor::default().content(bytes) {
                    assert_eq!(result, content, "bit {bit}");
                }
            }
            let twice = Decompressor::default().content(frame(&good, 3, with_size));
            assert!(twice.unwrap_err().contains("a different compressed file"));
        }
    }
}
