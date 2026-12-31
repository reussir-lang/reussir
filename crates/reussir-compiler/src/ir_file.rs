//! The files of the serialized stages (`hir`, `rri`, `mir`): text, or the
//! binary form of the same content (*agentic-note*: design-ir-binary).

use std::sync::LazyLock;

use reussir_core::full::{interface::RRI_FORMAT, mir};
use reussir_core::ir_binary::{self, Form, Header, SOURCE_HASH};
use reussir_core::semi::hir;
use reussir_core::semi::hir::interface::{self, Interface, Loaded};
use reussir_core::semi::hir::raw::InterfaceHeader;
use reussir_core::semi::ty::TyCtxt;

/// The name of this compiler in the files that it writes. The version is equal
/// for all builds between two releases, but the hash is not.
pub static PRODUCER: LazyLock<String> =
    LazyLock::new(|| format!("rrc {} ({SOURCE_HASH})", env!("CARGO_PKG_VERSION")));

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

/// Load the interface of a dependency.
pub fn load_interface<'a, 'tcx>(
    tcx: &TyCtxt<'tcx>,
    content: Content<'a>,
) -> Result<Loaded<'a, 'tcx>, String> {
    match content {
        Content::Text(text) => Loaded::from_text(tcx, text),
        Content::Binary(bytes) => {
            let (header, body) = decode(bytes, &[Form::Interface])?;
            Loaded::from_binary(tcx, interface_header(header), body)
        }
    }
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
