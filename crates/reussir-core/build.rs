//! Generates the textual-IR parser from the lalrpop grammar at build time, and
//! calculates the hash of the sources for the header of the IR files.

use std::fs;
use std::path::Path;

use walkdir::WalkDir;

fn main() {
    lalrpop::process_root().unwrap();

    println!("cargo::rerun-if-changed=src");
    let hash = source_hash(Path::new("src")).to_hex();
    println!("cargo::rustc-env=REUSSIR_CORE_SOURCE_HASH={}", &hash[..16]);
}

/// The hash of the relative path and the content of each file in `root`. The
/// order of the files and the separator in the paths are the same on all hosts.
fn source_hash(root: &Path) -> blake3::Hash {
    let mut hasher = blake3::Hasher::new();
    for entry in WalkDir::new(root).sort_by_file_name() {
        let entry = entry.unwrap();
        if !entry.file_type().is_file() {
            continue;
        }
        for component in entry.path().strip_prefix(root).unwrap() {
            hasher.update(b"/");
            hasher.update(component.as_encoded_bytes());
        }
        let content = fs::read(entry.path()).unwrap();
        hasher.update(&(content.len() as u64).to_le_bytes());
        hasher.update(&content);
    }
    hasher.finalize()
}
