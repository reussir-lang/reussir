use std::{env, ffi::OsString, path::PathBuf};

// Shared by bindgen and rene's source bundler so they select the same header.
pub fn find() -> Option<PathBuf> {
    println!("cargo:rerun-if-env-changed=REUSSIR_PJRT_C_API_HEADER");
    println!("cargo:rerun-if-env-changed=REUSSIR_PJRT_PATH");
    resolve(|k| env::var_os(k))
}

pub(crate) fn resolve(get: impl Fn(&str) -> Option<OsString>) -> Option<PathBuf> {
    if let Some(header) = get("REUSSIR_PJRT_C_API_HEADER").filter(|v| !v.is_empty()) {
        return Some(header.into());
    }
    if let Some(root) = get("REUSSIR_PJRT_PATH").filter(|v| !v.is_empty()) {
        let root = PathBuf::from(root);
        return Some(
            ["pjrt_c_api.h", "xla/pjrt/c/pjrt_c_api.h"]
                .into_iter()
                .map(|suffix| root.join(suffix))
                .find(|path| path.is_file())
                .expect("REUSSIR_PJRT_PATH must contain pjrt_c_api.h or xla/pjrt/c/pjrt_c_api.h"),
        );
    }
    // Present in rene's extracted runtime bundle, not vendored in this repo.
    let bundled =
        PathBuf::from(get("CARGO_MANIFEST_DIR").unwrap_or_default()).join("bundled/pjrt_c_api.h");
    bundled.is_file().then_some(bundled)
}
