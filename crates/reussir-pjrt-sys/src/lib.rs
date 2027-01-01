//! Raw, target-generated bindings to OpenXLA's PjRt plugin C API.
//!
//! No XLA library is linked. The caller loads `GetPjrtApi`, checks the table's
//! version/size, and manages handles according to the supplied `pjrt_c_api.h`.

#![allow(non_camel_case_types, non_snake_case, non_upper_case_globals)]

include!(concat!(env!("OUT_DIR"), "/pjrt.rs"));

#[cfg(test)]
#[allow(dead_code)]
#[path = "../header.rs"]
mod header;

#[test]
fn empty_env_falls_back_to_manifest_bundled_header() {
    let dir = std::env::temp_dir().join(format!("pjrt-hdr-{}", std::process::id()));
    let h = dir.join("bundled/pjrt_c_api.h");
    std::fs::create_dir_all(h.parent().unwrap()).unwrap();
    std::fs::write(&h, "").unwrap();
    let (m, e) = (dir.as_os_str(), std::ffi::OsStr::new(""));
    let got = header::resolve(|k| Some((if k == "CARGO_MANIFEST_DIR" { m } else { e }).into()));
    assert_eq!(got, Some(h));
    let none = header::resolve(|k| (k == "CARGO_MANIFEST_DIR").then(|| "/nonexistent".into()));
    assert!(none.is_none());
    let _ = std::fs::remove_dir_all(&dir);
}
