#![allow(clippy::disallowed_methods)]

use std::{
    env, fs,
    hash::Hasher,
    path::{Path, PathBuf},
};

fn collect(dir: &Path, files: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(dir).unwrap().flatten() {
        let path = entry.path();
        if path.is_dir() {
            collect(&path, files);
        } else {
            files.push(path);
        }
    }
}

/// Identifies the runtime sources, so compiled files of another build are never reused.
fn build_id() -> String {
    let manifest = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
    let roots = [
        manifest.join("src"),
        manifest.join("../capy-derive/src"),
        manifest.join("../../Cargo.lock"),
    ];
    let mut files = Vec::new();
    for root in &roots {
        println!("cargo:rerun-if-changed={}", root.display());
        if root.is_dir() {
            collect(root, &mut files);
        } else {
            files.push(root.clone());
        }
    }
    files.sort();
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    for file in files {
        hasher.write(file.file_name().unwrap().as_encoded_bytes());
        hasher.write(&fs::read(&file).unwrap());
    }
    format!("{:016x}", hasher.finish())
}

fn main() {
    println!("cargo:rerun-if-env-changed=CAPY_SYSROOT");
    let sysroot = env::var("CAPY_SYSROOT").unwrap_or_else(|_| "/usr/local".to_string());
    println!("cargo:rustc-env=CAPY_SYSROOT={}", sysroot);
    println!("cargo:rustc-env=CAPY_BUILD_ID={}", build_id());

    println!("cargo:rerun-if-changed=src/runtime/vm/setjmp_shim.c");
    cc::Build::new()
        .file("src/runtime/vm/setjmp_shim.c")
        .compile("capy_setjmp");
}
