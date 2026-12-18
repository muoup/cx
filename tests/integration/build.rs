use std::env;
use std::fs;
use std::path::{Path, PathBuf};

#[derive(Clone, Copy)]
enum TestKind {
    CParity,
    ChlE2E,
    CompileOnly,
    ParseError,
    TypeError,
    AnalysisError,
    RuntimeError,
}

fn main() {
    let manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").expect("Missing manifest dir"));
    let fixture_dir = manifest_dir.join("fixtures");
    let tests = [
        ("c-parity", TestKind::CParity),
        ("chl-e2e", TestKind::ChlE2E),
        ("compile-only", TestKind::CompileOnly),
    ];

    let mut output = String::new();

    for (root, kind) in tests {
        let root_path = fixture_dir.join(root);
        println!("cargo:rerun-if-changed={}", root_path.display());
        if root_path.exists() {
            write_module(&mut output, &sanitize_ident(root), &root_path, kind, 0, false);
        }
    }

    write_errors(&mut output, &fixture_dir.join("errors"));
    write_projects(&mut output, &fixture_dir.join("projects"));

    let out_dir = PathBuf::from(env::var("OUT_DIR").expect("Missing OUT_DIR"));
    fs::write(out_dir.join("generated_tests.rs"), output).expect("Failed to write generated tests");
}

fn write_errors(output: &mut String, errors_root: &Path) {
    println!("cargo:rerun-if-changed={}", errors_root.display());
    if !errors_root.exists() {
        return;
    }

    let error_roots = [
        ("parse", TestKind::ParseError),
        ("type", TestKind::TypeError),
        ("analysis", TestKind::AnalysisError),
        ("runtime", TestKind::RuntimeError),
    ];

    output.push_str("#[allow(non_snake_case)]\nmod errors {\n");
    for (sub, kind) in error_roots {
        let sub_path = errors_root.join(sub);
        println!("cargo:rerun-if-changed={}", sub_path.display());
        if sub_path.exists() {
            write_module(output, &sanitize_ident(sub), &sub_path, kind, 1, false);
        }
    }
    output.push_str("}\n");
}

fn write_module(
    output: &mut String,
    module_name: &str,
    current: &Path,
    kind: TestKind,
    depth: usize,
    llvm_only: bool,
) {
    println!("cargo:rerun-if-changed={}", current.display());
    let indent = "    ".repeat(depth);
    output.push_str(&format!(
        "{indent}#[allow(non_snake_case)]\n{indent}mod r#{module_name} {{\n"
    ));

    let mut entries = fs::read_dir(current)
        .unwrap_or_else(|_| panic!("Failed to read directory: {}", current.display()))
        .map(|entry| entry.expect("Failed to read directory entry"))
        .collect::<Vec<_>>();
    entries.sort_by_key(|entry| entry.path());

    for entry in entries {
        let path = entry.path();
        let file_name = entry.file_name();
        let file_name = file_name.to_string_lossy();

        if file_name.starts_with('_') {
            continue;
        }

        if path.is_dir() {
            let gated = matches!(
                kind,
                TestKind::CParity | TestKind::ChlE2E | TestKind::RuntimeError
            ) && file_name == "llvm-only";
            if gated {
                output.push_str(&format!("{indent}    #[cfg(feature = \"backend-llvm\")]\n"));
            }
            let llvm_only = llvm_only || gated;
            write_module(output, &sanitize_ident(&file_name), &path, kind, depth + 1, llvm_only);
            continue;
        }

        let extension = path.extension().and_then(|ext| ext.to_str());
        match kind {
            TestKind::CParity => {
                if extension == Some("chl") {
                    panic!(
                        "c-parity only accepts .c fixtures, found {}",
                        path.display()
                    );
                }
                if extension != Some("c") {
                    continue;
                }
            }
            TestKind::ChlE2E => {
                if extension == Some("c") {
                    panic!(
                        "chl-e2e only accepts .chl fixtures, found {}",
                        path.display()
                    );
                }
                if extension != Some("chl") {
                    continue;
                }
            }
            _ => {
                if !matches!(extension, Some("chl") | Some("c")) {
                    continue;
                }
            }
        }

        println!("cargo:rerun-if-changed={}", path.display());

        if matches!(kind, TestKind::ChlE2E) && !has_stdout_expectation(&path) {
            continue;
        }

        let path_literal = format!("{:?}", path.to_string_lossy().to_string());
        let test_name = sanitize_ident(
            path.file_stem()
                .expect("Missing file stem")
                .to_string_lossy()
                .as_ref(),
        );
        let indent = "    ".repeat(depth + 1);

        match kind {
            TestKind::CParity => output.push_str(&format!(
                "{indent}#[test]\n{indent}fn r#{test_name}() {{ crate::run_c_parity_test(std::path::Path::new({path_literal}), {llvm_only}); }}\n"
            )),
            TestKind::ChlE2E => output.push_str(&format!(
                "{indent}#[test]\n{indent}fn r#{test_name}() {{ crate::run_chl_e2e_test(std::path::Path::new({path_literal}), {llvm_only}); }}\n"
            )),
            TestKind::CompileOnly => {
                output.push_str(&format!(
                    "{indent}#[test]\n{indent}fn r#{test_name}() {{ crate::run_compile_only_test(std::path::Path::new({path_literal})); }}\n"
                ));
            }
            TestKind::ParseError => output.push_str(&format!(
                "{indent}#[test]\n{indent}fn r#{test_name}() {{ crate::run_parse_error_test(std::path::Path::new({path_literal})); }}\n"
            )),
            TestKind::TypeError => output.push_str(&format!(
                "{indent}#[test]\n{indent}fn r#{test_name}() {{ crate::run_type_error_test(std::path::Path::new({path_literal})); }}\n"
            )),
            TestKind::AnalysisError => output.push_str(&format!(
                "{indent}#[test]\n{indent}fn r#{test_name}() {{ crate::run_verifier_error_test(std::path::Path::new({path_literal})); }}\n"
            )),
            TestKind::RuntimeError => output.push_str(&format!(
                "{indent}#[test]\n{indent}fn r#{test_name}() {{ crate::run_runtime_error_test(std::path::Path::new({path_literal}), {llvm_only}); }}\n"
            )),
        }
    }

    output.push_str(&format!("{indent}}}\n"));
}

fn write_projects(output: &mut String, root: &Path) {
    println!("cargo:rerun-if-changed={}", root.display());
    let Ok(entries) = fs::read_dir(root) else {
        return;
    };
    let mut projects = entries
        .map(|entry| entry.expect("Failed to read directory entry").path())
        .filter(|path| path.join("expect.toml").is_file())
        .collect::<Vec<_>>();
    projects.sort();

    output.push_str("#[allow(non_snake_case)]\nmod projects {\n");
    for project in projects {
        println!("cargo:rerun-if-changed={}", project.display());
        let name = sanitize_ident(&project.file_name().expect("Missing project name").to_string_lossy());
        let path_literal = format!("{:?}", project.to_string_lossy().to_string());
        output.push_str(&format!(
            "    #[test]\n    fn r#{name}() {{ crate::project::run_project_test(std::path::Path::new({path_literal})); }}\n"
        ));
    }
    output.push_str("}\n");
}

fn has_stdout_expectation(path: &Path) -> bool {
    fs::read_to_string(path)
        .map(|source| source.contains("CHL-STDOUT:"))
        .unwrap_or(false)
}

fn sanitize_ident(name: &str) -> String {
    let mut output = String::with_capacity(name.len());

    for c in name.chars() {
        output.push(if c.is_ascii_alphanumeric() { c } else { '_' });
    }

    if output.is_empty() || output.chars().next().unwrap().is_ascii_digit() {
        output.insert(0, '_');
    }

    output
}
