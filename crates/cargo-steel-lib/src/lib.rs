use std::io::BufRead;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::{error::Error, ffi::OsString};

use serde_json::Value;

// The cargo that ran us (`cargo steel-lib` sets `$CARGO`), else the one on the path
fn cargo() -> OsString {
    std::env::var_os("CARGO").unwrap_or_else(|| OsString::from("cargo"))
}

// `cargo metadata --format-version 1`, the way cargo_metadata ran it
fn cargo_metadata(manifest_path: Option<&str>) -> Result<Value, Box<dyn Error>> {
    let mut command = Command::new(cargo());
    command.args(["metadata", "--format-version", "1"]);
    if let Some(path) = manifest_path {
        command.arg("--manifest-path").arg(path);
    }
    let output = command.output()?;
    if !output.status.success() {
        return Err(format!(
            "cargo metadata failed: {}",
            String::from_utf8_lossy(&output.stderr)
        )
        .into());
    }
    let stdout = String::from_utf8(output.stdout)?;
    let json = stdout
        .lines()
        .find(|line| line.starts_with('{'))
        .ok_or("cargo metadata printed no JSON")?;
    Ok(serde_json::from_str(json)?)
}

fn packages(metadata: &Value) -> &[Value] {
    metadata["packages"]
        .as_array()
        .map_or(&[], |p| p.as_slice())
}

// The resolve's root, or without a resolve, the package at the workspace root
fn root_package(metadata: &Value) -> Option<&Value> {
    let packages = packages(metadata);
    if metadata["resolve"].is_object() {
        let root = metadata["resolve"]["root"].as_str()?;
        packages.iter().find(|p| p["id"].as_str() == Some(root))
    } else {
        let root = Path::new(metadata["workspace_root"].as_str()?).join("Cargo.toml");
        packages
            .iter()
            .find(|p| p["manifest_path"].as_str().map(Path::new) == Some(root.as_path()))
    }
}

// A normal (not dev or build) dependency of the package itself on steel-core
fn package_depends_on_steel(package: &Value) -> bool {
    package["dependencies"].as_array().is_some_and(|deps| {
        deps.iter()
            .any(|dep| dep["name"].as_str() == Some("steel-core") && dep["kind"].is_null())
    })
}

// The files of a compiler-artifact message for a cdylib target
fn cdylib_files(line: &str) -> Option<Vec<PathBuf>> {
    let message = serde_json::from_str::<Value>(line).ok()?;
    let cdylib = message["target"]["kind"]
        .as_array()?
        .contains(&Value::from("cdylib"));
    if message["reason"] != "compiler-artifact" || !cdylib {
        return None;
    }
    let files = message["filenames"].as_array()?;
    Some(
        files
            .iter()
            .filter_map(|f| f.as_str().map(PathBuf::from))
            .collect(),
    )
}

/*
TODO:
- Desired output directory / do not copy to native automatically
- Specify target architecture
*/

pub fn steel_home() -> Option<PathBuf> {
    std::env::var("STEEL_HOME")
        .ok()
        .map(PathBuf::from)
        .or_else(|| {
            let home = env_home::env_home_dir().map(|x| x.join(".steel"));

            if let Some(home) = home {
                if home.exists() {
                    return Some(home);
                }

                #[cfg(target_os = "windows")]
                {
                    if let Err(e) = std::fs::create_dir(&home) {
                        eprintln!("Unable to create steel home directory {:?}: {}", home, e)
                    }

                    return Some(home);
                }
            }
            #[cfg(not(target_os = "windows"))]
            {
                let bd = xdg::BaseDirectories::new();
                let home = bd.data_home;

                home.map(|mut x: PathBuf| {
                    x.push("steel");

                    // Just go ahead and initialize the directory, even though
                    // this is probably not the best place to do this. This almost
                    // assuredly could be lifted out of this check since failing here
                    // could cause some annoyance.
                    if !x.exists() {
                        if let Err(e) = std::fs::create_dir(&x) {
                            eprintln!("Unable to create steel home directory {:?}: {}", x, e)
                        }
                    }

                    x
                })
            }

            #[cfg(target_os = "windows")]
            None
        })
}

pub fn run(args: Vec<String>, env_vars: Vec<(String, String)>) -> Result<bool, Box<dyn Error>> {
    let mut steel_home = steel_home().expect("Unable to find STEEL_HOME");

    steel_home.push("native");

    if !steel_home.exists() {
        std::fs::create_dir(&steel_home)?;
    }

    // --manifest-path
    let mut manifest_path = None;

    for pair in args.chunks(2) {
        match &pair {
            &[arg, path] if arg == "--manifest-path" => {
                manifest_path = Some(path.as_str());
            }
            _ => {}
        }
    }

    let metadata = cargo_metadata(manifest_path)?;

    let package = match root_package(&metadata) {
        Some(p) => p,
        None => return Err("cargo steel-lib must be run from within a crate".into()),
    };

    println!(
        "Attempting to install: {:#?}",
        package["name"].as_str().unwrap_or_default()
    );

    if !package_depends_on_steel(package) {
        return Err(
            "Cannot install package as a steel dylib - does not contain a dependency on steel!"
                .into(),
        );
    }

    let mut command = Command::new(cargo())
        .args([
            "build",
            "--release",
            "--message-format=json-render-diagnostics",
        ])
        .args(args)
        .envs(env_vars)
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();

    let reader = std::io::BufReader::new(command.stdout.take().unwrap());

    for line in reader.lines().map_while(Result::ok) {
        for file in cdylib_files(&line).unwrap_or_default() {
            if file.extension() == Some(std::env::consts::DLL_EXTENSION.as_ref()) {
                println!("Found a cdylib!");
                let prefix = if cfg!(target_os = "windows") {
                    "lib"
                } else {
                    ""
                };
                // Replace all hyphens with lowercase in order to match the naming
                // conventions
                let filename = format!("{}{}", prefix, file.file_name().unwrap().to_string_lossy())
                    .replace("-", "_");

                // If on windows, prefix with "lib" to match unix
                steel_home.push(filename);

                println!(
                    "Copying {} to {}",
                    file.display(),
                    steel_home.to_str().unwrap()
                );

                if steel_home.exists() {
                    std::fs::remove_file(&steel_home).expect("Unable to delete the existing dylib");
                }

                std::fs::copy(file, &steel_home).unwrap();

                steel_home.pop();
                break;
            }
        }
    }

    let exit_status = command.wait().expect("Couldn't get cargo's exit status");

    if exit_status.success() {
        println!("Done!");
    } else {
        eprintln!("cargo build failed: {exit_status}");
    }

    Ok(exit_status.success())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cdylib_files_from_cargo_messages() {
        let artifact = |reason: &str, kind: &str| {
            format!(
                r#"{{"reason":"{reason}","target":{{"kind":["{kind}"]}},"filenames":["a.so","b.rlib"]}}"#
            )
        };
        assert_eq!(
            cdylib_files(&artifact("compiler-artifact", "cdylib")),
            Some(vec![PathBuf::from("a.so"), PathBuf::from("b.rlib")])
        );
        assert_eq!(cdylib_files(&artifact("compiler-artifact", "lib")), None);
        assert_eq!(cdylib_files(&artifact("build-finished", "cdylib")), None);
        assert_eq!(cdylib_files("not json"), None);
        assert_eq!(cdylib_files(r#"{"reason":"compiler-artifact"}"#), None);
    }
}
