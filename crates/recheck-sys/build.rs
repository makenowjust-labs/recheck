use std::env;
use std::error::Error;
use std::fs::{self, File};
use std::io;
use std::path::{Path, PathBuf};
use std::process::{Command, exit};

use flate2::read::GzDecoder;
use sha2::{Digest, Sha256};

const RELEASES: &str = "https://github.com/makenowjust-labs/recheck/releases/download";

fn main() {
    println!("cargo::rerun-if-env-changed=RECHECK_LIB");
    println!("cargo::rerun-if-env-changed=DOCS_RS");
    // The builder of docs.rs has no network, and the documents need no library.
    if env::var_os("DOCS_RS").is_some() {
        return;
    }
    if let Err(error) = link() {
        println!("cargo::error={error}");
        exit(1);
    }
}

fn link() -> Result<(), Box<dyn Error>> {
    let out_dir = PathBuf::from(env::var("OUT_DIR")?);
    let library = out_dir.join("librecheck-c.a");
    // An empty path is for the release, which must not use the one of `.cargo/config.toml`.
    match env::var_os("RECHECK_LIB").filter(|path| !path.is_empty()) {
        Some(path) => {
            let path = Path::new(&path);
            println!("cargo::rerun-if-changed={}", path.display());
            fs::copy(path, &library).map_err(|error| {
                format!(
                    "RECHECK_LIB is `{}`, which is not copied: {error}",
                    path.display()
                )
            })?;
        }
        None => {
            println!("cargo::rerun-if-changed=checksums.txt");
            download(&out_dir, &library).map_err(|error| {
                format!(
                    "{error}. Set the path of the static library of recheck to the environment variable RECHECK_LIB to build without the download."
                )
            })?;
        }
    }
    println!("cargo::rustc-link-search=native={}", out_dir.display());
    println!("cargo::rustc-link-lib=static=recheck-c");
    Ok(())
}

/// Downloads the static library of the target from the release of this version.
fn download(out_dir: &Path, library: &Path) -> Result<(), Box<dyn Error>> {
    let name = format!("librecheck-{}.a.gz", platform()?);
    let expected = checksum(&name)?;
    let url = format!("{RELEASES}/v{}/{name}", env::var("CARGO_PKG_VERSION")?);
    let archive = out_dir.join(&name);
    let status = Command::new("curl")
        .args([
            "--fail",
            "--location",
            "--silent",
            "--show-error",
            "--output",
        ])
        .arg(&archive)
        .arg(&url)
        .status()
        .map_err(|error| format!("curl does not run: {error}"))?;
    if !status.success() {
        return Err(format!("{url} is not downloaded: curl gives {status}").into());
    }
    let actual: String = Sha256::digest(fs::read(&archive)?)
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect();
    if actual != expected {
        return Err(format!("{url} has the checksum {actual} instead of {expected}").into());
    }
    io::copy(
        &mut GzDecoder::new(File::open(&archive)?),
        &mut File::create(library)?,
    )?;
    fs::remove_file(&archive)?;
    Ok(())
}

/// Returns the name of the platform of the target in the names of the released files.
fn platform() -> Result<&'static str, Box<dyn Error>> {
    let target = env::var("TARGET")?;
    match target.as_str() {
        "aarch64-apple-darwin" => Ok("macos-arm64"),
        "x86_64-apple-darwin" => Ok("macos-x64"),
        "aarch64-unknown-linux-gnu" => Ok("linux-arm64"),
        "x86_64-unknown-linux-gnu" => Ok("linux-x64"),
        _ => Err(format!("No static library of recheck is released for {target}").into()),
    }
}

/// Returns the SHA-256 checksum of the released file, which `checksums.txt` has in the format of `sha256sum`.
fn checksum(name: &str) -> Result<String, Box<dyn Error>> {
    let path = Path::new(&env::var("CARGO_MANIFEST_DIR")?).join("checksums.txt");
    let checksums = fs::read_to_string(&path)
        .map_err(|error| format!("{} is not read: {error}", path.display()))?;
    checksums
        .lines()
        .filter_map(|line| line.split_once("  "))
        .find(|(_, file)| *file == name)
        .map(|(checksum, _)| checksum.to_owned())
        .ok_or_else(|| format!("{} has no {name}", path.display()).into())
}
