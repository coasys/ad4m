use sha2::{Digest, Sha256};
use std::path::Path;
use std::process::Command;

/// The Unyt alliance DNA (HoloFuel MainNet), as unyt-release publishes it. To take a new
/// release, set the version and the sha256 from that release's `SHA256SUMS`.
const ALLIANCE_DNA_VERSION: &str = "1.0.1";
const ALLIANCE_DNA_URL: &str =
    "https://github.com/unytco/unyt-release/releases/download/v1.0.1/alliance.dna";
const ALLIANCE_DNA_SHA256: &str =
    "5ef488a86689d4135004937b691b4896e9d2a53ede64de43a0165896e152658e";

fn main() {
    // The web executor (wasm32) has no Deno snapshot, no dapp and no Holochain DNA; it
    // reports its commit as native does (`globals::AD4M_COMMIT`).
    if std::env::var("CARGO_CFG_TARGET_ARCH").as_deref() == Ok("wasm32") {
        embed_git_commit();
        return;
    }
    println!(
        "cargo:rustc-env=ALLIANCE_DNA_VERSION={}",
        ALLIANCE_DNA_VERSION
    );

    embed_git_commit();
    download_alliance_dna();
}

/// The commit this executor is built from, as `AD4M_GIT_COMMIT` (empty when unknown), so
/// `runtime.info` can report it next to the version. The version alone says which release a build
/// descends from; every build between two releases reports the same one.
///
/// An explicit `AD4M_GIT_COMMIT` wins, then CI's own variables, then `git rev-parse HEAD`. A build
/// from a source tarball has no `.git` and reports no commit rather than failing.
fn embed_git_commit() {
    println!("cargo:rerun-if-env-changed=AD4M_GIT_COMMIT");
    println!("cargo:rerun-if-env-changed=GITHUB_SHA");
    println!("cargo:rerun-if-env-changed=CIRCLE_SHA1");

    let from_env = ["AD4M_GIT_COMMIT", "GITHUB_SHA", "CIRCLE_SHA1"]
        .iter()
        .find_map(|name| std::env::var(name).ok().filter(|v| !v.is_empty()));

    let commit = from_env.or_else(|| {
        let git = |args: &[&str]| {
            Command::new("git")
                .args(args)
                .output()
                .ok()
                .filter(|o| o.status.success())
                .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string())
                .filter(|s| !s.is_empty())
        };
        let commit = git(&["rev-parse", "HEAD"])?;
        // Re-run when HEAD moves: a checkout or a commit changes HEAD itself or the ref it points
        // at, and a ref that has been packed lives in packed-refs. `--git-path` finds each file in a
        // worktree as well as in a plain checkout. `rerun-if-changed=build.rs` above narrows the
        // triggers to the files named, so without these a rebuild would keep the old commit.
        for path in ["HEAD", "packed-refs"] {
            if let Some(file) = git(&["rev-parse", "--git-path", path]) {
                println!("cargo:rerun-if-changed={}", file);
            }
        }
        if let Some(reference) = git(&["symbolic-ref", "-q", "HEAD"]) {
            if let Some(file) = git(&["rev-parse", "--git-path", &reference]) {
                println!("cargo:rerun-if-changed={}", file);
            }
        }
        Some(commit)
    });

    println!(
        "cargo:rustc-env=AD4M_GIT_COMMIT={}",
        commit.unwrap_or_default()
    );
}

fn download_alliance_dna() {
    // Re-run when the pinned version changes or the cached DNA is replaced.
    println!("cargo:rerun-if-changed=build.rs");

    let out_dir = std::env::var("OUT_DIR").unwrap();
    let dest = Path::new(&out_dir).join("alliance.dna");
    println!("cargo:rerun-if-changed={}", dest.display());

    // A cached file is kept only when it has the pinned hash (an older version's DNA does not).
    if sha256_of(&dest).as_deref() == Some(ALLIANCE_DNA_SHA256) {
        return;
    }

    println!(
        "cargo:warning=Downloading alliance DNA v{} from GitHub...",
        ALLIANCE_DNA_VERSION
    );

    // Into a file of its own first, so a download that fails or does not match is never
    // taken for the cached file.
    let partial = Path::new(&out_dir).join("alliance.dna.part");
    let status = Command::new("curl")
        .args([
            "-L",
            "--fail",
            "--silent",
            "--show-error",
            "-o",
            partial.to_str().unwrap(),
            ALLIANCE_DNA_URL,
        ])
        .status()
        .expect("failed to run curl – is it installed?");

    assert!(
        status.success(),
        "Failed to download alliance DNA from {}",
        ALLIANCE_DNA_URL
    );

    let got = sha256_of(&partial).unwrap_or_default();
    if got != ALLIANCE_DNA_SHA256 {
        let _ = std::fs::remove_file(&partial);
        panic!(
            "alliance.dna from {} has sha256 {}, but build.rs pins {} for v{}. \
             Set ALLIANCE_DNA_SHA256 to the hash in that release's SHA256SUMS.",
            ALLIANCE_DNA_URL, got, ALLIANCE_DNA_SHA256, ALLIANCE_DNA_VERSION
        );
    }
    // Cargo takes a file newer than the start of this run for a change, so one written now
    // would re-run the script, and recompile the crate, on the next build as well. Date it
    // back to this script's binary, which was built before the run started.
    let built = std::env::current_exe()
        .and_then(std::fs::metadata)
        .and_then(|m| m.modified())
        .unwrap();
    std::fs::File::options()
        .write(true)
        .open(&partial)
        .and_then(|f| f.set_modified(built))
        .unwrap();
    std::fs::rename(&partial, &dest).unwrap();

    let size = std::fs::metadata(&dest).unwrap().len();
    println!(
        "cargo:warning=Downloaded alliance DNA v{} ({} bytes)",
        ALLIANCE_DNA_VERSION, size
    );
}

/// The sha256 of a file as lowercase hex, or None when it cannot be read.
fn sha256_of(path: &Path) -> Option<String> {
    let bytes = std::fs::read(path).ok()?;
    Some(format!("{:x}", Sha256::digest(bytes)))
}
