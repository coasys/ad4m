use std::process::Command;

fn git_output(args: &[&str]) -> Option<String> {
    let output = Command::new("git").args(args).output().ok()?;
    if !output.status.success() {
        return None;
    }
    let text = String::from_utf8(output.stdout).ok()?;
    let text = text.trim();
    if text.is_empty() {
        None
    } else {
        Some(text.to_string())
    }
}

fn main() {
    let git_hash =
        git_output(&["rev-parse", "--short", "HEAD"]).unwrap_or_else(|| "unknown".to_string());

    let git_dirty = Command::new("git")
        .args(["diff", "--quiet"])
        .status()
        .map(|status| !status.success())
        .unwrap_or(false);

    println!("cargo:rustc-env=GIT_COMMIT_HASH={git_hash}");
    println!(
        "cargo:rustc-env=GIT_DIRTY={}",
        if git_dirty { "dirty" } else { "clean" }
    );

    // Cargo joins a relative rerun path to this package's root, `cli/`.
    // `cli/.git/HEAD` does not exist, so the script was stale on every
    // build and the restored ad4m unit never stayed fresh. The path git
    // reports is absolute and, on CI, inside the workdir the test job
    // bind-mounts onto the build path.
    for spec in ["HEAD", "index"] {
        if let Some(path) = git_output(&["rev-parse", "--path-format=absolute", "--git-path", spec])
        {
            println!("cargo:rerun-if-changed={path}");
        }
    }
}
