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
    // `cli/.git/HEAD` does not exist, so a relative path made the script
    // stale on every build and the restored ad4m unit never stayed fresh.
    // Absolute paths are inside the CI workdir, which the test job
    // bind-mounts onto the build path. A missing loose ref is skipped:
    // once packed, that file is gone, and a missing rerun path is stale
    // forever. `packed-refs` and the branch ref cover a commit that does
    // not rewrite `HEAD` itself.
    for spec in ["HEAD", "index", "packed-refs"] {
        if let Some(path) = git_output(&["rev-parse", "--path-format=absolute", "--git-path", spec])
        {
            rerun_if_file(&path);
        }
    }
    if let Some(reference) = git_output(&["symbolic-ref", "-q", "HEAD"]) {
        if let Some(path) = git_output(&[
            "rev-parse",
            "--path-format=absolute",
            "--git-path",
            &reference,
        ]) {
            rerun_if_file(&path);
        }
    }
    // A packed branch has no loose file, so the loop above does not watch it.
    // The next commit creates that file and does not rewrite HEAD, the index,
    // or packed-refs. refs/heads exists in both states, and a new file there
    // changes the directory.
    if let Some(path) = git_output(&[
        "rev-parse",
        "--path-format=absolute",
        "--git-path",
        "refs/heads",
    ]) {
        if std::path::Path::new(&path).is_dir() {
            println!("cargo:rerun-if-changed={path}");
        }
    }

    // Any explicit rerun path replaces Cargo's default "any file in the
    // package" scan. `git diff --quiet` is the whole worktree, so an edit
    // outside `cli/` would otherwise leave GIT_DIRTY at the previous value
    // while Cargo relinks this binary.
    watch_worktree();
}

fn rerun_if_file(path: &str) {
    if std::path::Path::new(path).is_file() {
        println!("cargo:rerun-if-changed={path}");
    }
}

fn watch_worktree() {
    let Some(toplevel) = git_output(&["rev-parse", "--show-toplevel"]) else {
        return;
    };
    // `git ls-files` from this package only lists `cli/`. `git diff --quiet`
    // sees the whole worktree, so list from the toplevel.
    let Ok(output) = Command::new("git")
        .args(["-C", &toplevel, "ls-files", "-z", "--full-name"])
        .output()
    else {
        return;
    };
    if !output.status.success() {
        return;
    }
    let Ok(pkg) = std::env::current_dir() else {
        return;
    };
    let root = std::path::PathBuf::from(toplevel);
    for entry in output.stdout.split(|byte| *byte == 0) {
        if entry.is_empty() {
            continue;
        }
        let Ok(rel) = std::str::from_utf8(entry) else {
            continue;
        };
        let abs = root.join(rel);
        // A deleted tracked file is still in the index. Emitting a path that
        // is not there makes Cargo treat the script as stale on every later
        // build. The build that still lists the old path reruns once.
        if !abs.exists() {
            continue;
        }
        if let Ok(local) = abs.strip_prefix(&pkg) {
            if !local.as_os_str().is_empty() {
                println!("cargo:rerun-if-changed={}", local.display());
            }
        } else {
            println!("cargo:rerun-if-changed={}", abs.display());
        }
    }
}
