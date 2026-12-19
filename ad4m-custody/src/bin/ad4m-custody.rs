//! The custody service as a sidecar process: see `ad4m_custody::sidecar`.
//!
//! `ad4m-custody --executor-port <port> --universe <staging|production> [--custody-dir <dir>]`, with the executor's custody credential
//! as the first line of stdin and the requests after it. Exits 0 when stdin closes, 2 on a bad
//! configuration: an unknown argument, no credential line, or a custody credential in the
//! environment.

use std::process::ExitCode;

use ad4m_custody::sidecar::{self, Config, Stopped};

fn main() -> ExitCode {
    sidecar::log_to_stderr();
    let config = match Config::parse(std::env::args().skip(1), |name| std::env::var(name).ok()) {
        Ok(config) => config,
        Err(problem) => {
            eprintln!("[ad4m-custody] {problem}");
            return ExitCode::from(2);
        }
    };
    match sidecar::main(config) {
        Ok(()) => ExitCode::SUCCESS,
        Err(Stopped::NoCredential(problem)) => {
            eprintln!("[ad4m-custody] {problem}");
            ExitCode::from(2)
        }
        Err(e) => {
            eprintln!("[ad4m-custody] {e}");
            ExitCode::FAILURE
        }
    }
}
