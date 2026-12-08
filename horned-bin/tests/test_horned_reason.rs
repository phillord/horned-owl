//! `horned reason` runs `horned-reason`, which is stood in for here.
#![cfg(unix)]

use std::os::unix::fs::PermissionsExt;
use std::path::PathBuf;
use std::process::Command;
use std::sync::{Mutex, MutexGuard, PoisonError};

use assert_cmd::cargo;

/// A program cannot be run while another thread's child still holds it open
/// for writing, so each test writes and runs its programs alone.
static ALONE: Mutex<()> = Mutex::new(());

/// A directory holding `horned` and, if given, a `horned-reason` script.
fn install(script: Option<&str>) -> (MutexGuard<'static, ()>, mktemp::Temp, PathBuf) {
    let alone = ALONE.lock().unwrap_or_else(PoisonError::into_inner);
    let dir = mktemp::Temp::new_dir().unwrap();
    let horned = dir.join("horned");
    std::fs::copy(cargo::cargo_bin!("horned"), &horned).unwrap();
    if let Some(script) = script {
        let reason = dir.join("horned-reason");
        std::fs::write(&reason, format!("#!/bin/sh\n{script}\n")).unwrap();
        std::fs::set_permissions(&reason, std::fs::Permissions::from_mode(0o755)).unwrap();
    }
    (alone, dir, horned)
}

fn run(command: &mut Command) -> (i32, String, String) {
    let output = command.env("PATH", "").output().unwrap();
    (
        output.status.code().unwrap(),
        String::from_utf8(output.stdout).unwrap(),
        String::from_utf8(output.stderr).unwrap(),
    )
}

#[test]
fn arguments_and_exit_code_are_passed_on() {
    let (_alone, _dir, horned) = install(Some(r#"echo "$@"; exit 2"#));
    for (args, passed) in [
        (&["reason", "list"][..], "list\n"),
        (
            &["--local-only", "reason", "check", "reason"],
            "--local-only check reason\n",
        ),
        (
            &["--catalog", "reason", "reason", "check", "a.ofn"],
            "--catalog reason check a.ofn\n",
        ),
        (&["reason", "--help"], "--help\n"),
    ] {
        let (code, out, err) = run(Command::new(&horned).args(args));
        assert_eq!((code, out.as_str()), (2, passed), "{args:?} {err}");
    }
}

#[test]
fn another_subcommand_is_not_passed_on() {
    let (_alone, _dir, horned) = install(Some("exit 2"));
    let (code, _, err) = run(Command::new(&horned).args(["parse", "reason"]));
    assert_ne!(code, 2, "{err}");
}

#[test]
fn a_missing_program_is_reported() {
    let (_alone, _dir, horned) = install(None);
    let (code, out, err) = run(Command::new(&horned).args(["reason", "list"]));
    assert_eq!((code, out.as_str()), (3, ""));
    assert!(
        err.contains("horned-reason, which is not installed"),
        "{err}"
    );
}
