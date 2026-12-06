//! `--catalog`, `--no-catalog` and the `catalog-v001.xml` found beside the input.

use assert_cmd::cargo;
use assert_cmd::prelude::*;
use predicates::prelude::*;
use std::{fs, path::Path, process::Command};

type TestResult = Result<(), Box<dyn std::error::Error>>;

const MAIN: &str = "../src/ont/owl-rdf/withcatalog/import-property.owl";
const IMPORT: &str = "../src/ont/owl-rdf/withcatalog/imports/other-property.owl";

fn catalog(target: &str) -> String {
    format!(
        r#"<?xml version="1.0" encoding="UTF-8"?>
<catalog xmlns="urn:oasis:names:tc:entity:xmlns:xml:catalog">
    <uri name="http://www.example.com/other-property" uri="{target}"/>
</catalog>
"#
    )
}

/// A directory holding `main.owl`, which imports a document that exists
/// only as `store/other-property.owl`, and no catalog.
fn fixture() -> Result<mktemp::Temp, Box<dyn std::error::Error>> {
    let dir = mktemp::Temp::new_dir()?;
    fs::copy(MAIN, dir.join("main.owl"))?;
    fs::create_dir(dir.join("store"))?;
    fs::copy(IMPORT, dir.join("store/other-property.owl"))?;
    Ok(dir)
}

fn horned(dir: &Path, args: &[&str]) -> Command {
    let mut cmd = Command::new(cargo::cargo_bin!("horned"));
    cmd.arg("--local-only").args(args).arg(dir.join("main.owl"));
    cmd
}

#[test]
fn import_fails_without_a_catalog() -> TestResult {
    let dir = fixture()?;
    horned(&dir, &["parse"]).assert().failure();
    Ok(())
}

#[test]
fn explicit_catalog_resolves_imports() -> TestResult {
    let dir = fixture()?;
    let cat = dir.join("elsewhere.xml");
    fs::write(&cat, catalog("store/other-property.owl"))?;

    for command in ["parse", "validate", "summary"] {
        horned(&dir, &[command, "--catalog", cat.to_str().unwrap()])
            .assert()
            .success();
    }
    Ok(())
}

#[test]
fn catalog_v001_beside_the_input_is_found() -> TestResult {
    let dir = fixture()?;
    fs::write(
        dir.join("catalog-v001.xml"),
        catalog("store/other-property.owl"),
    )?;

    for command in ["parse", "validate", "summary", "round"] {
        horned(&dir, &[command]).assert().success();
    }
    Ok(())
}

#[test]
fn no_catalog_disables_discovery() -> TestResult {
    let dir = fixture()?;
    fs::write(
        dir.join("catalog-v001.xml"),
        catalog("store/other-property.owl"),
    )?;

    horned(&dir, &["parse", "--no-catalog"]).assert().failure();
    Ok(())
}

#[test]
fn no_catalog_does_not_disable_an_explicit_catalog() -> TestResult {
    let dir = fixture()?;
    let cat = dir.join("c.xml");
    fs::write(&cat, catalog("store/other-property.owl"))?;

    horned(
        &dir,
        &["--no-catalog", "parse", "--catalog", cat.to_str().unwrap()],
    )
    .assert()
    .success();
    Ok(())
}

#[test]
fn explicit_catalog_wins_over_discovery() -> TestResult {
    let dir = fixture()?;
    // The catalog beside the input points nowhere.
    fs::write(dir.join("catalog-v001.xml"), catalog("store/missing.owl"))?;
    horned(&dir, &["parse"]).assert().failure();

    let cat = dir.join("good.xml");
    fs::write(&cat, catalog("store/other-property.owl"))?;
    horned(&dir, &["parse", "--catalog", cat.to_str().unwrap()])
        .assert()
        .success();
    Ok(())
}

#[test]
fn catalog_is_only_sought_in_the_inputs_directory() -> TestResult {
    let dir = fixture()?;
    fs::write(dir.join("catalog.xml"), catalog("store/other-property.owl"))?;
    fs::create_dir(dir.join("sub"))?;
    fs::copy(MAIN, dir.join("sub/main.owl"))?;
    fs::write(
        dir.join("catalog-v001.xml"),
        catalog("store/other-property.owl"),
    )?;

    // Neither `catalog.xml` nor a parent's catalog is used.
    Command::new(cargo::cargo_bin!("horned"))
        .args(["--local-only", "parse"])
        .arg(dir.join("sub/main.owl"))
        .assert()
        .failure();
    fs::remove_file(dir.join("catalog-v001.xml"))?;
    horned(&dir, &["parse"]).assert().failure();
    Ok(())
}

#[test]
fn input_without_imports_is_unchanged_by_a_catalog() -> TestResult {
    let dir = mktemp::Temp::new_dir()?;
    fs::copy("../src/ont/owl-rdf/and.owl", dir.join("main.owl"))?;
    horned(&dir, &["validate"]).assert().success();
    fs::write(dir.join("catalog-v001.xml"), catalog("nowhere.owl"))?;
    horned(&dir, &["validate"]).assert().success();
    Ok(())
}

#[test]
fn malformed_discovered_catalog_is_an_error() -> TestResult {
    let dir = fixture()?;
    fs::write(dir.join("catalog-v001.xml"), "<catalog><uri name=")?;

    horned(&dir, &["parse"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("Cannot read catalog"));
    horned(&dir, &["parse", "--no-catalog"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("Cannot read catalog").not());
    Ok(())
}

#[test]
fn missing_explicit_catalog_is_an_error() -> TestResult {
    let dir = fixture()?;
    horned(&dir, &["parse", "--catalog", "/no/such/catalog.xml"])
        .assert()
        .failure()
        .stderr(predicate::str::contains("Cannot read catalog"));
    Ok(())
}
