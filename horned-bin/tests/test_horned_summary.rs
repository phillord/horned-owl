use assert_cmd::cargo;
use assert_cmd::prelude::*;

use predicates::prelude::*;
use std::process::Command;

const ONT: &str = "../src/ont/owl-functional/annotation-with-annotation-and-sibling.ofn";

#[test]
fn integration_summary_reports_annotations() -> Result<(), Box<dyn std::error::Error>> {
    let mut cmd = Command::new(cargo::cargo_bin!("horned"));
    cmd.arg("summary").arg(ONT);
    cmd.assert()
        .success()
        .stdout(predicate::str::contains("Annotated Components: "))
        .stdout(predicate::str::contains("Nested Annotations: "))
        .stdout(predicate::str::contains(
            "Annotations per Annotated Component",
        ));
    Ok(())
}
