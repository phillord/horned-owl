//! Ensures a pinned ROBOT release is available locally, downloading it to a
//! `dev/` cache directory on first use. Mirrors horned-owl's own
//! `bubo_ensure` (`src/io/mod.rs`): every `reason` / `--robot-ground-truth`
//! run in this crate should be pinned to a known ROBOT version, not
//! whatever (if anything) happens to be on `$PATH`.
//!
//! Downloads via `reqwest` (already a dependency, for `fetch`'s BioPortal
//! calls) rather than shelling out to `wget` or `curl` -- neither is stock
//! on Windows/macOS, and horned-corpus already pulls in one HTTP client
//! directly plus `ureq` transitively via horned-owl's `remote` feature;
//! reusing `reqwest` avoids adding a third.

use crate::compare::{Answer, Types};
use std::path::PathBuf;
use std::sync::OnceLock;

/// The ROBOT release this crate is validated against. Bump deliberately --
/// changing it changes every `reason` / `--robot-ground-truth` result.
const ROBOT_VERSION: &str = "1.9.10";

/// Ensure the pinned ROBOT jar exists at `dev/robot-<version>.jar`,
/// downloading it from the GitHub release if missing, and return its path.
pub fn robot_ensure() -> PathBuf {
    static ROBOT_PATH: OnceLock<PathBuf> = OnceLock::new();

    ROBOT_PATH
        .get_or_init(|| {
            // Anchored to the crate dir via CARGO_MANIFEST_DIR, not a
            // CWD-relative path -- unlike `cargo test` (always run from the
            // crate root), this binary is invoked from wherever a caller's
            // shell happens to be. A flat file directly under dev/ (not a
            // dev/robot-<version>/robot.jar subdirectory), matching
            // bubo_ensure's dev/bubo-0.4.0 convention exactly -- a nested
            // ignored subdirectory confuses `git ls-files --directory`'s
            // untracked-file detection (it reports the containing dev/ as
            // untracked even though its only content is gitignored).
            let local = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                .join(format!("dev/robot-{ROBOT_VERSION}.jar"));

            if !local.exists() {
                let dir = local.parent().expect("robot jar path always has a parent");
                std::fs::create_dir_all(dir).expect("failed to create dev/");
                eprintln!("Downloading ROBOT {ROBOT_VERSION} from GitHub...");
                let url = format!(
                    "https://github.com/ontodev/robot/releases/download/v{ROBOT_VERSION}/robot.jar"
                );
                let bytes = reqwest::blocking::Client::builder()
                    .timeout(std::time::Duration::from_secs(120))
                    .build()
                    .and_then(|c| c.get(&url).send())
                    .and_then(reqwest::blocking::Response::error_for_status)
                    .and_then(|r| r.bytes())
                    .unwrap_or_else(|e| panic!("failed to download ROBOT {ROBOT_VERSION}: {e}"));

                // Written to a temp path and renamed into place, not written
                // directly to `local`: a run killed mid-download would
                // otherwise leave a truncated jar that the `local.exists()`
                // check above treats as already-downloaded on every
                // subsequent run.
                let tmp = local.with_extension("jar.part");
                std::fs::write(&tmp, &bytes)
                    .unwrap_or_else(|e| panic!("failed to write ROBOT {ROBOT_VERSION}: {e}"));
                std::fs::rename(&tmp, &local)
                    .unwrap_or_else(|e| panic!("failed to finalize ROBOT {ROBOT_VERSION}: {e}"));
            }

            local
        })
        .clone()
}

/// A `java -jar <robot.jar>` command ready for callers to append their own
/// `reason` / `validate-profile` / ... subcommand and args to.
///
/// The heap cap is fixed here rather than left to the JVM default (25% of
/// system RAM): four parallel `--jobs` workers each defaulting to several
/// GB pushed the corpus sweep into swap and got a worker OOM-killed.
pub fn robot_command() -> std::process::Command {
    let mut cmd = std::process::Command::new("java");
    cmd.arg("-Xmx4g").arg("-jar").arg(robot_ensure());
    cmd
}

const CLASSIFY_JAVA: &str = include_str!("../java/Classify.java");

/// `java/Classify.java`, compiled against the ROBOT jar into a temporary
/// directory which is removed on drop.
pub struct Classifier {
    dir: PathBuf,
}

impl Classifier {
    pub fn compile() -> anyhow::Result<Self> {
        static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let n = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let classifier = Classifier {
            dir: std::env::temp_dir()
                .join(format!("horned-corpus-classify-{}-{n}", std::process::id())),
        };
        std::fs::create_dir_all(&classifier.dir)?;
        let source = classifier.dir.join("Classify.java");
        std::fs::write(&source, CLASSIFY_JAVA)?;
        let output = std::process::Command::new("javac")
            .arg("-cp")
            .arg(robot_ensure())
            .arg("-d")
            .arg(&classifier.dir)
            .arg(&source)
            .output()
            .map_err(|e| anyhow::anyhow!("cannot run javac (a JDK is needed): {e}"))?;
        anyhow::ensure!(
            output.status.success(),
            "javac failed: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        Ok(classifier)
    }

    /// A command ready for the reasoner name, input and output arguments.
    pub fn command(&self) -> anyhow::Result<std::process::Command> {
        let classpath = std::env::join_paths([robot_ensure(), self.dir.clone()])?;
        let mut cmd = std::process::Command::new("java");
        cmd.arg("-Xmx4g").arg("-cp").arg(classpath).arg("Classify");
        Ok(cmd)
    }
}

impl Drop for Classifier {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.dir);
    }
}

/// The answer in `Classify`'s output, or its error message. `None` if the
/// output is neither.
pub fn parse_classification(text: &str) -> Option<Result<Answer, String>> {
    let mut complete = false;
    let mut answer: Option<Answer> = None;
    let mut types = Types::new(false);
    for line in text.lines() {
        let mut fields = line.split('\t');
        match (fields.next()?, fields.next()?) {
            ("error", message) => return Some(Err(message.chars().take(300).collect())),
            ("complete", v) => complete = v == "true",
            ("consistent", v) => answer = Some(Answer::new(v == "true", complete)),
            ("unsat", class) => answer.as_mut()?.unsatisfiable(class),
            ("sub", sub) => answer.as_mut()?.subsumption(sub, fields.next()?),
            ("type", individual) => types.instance(individual, fields.next()?),
            ("realised", _) => {
                types.complete = complete;
                answer.as_mut()?.types = Some(std::mem::take(&mut types));
            }
            ("realising" | "unrealised", _) => (),
            _ => return None,
        }
    }
    answer.map(Ok)
}

/// Of the output of a run that did not finish, the part before it began to
/// realise: a whole classification. `None` if it did not get that far.
pub fn classification_before_realising(text: &str) -> Option<&str> {
    text.find("\nrealising\t").map(|end| &text[..=end])
}

/// Why `Classify` gave no types, if it says.
pub fn unrealised_message(text: &str) -> Option<String> {
    text.lines()
        .find_map(|l| l.strip_prefix("unrealised\t"))
        .map(|message| message.chars().take(300).collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn classification_output_is_parsed() {
        let a = parse_classification("complete\ttrue\nconsistent\ttrue\nunsat\tU\nsub\tA\tB\n")
            .unwrap()
            .unwrap();
        assert!(a.complete && a.consistent);
        assert_eq!(a.unsatisfiable, ["U".to_string()].into());
        assert_eq!(a.subsumptions, [("A".to_string(), "B".to_string())].into());
    }

    #[test]
    fn types_are_parsed_once_all_are_there() {
        let classified = "complete\ttrue\nconsistent\ttrue\nsub\tA\tB\n";
        let started = format!("{classified}realising\ttrue\ntype\ti\tA\n");
        let parse = |text: &str| parse_classification(text).unwrap().unwrap();

        let types = parse(&format!("{started}realised\ttrue\n")).types.unwrap();
        assert!(types.complete);
        assert_eq!(types.of, [("i".to_string(), "A".to_string())].into());

        let failed = format!("{started}unrealised\tboom\n");
        assert_eq!(parse(&failed).types, None);
        assert_eq!(unrealised_message(&failed), Some("boom".into()));

        // Killed part way through a line.
        let killed = format!("{started}type\ti");
        assert_eq!(classification_before_realising(&killed), Some(classified));
        assert_eq!(classification_before_realising(classified), None);
    }

    #[test]
    fn classification_errors_and_truncated_output() {
        assert_eq!(
            parse_classification("complete\ttrue\nerror\tboom\n"),
            Some(Err("boom".into()))
        );
        assert_eq!(parse_classification(""), None);
        assert_eq!(parse_classification("complete\ttrue\n"), None);
    }
}
