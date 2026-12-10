# AGENTS.md

Rules for anyone, human or agent, sending a change to horned-owl. Read
`contribute.md` for hook installation.

## The project

Horned-OWL is a Rust library for reading, writing and manipulating OWL 2
ontologies, including SWRL rules. It is built to handle ontologies with
millions of terms. It reads and writes the RDF syntaxes, OWL/XML, Functional,
Manchester and OBO.

The repository is a Cargo workspace: the `horned-owl` library at the root, the
command line tools in `horned-bin`, and supporting crates in the other
`horned-*` directories.

## Before you start

- Open or find an issue first for anything beyond a small fix, and say you are
  working on it. Duplicated fixes have been closed as superseded.
- Do not add a dependency, a Cargo feature or a public configuration option
  without agreeing it in the issue first.
- Tolerance of non-conforming input goes behind the existing `lax` flag of the
  reader or writer. Do not add a second flag.

## Branches and pull requests

- Fork, then branch from the current `devel` with a topic branch. Never open a
  PR from your fork's `devel`.
- Target `devel`. It is the default branch and the development line (7.0);
  `main` is the released crate.
- One PR per issue or logical change. Unrelated formatting or refactoring goes
  in its own PR.
- A PR body says: what changed and why, `Closes #N` for the issue it finishes,
  which tests cover it, and any breaking change to the public API.
- If an AI tool wrote a substantial part of the change, say so
  in one line of the PR body. You are accountable for every line. Do not add AI
  tools as `Co-Authored-By` trailers.

## Commits

- One logical change per commit, with its tests and regenerated fixtures. Every
  commit builds and passes the checks below.
- Subject: a short imperative sentence ("Read anonymous individuals from RDF").
  No `feat:` or `fix:` prefix, no ticket prefix, no emoji.
- Add a body only when the reason is not obvious, in a short paragraph of what
  is durable. Leave out how you debugged or verified it.
- No WIP, `fixup!` or "address review" commits in the final branch.
- Commit messages are final. The maintainer normally lands your commits as they
  are, with you as author.

## Keeping a PR up to date

Avoid merge commits where they are unnecessary. If you can merge to `devel`
yourself, that is usually the case: rebase and fast-forward.

If you are contributing from a fork, you will not be asked to keep rebasing
while your PR waits, as `devel` may well move again before it lands. Merges are
fine.

- Add `phillord/horned-owl` as `upstream`, and start from `upstream/devel`.
- To pick up changes or resolve a conflict, merge `upstream/devel` into your
  branch or rebase onto it, whichever you prefer.
- Re-run the checks after either. If you rebase, push with
  `git push --force-with-lease`, only to your own PR branch, and during a
  review say in a comment that you have.
- Avoid stacked PRs. Put dependent commits in one PR, or wait for the first to
  land. If you must stack, state "depends on #N" in the body.
- The maintainer may land the PR by merge, rebase-merge or cherry-pick. If it is
  then closed with a comment giving the new commit hashes, that is a normal
  outcome.

## Checks to run before opening a PR

Run from the repository root of a clean checkout. CI runs these through
`pre-commit` on every PR, apart from `cargo check --benches`.

```sh
cargo fmt --check --
make clippy             # cargo clippy --workspace --all-targets --features horned-bin/oml
make quick-test         # unit and integration tests, skipping network/large-file tests
./dev/untracked-files.sh  # no stray untracked files may remain
cargo check --benches   # if you touched anything performance related
```

To run them on every commit: `pip install pre-commit && pre-commit install &&
pre-commit install -t pre-push`.

Fix warnings you introduce. Do not silence a clippy lint without a one-line
reason.

## Tests

- Never edit an existing test or fixture to make it pass. If you think an
  expectation is wrong, say why in the PR and leave it for the maintainer.
- Reader or writer bug: add a bubo fixture, as below.
- Bug in anything else: a regression test that fails before your fix and
  passes after.
- New public API: a doc comment with a short first line, plus a test.
- Run `make just-bubo` then `cargo test` after touching `src/ont`: fixture
  discovery is compile-time, so a stale build can miss changed files.
- Real-world ontology behaviour (round-trip, profiles): see `horned-corpus/`
  and its README. Include before/after counts in the PR if you ran it.

### Bubo fixtures

Most reader and writer tests are generated. A script in `src/ont/bubo/`
describes a small ontology once, using
[Tawny Bubo](https://github.com/phillord/tawny-bubo), and the OWL API writes it
in each syntax into `src/ont/owl-*`. The tests pick up those files and compare
what the readers make of them. This checks horned-owl against the OWL API, not
against our own idea of each syntax.

- Add `src/ont/bubo/<name>.clj`, copying a neighbour.
- Run `make fetch_bubo` once (needs `wget` and Java 21), then `make just-bubo`.
- Commit the generated files with the `.clj`. Never edit them by hand.
- Only the OWL/XML reader needs its own test that the ontology was read
  correctly.
- Where the OWL API cannot produce the case, write the file by hand in a
  `manual/` directory under `src/ont/`, or a test in `tests/`, and say why.

## Code

- `cargo fmt` formatting is enforced, including `rustfmt.toml`
  (`array_width=100`). Do not reformat code you do not change.
- Doc comments and comments state what the code is for, not its history. One
  line by default.
- Rust edition 2024. horned-owl tracks the latest stable Rust, so newer language
  and library features are fine. Raise `rust-version` in `Cargo.toml` if your
  change needs it.

## Compatibility

- `devel` may break the public API. Say so under a "Breaking" heading in the
  PR body, list what callers must change, and keep the break as small as the
  change needs. Do not edit `releases.md` or bump versions; the maintainer
  does both.
- A change that is not breaking must not alter existing signatures or the
  default output of a writer.
- Do not touch `Cargo.lock` (ignored), crate version numbers, `CITATION.cff`,
  `make-new-release` or `.github/`.

## Performance

- A claim of faster or smaller needs numbers in the PR: the command, before and
  after, from the same checkout and build directory, on a release build.
  Use `cargo bench --bench <name>` (`benches/`) with `critcmp`, or the corpus
  tools for memory.
- Do not trade correctness for speed without the maintainer agreeing in the
  issue.

## What not to touch

- Generated files in `src/ont/owl-*`, `oml-from-bubo`, `owl-from-oml`: change
  the `.clj` source and regenerate.
- `horned-corpus/known_failures.json` and `requires_lax.json`: entries need a
  self-contained cause and are the maintainer's call.
- Anything under `dev/` other than a script you were asked to change.
- Licence: contributions are under the licence of the crate you change
  (LGPL-3.0; `horned-corpus` is MIT OR LGPL-3.0).
