# horned-pest

The original [pest](https://pest.rs)-based readers for OWL Functional Syntax
(`horned_pest::ofn`), Manchester Syntax (`horned_pest::omn`) and OBO
(`horned_pest::obo`), split out of [horned-owl](https://github.com/phillord/horned-owl).

**This crate is effectively deprecated.** The hand-written readers in
`horned_owl::io::{ofn, omn, obo}::reader` accept the same languages, are
faster, and can stream; use those. What remains here is the reference
implementation: the differential tests in `tests/` check that the main
readers accept and build exactly what these do, and `horned-corpus` uses it as a
baseline.

Each module has a `read` function with the same signature as the matching
`horned-owl` reader:

```rust
use horned_owl::io::ParserConfiguration;
use horned_owl::model::{Build, RcStr};
use horned_owl::ontology::set::SetOntology;

fn main() -> Result<(), horned_owl::error::HornedError> {
    let source = "Ontology(<http://example.com/animals>
        Declaration(Class(<http://example.com/Dog>)))";
    let build: Build<RcStr> = Build::new_rc();
    let (_ont, _prefixes): (SetOntology<RcStr>, _) = horned_pest::ofn::read(
        &mut source.as_bytes(),
        ParserConfiguration::new(&build),
    )?;
    Ok(())
}
```

Licensed under the LGPL-3.0, as `horned-owl`.
