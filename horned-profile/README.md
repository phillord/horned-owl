# horned-profile

Checks whether an ontology loaded with [horned-owl](https://github.com/phillord/horned-owl) conforms to
OWL 2 DL and the [OWL 2 profiles](https://www.w3.org/TR/owl2-profiles/) EL, QL and RL.

`check` reports the violations for one profile; `conformant_profiles` lists every profile an
ontology conforms to. The command line equivalent is `horned profile`, from
[horned-bin](https://github.com/phillord/horned-owl/tree/main/horned-bin).

## Example

```rust
use horned_owl::io::ParserConfiguration;
use horned_owl::model::{Build, RcStr};
use horned_owl::ontology::set::SetOntology;
use horned_profile::{Profile, check, conformant_profiles};

fn main() -> Result<(), horned_owl::error::HornedError> {
    let source = "
        Prefix(:=<http://example.com/>)
        Ontology(<http://example.com/animals>
            Declaration(Class(:Cat))
            Declaration(Class(:Dog))
            Declaration(Class(:Pet))
            SubClassOf(ObjectUnionOf(:Cat :Dog) :Pet)
        )";
    let build: Build<RcStr> = Build::new_rc();
    let (ont, _prefixes): (SetOntology<RcStr>, _) = horned_owl::io::ofn::reader::read(
        &mut source.as_bytes(),
        ParserConfiguration::new(&build),
    )?;

    // EL has no class union.
    let report = check(&ont, Profile::EL);
    assert!(!report.is_conformant());
    for violation in report.violations() {
        println!("{violation:?}");
    }

    println!("Conforms to {:?}", conformant_profiles(&ont));
    Ok(())
}
```

Licensed under the LGPL-3.0, as `horned-owl`.
