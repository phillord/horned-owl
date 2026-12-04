# horned-oml

Support for the [Ontological Modeling Language](https://www.opencaesar.io/oml/) (OML) in
[horned-owl](https://github.com/phillord/horned-owl). OML's semantics are defined by its mapping to OWL 2 DL
and SWRL; this crate reads `.oml` files and produces the OWL that the reference `oml2owl` tool
produces from them.

- `reader` reads OML into a `horned-owl` ontology. `read_path` also finds imports through the
  nearest `catalog.xml`.
- `validate` checks an OML document.
- `writer` writes OML from the OWL that `oml2owl` makes, using its `oml:*` annotations.

## Example

```rust
use horned_owl::model::{Build, Component, RcStr};
use horned_owl::ontology::set::SetOntology;

fn main() -> Result<(), horned_oml::reader::OmlError> {
    let source = "
        vocabulary <http://example.com/animals#> as animals {
            concept Animal
            concept Dog < Animal
        }";
    let build: Build<RcStr> = Build::new_rc();
    let ont: SetOntology<RcStr> = horned_oml::reader::read(source, &build)?;

    assert!(
        ont.iter()
            .any(|ac| matches!(ac.component, Component::SubClassOf(_)))
    );
    Ok(())
}
```

## Command line tools

`cargo install horned-oml` installs `horned-oml2owl` and `horned-owl2oml`, which take the options
of `oml2owl` and `owl2oml` from [owl-adapter](https://github.com/opencaesar/owl-adapter):

```sh
horned-oml2owl -i oml/catalog.xml -o owl/catalog.xml -f ttl
horned-owl2oml -i owl/catalog.xml -o oml/catalog.xml
```

The tools are behind the default `cli` feature; library users can set `default-features = false`.

Licensed under the LGPL-3.0, as `horned-owl`.
