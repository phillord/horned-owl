# horned-macro

Macros to write ontologies directly in Rust source for
[horned-owl](https://github.com/phillord/horned-owl): `omn!` for Manchester Syntax and `ofn!` for OWL Functional
Syntax.

Each takes a `&Build` and a string literal, and expands to an expression which reads that string
into the ontology type expected at the call site. A syntax mistake in the string is a compile
error. The expansion refers to `horned_owl`, so you need both crates:

```toml
[dependencies]
horned-owl = "7.0.0"
horned-macro = "7.0.0"
```

## Example

```rust
use horned_macro::{ofn, omn};
use horned_owl::model::{Build, RcStr};
use horned_owl::ontology::set::SetOntology;

fn main() {
    let b: Build<RcStr> = Build::new_rc();

    let manchester: SetOntology<RcStr> = omn!(&b, "
        Prefix: : <http://example.com/>
        Ontology: <http://example.com/animals>
        Class: Animal
        Class: Dog
            SubClassOf: Animal
    ");

    let functional: SetOntology<RcStr> = ofn!(&b, "
        Prefix(:=<http://example.com/>)
        Ontology(<http://example.com/animals>
            Declaration(Class(:Animal))
            Declaration(Class(:Dog))
            SubClassOf(:Dog :Animal)
        )
    ");

    assert_eq!(manchester, functional);
}
```

Licensed under the LGPL-3.0, as `horned-owl`.
