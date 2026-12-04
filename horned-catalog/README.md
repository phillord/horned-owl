# horned-catalog

Parsing and resolution of [OASIS XML Catalogs](https://www.oasis-open.org/committees/entity/spec-2001-08-06.html),
which map IRIs to local files. It is part of [horned-owl](https://github.com/phillord/horned-owl), which uses it to
resolve ontology imports, but it does not depend on `horned-owl` and can be used on its own.

Supported entries are `uri`, `system`, `rewriteURI`, `rewriteSystem`, `nextCatalog` and `group`.
The `public` and `delegate*` entries are not supported.

## Example

```rust
use horned_catalog::Catalog;
use std::path::PathBuf;

fn main() -> Result<(), horned_catalog::CatalogError> {
    let xml = r#"<catalog xmlns="urn:oasis:names:tc:entity:xmlns:xml:catalog">
        <uri name="http://example.com/pizza" uri="pizza.owl"/>
    </catalog>"#;

    // Relative targets are resolved against the second argument.
    // `Catalog::from_path` reads a catalog file instead.
    let catalog = Catalog::from_str(xml, "/ontologies")?;

    assert_eq!(
        catalog.resolve("http://example.com/pizza"),
        Some(PathBuf::from("/ontologies/pizza.owl"))
    );
    assert_eq!(catalog.resolve("http://example.com/other"), None);
    Ok(())
}
```

Licensed under the LGPL-3.0, as `horned-owl`.
