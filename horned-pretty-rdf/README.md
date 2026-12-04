Horned Pretty RDF/XML
=====================

This library, part of [horned-owl](https://github.com/phillord/horned-owl), allows writing of [XML
RDF](https://www.w3.org/TR/rdf12-xml/). It is similar to the
[oxrdfio](https://github.com/oxigraph/oxrdfio) writer, however, unlike oxrdf, it
is aimed at producing a readable syntax by taking the various
shortcuts that the RDF specification provides for. So, for instance, this longer piece of RDF:


```xml
<rdf:Description rdf:about="http://www.w3.org/TR/rdf-syntax-grammar">
  <ex:editor>
    <rdf:Description>
      <ex:homePage>
        <rdf:Description rdf:about="http://purl.org/net/dajobe/">
        </rdf:Description>
      </ex:homePage>
    </rdf:Description>
  </ex:editor>
</rdf:Description>

<rdf:Description rdf:about="http://www.w3.org/TR/rdf-syntax-grammar">
  <ex:editor>
    <rdf:Description>
      <ex:fullName>Dave Beckett</ex:fullName>
    </rdf:Description>
  </ex:editor>
</rdf:Description>

<rdf:Description rdf:about="http://www.w3.org/TR/rdf-syntax-grammar">
  <dc:title>RDF 1.2 XML Syntax</dc:title>
</rdf:Description>
```

will be shrunk using multiple property elements to this:

```xml
<rdf:Description rdf:about="http://www.w3.org/TR/rdf-syntax-grammar">
  <ex:editor>
    <rdf:Description>
      <ex:homePage>
        <rdf:Description rdf:about="http://purl.org/net/dajobe/">
        </rdf:Description>
      </ex:homePage>
      <ex:fullName>Dave Beckett</ex:fullName>
    </rdf:Description>
  </ex:editor>
  <dc:title>RDF 1.2 XML Syntax</dc:title>
</rdf:Description>
```

The library uses its own RDF data model which is similar to oxrdf but
is, however, fully owned but generic. This library can therefore
operate directly over, for example, `Rc<str>` without requiring
conversion to `String` instances.

There are also translators for the oxrdfio data model and
WriterQuadSerializer meaning that this library can be used in a
pluggable way to output any oxrdfio format.

## Example

With `horned-pretty-rdf = "2.0"` and `oxrdfio = "0.2"` as dependencies, this rewrites N-Triples
as readable RDF/XML:

```rust
use horned_pretty_rdf::{ChunkedRdfXmlFormatterConfig, PrettyRdfXmlFormatter, RdfFormatter};
use oxrdfio::{RdfFormat, RdfParser};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let input = r#"
<http://example.com/dog> <http://www.w3.org/2000/01/rdf-schema#label> "Dog" .
<http://example.com/dog> <http://www.w3.org/2000/01/rdf-schema#comment> "A good one" .
"#;

    let mut formatter: PrettyRdfXmlFormatter<String, _> =
        PrettyRdfXmlFormatter::new(Vec::new(), ChunkedRdfXmlFormatterConfig::all())?;
    for quad in RdfParser::from_format(RdfFormat::NTriples).for_slice(input.as_bytes()) {
        formatter.format(quad?.into())?;
    }
    println!("{}", String::from_utf8(formatter.finish()?)?);
    Ok(())
}
```
