//! Write Manchester Syntax ([`omn!`]) or OWL Functional Syntax ([`ofn!`])
//! directly in Rust source -- named after the file extension each
//! format already uses elsewhere in this repo (`.omn`, `.ofn`).
//!
//! Each macro reads the embedded text at compile time with
//! `horned_owl::io::{omn,ofn}::reader::read` (a genuine Rust compile error
//! if the reader rejects it), then expands to a call into the same reader
//! to construct the ontology at runtime.
//!
//! The document is a quoted string, not bare tokens. An earlier version
//! of `omn!` took unquoted tokens instead (no string at all) -- see
//! `dev/doc/horned-macro-plan.md`'s "Unquoted tokens: tried and reverted"
//! section in the horned-owl repository for why that was abandoned: it could never accept a full
//! `<http://...>` IRI (Rust's lexer strips `//` as a comment before any
//! macro sees tokens), which meant it wasn't actually accepting the
//! real grammar, only a CURIE-only dialect of it. A quoted string has
//! no such restriction -- the full grammar `read` already supports is
//! available here, unrestricted.

use horned_owl::error::HornedError;
use horned_owl::io::ParserConfiguration;
use horned_owl::model::Build;
use horned_owl::ontology::set::SetOntology;
use proc_macro::TokenStream;
use quote::quote;
use syn::parse::{Parse, ParseStream};
use syn::{Expr, LitStr, Token, parse_macro_input};

struct MacroInput {
    build: Expr,
    text: LitStr,
}

impl Parse for MacroInput {
    fn parse(input: ParseStream) -> syn::Result<Self> {
        let build: Expr = input.parse()?;
        input.parse::<Token![,]>()?;
        let text: LitStr = input.parse()?;
        Ok(MacroInput { build, text })
    }
}

/// Shared expansion for `omn!`/`ofn!`: read the text at compile time, and
/// on success emit a call into the same reader.
fn expand(
    input: TokenStream,
    label: &str,
    check: impl Fn(&str) -> Result<(), HornedError>,
    reader_call: proc_macro2::TokenStream,
) -> TokenStream {
    let MacroInput { build, text } = parse_macro_input!(input as MacroInput);

    if let Err(e) = check(&text.value()) {
        let message = format!("{label}!: invalid ontology: {e}");
        return syn::Error::new(text.span(), message)
            .to_compile_error()
            .into();
    }

    let expanded = quote! {
        match #reader_call(
            &mut #text.as_bytes(),
            ::horned_owl::io::ParserConfiguration::new(#build),
        ) {
            ::std::result::Result::Ok((onto, _prefixes)) => onto,
            ::std::result::Result::Err(e) => panic!(
                "horned-macro: `{}!` passed its compile-time check but failed at \
                 runtime construction: {}",
                #label,
                e,
            ),
        }
    };

    expanded.into()
}

/// Parse `$text` as a Manchester Syntax document at compile time, and
/// expand to code that constructs the ontology at runtime via `$build`
/// (a `&Build<A>` for whatever `A: ForIRI` the surrounding code uses).
///
/// ```
/// # use horned_owl::model::Build;
/// # use horned_owl::ontology::set::SetOntology;
/// # use horned_macro::omn;
/// let b = Build::new_rc();
/// let onto: SetOntology<_> = omn!(&b, "
///     Prefix: : <http://example.org/>
///     Class: Foo
///     Class: Bar
///         SubClassOf: Foo
/// ");
/// ```
///
/// Text which the reader rejects, whether for a syntax mistake or for
/// something like an undeclared prefix, is a compile error at the macro
/// invocation site. Line and column numbers in the message count from the
/// start of the string.
#[proc_macro]
pub fn omn(input: TokenStream) -> TokenStream {
    expand(
        input,
        "omn",
        |text| {
            let build = Build::new_rc();
            horned_owl::io::omn::reader::read::<_, _, SetOntology<_>, _>(
                text.as_bytes(),
                ParserConfiguration::new(&build),
            )
            .map(|_| ())
        },
        quote! { ::horned_owl::io::omn::reader::read },
    )
}

/// Parse `$text` as an OWL Functional Syntax document at compile time,
/// and expand to code that constructs the ontology at runtime via
/// `$build` (a `&Build<A>` for whatever `A: ForIRI` the surrounding
/// code uses).
///
/// ```
/// # use horned_owl::model::Build;
/// # use horned_owl::ontology::set::SetOntology;
/// # use horned_macro::ofn;
/// let b = Build::new_rc();
/// let onto: SetOntology<_> = ofn!(&b, "
///     Prefix(:=<http://example.org/>)
///     Ontology(<http://example.org/>
///         Declaration(Class(:Foo))
///         Declaration(Class(:Bar))
///         SubClassOf(:Bar :Foo)
///     )
/// ");
/// ```
///
/// Text which the reader rejects, whether for a syntax mistake or for
/// something like an undeclared prefix, is a compile error at the macro
/// invocation site. Line and column numbers in the message count from the
/// start of the string.
#[proc_macro]
pub fn ofn(input: TokenStream) -> TokenStream {
    expand(
        input,
        "ofn",
        |text| {
            let build = Build::new_rc();
            horned_owl::io::ofn::reader::read::<_, _, SetOntology<_>, _>(
                &mut text.as_bytes(),
                ParserConfiguration::new(&build),
            )
            .map(|_| ())
        },
        quote! { ::horned_owl::io::ofn::reader::read },
    )
}
