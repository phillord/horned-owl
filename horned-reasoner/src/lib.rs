//! A common interface to OWL reasoners for `horned-owl`.
//!
//! A [`Reasoner`] makes a [`Session`] for an ontology, and each [`Session`]
//! question returns an [`Answer`]: a value with its [`Completeness`], or a
//! [`Failure`].
//!
//! ```
//! use horned_owl::model::RcStr;
//! use horned_owl::ontology::set::SetOntology;
//! use horned_reasoner::{Load, Options, reasoners};
//!
//! let ontology = SetOntology::<RcStr>::new();
//! for reasoner in reasoners::<RcStr>() {
//!     let mut session = reasoner.load(ontology.clone(), &Options::default())?;
//!     let reply = session.classify()?;
//!     println!("{}: {:?}", reasoner.info().name, reply.completeness);
//! }
//! # Ok::<(), horned_reasoner::Failure>(())
//! ```
//!
//! # Features
//!
//! Each reasoner is a feature.
//!
//! | Feature      | Reasoner          | Default |
//! |--------------|-------------------|---------|
//! | `rustdl`     | rustdl            | yes     |
//! | `whelk`      | whelk-rs          | yes     |
//! | `structural` | horned-structural | yes     |
//! | `pellet`     | pellet-rs         | no      |
//!
//! `structural` is not a full reasoner: it closes the class and property
//! hierarchies that the ontology states. It uses `SubClassOf` between named
//! classes, `SubObjectPropertyOf` between two named properties or two inverses,
//! `SubDataPropertyOf`, and the equivalences of each. It ignores every other
//! logical axiom, class expressions and property chains included, and does not
//! check consistency or realise. What it says is entailed is entailed.
//!
//! # Licence
//!
//! This crate is LGPL-3.0. pellet-rs is AGPL-3.0, so **any binary built with the
//! `pellet` feature is AGPL-3.0**. Cargo unifies features across a build, so one
//! crate enabling `pellet` enables it for everything linked with it.

mod closure;
mod hierarchy;
#[cfg(feature = "pellet")]
pub mod pellet;
mod reasoner;
#[cfg(feature = "rustdl")]
pub mod rustdl;
mod signature;
#[cfg(feature = "structural")]
pub mod structural;
#[cfg(feature = "whelk")]
pub mod whelk;

pub use closure::read_closure;
pub use hierarchy::Hierarchy;
pub use horned_profile::Profile;
pub use reasoner::*;
pub use signature::Signature;

/// The reasoners built in.
pub fn reasoners<A: horned_owl::model::ForIRI + 'static>() -> Vec<Box<dyn Reasoner<A>>> {
    vec![
        #[cfg(feature = "pellet")]
        Box::new(pellet::Pellet),
        #[cfg(feature = "rustdl")]
        Box::new(rustdl::Rustdl),
        #[cfg(feature = "whelk")]
        Box::new(whelk::Whelk),
        #[cfg(feature = "structural")]
        Box::new(structural::Structural),
    ]
}
