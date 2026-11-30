//! The set of annotations attached to a component or another annotation.
use std::fmt::{Debug, Formatter};
use std::iter::FusedIterator;

use thin_vec::ThinVec;

use super::Annotation;

/// An ordered set of [`Annotation`].
///
/// Iteration is in `Ord` order and duplicates are dropped. The empty
/// set does not allocate and is one pointer wide.
#[derive(Clone, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct AnnotationSet<A>(ThinVec<Annotation<A>>);

impl<A> AnnotationSet<A> {
    pub fn new() -> Self {
        AnnotationSet(ThinVec::new())
    }

    pub fn len(&self) -> usize {
        self.0.len()
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    pub fn iter(&self) -> Iter<'_, A> {
        Iter(self.0.iter())
    }
}

impl<A: Ord> AnnotationSet<A> {
    pub fn contains(&self, ann: &Annotation<A>) -> bool {
        self.0.binary_search(ann).is_ok()
    }

    /// Add `ann`, returning whether it was absent.
    pub fn insert(&mut self, ann: Annotation<A>) -> bool {
        match self.0.binary_search(&ann) {
            Ok(_) => false,
            Err(i) => {
                self.0.insert(i, ann);
                true
            }
        }
    }

    /// Remove `ann`, returning whether it was present.
    pub fn remove(&mut self, ann: &Annotation<A>) -> bool {
        match self.0.binary_search(ann) {
            Ok(i) => {
                self.0.remove(i);
                true
            }
            Err(_) => false,
        }
    }

    /// Remove and return the annotation equal to `ann`.
    pub fn take(&mut self, ann: &Annotation<A>) -> Option<Annotation<A>> {
        self.0.binary_search(ann).ok().map(|i| self.0.remove(i))
    }

    /// Move every annotation of `other` into `self`, leaving `other` empty.
    pub fn append(&mut self, other: &mut Self) {
        self.extend(std::mem::take(other));
    }

    /// Move the annotations out, in order.
    pub fn into_vec(self) -> Vec<Annotation<A>> {
        self.0.into_iter().collect()
    }

    fn normalize(&mut self) {
        self.0.sort();
        self.0.dedup();
    }
}

impl<A> Default for AnnotationSet<A> {
    fn default() -> Self {
        Self::new()
    }
}

impl<A: Debug> Debug for AnnotationSet<A> {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.debug_set().entries(self.iter()).finish()
    }
}

impl<A: Ord> FromIterator<Annotation<A>> for AnnotationSet<A> {
    fn from_iter<I: IntoIterator<Item = Annotation<A>>>(iter: I) -> Self {
        let mut s = AnnotationSet(iter.into_iter().collect());
        s.normalize();
        s
    }
}

impl<A: Ord> From<Vec<Annotation<A>>> for AnnotationSet<A> {
    fn from(v: Vec<Annotation<A>>) -> Self {
        v.into_iter().collect()
    }
}

impl<A: Ord, const N: usize> From<[Annotation<A>; N]> for AnnotationSet<A> {
    fn from(v: [Annotation<A>; N]) -> Self {
        v.into_iter().collect()
    }
}

impl<A: Ord> Extend<Annotation<A>> for AnnotationSet<A> {
    fn extend<I: IntoIterator<Item = Annotation<A>>>(&mut self, iter: I) {
        self.0.extend(iter);
        self.normalize();
    }
}

/// Iterator over the annotations of an [`AnnotationSet`].
pub struct Iter<'a, A>(std::slice::Iter<'a, Annotation<A>>);

impl<A> Clone for Iter<'_, A> {
    fn clone(&self) -> Self {
        Iter(self.0.clone())
    }
}

impl<'a, A> Iterator for Iter<'a, A> {
    type Item = &'a Annotation<A>;
    fn next(&mut self) -> Option<Self::Item> {
        self.0.next()
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        self.0.size_hint()
    }
}

impl<A> DoubleEndedIterator for Iter<'_, A> {
    fn next_back(&mut self) -> Option<Self::Item> {
        self.0.next_back()
    }
}

impl<A> ExactSizeIterator for Iter<'_, A> {}
impl<A> FusedIterator for Iter<'_, A> {}

/// Owning iterator over the annotations of an [`AnnotationSet`].
pub struct IntoIter<A>(thin_vec::IntoIter<Annotation<A>>);

impl<A> Iterator for IntoIter<A> {
    type Item = Annotation<A>;
    fn next(&mut self) -> Option<Self::Item> {
        self.0.next()
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        self.0.size_hint()
    }
}

impl<A> DoubleEndedIterator for IntoIter<A> {
    fn next_back(&mut self) -> Option<Self::Item> {
        self.0.next_back()
    }
}

impl<A> ExactSizeIterator for IntoIter<A> {}
impl<A> FusedIterator for IntoIter<A> {}

impl<A> IntoIterator for AnnotationSet<A> {
    type Item = Annotation<A>;
    type IntoIter = IntoIter<A>;
    fn into_iter(self) -> IntoIter<A> {
        IntoIter(self.0.into_iter())
    }
}

impl<'a, A> IntoIterator for &'a AnnotationSet<A> {
    type Item = &'a Annotation<A>;
    type IntoIter = Iter<'a, A>;
    fn into_iter(self) -> Iter<'a, A> {
        self.iter()
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::model::{Build, Literal, RcStr};

    fn ann(b: &Build<RcStr>, s: &str) -> Annotation<RcStr> {
        Annotation {
            ap: b.annotation_property("http://example.com/p"),
            av: Literal::Simple { literal: s.into() }.into(),
            ann: Default::default(),
        }
    }

    #[test]
    fn sorted_and_deduplicated() {
        let b = Build::new();
        let s: AnnotationSet<_> = ["b", "a", "b"].into_iter().map(|x| ann(&b, x)).collect();
        assert_eq!(s.len(), 2);
        assert!(s.iter().zip(s.iter().skip(1)).all(|(x, y)| x < y));
    }

    #[test]
    fn insert_remove_contains() {
        let b = Build::new();
        let mut s = AnnotationSet::new();
        assert!(s.insert(ann(&b, "x")));
        assert!(!s.insert(ann(&b, "x")));
        assert!(s.contains(&ann(&b, "x")));
        assert!(s.remove(&ann(&b, "x")));
        assert!(s.is_empty());
    }

    #[test]
    fn empty_is_one_word() {
        assert_eq!(
            std::mem::size_of::<AnnotationSet<RcStr>>(),
            std::mem::size_of::<usize>()
        );
    }
}
