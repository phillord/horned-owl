Version 0.1.0
=============

The first release: a structural reasoner built on horned-owl 7.0.

Features:
- Class, object property and data property hierarchies from the stated
  subsumptions and equivalences, closed under transitivity.
- Direct and indirect sub and super queries, equivalents, roots and
  unsatisfiable names.
- A report of the axioms which were not used, so that a caller can tell when
  answers may be incomplete.
- Detection of a stated inconsistency.
