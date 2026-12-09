"""Print the answers of py-horned-owl's structural reasoner about an ontology.

usage: pho_dump.py FILE.ofn CLASSES.txt

CLASSES.txt lists the classes to ask about, one IRI to a line, as written by
`structural-gold normalise`. The output is JSON Lines, in the form of a
`structural_gold::Dump`.
"""

import hashlib
import json
import sys

import pyhornedowl
from pyhornedowl import model
from pyhornedowl.reasoning import create_structural_reasoner


def emit(line):
    print(json.dumps(line, ensure_ascii=False, separators=(",", ":")))


def names(classes):
    return sorted(str(c.iri) for c in classes)


def main(ofn, class_file):
    with open(ofn, "rb") as f:
        sha256 = hashlib.sha256(f.read()).hexdigest()
    with open(class_file, encoding="utf-8") as f:
        classes = f.read().splitlines()

    ontology = pyhornedowl.open_ontology_from_file(ofn, "ofn")
    kinds = [type(c.component).__name__ for c in ontology.get_components()]
    emit({"meta": {
        "tool": "py-horned-owl",
        "version": pyhornedowl.__version__,
        "input_sha256": sha256,
        "declared": names(ontology.get_classes()),
        "counts": {k: kinds.count(k) for k in ("EquivalentClasses", "SubClassOf")},
    }})

    reasoner = create_structural_reasoner(ontology)
    for iri in classes:
        cls = model.Class(model.IRI.parse(iri))
        emit({
            "class": iri,
            "subclasses": names(reasoner.get_subclasses(cls)),
            "superclasses": names(reasoner.get_superclasses(cls)),
        })

    emit({"roots": sorted(ontology.get_root_classes())})


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    sys.stdout.reconfigure(encoding="utf-8")
    main(*sys.argv[1:])
