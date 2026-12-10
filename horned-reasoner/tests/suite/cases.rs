//! The ontologies of `tests/ontologies`, with what each entails. They were
//! written for this crate and carry its licence.
//!
//! Names are local to `http://example.org/hr#`, except `Thing`. A hierarchy is
//! written as `A<B` and `C=D` terms, in any form whose closure is what is
//! entailed; names of the ontology not mentioned are only below the top.

use horned_reasoner::Profile;

pub struct Case {
    pub ontology: &'static str,
    /// A reasoner for this profile must give the full answer to every task it
    /// does. Others, and every reasoner where this is `None`, need only not be
    /// wrong.
    pub required: Option<Profile>,
    /// The full answer needs reasoning about data, so is not required of a
    /// reasoner without it.
    pub needs_data: bool,
    /// `None` if the ontology is inconsistent.
    pub truth: Option<Truth>,
    /// An entailment as `inconsistent`, `unsat C`, `sub C D` or `type a C`, and
    /// all its justifications.
    pub explanations: &'static [(&'static str, &'static [&'static [&'static str]])],
}

#[derive(Default)]
pub struct Truth {
    pub classes: &'static str,
    pub unsatisfiable: &'static str,
    pub object_properties: &'static str,
    pub unsatisfiable_object_properties: &'static str,
    pub data_properties: &'static str,
    /// An individual and its classes; `Thing` is implied.
    pub types: &'static [(&'static str, &'static str)],
    /// `subject property object`.
    pub values: &'static [&'static str],
    /// Subject, property, and the literal as written in functional syntax.
    pub data_values: &'static [(&'static str, &'static str, &'static str)],
}

macro_rules! ontology {
    ($name:literal) => {
        include_str!(concat!("../ontologies/", $name, ".ofn"))
    };
}

pub fn el_hierarchy() -> Case {
    Case {
        ontology: ontology!("el-hierarchy"),
        required: Some(Profile::EL),
        needs_data: false,
        truth: Some(Truth {
            classes: "A<B B<C D<B D<E F<D G=H G<A Entity=Thing \
                      Finger<ArmPart Hand<ArmPart Injury<ArmInjury ArmInjury<Located",
            ..Default::default()
        }),
        explanations: &[
            (
                "sub F C",
                &[&["SubClassOf(:F ObjectIntersectionOf(:B :E))", "SubClassOf(:B :C)"]],
            ),
            ("sub C A", &[]),
        ],
    }
}

pub fn el_unsatisfiable() -> Case {
    Case {
        ontology: ontology!("el-unsatisfiable"),
        required: Some(Profile::EL),
        needs_data: false,
        truth: Some(Truth {
            classes: "Rose<Plant Garden<PlantFarm",
            unsatisfiable: "Triffid Sapling TriffidFarm",
            ..Default::default()
        }),
        explanations: &[(
            "unsat TriffidFarm",
            &[&[
                "SubClassOf(:TriffidFarm ObjectSomeValuesFrom(:grows :Triffid))",
                "SubClassOf(:Triffid :Plant)",
                "SubClassOf(:Triffid :Animal)",
                "DisjointClasses(:Plant :Animal)",
            ]],
        )],
    }
}

pub fn el_inconsistent() -> Case {
    Case {
        ontology: ontology!("el-inconsistent"),
        required: Some(Profile::EL),
        needs_data: false,
        truth: None,
        explanations: &[(
            "inconsistent",
            &[&[
                "DisjointClasses(:Cat :Dog)",
                "SubClassOf(:Puppy :Dog)",
                "ClassAssertion(:Cat :rex)",
                "ClassAssertion(:Puppy :rex)",
            ]],
        )],
    }
}

pub fn el_individuals() -> Case {
    Case {
        ontology: ontology!("el-individuals"),
        required: Some(Profile::EL),
        needs_data: false,
        truth: Some(Truth {
            classes: "Grandparent<Parent Parent<Person",
            object_properties: "hasChild<hasDescendant",
            types: &[
                ("alice", "Person Parent Grandparent"),
                ("bob", "Person Parent"),
                ("carol", "Person"),
            ],
            values: &[
                "alice hasChild bob",
                "bob hasChild carol",
                "alice hasDescendant bob",
                "alice hasDescendant carol",
                "bob hasDescendant carol",
            ],
            ..Default::default()
        }),
        explanations: &[(
            "type alice Grandparent",
            &[&[
                "EquivalentClasses(:Grandparent ObjectSomeValuesFrom(:hasChild :Parent))",
                "EquivalentClasses(:Parent ObjectSomeValuesFrom(:hasChild :Person))",
                "ObjectPropertyAssertion(:hasChild :alice :bob)",
                "ObjectPropertyAssertion(:hasChild :bob :carol)",
                "ClassAssertion(:Person :carol)",
            ]],
        )],
    }
}

pub fn el_data() -> Case {
    Case {
        ontology: ontology!("el-data"),
        required: Some(Profile::EL),
        needs_data: true,
        truth: Some(Truth {
            classes: "Centenarian<Notable",
            data_properties: "nickname<name",
            types: &[("ethel", "Centenarian Notable"), ("fred", "")],
            data_values: &[
                ("ethel", "age", "\"100\"^^xsd:integer"),
                ("fred", "age", "\"42\"^^xsd:integer"),
                ("fred", "nickname", "\"Freddy\""),
                ("fred", "name", "\"Freddy\""),
            ],
            ..Default::default()
        }),
        explanations: &[],
    }
}

pub fn el_properties() -> Case {
    Case {
        ontology: ontology!("el-properties"),
        required: Some(Profile::EL),
        needs_data: false,
        truth: Some(Truth {
            object_properties: "p<q q<r r=s",
            data_properties: "d<e e=f",
            ..Default::default()
        }),
        explanations: &[],
    }
}

/// A property that class reasoning shows to be empty. In EL, but not required:
/// reasoners commonly take the property hierarchy from property axioms alone.
pub fn el_empty_property() -> Case {
    Case {
        ontology: ontology!("el-empty-property"),
        required: None,
        needs_data: false,
        truth: Some(Truth {
            unsatisfiable_object_properties: "never",
            ..Default::default()
        }),
        explanations: &[],
    }
}

pub fn dl_disjunction() -> Case {
    Case {
        ontology: ontology!("dl-disjunction"),
        required: Some(Profile::OWL2DL),
        needs_data: false,
        truth: Some(Truth {
            classes: "Vehicle<Machine Car<Machine Bike<Machine Silent<Quiet \
                      Rabbit<Vegetarian Rabbit<PlantEater Unicyclist<RedUnicycleOwner",
            ..Default::default()
        }),
        explanations: &[(
            "sub Vehicle Machine",
            &[&[
                "SubClassOf(:Vehicle ObjectUnionOf(:Car :Bike))",
                "SubClassOf(:Car :Machine)",
                "SubClassOf(:Bike :Machine)",
            ]],
        )],
    }
}

pub fn dl_unsatisfiable() -> Case {
    Case {
        ontology: ontology!("dl-unsatisfiable"),
        required: Some(Profile::OWL2DL),
        needs_data: false,
        truth: Some(Truth {
            classes: "Odd<Number Even<Number",
            unsatisfiable: "Confused Overbooked Neither Trio",
            ..Default::default()
        }),
        explanations: &[],
    }
}

pub fn dl_inconsistent() -> Case {
    Case {
        ontology: ontology!("dl-inconsistent"),
        required: Some(Profile::OWL2DL),
        needs_data: false,
        truth: None,
        explanations: &[(
            "inconsistent",
            &[&[
                "FunctionalObjectProperty(:hasMother)",
                "ObjectPropertyAssertion(:hasMother :sam :ann)",
                "ObjectPropertyAssertion(:hasMother :sam :bea)",
                "DifferentIndividuals(:ann :bea)",
            ]],
        )],
    }
}

pub fn dl_individuals() -> Case {
    Case {
        ontology: ontology!("dl-individuals"),
        required: Some(Profile::OWL2DL),
        needs_data: false,
        truth: Some(Truth {
            types: &[("piston", "Metal"), ("pet", "Dog"), ("kim", "Manager"), ("lee", "Manager")],
            values: &[
                "piston partOf engine",
                "engine hasPart piston",
                "ann marriedTo bob",
                "bob marriedTo ann",
                "joe hasBoss kim",
                "joe hasBoss lee",
            ],
            ..Default::default()
        }),
        explanations: &[],
    }
}

/// Subsumptions that need an individual to be its own successor.
pub fn dl_self_loops() -> Case {
    Case {
        ontology: ontology!("dl-self-loops"),
        required: Some(Profile::OWL2DL),
        needs_data: false,
        truth: Some(Truth {
            classes: "Narcissist<Perfect Judge<Impartial",
            ..Default::default()
        }),
        explanations: &[],
    }
}

/// A rule with a built-in no reasoner can know. What holds without the rule is
/// all that can be claimed.
pub fn unsupported_builtin() -> Case {
    Case {
        ontology: ontology!("unsupported-builtin"),
        required: None,
        needs_data: false,
        truth: Some(Truth {
            classes: "A<B",
            types: &[("a", "A B")],
            data_values: &[("a", "p", "\"1\"^^xsd:integer")],
            ..Default::default()
        }),
        explanations: &[],
    }
}

/// A rule that Pellet cannot use.
pub fn unsupported_rule() -> Case {
    Case {
        ontology: ontology!("unsupported-rule"),
        required: None,
        needs_data: false,
        truth: Some(Truth {
            types: &[("a", "A B")],
            ..Default::default()
        }),
        explanations: &[],
    }
}

/// Outside OWL 2 DL: a functional, transitive property.
pub fn non_simple_property() -> Case {
    Case {
        ontology: ontology!("non-simple-property"),
        required: None,
        needs_data: false,
        // `r` makes `b` and `c` one individual.
        truth: Some(Truth {
            values: &["a r b", "a r c", "b r b", "b r c", "c r b", "c r c"],
            ..Default::default()
        }),
        explanations: &[],
    }
}
