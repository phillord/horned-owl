import java.io.File;
import java.io.PrintStream;
import java.util.HashSet;
import java.util.Set;
import org.semanticweb.elk.owlapi.ElkReasonerFactory;
import org.semanticweb.owlapi.apibinding.OWLManager;
import org.semanticweb.owlapi.model.OWLClass;
import org.semanticweb.owlapi.model.OWLNamedIndividual;
import org.semanticweb.owlapi.model.OWLObjectHasValue;
import org.semanticweb.owlapi.model.OWLObjectOneOf;
import org.semanticweb.owlapi.model.OWLOntology;
import org.semanticweb.owlapi.model.parameters.Imports;
import org.semanticweb.owlapi.profiles.OWL2ELProfile;
import org.semanticweb.owlapi.reasoner.InconsistentOntologyException;
import org.semanticweb.owlapi.reasoner.InferenceType;
import org.semanticweb.owlapi.reasoner.OWLReasoner;
import org.semanticweb.owlapi.reasoner.OWLReasonerFactory;

/**
 * Classify an ontology with one of the reasoners in ROBOT's jar. Unlike
 * {@code robot reason}, this answers for incoherent ontologies too.
 *
 * <p>Usage: {@code Classify ELK|HermiT|JFact INPUT OUTPUT}. OUTPUT is tab
 * separated lines: {@code complete true|false}, {@code consistent true|false},
 * then, if consistent, {@code unsat CLASS} and {@code sub SUB SUPER} for each
 * direct or equivalent superclass. A failure writes {@code error MESSAGE}.
 *
 * <p>If the ontology is consistent and has named individuals, there follow
 * {@code realising true}, {@code type INDIVIDUAL CLASS} for each named class
 * but owl:Thing that an individual is an instance of, and then
 * {@code realised true}, or {@code unrealised MESSAGE} if that failed.
 */
public class Classify {
    public static void main(String[] args) throws Exception {
        try (PrintStream out = new PrintStream(args[2], "UTF-8")) {
            try {
                classify(args[0], new File(args[1]), out);
            } catch (Throwable e) {
                out.print("error\t" + String.valueOf(e).split("\\R", 2)[0] + "\n");
                out.close();
                System.exit(1);
            }
        }
    }

    private static OWLReasonerFactory factory(String name) {
        switch (name) {
            case "ELK":
                return new ElkReasonerFactory();
            case "HermiT":
                return new org.semanticweb.HermiT.ReasonerFactory();
            case "JFact":
                return new uk.ac.manchester.cs.jfact.JFactFactory();
            default:
                throw new IllegalArgumentException("unknown reasoner " + name);
        }
    }

    /** In OWL 2 EL, not counting missing declarations. */
    private static boolean isEL(OWLOntology o) {
        return new OWL2ELProfile().checkOntology(o).getViolations().stream()
            .allMatch(v -> v.getClass().getSimpleName().startsWith("UseOfUndeclared"));
    }

    /** ELK is not complete for the nominals that OWL 2 EL allows. */
    private static boolean usesNominals(OWLOntology o) {
        return o.getLogicalAxioms(Imports.INCLUDED).stream()
            .flatMap(a -> a.getNestedClassExpressions().stream())
            .anyMatch(c -> c instanceof OWLObjectOneOf || c instanceof OWLObjectHasValue);
    }

    private static void classify(String name, File input, PrintStream out) throws Exception {
        OWLOntology o = OWLManager.createOWLOntologyManager().loadOntologyFromOntologyDocument(input);
        boolean complete = !name.equals("ELK") || (isEL(o) && !usesNominals(o));
        out.print("complete\t" + complete + "\n");

        OWLReasoner r;
        try {
            r = factory(name).createReasoner(o);
            if (!r.isConsistent()) {
                out.print("consistent\tfalse\n");
                return;
            }
            r.precomputeInferences(InferenceType.CLASS_HIERARCHY);
        } catch (InconsistentOntologyException e) {
            out.print("consistent\tfalse\n");
            return;
        }
        out.print("consistent\ttrue\n");

        Set<OWLClass> unsat = r.getUnsatisfiableClasses().getEntities();
        for (OWLClass c : unsat) {
            out.print("unsat\t" + c.getIRI() + "\n");
        }
        Set<OWLClass> classes = new HashSet<>(o.getClassesInSignature(Imports.INCLUDED));
        classes.add(o.getOWLOntologyManager().getOWLDataFactory().getOWLThing());
        for (OWLClass sub : classes) {
            if (unsat.contains(sub)) {
                continue;
            }
            for (OWLClass sup : r.getEquivalentClasses(sub).getEntities()) {
                out.print("sub\t" + sub.getIRI() + "\t" + sup.getIRI() + "\n");
            }
            for (OWLClass sup : r.getSuperClasses(sub, true).getFlattened()) {
                out.print("sub\t" + sub.getIRI() + "\t" + sup.getIRI() + "\n");
            }
        }
        realise(o, r, out);
    }

    private static void realise(OWLOntology o, OWLReasoner r, PrintStream out) {
        Set<OWLNamedIndividual> individuals = o.getIndividualsInSignature(Imports.INCLUDED);
        if (individuals.isEmpty()) {
            return;
        }
        // Flushed, so that the classification outlives a run killed from here on.
        out.print("realising\ttrue\n");
        out.flush();
        try {
            for (OWLNamedIndividual i : individuals) {
                for (OWLClass type : r.getTypes(i, false).getFlattened()) {
                    if (!type.isOWLThing()) {
                        out.print("type\t" + i.getIRI() + "\t" + type.getIRI() + "\n");
                    }
                }
            }
            out.print("realised\ttrue\n");
        } catch (Throwable e) {
            out.print("unrealised\t" + String.valueOf(e).split("\\R", 2)[0] + "\n");
        }
    }
}
