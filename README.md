CellDesigner Model Audit Tool
================================================================

An R script that parses a CellDesigner model directly from its
XML/SBML file and produces a multi-sheet Excel audit report -
solving a set of counting and data-integrity problems that
CellDesigner's own UI and CSV exports cannot solve on their own.


WHY THIS EXISTS
================================================================

While building a large signaling-network model (RAAS pathway,
~1,500+ species, 150+ complexes) in CellDesigner, I ran into a
series of inconsistencies that made it impossible to report
simple, trustworthy numbers ("how many proteins/ions/species does
this model have?") for a manuscript, and that occasionally caused
saved files to become unopenable. Investigating them uncovered a
consistent underlying pattern in how CellDesigner identifies and
stores elements.


THE CORE MENTAL MODEL
================================================================

Everything below follows from one hierarchy that CellDesigner
does not document end-to-end in one place:

  one biological entity
        |
        v
  one unique reference (proteinReference / geneReference / ...)
        |
        +--> Species #1  (a specific compartment x state combination)
        |        |
        |        +--> Alias #1, Alias #2, ... (graphical instances)
        |
        +--> Species #2  (a different compartment or state)
                 |
                 +--> Alias #1, ...

A new SPECIES (not just a new alias) is required whenever the
compartment or the state (phosphorylated/unphosphorylated,
active/inactive, open/closed, etc.) differs - even though all of
these still correctly share the same underlying reference. A new
REFERENCE is only required when the two entities are genuinely
different biological entities that happen to share a name. Most
of the "duplicate" cases encountered while building this model
turned out to be legitimate species-level differences (different
compartment or state), not errors.


WHAT I FOUND
================================================================

1) The Species tab and the Proteins tab report different counts.
CellDesigner's Species export only lists free/top-level species.
Species that exist solely as members of a complex are stored
under celldesigner:listOfIncludedSpecies in the XML and are
invisible in the Species export, yet the corresponding protein
definition still shows up in the Proteins tab, because that tab
lists protein type definitions independent of where they are
used. In one model, roughly 40 proteins fell into this gap.

2) There is no dedicated tab or export for Ions or Simple
Molecules, unlike Protein, Gene, RNA and Antisense RNA. If one of
these exists only inside a complex, it is not visible anywhere in
the UI; the only way to find it is to parse the raw XML.

3) "Species" and "Alias" are different concepts, and the
difference can be large. A Species is a single logical definition
(one unique ID); an Alias is a graphical instance drawn on the
canvas, and the same species can legitimately be drawn multiple
times - for example the same ion appearing at several binding
sites within one complex. In the model this tool was built for,
1,500+ defined species were drawn as nearly 1,900 graphical
nodes, a gap invisible in every available export or count in the
UI, even when combining the Species and Proteins exports.

4) A Complex is itself a type of Species, but its graphical alias
(ComplexSpeciesAlias) lives in a completely separate XML list
from ordinary SpeciesAlias entries - anything that counts
"aliases" needs to read both lists.

5) Copy-pasting a species (instead of using "New Protein/Gene")
creates a new species with a new ID but silently keeps the
original's proteinReference/geneReference - inflating the species
count without any visible warning, and only distinguishable from
a legitimate new compartment/state instance by checking whether
the compartment and state actually differ.

6) CellDesigner identifies a Species purely by its NAME - not by
name + compartment. This is documented behavior (confirmed on
celldesigner.org): giving a new species the same name as an
existing one is meant to make it a second alias of that same
species, and the official "Change identity of the species" tool
is the documented way to merge two identically-named species into
one. Because compartment is not part of this identity check, the
standard "New Protein/Gene" creation dialog refuses to create a
second, legitimately different-compartment instance under the
same name - forcing users toward the copy/paste workaround in
point 5 in the first place.

7) The same name-only identification rule appears to extend to
Compartments. Creating two compartments with the same name (e.g.
"nucleus" built separately for two different cells in the same
diagram) does not automatically give them two independent
compartment IDs - both can end up sharing one compartment ID,
because compartment identity, like species identity, is
apparently resolved by name alone. This produces confusing
false-positive "duplicate protein" results downstream (the same
gene/protein appearing to exist twice in "the same compartment")
when the real cause is that two biologically distinct
compartments were merged under one ID. The practical fix is to
give every biologically distinct compartment instance its own
unique name from the start.

8) MIRIAM annotations (HGNC ID, PubMed/PMID references, etc.)
cannot be assigned to species that only exist as complex members,
the way they can for top-level species - a significant limitation
for models intended for publication, where every protein is
expected to carry a stable identifier and/or reference.

9) Special characters in species/phenotype names (e.g. "&") can
make a saved file permanently unopenable on the next load,
throwing an unhandled java.lang.NullPointerException with no
recoverable warning. CellDesigner has a documented naming
convention for special characters; names that do not follow it
appear to be what triggers this crash.

10) Manually drawn links/reactions can save without any error but
leave incomplete or dangling references in the underlying
SBML/XML, causing the file to fail to reopen later with a
NullPointerException or XML parsing error - the save process does
not appear to validate the integrity of manually created
connections before writing the file.

None of this means CellDesigner is broken. Most of it follows
directly from one consistent rule (elements are identified by
name, not by name + location), once you know to look for it. But
it does mean that manually counting elements from the UI, or
trusting a single export, will usually give you an incomplete or
misleading number, and that certain everyday editing actions
carry a silent risk of corrupting a file or double-counting data.
This script closes the counting gap by reading the full XML
directly; the file-corruption issues (9 and 10) and the
identification-related issues (6 and 7) have been reported to the
CellDesigner development team.


WHAT THE SCRIPT DOES
================================================================

celldesigner_comprehensive_audit.R parses the model XML and
produces one Excel workbook with six sheets:

Class_Summary
Species vs. graphical-node (alias) counts per class (PROTEIN,
ION, SIMPLE_MOLECULE, COMPLEX, GENE, RNA, PHENOTYPE, DEGRADED),
split by inside/outside complexes, with the gap between the two
broken into "explained by duplicated complex drawings" vs.
"unexplained."

Species_Alias_Unified
One row per species, with its total number of graphical instances
(extra_instances = n_aliases - 1). Sorted by most-duplicated
first - the starting point for manual review.

Duplicated_Complexes
Complexes that were drawn more than once on the diagram, with the
class composition of each drawn instance.

Suspicious_Duplicates
Species (PROTEIN/GENE/RNA only) that share both a
proteinReference/geneReference and a compartment - candidates for
accidental copy/paste, after excluding legitimate state
differences (phosphorylation, active/inactive, open/closed) via
each species' celldesigner:state block.

Complex_Members
Full list of every species that is a member of a complex, with
its parent complex.

Review_Priority
A combined, prioritized checklist (duplicated complexes +
suspicious same-compartment duplicates) with an action_needed
note per row.

A companion script (find_naming_artifact_duplicates.R) further
separates true accidental duplicates from cases where a
leading/trailing space, hyphen, or underscore was used (knowingly
or not) to work around CellDesigner's duplicate-name restriction,
while still correctly excluding legitimate state-based
differences.


USAGE
================================================================

install.packages(c("xml2", "dplyr", "tidyr", "stringr", "openxlsx"))

Set xml_path at the top of the script to your model's XML file,
then run:

source("celldesigner_comprehensive_audit.R")

The script reads the model's namespaces explicitly (rather than
relying on xml2's automatic namespace detection), which makes it
robust on large models with thousands of repeated MIRIAM/
annotation namespace declarations - a case where namespace
auto-detection can silently under-count elements.


REQUIREMENTS
================================================================

R >= 4.0
Packages: xml2, dplyr, tidyr, stringr, openxlsx


LICENSE
================================================================

MIT - use, adapt, and redistribute freely.
