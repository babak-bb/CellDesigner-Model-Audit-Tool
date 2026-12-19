# Guide to the audit workbook (v9)

This guide explains every sheet that `celldesigner_comprehensive_audit_v9.R`
writes, what each number means, and what to do with a finding. The script only
reads the model; it never changes it.

## Running it

```r
# terminal
Rscript celldesigner_comprehensive_audit_v9.R model.xml
Rscript celldesigner_comprehensive_audit_v9.R new.xml old.xml    # also compares two versions
```

or edit `xml_path` / `xml_path_old` at the top of the script and `source()` it.
The workbook is written next to the model as `<model>_audit_v9.xlsx`.

Packages: `xml2`, `dplyr`, `tidyr`, `stringr`, `tibble`, `openxlsx`.
A model of about 1,500 species and 900 reactions takes a few seconds.

## Words used

| Word | Meaning |
|---|---|
| top-level species | a species listed in `listOfSpecies` (free species and complexes) |
| included species | a species that exists only as a member inside a complex (`listOfIncludedSpecies`); it never appears in the Species export |
| alias | one graphical node of a species; one species can be drawn many times |
| unique entity | one biological thing: a protein/gene/RNA is identified by its definition (`proteinReference`, `geneReference`, ...), every other class by its exact name |
| code | an HGNC id (genes, proteins, RNAs) or a ChEBI id (small molecules, ions) written as a MIRIAM annotation |
| PMID | a PubMed id written as a MIRIAM annotation on a reaction |

## Sheets

### Overview
One page of numbers for the whole model: species (top-level, included, total),
graphical nodes, unique entities, compartments, reactions, complexes; HGNC and
ChEBI lines (with repeats) and unique ids; top-level species with a code and
with no code; PMID lines and unique PMIDs; and how many findings each check
group produced. Copy these numbers into your log after every version.

### Class_Summary
Species and graphical nodes per class (`PROTEIN`, `ION`, `COMPLEX`, ...), split
into outside and inside complexes, the gap between them, how much of the gap is
explained by complexes drawn more than once, and the number of unique entities.
The last row is the total. Below it: number of compartments and compartment
names shared by more than one compartment id.

### Annotation_Summary
One row per class, plus a total row: how many top-level species carry an HGNC
code, a ChEBI code, any code or no code; how many code lines exist (a species
that lists the same code twice counts twice); how many unique codes. Species
that only exist inside complexes are not counted here (see rule R3).

### Annotation_Rule_Checks
Codes in a place where they should not be. An empty result means no violation.

| Rule | Meaning | Usual fix |
|---|---|---|
| R1 | HGNC code on an `ION` | remove it; an ion has a ChEBI id |
| R2 | ChEBI code on a `PROTEIN`, `GENE`, `RNA` or `ANTISENSE_RNA` | remove it, or the species is a small molecule typed as a protein |
| R3 | any code on a species that is only a member inside a complex | remove it; the complex species carries the members' codes (CellDesigner cannot show codes of members) |
| R4 | the same code listed twice on one species | remove one line |

### Code_Conflicts (informational)
A conflict is not always an error; look at each row.

* `same_code_several_names`: one code is used by species with different names
  (same class). Normal for a subunit set shared by several names, wrong when a
  name was given the code of an unrelated gene.
* `same_name_different_codes`: top-level species with the same name and class
  but different code sets. Often a missing or stale code on one of them.

### Complex_Code_Check
Rule of thumb: a complex carries the codes of its members. A member's code is
the code of the free species with the same name and class. Status per complex:

| Status | Meaning |
|---|---|
| `COMPLETE` | the complex has exactly the members' codes |
| `COMPLETE_PLUS_EXTRA` | has all members' codes plus others |
| `PARTIAL` | some member codes are missing (listed in `missing_on_complex`) |
| `NO_CODE` | no code on the complex although members have codes |
| `NO_MEMBER_CODES` | nothing to carry: no member has a code anywhere |

`members_without_any_code` lists member names that have no code on any free
species; these can only be coded by giving the member a free species or by
writing the code on the complex directly.

### Reaction_Summary
Four small tables: reactions by type (`STATE_TRANSITION`, `TRANSPORT`, ...);
reactions by modifier type (`CATALYSIS`, `INHIBITION`, ...); shape of the
reactions (reversible, no reactant, no product, with modifiers, with notes, with
or without PMID); and the PMID summary (lines with repeats, unique PMIDs,
reactions with and without a PMID, PMID numbers that appear only in the notes
text).

### Reaction_List
One row per reaction with its type, reactant / product / modifier species ids,
modifier types, number of PMID lines and the PMIDs themselves.

### Integrity_Checks
Problems that can make a file hard to reopen or that signal leftovers:
species used in no reaction; protein/gene/RNA definitions used by no species;
species pointing to a missing definition or compartment; reactions pointing to
a missing species; duplicated ids; reactions without reactant or product.
An unused species is not always an error (a phenotype can be a deliberate end
point) but each one deserves a look.

### Name_Hygiene
Names with leading or trailing spaces, double spaces, non-breaking spaces,
`& < > " '` or empty names. Brackets and `·` in `name_display` reveal hidden
spaces. CellDesigner identifies a species by name, so a trailing space is
sometimes a deliberate workaround; the sheet only reports it.

### The v8 sheets
`Species_Alias_Unified`, `Complex_Members`, `Duplicated_Complexes`,
`Suspicious_Reference_Duplicates`, `Review_Priority`,
`Suspicious_Name_Duplicates`, `Unique_Entities_List` and `Name_Variants` are
unchanged from v8. `Name_Variants` reports names that probably mean the same
thing (spelling only, word order or plural, manual synonyms, same definition
with different names, same name in different classes). Add your own pairs to
the `SYNONYMS` list near the top of that section.

### Compare_Summary, Compare_Species, Compare_Reactions
Only written when an older version is given. Species and reactions are matched
by id. The sheets list species and reactions added or removed, and changes of
name, class, compartment, codes, reaction type, participants and PMIDs.
Use them after every editing round to confirm that only intended changes
happened.

## Limits

* Only the annotation on top-level species, included species and reactions is
  read. Codes written in notes text are not counted as codes.
* PMIDs are counted from the MIRIAM annotation of reactions. PMID numbers that
  only appear in the notes text are reported separately.
* The script cannot tell whether a code is biologically right, only whether it
  is present and in an allowed place. Use the annotation finder (separate
  project) to check codes against the HGNC and ChEBI files.
* The script does not open the model in CellDesigner; a file that the editor
  cannot reopen needs a manual check.
