# Quality-control protocol for a CellDesigner model

A repeatable routine to run every time a map (or a submap) is built or edited.
It uses the audit script in this repository. A submap is checked exactly like a
map: run the same script on its file.

## 0. Principles

1. **Never edit the only copy.** Every change goes into a new file with a new
   version number (`model_v10.xml`, `model_v11.xml`). Keep the old ones.
2. **Measure before and after.** Record the numbers of the Overview sheet for
   every version. A change you did not intend shows up as a number that moved.
3. **Compare, do not trust.** After any editing round, run the audit in compare
   mode (new file, old file) and read the Compare sheets.
4. **One owner for each decision.** Findings are listed by the script; a person
   decides. Write the decision down (keep / fix / remove) with the reason.
5. **Open the file in CellDesigner once at the end** and save it from there,
   then audit again. The editor can rewrite parts of the file (for example
   graphical coordinates); the second audit shows whether anything else moved.

## 1. Routine

| Step | What | Output |
|---|---|---|
| 1 | Freeze the version to check; note its file name and date | version label |
| 2 | Run the audit: `Rscript celldesigner_comprehensive_audit_v9.R model.xml` | workbook |
| 3 | Copy the Overview numbers into your log | log entry |
| 4 | Review the sheets in the order of section 2 | list of findings |
| 5 | Decide each finding; fix in CellDesigner (structure) or on a copy of the file (annotation) | decisions |
| 6 | Save as the next version | new file |
| 7 | Run the audit in compare mode: `... new.xml old.xml` | Compare sheets |
| 8 | Check that every difference is intended and that no new rule violation appeared | sign-off |
| 9 | Open and save in CellDesigner, run step 2 and 7 once more | final file and log |

## 2. Order in which to read the workbook

1. **Integrity_Checks.** Anything pointing to a missing object comes first,
   because it can stop a file from reopening.
2. **Annotation_Rule_Checks (R1-R4).** These are errors of place; fix them all.
3. **Complex_Code_Check.** Every complex should be `COMPLETE`, or
   `NO_MEMBER_CODES` when nothing can be coded.
4. **Code_Conflicts.** Judge each row.
5. **Name_Hygiene and Name_Variants.** Typing differences that split one entity
   into several unique entities and inflate counts.
6. **Duplicated_Complexes, Suspicious_Reference_Duplicates,
   Suspicious_Name_Duplicates, Review_Priority.** Candidates for accidental
   copies. A candidate is legitimate when the two items sit in different
   compartments, in different complexes or in different states.
7. **Reaction_Summary.** Reactions without a PMID, unusual type counts.

## 3. Conventions recommended for the annotation

Adapt them, but write down what you chose.

* Genes, RNAs and proteins carry **HGNC** ids. Small molecules and ions carry
  **ChEBI** ids. Never the other way round (rules R1, R2).
* A species that exists only as a member of a complex cannot carry a code in
  CellDesigner (R3). The **complex species carries the codes of its members**.
* A protein made of several subunits can carry several HGNC ids, one per
  subunit. Several consecutive ids are not an error by themselves.
* A code is attached to a name, not to a drawing: give all species with the
  same name and class the same codes.
* Use the approved symbol or the full standard name for names where possible;
  keep one spelling for one entity.
* Reactions carry their evidence as PMIDs in the annotation, so they can be
  counted.
* Every name must be unique inside its class. If a duplicate has to exist for a
  biological reason (another compartment or state), say so in the log.

## 4. CellDesigner pitfalls this routine guards against

* Species are identified by **name**, not by name plus compartment; a second
  instance with the same name has to be a new alias of the same species or be
  given a different name. A trailing space is a common workaround.
* Copy-pasting a species creates a new id that keeps the old definition.
* Special characters (for example `&`) in names can make a saved file
  unreadable on the next load. Keep names to plain characters.
* Links drawn by hand can leave dangling references in the file. The
  Integrity_Checks sheet reports reactions that point to missing species.

## 5. Submaps

Treat each submap as a map of its own:

1. Run the audit on the submap file and log its Overview numbers.
2. Run steps 4 to 8 of the routine on it.
3. Keep names, classes and codes of shared species identical between a submap
   and its parent; the compare mode (submap against a version of itself, or
   the parent against its earlier version) shows any drift.

## 6. Log template

```
Model / submap:        <name>
Version (file, date):  <file> <date>
Audit numbers:         species <n> | reactions <n> | unique entities <n> |
                       HGNC lines <n> (unique <n>) | ChEBI lines <n> (unique <n>) |
                       unique PMIDs <n>
Findings:              R1 <n> R2 <n> R3 <n> R4 <n> | integrity <n> | hygiene <n>
Decisions:             <finding> -> keep / fix / remove, reason
Compared with:         <older file>; unintended differences: none / <list>
Opened in CellDesigner: yes / no
```
