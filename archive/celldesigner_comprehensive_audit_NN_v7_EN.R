# =====================================================================
# CellDesigner Model Audit - Comprehensive Final Version (merged, v2)
# =====================================================================
# This script consolidates every analysis performed while auditing a
# large CellDesigner model into a single script, producing one
# multi-sheet Excel workbook.
#
# Just set xml_path below to the path of your model's XML file.
#
# Output sheets (in this order):
#   1) Class_Summary                : main summary table (Species/Alias
#                                      counts broken down by class)
#   2) Species_Alias_Unified        : one row per species, with how many
#                                      times it is graphically drawn
#   3) Complex_Members              : full list of members of every
#                                      complex
#   4) Duplicated_Complexes         : complexes drawn more than once on
#                                      the diagram
#   5) Suspicious_Reference_Duplicates : species that share a formal
#                                      proteinReference/geneReference,
#                                      the same compartment, state, AND
#                                      level (PROTEIN/GENE/RNA only -
#                                      the only classes with a real,
#                                      independent element registry)
#   6) Review_Priority              : final prioritized checklist for
#                                      manual review
#   7) Suspicious_Name_Duplicates   : species that share compartment,
#                                      state, and level, with a
#                                      case/whitespace/hyphen/underscore
#                                      -normalized identical name,
#                                      regardless of whether their
#                                      reference matches (all classes)
#   8) Unique_Entities_List          : one row per truly unique
#                                      biological entity - grouped by
#                                      formal reference (proteinReference/
#                                      geneReference/...) for
#                                      PROTEIN/GENE/RNA/ANTISENSE_RNA, or
#                                      by normalized name for classes
#                                      with no such reference (ION,
#                                      SIMPLE_MOLECULE, COMPLEX,
#                                      PHENOTYPE, DEGRADED) - with the
#                                      number of species and graphical
#                                      nodes behind each entity
# =====================================================================

library(xml2)
library(dplyr)
library(tidyr)
library(stringr)
library(openxlsx)

xml_path    <- "model.xml"                       # <-- set this to your model's XML path
output_xlsx <- "celldesigner_full_report.xlsx"

doc <- read_xml(xml_path)

# ---------------------------------------------------------------------
# Namespaces are defined explicitly and fixed (instead of guessing from
# xml_ns) so the script works reliably on large files with heavy
# annotation content (which can register hundreds of duplicate
# namespace prefixes and break automatic namespace detection).
# ---------------------------------------------------------------------
ns_all   <- xml_ns(doc)
sbml_uri <- unname(ns_all[!str_detect(ns_all, "celldesigner")][1])
all_ns <- c(
  celldesigner = "http://www.sbml.org/2001/ns/celldesigner",
  sbml         = sbml_uri
)

# Classes that have their own independent element registry
# (Proteins/Genes/RNAs tabs) - and therefore CANNOT legitimately have
# two elements with the exact same name in the same compartment/state/
# level, unlike ION/SIMPLE_MOLECULE/COMPLEX/PHENOTYPE/DEGRADED, which
# have no such registry and no duplicate-name protection at all.
REGISTRY_CLASSES <- c("PROTEIN", "GENE", "RNA", "ANTISENSE_RNA")

get_class <- function(node) {
  cls <- xml_find_first(node, ".//celldesigner:speciesIdentity/celldesigner:class", ns = all_ns)
  if (inherits(cls, "xml_missing")) NA_character_ else xml_text(cls)
}
get_ref <- function(node) {
  ident <- xml_find_first(node, ".//celldesigner:speciesIdentity", ns = all_ns)
  if (inherits(ident, "xml_missing")) return(NA_character_)
  ch <- xml_children(ident)
  other <- ch[!xml_name(ch) %in% c("class", "state")]
  if (length(other) > 0) xml_text(other)[1] else NA_character_
}
get_parent_complex <- function(node) {
  p <- xml_find_first(node, ".//celldesigner:complexSpecies", ns = all_ns)
  if (inherits(p, "xml_missing")) NA_character_ else xml_text(p)
}
# State signature: phosphorylation, Active/Inactive, Open/Closed,
# homodimer, etc. We serialize the whole <celldesigner:state> subtree
# to a single text signature. If there is no state block, the
# signature is an empty string (meaning "no special state").
get_state_signature <- function(node) {
  st <- xml_find_first(node, ".//celldesigner:speciesIdentity/celldesigner:state", ns = all_ns)
  if (inherits(st, "xml_missing")) "" else as.character(st)
}

# =======================================================================
# 1) Free (top-level) species and complex-member (included) species,
#    with class, reference, state, and compartment
# =======================================================================
top_nodes <- xml_find_all(doc, "//sbml:listOfSpecies/sbml:species", ns = all_ns)
inc_nodes <- xml_find_all(doc, "//celldesigner:listOfIncludedSpecies/celldesigner:species", ns = all_ns)

top_df <- tibble(
  id = xml_attr(top_nodes, "id"), name = xml_attr(top_nodes, "name"),
  class = sapply(top_nodes, get_class), reference_id = sapply(top_nodes, get_ref),
  state_signature = sapply(top_nodes, get_state_signature),
  compartment = xml_attr(top_nodes, "compartment"),
  level = "top_level", parent_complex = NA_character_
)

inc_df <- tibble(
  id = xml_attr(inc_nodes, "id"), name = xml_attr(inc_nodes, "name"),
  class = sapply(inc_nodes, get_class), reference_id = sapply(inc_nodes, get_ref),
  state_signature = sapply(inc_nodes, get_state_signature),
  compartment = NA_character_,
  level = "included", parent_complex = sapply(inc_nodes, get_parent_complex)
)
# Complex members inherit their compartment from their parent complex
# (which is in top_df), since they have none of their own. Nested
# compartments are not a problem here because every species always
# references the exact compartment ID it is in, never the hierarchy.
inc_df <- inc_df %>%
  left_join(top_df %>% select(id, complex_compartment = compartment), by = c("parent_complex" = "id")) %>%
  mutate(compartment = complex_compartment) %>% select(-complex_compartment)

master <- bind_rows(top_df, inc_df)

# Normalized name: lower-case, all whitespace removed (not just
# leading/trailing), and all hyphens/underscores removed. This makes
# e.g. "AT1 - R ", "at1_r", and "AT1R" compare as identical.
master <- master %>%
  mutate(
    normalized_name = name %>%
      str_to_lower() %>%
      str_replace_all("[-_]+", "") %>%
      str_replace_all("\\s+", "")
  )

complexes <- master %>% filter(class == "COMPLEX") %>% transmute(complex_id = id, complex_name = name)

# =======================================================================
# 2) Aliases of regular species + aliases of the complexes themselves
# =======================================================================
sp_alias_nodes <- xml_find_all(doc, "//celldesigner:listOfSpeciesAliases/celldesigner:speciesAlias", ns = all_ns)
sp_alias_df <- tibble(
  species_id = xml_attr(sp_alias_nodes, "species"),
  parent_complex_alias = xml_attr(sp_alias_nodes, "complexSpeciesAlias")
) %>% mutate(location = if_else(is.na(parent_complex_alias), "outside", "inside"))

cplx_alias_nodes <- xml_find_all(doc, "//celldesigner:listOfComplexSpeciesAliases/celldesigner:complexSpeciesAlias", ns = all_ns)
cplx_alias_df <- tibble(
  complex_alias_id = xml_attr(cplx_alias_nodes, "id"),
  species_id       = xml_attr(cplx_alias_nodes, "species"),
  parent_complex_alias = xml_attr(cplx_alias_nodes, "complexSpeciesAlias")
) %>% mutate(location = if_else(is.na(parent_complex_alias), "outside", "inside"))

all_alias_df <- bind_rows(
  sp_alias_df %>% select(species_id, location),
  cplx_alias_df %>% select(species_id, location)
)

# =======================================================================
# Sheet 2 - Species_Alias_Unified: one row per species
# (row count always equals Species_ALL in Class_Summary, since this is
# a 1:1 left_join onto master - a useful sanity check)
# =======================================================================
alias_counts <- all_alias_df %>%
  count(species_id, location) %>%
  pivot_wider(names_from = location, values_from = n, values_fill = 0)
if (!"outside" %in% names(alias_counts)) alias_counts$outside <- 0
if (!"inside"  %in% names(alias_counts)) alias_counts$inside  <- 0

species_alias_unified <- master %>%
  left_join(alias_counts, by = c("id" = "species_id")) %>%
  mutate(
    n_aliases_outside = if_else(is.na(outside), 0L, as.integer(outside)),
    n_aliases_inside  = if_else(is.na(inside),  0L, as.integer(inside)),
    n_aliases_total   = n_aliases_outside + n_aliases_inside,
    extra_instances   = n_aliases_total - 1L
  ) %>%
  select(id, name, class, level, parent_complex, compartment,
         n_aliases_outside, n_aliases_inside, n_aliases_total, extra_instances) %>%
  arrange(desc(extra_instances))

# =======================================================================
# Sheet 3 - Complex_Members: full list of every complex's members
# =======================================================================
complex_members <- master %>%
  filter(!is.na(parent_complex)) %>%
  left_join(complexes, by = c("parent_complex" = "complex_id")) %>%
  select(member_id = id, member_name = name, member_class = class,
         reference_id, parent_complex_id = parent_complex, parent_complex_name = complex_name)

# =======================================================================
# Sheet 4 - Duplicated_Complexes: complexes drawn more than once
# =======================================================================
members_per_alias <- sp_alias_df %>%
  filter(!is.na(parent_complex_alias)) %>%
  count(parent_complex_alias, name = "n_members") %>%
  rename(complex_alias_id = parent_complex_alias)

members_by_class <- sp_alias_df %>%
  filter(!is.na(parent_complex_alias)) %>%
  left_join(master %>% select(id, class), by = c("species_id" = "id")) %>%
  count(parent_complex_alias, class) %>%
  pivot_wider(names_from = class, values_from = n, values_fill = 0) %>%
  rename(complex_alias_id = parent_complex_alias)

duplicated_complexes <- cplx_alias_df %>%
  select(complex_alias_id, complex_species_id = species_id) %>%
  left_join(complexes, by = c("complex_species_id" = "complex_id")) %>%
  left_join(members_per_alias, by = "complex_alias_id") %>%
  left_join(members_by_class, by = "complex_alias_id") %>%
  mutate(n_members = if_else(is.na(n_members), 0L, n_members)) %>%
  group_by(complex_species_id) %>%
  mutate(n_aliases_for_this_complex = n(), .instance_order = row_number()) %>%
  ungroup() %>%
  filter(n_aliases_for_this_complex > 1) %>%
  arrange(complex_species_id, complex_alias_id)

class_cols <- setdiff(names(members_by_class), "complex_alias_id")

# Only the "extra" drawn instances (beyond the first) count toward the
# explained gap, broken down by the class of each member.
explained_by_duplicated_complexes <- duplicated_complexes %>%
  filter(.instance_order > 1) %>%
  select(all_of(class_cols)) %>%
  summarise(across(everything(), ~ sum(., na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "class", values_to = "explained")

# The complex box itself is also a COMPLEX-class node; its extra drawn
# instances (beyond the first) must be added under class = COMPLEX too.
n_extra_complex_boxes <- duplicated_complexes %>%
  distinct(complex_species_id, n_aliases_for_this_complex) %>%
  summarise(x = sum(n_aliases_for_this_complex - 1)) %>%
  pull(x)

explained_by_duplicated_complexes <- explained_by_duplicated_complexes %>%
  mutate(explained = if_else(class == "COMPLEX", explained + n_extra_complex_boxes, explained))
if (!"COMPLEX" %in% explained_by_duplicated_complexes$class) {
  explained_by_duplicated_complexes <- bind_rows(
    explained_by_duplicated_complexes,
    tibble(class = "COMPLEX", explained = n_extra_complex_boxes)
  )
}

duplicated_complexes <- duplicated_complexes %>% select(-.instance_order)

# =======================================================================
# Sheet 1 - Class_Summary: the main summary table
# =======================================================================
species_by_class <- master %>%
  count(class, level) %>%
  pivot_wider(names_from = level, values_from = n, values_fill = 0)
if (!"top_level" %in% names(species_by_class)) species_by_class$top_level <- 0
if (!"included"  %in% names(species_by_class)) species_by_class$included  <- 0

alias_by_class <- all_alias_df %>%
  left_join(master %>% select(id, class), by = c("species_id" = "id")) %>%
  count(class, location) %>%
  pivot_wider(names_from = location, values_from = n, values_fill = 0)
if (!"outside" %in% names(alias_by_class)) alias_by_class$outside <- 0
if (!"inside"  %in% names(alias_by_class)) alias_by_class$inside  <- 0

class_summary <- species_by_class %>%
  rename(Species_top_level = top_level, Species_included = included) %>%
  mutate(Species_ALL = Species_top_level + Species_included) %>%
  left_join(alias_by_class %>% rename(Alias_outside = outside, Alias_inside = inside), by = "class") %>%
  mutate(
    Alias_outside = if_else(is.na(Alias_outside), 0L, Alias_outside),
    Alias_inside  = if_else(is.na(Alias_inside), 0L, Alias_inside),
    Alias_ALL     = Alias_outside + Alias_inside,
    Diff_total    = Alias_ALL - Species_ALL,
    Diff_outside  = Alias_outside - Species_top_level,
    Diff_inside   = Alias_inside - Species_included
  ) %>%
  left_join(explained_by_duplicated_complexes, by = "class") %>%
  mutate(
    explained   = if_else(is.na(explained), 0L, as.integer(explained)),
    unexplained = Diff_total - explained
  ) %>%
  rename(Explained_duplicated_complexes = explained, Unexplained = unexplained) %>%
  select(class, Species_top_level, Species_included, Species_ALL,
         Alias_outside, Alias_inside, Alias_ALL,
         Diff_total, Diff_outside, Diff_inside,
         Explained_duplicated_complexes, Unexplained) %>%
  arrange(desc(Diff_total))

total_row <- class_summary %>%
  summarise(across(where(is.numeric), sum)) %>%
  mutate(class = "TOTAL")
class_summary <- bind_rows(class_summary, total_row)

# =======================================================================
# Sheet 5 - Suspicious_Reference_Duplicates: shared formal reference +
#           shared compartment + shared state + shared level.
#           Restricted to PROTEIN/GENE/RNA/ANTISENSE_RNA (REGISTRY_CLASSES),
#           the only classes with a real, independent element reference.
#           Requiring level to match too excludes the very common and
#           legitimate "free species + the same species inside a
#           complex" pattern, which is not a duplicate.
# =======================================================================
suspicious_reference_duplicates <- master %>%
  filter(!is.na(reference_id), !is.na(compartment), class %in% REGISTRY_CLASSES) %>%
  group_by(reference_id, compartment, state_signature, level) %>%
  mutate(group_size = n()) %>%
  ungroup() %>%
  filter(group_size > 1) %>%
  select(id, name, class, level, parent_complex, compartment, reference_id, state_signature, group_size) %>%
  arrange(reference_id, compartment, state_signature)

# =======================================================================
# Sheet 6 - Review_Priority: final prioritized manual-review checklist
# =======================================================================
review_from_complexes <- duplicated_complexes %>%
  distinct(complex_species_id, complex_name, n_aliases_for_this_complex) %>%
  transmute(
    category = "Duplicated complex drawing",
    item_id = complex_species_id,
    item_name = complex_name,
    detail = paste0("Drawn ", n_aliases_for_this_complex, " times on the diagram"),
    action_needed = "Check if the extra drawing is intentional (used in 2+ pathway locations) or an accidental duplicate to delete"
  )

review_from_suspicious <- suspicious_reference_duplicates %>%
  transmute(
    category = "Same reference + same compartment + same state + same level (real suspect)",
    item_id = id,
    item_name = name,
    detail = paste0("class=", class, ", level=", level, ", compartment=", compartment, ", reference=", reference_id, ", group_size=", group_size),
    action_needed = "Verify in CellDesigner; if truly the same entity, merge via 'Change identity of the species' or delete the extra one and reconnect its reactions"
  )

review_priority <- bind_rows(review_from_complexes, review_from_suspicious)

# =======================================================================
# Sheet 7 - Suspicious_Name_Duplicates: species that share compartment,
#           state, and level, with a normalized-identical name
#           (case/whitespace/hyphen/underscore-insensitive), regardless
#           of whether their reference matches. This catches:
#           (a) copy/paste duplicates that kept the same reference, and
#           (b) duplicates created via the official "New X" dialog with
#               a deliberately/accidentally modified name, which get a
#               brand-new, independent reference instead.
#
#           Filtering rule differs by class, because "exact same raw
#           name" means different things depending on whether the class
#           has an independent element registry (see REGISTRY_CLASSES):
#             - PROTEIN/GENE/RNA/ANTISENSE_RNA: CellDesigner's own
#               identification rule means two elements of these classes
#               should never legitimately share an exact name in the
#               same compartment/state/level - so ALL matches are shown,
#               whether the raw name was already identical or only
#               became identical after normalization.
#             - All other classes (ION, SIMPLE_MOLECULE, COMPLEX,
#               PHENOTYPE, DEGRADED, ...) have no such registry or
#               protection, so an exact raw-name match in the same
#               compartment/state/level is common and usually natural
#               (e.g. the same ion reused in different complexes within
#               one compartment) - only normalization-only matches
#               (is_exact_name_duplicate == FALSE) are shown for these.
# =======================================================================
naming_groups <- master %>%
  filter(!is.na(compartment)) %>%
  group_by(compartment, state_signature, level, normalized_name, class) %>%
  mutate(
    group_size = n(),
    n_distinct_references = n_distinct(reference_id, na.rm = TRUE),
    is_exact_name_duplicate = n_distinct(name) == 1
  ) %>%
  ungroup() %>%
  filter(group_size > 1)

suspicious_name_duplicates <- naming_groups %>%
  filter(class %in% REGISTRY_CLASSES | !is_exact_name_duplicate) %>%
  mutate(name_display = paste0("[", name, "]")) %>%   # brackets reveal hidden whitespace
  arrange(class, compartment, normalized_name, state_signature) %>%
  select(id, name_display, class, level, parent_complex, compartment,
         reference_id, n_distinct_references, is_exact_name_duplicate,
         state_signature, group_size)

# =======================================================================
# Sheet 8 - Unique_Entities_List: one row per truly unique biological
#           entity, collapsing away compartment/state/level and
#           duplicate-drawing variation entirely.
#
#           For classes with a real independent element registry
#           (REGISTRY_CLASSES: PROTEIN/GENE/RNA/ANTISENSE_RNA), the
#           formal reference (proteinReference/geneReference/...) is
#           the true identity key - two species with the same reference
#           are always the same underlying entity, regardless of name.
#
#           For classes with no such registry (ION, SIMPLE_MOLECULE,
#           COMPLEX, PHENOTYPE, DEGRADED, ...), there is no formal
#           reference, so the exact raw name is used as the identity
#           key instead - equivalent to an Excel "Remove Duplicates" on
#           the name column, with no extra case/whitespace/hyphen
#           normalization (that normalization is reserved for the
#           Suspicious_Name_Duplicates sheet, where it is meant to
#           catch likely naming-workaround artifacts, not to merge
#           entities here).
# =======================================================================
entity_alias_totals <- master %>%
  left_join(alias_counts, by = c("id" = "species_id")) %>%
  mutate(
    n_aliases_total = if_else(is.na(outside), 0L, as.integer(outside)) +
                       if_else(is.na(inside),  0L, as.integer(inside))
  ) %>%
  mutate(
    entity_key = if_else(class %in% REGISTRY_CLASSES & !is.na(reference_id),
                          reference_id, name)
  )

unique_entities_list <- entity_alias_totals %>%
  group_by(class, entity_key) %>%
  summarise(
    representative_name = first(name),
    n_species            = n(),
    n_species_top_level  = sum(level == "top_level"),
    n_species_included   = sum(level == "included"),
    n_aliases_total       = sum(n_aliases_total),
    .groups = "drop"
  ) %>%
  arrange(class, desc(n_species))

# Per-class count of truly unique entities, for the Class_Summary sheet
unique_entity_counts <- unique_entities_list %>%
  count(class, name = "Unique_Entities")

# =======================================================================
# Sheet 1 (continued) - add Unique_Entities to Class_Summary
# (recomputed here since unique_entity_counts depends on entity_key,
# which is built after class_summary was first assembled above)
# =======================================================================
class_summary <- class_summary %>%
  left_join(unique_entity_counts, by = "class") %>%
  mutate(Unique_Entities = if_else(is.na(Unique_Entities), 0L, Unique_Entities))

class_summary$Unique_Entities[class_summary$class == "TOTAL"] <- sum(unique_entity_counts$Unique_Entities)

# =======================================================================
# Compartments: total count, and any compartment names that are reused
# by more than one compartment ID. Per the identification-by-name-only
# behavior discovered for Species, the same appears to hold for
# Compartments - two independently created compartments with the exact
# same name are at risk of being silently merged into a single ID
# (see pipeline notes). This check flags any name that still maps to
# more than one ID, and is written below the Class_Summary table.
# =======================================================================
compartment_nodes <- xml_find_all(doc, "//sbml:listOfCompartments/sbml:compartment", ns = all_ns)
compartment_df <- tibble(
  compartment_id   = xml_attr(compartment_nodes, "id"),
  compartment_name = xml_attr(compartment_nodes, "name")
)
n_compartments <- nrow(compartment_df)

duplicated_compartment_names <- compartment_df %>%
  filter(!is.na(compartment_name)) %>%
  group_by(compartment_name) %>%
  mutate(n_ids_with_this_name = n()) %>%
  ungroup() %>%
  filter(n_ids_with_this_name > 1) %>%
  arrange(compartment_name)

# =======================================================================
# Write the final Excel workbook, in the requested sheet order
# =======================================================================
wb <- createWorkbook()

addWorksheet(wb, "Class_Summary")
writeData(wb, "Class_Summary", class_summary)

compartment_note_row <- nrow(class_summary) + 3
writeData(wb, "Class_Summary",
          paste0("Total compartments: ", n_compartments),
          startRow = compartment_note_row)

if (nrow(duplicated_compartment_names) > 0) {
  writeData(wb, "Class_Summary", "Compartment names shared by more than one compartment ID (possible unintended merges):",
            startRow = compartment_note_row + 2)
  writeData(wb, "Class_Summary", duplicated_compartment_names,
            startRow = compartment_note_row + 3)
} else {
  writeData(wb, "Class_Summary", "No compartment name is shared by more than one compartment ID.",
            startRow = compartment_note_row + 2)
}

addWorksheet(wb, "Species_Alias_Unified");             writeData(wb, "Species_Alias_Unified", species_alias_unified)
addWorksheet(wb, "Complex_Members");                   writeData(wb, "Complex_Members", complex_members)
addWorksheet(wb, "Duplicated_Complexes");              writeData(wb, "Duplicated_Complexes", duplicated_complexes)
addWorksheet(wb, "Suspicious_Reference_Duplicates");   writeData(wb, "Suspicious_Reference_Duplicates", suspicious_reference_duplicates)
addWorksheet(wb, "Review_Priority");                   writeData(wb, "Review_Priority", review_priority)
addWorksheet(wb, "Suspicious_Name_Duplicates");        writeData(wb, "Suspicious_Name_Duplicates", suspicious_name_duplicates)
addWorksheet(wb, "Unique_Entities_List");              writeData(wb, "Unique_Entities_List", unique_entities_list)

saveWorkbook(wb, output_xlsx, overwrite = TRUE)

cat("Done ->", output_xlsx, "\n")
cat("Total species:", nrow(master), " | Total aliases:", nrow(all_alias_df), "\n")
cat("Diff (should match Class_Summary TOTAL row):",
    nrow(all_alias_df) - nrow(master), "\n")
