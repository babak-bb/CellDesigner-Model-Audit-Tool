# =====================================================================
# CellDesigner Model Audit - v9
# =====================================================================
# Reads a CellDesigner SBML/XML model directly and writes ONE Excel
# workbook with counts and checks that CellDesigner's own exports cannot
# give. The model is only READ, never changed.
#
# USAGE
#   Rscript celldesigner_comprehensive_audit_v9.R model.xml
#   Rscript celldesigner_comprehensive_audit_v9.R new.xml old.xml   # + compare
# or set xml_path / xml_path_old below and source() the script.
#
# Sheets (in this order):
#   Overview                  one-page numbers for the whole model
#   Class_Summary             species vs graphical nodes (aliases) per class
#   Annotation_Summary        HGNC / ChEBI lines, species with a code,
#                             unique ids, per class
#   Annotation_Rule_Checks    R1 HGNC on an ion, R2 ChEBI on a protein/gene/
#                             RNA, R3 code on a complex member, R4 repeated line
#   Code_Conflicts            one code on several names / one name with
#                             several code sets (informational)
#   Complex_Code_Check        does each complex carry its members' codes?
#   Reaction_Summary          reactions in total, by type, by modifier type,
#                             PMID coverage (unique PMIDs)
#   Reaction_List             one row per reaction
#   Integrity_Checks          unused species/definitions, dangling references
#   Name_Hygiene              edge spaces, double spaces, odd characters
#   Species_Alias_Unified, Complex_Members, Duplicated_Complexes,
#   Suspicious_Reference_Duplicates, Review_Priority,
#   Suspicious_Name_Duplicates, Unique_Entities_List, Name_Variants
#   Compare_Summary / Compare_Species / Compare_Reactions   (only when an
#                             older version is given)
#
# Requires: R >= 4.0, packages xml2, dplyr, tidyr, stringr, openxlsx, tibble
# License: MIT
# =====================================================================

library(xml2)
library(dplyr)
library(tidyr)
library(stringr)
library(openxlsx)

library(tibble)

xml_path     <- "model.xml"   # <-- the model to audit
xml_path_old <- ""            # <-- optional: an older version to compare with
output_xlsx  <- ""            # <-- "" = automatic name next to the model

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) xml_path     <- args[1]
if (length(args) >= 2) xml_path_old <- args[2]
xml_path     <- getOption("audit.xml",     xml_path)
xml_path_old <- getOption("audit.xml_old", xml_path_old)
output_xlsx  <- getOption("audit.out",     output_xlsx)
if (!nzchar(output_xlsx))
  output_xlsx <- file.path(dirname(xml_path),
                           paste0(tools::file_path_sans_ext(basename(xml_path)), "_audit_v9.xlsx"))
if (!file.exists(xml_path)) stop("Model file not found: ", xml_path)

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
# =======================================================================
# Sheet 9 - Name_Variants: names that probably refer to the same entity
#   but are currently counted separately in Unique_Entities.
#   This sheet only REPORTS; it does not change any count or the model.
#   It ignores compartment/state/level (unlike Suspicious_Name_Duplicates).
# =======================================================================
# Manual synonym list: add your own pairs (one vector per group)
# Names that mean the same thing but cannot be found by spelling rules.
# Add one vector per group, e.g.  c("Ca2+", "Ca++"), c("name A", "name B")
SYNONYMS <- list()

clean_name <- function(x) {
  x <- gsub("\u2212|\u2013", "-", x)     # unicode minus / en dash
  x <- gsub("\u00a0", " ", x)            # non-breaking space
  tolower(trimws(x))
}
# Ignore case, spaces, "_" and "-"; a FINAL "-" is kept (it is a charge)
strict_key <- function(x) gsub("-(?!$)", "", gsub("[[:space:]_]+", "", clean_name(x)), perl = TRUE)
# Also ignore word order, the word "complex" and a plural "s"
loose_key <- function(x) {
  sapply(clean_name(x), function(s) {
    s <- sub("-$", "minus", s)
    w <- strsplit(s, "[[:space:]_/&,-]+")[[1]]
    w <- w[w != "" & w != "complex"]
    w <- ifelse(nchar(w) >= 6, sub("s$", "", w), w)
    paste(sort(w), collapse = " ")
  }, USE.NAMES = FALSE)
}

# Members of each complex, to compare composition before merging
composition <- master %>%
  filter(!is.na(parent_complex)) %>%
  group_by(parent_complex) %>%
  summarise(members = paste(sort(unique(name)), collapse = "; "), .groups = "drop")

variants_base <- master %>%
  left_join(composition, by = c("id" = "parent_complex")) %>%
  mutate(entity_key = if_else(class %in% REGISTRY_CLASSES & !is.na(reference_id),
                              reference_id, name)) %>%
  group_by(class, entity_key, name) %>%
  summarise(n_species = n(),
            members = paste(unique(na.omit(members)), collapse = " || "),
            .groups = "drop") %>%
  mutate(strict = strict_key(name), loose = loose_key(name))

syn_id <- rep(NA_integer_, nrow(variants_base))
for (i in seq_along(SYNONYMS)) syn_id[clean_name(variants_base$name) %in% clean_name(SYNONYMS[[i]])] <- i
variants_base$synonym <- syn_id

find_groups <- function(df, group_cols, check_type, keep) {
  df %>%
    group_by(across(all_of(group_cols))) %>%
    filter({{ keep }}) %>%
    mutate(group_id = paste(check_type, cur_group_id(), sep = " #")) %>%
    ungroup() %>%
    mutate(check_type = check_type)
}

name_variants <- bind_rows(
  find_groups(variants_base, c("class", "strict"), "1_Spelling_only",
              n_distinct(entity_key) > 1),
  find_groups(variants_base, c("class", "loose"), "2_Word_order_or_plural",
              n_distinct(entity_key) > 1 & n_distinct(strict) > 1),
  find_groups(filter(variants_base, !is.na(synonym)), c("class", "synonym"), "3_Manual_synonym",
              n_distinct(entity_key) > 1),
  find_groups(filter(variants_base, class %in% REGISTRY_CLASSES), c("class", "entity_key"),
              "4_Same_reference_different_names", n_distinct(name) > 1),
  find_groups(variants_base, "strict", "5_Across_classes_spelling",
              n_distinct(class) > 1 & n_distinct(name) > 1)
) %>%
  mutate(name_display = paste0("[", gsub("\u00a0", "\u00b7", name), "]")) %>%  # reveals hidden spaces
  arrange(check_type, group_id, name) %>%
  select(check_type, group_id, class, name_display, entity_key, n_species,
         complex_members = members)

# =======================================================================
# v9 ADDITIONS
#   Overview, Annotation_Summary, Annotation_Rule_Checks, Code_Conflicts,
#   Complex_Code_Check, Reaction_Summary, Reaction_List, Integrity_Checks,
#   Name_Hygiene and (optional) the version-compare sheets.
#   Everything below only READS the model; nothing is modified.
# =======================================================================

all_ns <- c(all_ns, rdf = "http://www.w3.org/1999/02/22-rdf-syntax-ns#")

empty_codes <- function() list(hgnc = character(0), chebi = character(0), pmid = character(0))

# Reads every miriam URN under the node's RDF block(s) and sorts it into
# HGNC ids, ChEBI ids and PubMed ids. Both "HGNC%3A123" and "HGNC:123"
# spellings are understood.
node_codes <- function(node) {
  rdf <- xml_find_all(node, ".//rdf:RDF", ns = all_ns)
  if (length(rdf) == 0) return(empty_codes())
  txt <- paste(vapply(rdf, as.character, ""), collapse = " ")
  r <- unlist(regmatches(txt, gregexpr('urn:miriam:[^"<> ]+', txt)))
  if (length(r) == 0) return(empty_codes())
  r <- gsub("%3A", ":", r, fixed = TRUE)
  pick <- function(prefix, add = "") {
    x <- r[startsWith(r, prefix)]
    if (length(x) == 0) return(character(0))
    paste0(add, sub(prefix, "", x, fixed = TRUE))
  }
  hg <- r[startsWith(r, "urn:miriam:hgnc:")]
  hg <- if (length(hg)) paste0("HGNC:", sub("^urn:miriam:hgnc:(HGNC:)?", "", hg)) else character(0)
  list(hgnc  = hg,
       chebi = {x <- r[startsWith(r, "urn:miriam:obo.chebi:")]
                if (length(x)) sub("^urn:miriam:obo\\.chebi:", "", x) else character(0)},
       pmid  = pick("urn:miriam:pubmed:"))
}
collapse_codes <- function(l) vapply(l, function(x) paste(x, collapse = ";"), "")
split_codes    <- function(s) { s <- s[!is.na(s) & s != ""]; unique(unlist(strsplit(s, ";", fixed = TRUE))) }

# One row per species (top-level and included) with its codes
extract_species <- function(doc) {
  top <- xml_find_all(doc, "//sbml:listOfSpecies/sbml:species", ns = all_ns)
  inc <- xml_find_all(doc, "//celldesigner:listOfIncludedSpecies/celldesigner:species", ns = all_ns)
  build <- function(nodes, lvl) {
    if (length(nodes) == 0) return(NULL)
    cds <- lapply(nodes, node_codes)
    tibble(
      id = xml_attr(nodes, "id"), name = xml_attr(nodes, "name"),
      class = vapply(nodes, get_class, ""), reference_id = vapply(nodes, get_ref, ""),
      compartment = if (lvl == "top_level") xml_attr(nodes, "compartment") else NA_character_,
      level = lvl,
      parent_complex = if (lvl == "included") vapply(nodes, get_parent_complex, "") else NA_character_,
      hgnc_list = lapply(cds, `[[`, "hgnc"), chebi_list = lapply(cds, `[[`, "chebi")
    )
  }
  sp <- bind_rows(build(top, "top_level"), build(inc, "included"))
  inc_comp <- sp %>% filter(level == "top_level") %>% select(id, pc = compartment)
  sp <- sp %>% left_join(inc_comp, by = c("parent_complex" = "id")) %>%
    mutate(compartment = if_else(level == "included", pc, compartment)) %>% select(-pc)
  sp$hgnc  <- collapse_codes(sp$hgnc_list)
  sp$chebi <- collapse_codes(sp$chebi_list)
  sp$strict_name <- strict_key(sp$name)
  sp
}

# One row per reaction
extract_reactions <- function(doc) {
  rx <- xml_find_all(doc, "//sbml:listOfReactions/sbml:reaction", ns = all_ns)
  if (length(rx) == 0) return(tibble(id = character(), name = character(), type = character()))
  ids_of <- function(n, path) paste(sort(xml_attr(xml_find_all(n, path, ns = all_ns), "species")), collapse = ";")
  cds <- lapply(rx, node_codes)
  notes <- vapply(rx, function(n) {
    x <- xml_find_first(n, "sbml:notes", ns = all_ns)
    if (inherits(x, "xml_missing")) "" else trimws(xml_text(x))
  }, "")
  tibble(
    id = xml_attr(rx, "id"), name = xml_attr(rx, "name"),
    type = vapply(rx, function(n) {
      x <- xml_find_first(n, ".//celldesigner:reactionType", ns = all_ns)
      if (inherits(x, "xml_missing")) NA_character_ else xml_text(x)
    }, ""),
    reversible = xml_attr(rx, "reversible"),
    reactants = vapply(rx, ids_of, "", path = "sbml:listOfReactants/sbml:speciesReference"),
    products  = vapply(rx, ids_of, "", path = "sbml:listOfProducts/sbml:speciesReference"),
    modifiers = vapply(rx, ids_of, "", path = "sbml:listOfModifiers/sbml:modifierSpeciesReference"),
    modifier_types = vapply(rx, function(n)
      paste(sort(unique(xml_attr(xml_find_all(n, ".//celldesigner:listOfModification/celldesigner:modification", ns = all_ns), "type"))), collapse = ";"), ""),
    pmid_list = lapply(cds, `[[`, "pmid"),
    pmid_in_notes = lapply(notes, function(t) unique(unlist(regmatches(t, gregexpr("(?<=PMID)[: ]*[0-9]{5,9}", t, perl = TRUE))))),
    has_notes = nchar(notes) > 0
  ) %>% mutate(
    n_reactants = lengths(strsplit(reactants, ";", fixed = TRUE)),
    n_products  = lengths(strsplit(products,  ";", fixed = TRUE)),
    n_modifiers = lengths(strsplit(modifiers, ";", fixed = TRUE)),
    pmids = collapse_codes(pmid_list), n_pmid_lines = lengths(pmid_list)
  )
}

mx_species   <- extract_species(doc)
mx_reactions <- extract_reactions(doc)

stopifnot(nrow(mx_species) == nrow(master))   # sanity: both readers agree

top_sp <- mx_species %>% filter(level == "top_level")
inc_sp <- mx_species %>% filter(level == "included")

# ---------------------------------------------------------------------
# Annotation_Summary: HGNC / ChEBI lines, species with a code, unique ids
# ---------------------------------------------------------------------
cnt_unique <- function(l) length(unique(unlist(l)))
ann_by_class <- top_sp %>%
  group_by(class) %>%
  summarise(
    species_top_level = n(),
    with_HGNC   = sum(lengths(hgnc_list)  > 0),
    with_ChEBI  = sum(lengths(chebi_list) > 0),
    with_any_code = sum(lengths(hgnc_list) > 0 | lengths(chebi_list) > 0),
    without_code  = sum(lengths(hgnc_list) == 0 & lengths(chebi_list) == 0),
    HGNC_lines  = sum(lengths(hgnc_list)),
    ChEBI_lines = sum(lengths(chebi_list)),
    unique_HGNC  = cnt_unique(hgnc_list),
    unique_ChEBI = cnt_unique(chebi_list),
    .groups = "drop") %>%
  arrange(desc(species_top_level))
ann_total <- tibble(
  class = "TOTAL (top-level)",
  species_top_level = nrow(top_sp),
  with_HGNC = sum(ann_by_class$with_HGNC), with_ChEBI = sum(ann_by_class$with_ChEBI),
  with_any_code = sum(ann_by_class$with_any_code), without_code = sum(ann_by_class$without_code),
  HGNC_lines = sum(ann_by_class$HGNC_lines), ChEBI_lines = sum(ann_by_class$ChEBI_lines),
  unique_HGNC = cnt_unique(top_sp$hgnc_list), unique_ChEBI = cnt_unique(top_sp$chebi_list))
annotation_summary <- bind_rows(ann_by_class, ann_total)

n_hgnc_lines_all  <- sum(lengths(mx_species$hgnc_list))
n_chebi_lines_all <- sum(lengths(mx_species$chebi_list))
unique_hgnc_all   <- cnt_unique(mx_species$hgnc_list)
unique_chebi_all  <- cnt_unique(mx_species$chebi_list)

# ---------------------------------------------------------------------
# PubMed (PMID) numbers, taken from the reactions' annotations
# ---------------------------------------------------------------------
all_pmids      <- unlist(mx_reactions$pmid_list)
all_pmid_notes <- trimws(gsub("[: ]", "", unlist(mx_reactions$pmid_in_notes)))
pmid_in_annotation <- unique(all_pmids)
pmid_summary <- tibble(
  metric = c("PMID lines in reaction annotations (with repeats)",
             "Unique PMIDs in reaction annotations",
             "Reactions with at least one PMID (annotation)",
             "Reactions without any PMID (annotation)",
             "PMID numbers written inside reaction notes (unique)",
             "of these, not also in the annotations",
             "Unique PMIDs on species annotations"),
  value = c(length(all_pmids), length(pmid_in_annotation),
            sum(mx_reactions$n_pmid_lines > 0), sum(mx_reactions$n_pmid_lines == 0),
            length(unique(all_pmid_notes)), length(setdiff(unique(all_pmid_notes), pmid_in_annotation)),
            0L))
sp_pmid <- unique(unlist(lapply(xml_find_all(doc, "//sbml:listOfSpecies/sbml:species", ns = all_ns),
                                function(n) node_codes(n)$pmid)))
pmid_summary$value[7] <- length(sp_pmid)

# ---------------------------------------------------------------------
# Annotation_Rule_Checks: rules that should never be broken
#   R1  HGNC code on an ION
#   R2  ChEBI code on a PROTEIN / GENE / RNA / ANTISENSE_RNA
#   R3  any HGNC/ChEBI code on a species that exists only as a complex member
#   R4  the same code written twice on one species
# ---------------------------------------------------------------------
rule_rows <- function(df, rule, text, db) {
  if (nrow(df) == 0) return(NULL)
  tibble(rule = rule, description = text, id = df$id, name = df$name, class = df$class,
         level = df$level, compartment = df$compartment,
         codes = if (db == "HGNC") df$hgnc else if (db == "ChEBI") df$chebi
                else trimws(gsub("^ \\| | \\| $", "", paste(df$hgnc, df$chebi, sep = " | "))))
}
dup_lines <- mx_species %>%
  filter(vapply(hgnc_list, anyDuplicated, 0L) > 0 | vapply(chebi_list, anyDuplicated, 0L) > 0)
annotation_rule_checks <- bind_rows(
  rule_rows(mx_species %>% filter(class == "ION", lengths(hgnc_list) > 0),
            "R1", "HGNC code on an ION", "HGNC"),
  rule_rows(mx_species %>% filter(class %in% REGISTRY_CLASSES, lengths(chebi_list) > 0),
            "R2", "ChEBI code on a PROTEIN/GENE/RNA/ANTISENSE_RNA", "ChEBI"),
  rule_rows(inc_sp %>% filter(lengths(hgnc_list) > 0 | lengths(chebi_list) > 0),
            "R3", "Code on a species that is only a member inside a complex", "both"),
  rule_rows(dup_lines, "R4", "The same code listed more than once on one species", "both")
)
if (is.null(annotation_rule_checks) || nrow(annotation_rule_checks) == 0)
  annotation_rule_checks <- tibble(rule = "none", description = "No rule violation found")

# ---------------------------------------------------------------------
# Code_Conflicts (informational: a conflict is not always an error)
#   same_code_several_names : one code used by species of different names
#   same_name_different_codes : same name and class, different code sets
# ---------------------------------------------------------------------
long_codes <- bind_rows(
  top_sp %>% filter(lengths(hgnc_list) > 0)  %>% transmute(db = "HGNC",  code = hgnc_list,  id, name, class, strict_name),
  top_sp %>% filter(lengths(chebi_list) > 0) %>% transmute(db = "ChEBI", code = chebi_list, id, name, class, strict_name)
) %>% tidyr::unnest(code) %>% filter(class != "COMPLEX")
conf1 <- long_codes %>% distinct(db, code, class, strict_name, name) %>%
  group_by(db, code, class) %>% filter(n_distinct(strict_name) > 1) %>% ungroup() %>%
  transmute(conflict = "same_code_several_names", db, code, class, name) %>% arrange(db, code, class, name)
conf2 <- top_sp %>% filter(class != "COMPLEX") %>%
  mutate(code_set = paste0("H:", vapply(hgnc_list, function(x) paste(sort(unique(x)), collapse = ","), ""),
                           " C:", vapply(chebi_list, function(x) paste(sort(unique(x)), collapse = ","), ""))) %>%
  group_by(class, strict_name) %>% filter(n_distinct(code_set) > 1) %>% ungroup() %>%
  transmute(conflict = "same_name_different_codes", db = "", code = code_set, class, name, id) %>%
  arrange(class, name)
code_conflicts <- bind_rows(conf1, conf2)
if (nrow(code_conflicts) == 0) code_conflicts <- tibble(conflict = "none")

# ---------------------------------------------------------------------
# Complex_Code_Check: a complex should carry the codes of its members.
#   A member's code is the code of the free species with the same name
#   and class. Status per complex:
#     COMPLETE / COMPLETE_PLUS_EXTRA / PARTIAL / NO_CODE / NO_MEMBER_CODES
# ---------------------------------------------------------------------
free_codes <- top_sp %>% filter(class != "COMPLEX") %>%
  group_by(class, strict_name) %>%
  summarise(f_hgnc = list(split_codes(hgnc)), f_chebi = list(split_codes(chebi)), .groups = "drop")
cx <- top_sp %>% filter(class == "COMPLEX") %>% select(id, name, hgnc, chebi)
mem <- inc_sp %>% select(parent_complex, name, class, strict_name) %>%
  left_join(free_codes, by = c("class", "strict_name"))
cx_rows <- lapply(seq_len(nrow(cx)), function(i) {
  m <- mem %>% filter(parent_complex == cx$id[i])
  member_codes <- unique(c(unlist(m$f_hgnc), unlist(m$f_chebi)))
  own <- split_codes(c(cx$hgnc[i], cx$chebi[i]))
  no_code <- m$name[vapply(seq_len(nrow(m)), function(k) length(m$f_hgnc[[k]]) + length(m$f_chebi[[k]]) == 0, TRUE)]
  missing <- setdiff(member_codes, own); extra <- setdiff(own, member_codes)
  status <- if (length(member_codes) == 0 && length(own) == 0) "NO_MEMBER_CODES"
            else if (length(own) == 0) "NO_CODE"
            else if (length(missing) > 0) "PARTIAL"
            else if (length(extra) > 0) "COMPLETE_PLUS_EXTRA" else "COMPLETE"
  tibble(complex_id = cx$id[i], complex_name = cx$name[i], n_members = nrow(m), status = status,
         codes_on_complex = paste(own, collapse = ";"), codes_expected_from_members = paste(member_codes, collapse = ";"),
         missing_on_complex = paste(missing, collapse = ";"), extra_on_complex = paste(extra, collapse = ";"),
         members_without_any_code = paste(unique(no_code), collapse = "; "))
})
complex_code_check <- if (length(cx_rows)) bind_rows(cx_rows) else tibble(note = "no complexes")

# ---------------------------------------------------------------------
# Reaction_Summary and Reaction_List
# ---------------------------------------------------------------------
rx_by_type <- mx_reactions %>% count(type, name = "n_reactions") %>% arrange(desc(n_reactions)) %>%
  mutate(percent = round(100 * n_reactions / sum(n_reactions), 1))
mod_types <- table(unlist(strsplit(mx_reactions$modifier_types[mx_reactions$modifier_types != ""], ";", fixed = TRUE)))
rx_by_modtype <- tibble(modifier_type = names(mod_types), n_reactions_with_it = as.integer(mod_types)) %>%
  arrange(desc(n_reactions_with_it))
rx_shape <- tibble(
  metric = c("Reactions in total", "Reversible reactions", "With no reactant", "With no product",
             "With at least one modifier", "With a note", "With at least one PMID",
             "Without any PMID", "Unique PMIDs"),
  value = c(nrow(mx_reactions), sum(mx_reactions$reversible == "true", na.rm = TRUE),
            sum(mx_reactions$n_reactants == 0 | mx_reactions$reactants == ""),
            sum(mx_reactions$n_products == 0 | mx_reactions$products == ""),
            sum(mx_reactions$modifiers != ""), sum(mx_reactions$has_notes),
            sum(mx_reactions$n_pmid_lines > 0), sum(mx_reactions$n_pmid_lines == 0),
            length(pmid_in_annotation)))
reaction_list <- mx_reactions %>%
  select(id, name, type, reversible, reactants, products, modifiers, modifier_types, n_pmid_lines, pmids, has_notes)

# ---------------------------------------------------------------------
# Integrity_Checks
# ---------------------------------------------------------------------
used_species <- unique(unlist(strsplit(c(mx_reactions$reactants, mx_reactions$products, mx_reactions$modifiers), ";", fixed = TRUE)))
used_species <- used_species[used_species != ""]
def_ids <- unique(c(
  xml_attr(xml_find_all(doc, "//celldesigner:listOfProteins/celldesigner:protein", ns = all_ns), "id"),
  xml_attr(xml_find_all(doc, "//celldesigner:listOfGenes/celldesigner:gene", ns = all_ns), "id"),
  xml_attr(xml_find_all(doc, "//celldesigner:listOfRNAs/celldesigner:RNA", ns = all_ns), "id"),
  xml_attr(xml_find_all(doc, "//celldesigner:listOfAntisenseRNAs/celldesigner:AntisenseRNA", ns = all_ns), "id")))
ref_used <- unique(mx_species$reference_id[mx_species$class %in% REGISTRY_CLASSES])
integrity_rows <- list(
  top_sp %>% filter(!(id %in% used_species)) %>% transmute(check = "Species not used in any reaction", id, name, class, detail = ""),
  tibble(check = "Definition (protein/gene/RNA) used by no species", id = setdiff(def_ids, ref_used), name = "", class = "", detail = ""),
  tibble(check = "Species points to a missing definition", id = mx_species$id[mx_species$class %in% REGISTRY_CLASSES & !(mx_species$reference_id %in% def_ids)],
         name = "", class = "", detail = ""),
  tibble(check = "Reaction points to a missing species", id = setdiff(used_species, top_sp$id), name = "", class = "", detail = ""),
  top_sp %>% filter(!(compartment %in% compartment_df$compartment_id)) %>%
    transmute(check = "Species points to a missing compartment", id, name, class, detail = compartment),
  top_sp %>% filter(id %in% id[duplicated(id)]) %>% transmute(check = "Duplicated species id", id, name, class, detail = ""),
  mx_reactions %>% filter(id %in% id[duplicated(id)]) %>% transmute(check = "Duplicated reaction id", id, name = name, class = "", detail = ""),
  mx_reactions %>% filter(reactants == "" | products == "") %>%
    transmute(check = "Reaction with no reactant or no product", id, name = name, class = "", detail = type)
)
integrity_checks <- bind_rows(integrity_rows)
integrity_counts <- integrity_checks %>% count(check, name = "n")
if (nrow(integrity_checks) == 0) integrity_checks <- tibble(check = "none", id = "", name = "", class = "", detail = "")

# ---------------------------------------------------------------------
# Name_Hygiene: names that CellDesigner or later tools may trip over
# ---------------------------------------------------------------------
hy <- function(df, what, cond) df %>% filter(cond) %>% transmute(problem = what, id, name_display = paste0("[", gsub("\u00a0", "\u00b7", name), "]"), class, level)
hyg <- mx_species %>% mutate(name = if_else(is.na(name), "", name))
name_hygiene <- bind_rows(
  hy(hyg, "Leading or trailing space",        grepl("^\\s|\\s$", hyg$name)),
  hy(hyg, "Two or more spaces in a row",     grepl("\\s{2,}", hyg$name)),
  hy(hyg, "Non-breaking space",               grepl("\u00a0", hyg$name)),
  hy(hyg, "Character & < > \" ' in the name", grepl("[&<>\"']", hyg$name)),
  hy(hyg, "Empty name",                       hyg$name == "")
)
if (nrow(name_hygiene) == 0) name_hygiene <- tibble(problem = "none")

# ---------------------------------------------------------------------
# Overview: one-page numbers for the whole model
# ---------------------------------------------------------------------
tl <- function(cls) sum(class_summary$Species_ALL[class_summary$class == cls])
overview <- tibble(
  section = c(rep("Model", 8), rep("Annotation", 7), rep("PubMed", 4), rep("Reactions", 2), rep("Checks", 4)),
  metric = c(
    "Species, top-level (free)", "Species, included (members of complexes)", "Species in total",
    "Graphical nodes (aliases) in total", "Unique entities (see Unique_Entities_List)", "Compartments",
    "Reactions", "Complexes (species)",
    "HGNC lines (all species, with repeats)", "ChEBI lines (all species, with repeats)",
    "Unique HGNC ids", "Unique ChEBI ids",
    "Top-level species with an HGNC code", "Top-level species with a ChEBI code",
    "Top-level species with no code at all",
    "PMID lines in reactions (with repeats)", "Unique PMIDs in reactions",
    "Reactions with at least one PMID", "Reactions without any PMID",
    "Reactions with no reactant or no product", "Reactions with a note",
    "Annotation rule violations (R1-R4)", "Complexes not COMPLETE or NO_MEMBER_CODES",
    "Integrity findings", "Name-hygiene findings"),
  value = c(
    nrow(top_sp), nrow(inc_sp), nrow(master), nrow(all_alias_df),
    sum(unique_entity_counts$Unique_Entities), n_compartments,
    nrow(mx_reactions), sum(top_sp$class == "COMPLEX"),
    n_hgnc_lines_all, n_chebi_lines_all, unique_hgnc_all, unique_chebi_all,
    ann_total$with_HGNC, ann_total$with_ChEBI, ann_total$without_code,
    length(all_pmids), length(pmid_in_annotation),
    sum(mx_reactions$n_pmid_lines > 0), sum(mx_reactions$n_pmid_lines == 0),
    sum(mx_reactions$reactants == "" | mx_reactions$products == ""), sum(mx_reactions$has_notes),
    if ("rule" %in% names(annotation_rule_checks) && annotation_rule_checks$rule[1] != "none") nrow(annotation_rule_checks) else 0L,
    if ("status" %in% names(complex_code_check)) sum(!(complex_code_check$status %in% c("COMPLETE", "COMPLETE_PLUS_EXTRA", "NO_MEMBER_CODES"))) else 0L,
    if (integrity_checks$check[1] == "none") 0L else nrow(integrity_checks),
    if ("problem" %in% names(name_hygiene) && name_hygiene$problem[1] != "none") nrow(name_hygiene) else 0L)
)
overview$value <- as.numeric(overview$value)

# ---------------------------------------------------------------------
# OPTIONAL: compare with an older version of the model
# Set xml_path_old (second command-line argument) to switch it on.
# Species are matched by id; reactions by id.
# ---------------------------------------------------------------------
compare_sheets <- NULL
if (nzchar(xml_path_old) && file.exists(xml_path_old)) {
  doc_old <- read_xml(xml_path_old)
  sp_old <- extract_species(doc_old); rx_old <- extract_reactions(doc_old)
  sp_new <- mx_species;               rx_new <- mx_reactions
  key_codes <- function(x) paste0("H:", x$hgnc, " C:", x$chebi)
  j <- inner_join(
    sp_old %>% transmute(id, level, o_name = name, o_class = class, o_comp = compartment, o_codes = key_codes(.)),
    sp_new %>% transmute(id, level, n_name = name, n_class = class, n_comp = compartment, n_codes = key_codes(.)),
    by = c("id", "level"))
  sp_changed <- bind_rows(
    j %>% filter(o_name  != n_name)  %>% transmute(change = "name changed",        id, level, old = o_name,  new = n_name),
    j %>% filter(o_class != n_class) %>% transmute(change = "class changed",       id, level, old = o_class, new = n_class),
    j %>% filter(!is.na(o_comp) & !is.na(n_comp) & o_comp != n_comp) %>% transmute(change = "compartment changed", id, level, old = o_comp, new = n_comp),
    j %>% filter(o_codes != n_codes) %>% transmute(change = "codes changed",       id, level, old = o_codes, new = n_codes))
  sp_added   <- sp_new %>% filter(!(paste(id, level) %in% paste(sp_old$id, sp_old$level))) %>% transmute(change = "species added",   id, level, old = "", new = paste(class, name, sep = " | "))
  sp_removed <- sp_old %>% filter(!(paste(id, level) %in% paste(sp_new$id, sp_new$level))) %>% transmute(change = "species removed", id, level, old = paste(class, name, sep = " | "), new = "")
  cmp_species <- bind_rows(sp_added, sp_removed, sp_changed) %>% arrange(change, id)
  rj <- inner_join(rx_old %>% transmute(id, o_type = type, o_r = reactants, o_p = products, o_m = modifiers, o_pm = pmids),
                   rx_new %>% transmute(id, n_type = type, n_r = reactants, n_p = products, n_m = modifiers, n_pm = pmids), by = "id")
  rx_changed <- bind_rows(
    rj %>% filter(o_type != n_type) %>% transmute(change = "reaction type changed", id, old = o_type, new = n_type),
    rj %>% filter(o_r != n_r | o_p != n_p | o_m != n_m) %>% transmute(change = "reaction participants changed", id,
          old = paste0("R:", o_r, " P:", o_p, " M:", o_m), new = paste0("R:", n_r, " P:", n_p, " M:", n_m)),
    rj %>% filter(o_pm != n_pm) %>% transmute(change = "reaction PMIDs changed", id, old = o_pm, new = n_pm))
  rx_added   <- rx_new %>% filter(!(id %in% rx_old$id)) %>% transmute(change = "reaction added",   id, old = "", new = paste0(type, ": ", reactants, " -> ", products))
  rx_removed <- rx_old %>% filter(!(id %in% rx_new$id)) %>% transmute(change = "reaction removed", id, old = paste0(type, ": ", reactants, " -> ", products), new = "")
  cmp_reactions <- bind_rows(rx_added, rx_removed, rx_changed) %>% arrange(change, id)
  cmp_summary <- bind_rows(
    tibble(what = "Species (top-level + included): old / new", old = nrow(sp_old), new = nrow(sp_new)),
    tibble(what = "Reactions: old / new", old = nrow(rx_old), new = nrow(rx_new)),
    tibble(what = "HGNC lines: old / new", old = sum(lengths(sp_old$hgnc_list)), new = sum(lengths(sp_new$hgnc_list))),
    tibble(what = "ChEBI lines: old / new", old = sum(lengths(sp_old$chebi_list)), new = sum(lengths(sp_new$chebi_list))),
    tibble(what = "Unique PMIDs: old / new", old = length(unique(unlist(rx_old$pmid_list))), new = length(unique(unlist(rx_new$pmid_list)))),
    bind_rows(count(bind_rows(cmp_species, cmp_reactions), change) %>% transmute(what = change, old = NA_integer_, new = n)))
  compare_sheets <- list(Compare_Summary = cmp_summary, Compare_Species = cmp_species, Compare_Reactions = cmp_reactions)
  cat("Compare mode: old =", xml_path_old, "\n")
}

wb <- createWorkbook()

addWorksheet(wb, "Overview");  writeData(wb, "Overview", overview)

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

addWorksheet(wb, "Name_Variants");                     writeData(wb, "Name_Variants", name_variants)


add_sheet <- function(name, df, startRow = 1) {
  if (!(name %in% names(wb))) addWorksheet(wb, name)
  writeData(wb, name, df, startRow = startRow)
}
add_sheet("Annotation_Summary", annotation_summary)
add_sheet("Annotation_Rule_Checks", annotation_rule_checks)
add_sheet("Code_Conflicts", code_conflicts)
add_sheet("Complex_Code_Check", complex_code_check)
add_sheet("Reaction_Summary", rx_by_type)
r0 <- nrow(rx_by_type) + 3
add_sheet("Reaction_Summary", rx_by_modtype, startRow = r0)
r0 <- r0 + nrow(rx_by_modtype) + 3
add_sheet("Reaction_Summary", rx_shape, startRow = r0)
r0 <- r0 + nrow(rx_shape) + 3
add_sheet("Reaction_Summary", pmid_summary, startRow = r0)
add_sheet("Reaction_List", reaction_list)
add_sheet("Integrity_Checks", integrity_checks)
add_sheet("Name_Hygiene", name_hygiene)
if (!is.null(compare_sheets)) for (nm in names(compare_sheets)) add_sheet(nm, compare_sheets[[nm]])
# put the new overview-type sheets in a friendly order
wanted <- c("Overview", "Class_Summary", "Annotation_Summary", "Annotation_Rule_Checks", "Code_Conflicts",
            "Complex_Code_Check", "Reaction_Summary", "Reaction_List", "Integrity_Checks", "Name_Hygiene")
rest <- setdiff(names(wb), wanted)
worksheetOrder(wb) <- match(c(wanted, rest), names(wb))

saveWorkbook(wb, output_xlsx, overwrite = TRUE)

cat("\n===== OVERVIEW =====\n"); print(as.data.frame(overview), row.names = FALSE)
cat("\nReactions by type:\n"); print(as.data.frame(rx_by_type), row.names = FALSE)
cat("\nIntegrity findings:\n"); print(as.data.frame(integrity_counts), row.names = FALSE)
cat("Done ->", output_xlsx, "\n")
cat("Total species:", nrow(master), " | Total aliases:", nrow(all_alias_df), "\n")
cat("Diff (should match Class_Summary TOTAL row):",
    nrow(all_alias_df) - nrow(master), "\n")
