###############################################################################
# Build ACUS crosswalks from the raw Lewis and Selin data.
#
# IMPORTANT TERMINOLOGY:
#   Committeesconfirmingapps describes committees confirming APPOINTMENTS,
#   not committees approving APPROPRIATIONS.
#
# This script creates and saves crosswalks for:
#   1. Reporting committees
#   2. Appointment-confirmation committees
#
# It also saves the Appropriations committees explicitly listed in the
# reporting field, but that subset is NOT evidence of a separate
# appropriations-approval relationship.
#
# Required files:
#   data/ACUS.csv
#   data/committee-crosswalk-unitedstates.csv
#   data/committee-crosswalk-stewart.csv
#
# The two committee crosswalk files come from the preceding scripts.
#
# Appointment-confirmation names lacking a chamber prefix are interpreted
# as Senate committee names. This is an explicit assumption.
#
# Parenthetical appointment/referral notes are retained separately.
# Commas are NOT treated as delimiters because committee names contain commas.
#
# Requires dplyr >= 1.1.1.
###############################################################################

library(tidyverse)
library(here)

###############################################################################
# 1. Helpers
###############################################################################

require_columns <- function(x, columns, label) {
  missing <- setdiff(columns, names(x))

  if (length(missing)) {
    stop(
      label, " is missing: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
}

clean_text <- function(x) {
  x <- str_squish(as.character(x))
  x[x %in% c("", "NA")] <- NA_character_
  x
}

# Reconcile punctuation without discarding substantive committee wording.
committee_key <- function(x) {
  x |>
    clean_text() |>
    str_to_upper() |>
    str_replace_all("[\u2018\u2019']", "") |>
    str_remove(
      "^(HOUSE|SENATE) (PERMANENT SELECT COMMITTEE|SELECT COMMITTEE|SPECIAL COMMITTEE|COMMITTEE) ON (THE )?"
    ) |>
    str_remove("^JOINT COMMITTEE ON (THE )?") |>
    str_replace("^JOINT ECONOMIC COMMITTEE$", "ECONOMIC") |>
    str_remove(
      "\\s*\\((JOINT, SELECT|JOINT COMMITTEE|JOINT|SELECT COMMITTEE|SELECT|SPECIAL COMMITTEE)\\)$"
    ) |>
    str_replace_all(",", " ") |>
    str_squish() |>
    na_if("")
}

###############################################################################
# 2. Read raw ACUS data and canonical crosswalks
###############################################################################

d <- read_csv(
  here("data", "ACUS.csv"),
  show_col_types = FALSE
) |>
  mutate(acus_record_id = row_number(),
         `Reporting Committees` = # fix typo
           str_replace(`Reporting Committees`, "S. Science, Space", "H. Science, Space") ) |>
  drop_na(Agency)

require_columns(
  d,
  c(
    "Agency", "Committeesconfirmingapps",
    "Reporting Committees", "acus_record_id"
  ),
  "ACUS data"
)

us_crosswalk <- read_csv(
  here("data", "committee-crosswalk-unitedstates.csv"),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

sw_crosswalk <- read_csv(
  here("data", "committee-crosswalk-stewart.csv"),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

require_columns(
  us_crosswalk,
  c(
    "committee_raw", "committee_scope", "committee_id",
    "committee_canonical", "entity_type"
  ),
  "United States crosswalk"
)

require_columns(
  sw_crosswalk,
  c(
    "committee_raw_sw", "committee_scope", "committee_id",
    "committee_canonical", "entity_type"
  ),
  "Stewart crosswalk"
)

###############################################################################
# 3. Build canonical metadata
###############################################################################

committee_metadata <- bind_rows(
  us_crosswalk |>
    select(committee_id, committee_canonical, entity_type),
  sw_crosswalk |>
    select(committee_id, committee_canonical, entity_type)
) |>
  filter(!is.na(committee_id)) |>
  distinct()

metadata_conflicts <- committee_metadata |>
  count(committee_id, name = "n") |>
  filter(n > 1)

if (nrow(metadata_conflicts)) {
  print(metadata_conflicts)
  stop("Canonical metadata disagree across the saved crosswalks.")
}

###############################################################################
# 4. Build a shared name dictionary from detailed and canonical names
#
# Historical equivalences are inherited from the saved Stewart crosswalk.
# Dictionary keys include chamber/scope, preventing House–Senate collisions.
###############################################################################

committee_dictionary <- bind_rows(
  us_crosswalk |>
    filter(
      !is.na(committee_id),
      entity_type == "committee"
    ) |>
    transmute(
      chamber = committee_scope,
      committee_id,
      name = committee_raw
    ),

  sw_crosswalk |>
    filter(
      !is.na(committee_id),
      entity_type == "committee"
    ) |>
    transmute(
      chamber = committee_scope,
      committee_id,
      name = committee_raw_sw
    ),

  us_crosswalk |>
    filter(
      !is.na(committee_id),
      entity_type == "committee"
    ) |>
    transmute(
      chamber = committee_scope,
      committee_id,
      name = committee_canonical
    ),

  sw_crosswalk |>
    filter(
      !is.na(committee_id),
      entity_type == "committee"
    ) |>
    transmute(
      chamber = committee_scope,
      committee_id,
      name = committee_canonical
    )
) |>
  mutate(committee_name_key = committee_key(name)) |>
  filter(!is.na(committee_name_key)) |>
  distinct(chamber, committee_name_key, committee_id)

###############################################################################
# 5. Explicit ACUS spelling variants and abbreviated names
#
# S. SCIENCE, SPACE, AND TECHNOLOGY remains unresolved.
# Do not silently map that name to House Science or Senate Commerce.
###############################################################################

acus_aliases <- tribble(
  ~chamber, ~name, ~committee_id,

  "Senate", "FOREIGN RELATION",              "S_FOREIGN_RELATIONS",
  "Senate", "BANKING, HOUSING, URBAN AFFAIRS", "S_BANKING",

  "House",  "EDUCATION AND WORKFORCE",       "H_EDUCATION",
  "House",  "ADMINISTRATION",                "H_HOUSE_ADMINISTRATION",
  "House",  "TRANSPORTATION",                "H_TRANSPORTATION"
) |>
  mutate(committee_name_key = committee_key(name)) |>
  select(chamber, committee_name_key, committee_id)

unknown_alias_ids <- acus_aliases |>
  anti_join(
    committee_metadata |> distinct(committee_id),
    by = "committee_id"
  )

if (nrow(unknown_alias_ids)) {
  print(unknown_alias_ids)
  stop("Some ACUS aliases reference unknown committee IDs.")
}

committee_dictionary <- bind_rows(
  committee_dictionary,
  acus_aliases
) |>
  distinct()

###############################################################################
# 6. Put the two ACUS fields in long format
#
# Each raw record contributes one reporting field and one confirmation field.
# Keep agency record IDs: Agency names alone need not be unique.
###############################################################################

acus_fields <- d |>
  select(
    acus_record_id,
    Agency,
    reporting = `Reporting Committees`,
    confirmation = Committeesconfirmingapps
  ) |>
  pivot_longer(
    cols = c(reporting, confirmation),
    names_to = "relationship_type",
    values_to = "source_field"
  ) |>
  mutate(source_field = clean_text(source_field) |>
           # fix typo
           str_replace("S. Science, Space", "H. Science, Space")
         )

###############################################################################
# 7. Split committee lists
#
# First split on semicolons or pipes.
#
# Then split at H. or S. prefixes to handle missing delimiters, such as:
#   H. Foreign Affairs H. Appropriations
#
# This also handles:
#   S. Commerce, Science, and Transportation, S. Appropriations,
#   H. Science, Space, and Technology
#
# Prefix recognition requires whitespace before H./S. and whitespace after
# the period. Commas inside committee names are preserved.
###############################################################################

acus_committee_tokens <- acus_fields |>
  mutate(
    token = str_split(source_field, "[;|]")
  ) |>
  unnest_longer(token) |>
  mutate(
    token = str_split(
      str_squish(token),
      regex("(?<!\\S)(?=[HS]\\.\\s)", ignore_case = TRUE)
    )
  ) |>
  unnest_longer(token) |>
  mutate(
    committee_token = token |>
      str_squish() |>
      str_remove("[,;|\\s]+$") |>
      clean_text()
  ) |>
  # Drop empty split artifacts, while retaining missing original fields.
  filter(
    is.na(source_field) |
      !is.na(committee_token)
  ) |>
  select(-token)

###############################################################################
# 8. Extract appointment/referral notes and committee names
#
# Split at the FIRST opening parenthesis.
# This also handles malformed notes with an unmatched opening parenthesis,
# such as the Interior and OMB examples.
#
# Notes remain attached to the original token. We do not treat committee
# names mentioned inside a referral note as additional committee entries.
###############################################################################

acus_committee_tokens <- acus_committee_tokens |>
  mutate(
    committee_note = str_extract(
      committee_token,
      "\\(.*$"
    ),

    committee_name = committee_token |>
      str_remove("\\(.*$") |>
      clean_text(),

    explicit_chamber = case_when(
      str_detect(
        committee_name,
        regex("^H\\.\\s*", ignore_case = TRUE)
      ) ~ "House",

      str_detect(
        committee_name,
        regex("^S\\.\\s*", ignore_case = TRUE)
      ) ~ "Senate",

      TRUE ~ NA_character_
    ),

    chamber = case_when(
      !is.na(explicit_chamber) ~ explicit_chamber,

      relationship_type == "confirmation" &
        !is.na(committee_name) ~ "Senate",

      TRUE ~ NA_character_
    ),

    chamber_assumed = (
      relationship_type == "confirmation" &
        is.na(explicit_chamber) &
        !is.na(committee_name)
    ),

    committee_name = committee_name |>
      str_remove(
        regex("^[HS]\\.\\s*", ignore_case = TRUE)
      ) |>
      clean_text(),

    committee_name_key = committee_key(committee_name)
  )

###############################################################################
# 9. Check ambiguity only for dictionary names actually used in ACUS
###############################################################################

relevant_dictionary <- committee_dictionary |>
  semi_join(
    acus_committee_tokens |>
      distinct(chamber, committee_name_key),
    by = c("chamber", "committee_name_key")
  )

dictionary_conflicts <- relevant_dictionary |>
  count(chamber, committee_name_key, name = "n") |>
  filter(n > 1)

if (nrow(dictionary_conflicts)) {
  print(dictionary_conflicts)
  stop("Some ACUS committee names map to multiple IDs within a chamber.")
}

###############################################################################
# 10. Map the tokens and attach canonical names
###############################################################################

acus_committees_long <- acus_committee_tokens |>
  left_join(
    relevant_dictionary,
    by = c("chamber", "committee_name_key"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  left_join(
    committee_metadata,
    by = "committee_id",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    mapping_status = case_when(
      is.na(source_field) ~ "missing_source_field",
      is.na(committee_name_key) ~ "missing_committee_name",
      is.na(chamber) ~ "missing_chamber",
      is.na(committee_id) ~ "unmatched_name",
      TRUE ~ "mapped"
    ),

    mapping_note = case_when(
      chamber == "Senate" &
        committee_name_key == "SCIENCE SPACE AND TECHNOLOGY" ~
        "Chamber/name inconsistency; inspect the original ACUS record",

      chamber == "House" &
        committee_name_key == "ADMINISTRATION" ~
        "Interpreted as House Administration",

      chamber_assumed ~
        "Senate chamber assumed for appointment-confirmation committee",

      TRUE ~ NA_character_
    )
  ) |>
  distinct() |>
  arrange(acus_record_id, relationship_type, chamber, committee_id)

###############################################################################
# 11. Save separate NAME crosswalks for reporting and confirmation committees
#
# These contain one row per observed committee label and its mapping.
# Parenthetical notes are in the detailed long table, not name lookup keys.
###############################################################################

crosswalk_columns <- c(
  "committee_name",
  "committee_name_key",
  "chamber",
  "chamber_assumed",
  "committee_id",
  "committee_canonical",
  "mapping_status",
  "mapping_note"
)

acus_reporting_crosswalk <- acus_committees_long |>
  filter(
    relationship_type == "reporting",
    !is.na(source_field)
  ) |>
  select(all_of(crosswalk_columns)) |>
  distinct() |>
  arrange(chamber, committee_name)

acus_confirmation_crosswalk <- acus_committees_long |>
  filter(
    relationship_type == "confirmation",
    !is.na(source_field)
  ) |>
  select(all_of(crosswalk_columns)) |>
  distinct() |>
  arrange(chamber, committee_name)

write_csv(
  acus_reporting_crosswalk,
  here("data", "committee-crosswalk-acus-reporting.csv")
)

write_csv(
  acus_confirmation_crosswalk,
  here("data", "committee-crosswalk-acus-confirmation.csv")
)

###############################################################################
# 12. Save original-field-to-committee lookups
#
# These are useful for joining the original ACUS fields to committee IDs.
# A multi-committee source string intentionally maps to multiple rows.
# Do not join reporting and confirmation lookups simultaneously to a wide
# agency table unless you intend a reporting × confirmation Cartesian product.
###############################################################################

acus_reporting_lookup <- acus_committees_long |>
  filter(relationship_type == "reporting") |>
  select(
    source_field,
    committee_token,
    committee_note,
    all_of(crosswalk_columns)
  ) |>
  distinct()

acus_confirmation_lookup <- acus_committees_long |>
  filter(relationship_type == "confirmation") |>
  select(
    source_field,
    committee_token,
    committee_note,
    all_of(crosswalk_columns)
  ) |>
  distinct()

write_csv(
  acus_reporting_lookup,
  here("data", "acus-reporting-committee-lookup.csv")
)

write_csv(
  acus_confirmation_lookup,
  here("data", "acus-confirmation-committee-lookup.csv")
)

###############################################################################
# 13. Save mapped agency–committee relationships
#
# The detailed table preserves appointment/referral notes.
# The deduplicated links represent agency relationships, not individual
# appointment positions or historical Congress-specific relationships.
###############################################################################

acus_reporting_long <- acus_committees_long |>
  filter(relationship_type == "reporting")

acus_confirmation_long <- acus_committees_long |>
  filter(relationship_type == "confirmation")

acus_agency_committee_links <- acus_committees_long |>
  filter(mapping_status == "mapped") |>
  distinct(
    acus_record_id,
    Agency,
    relationship_type,
    chamber,
    committee_id,
    committee_canonical
  )

write_csv(
  acus_reporting_long,
  here("data", "acus-reporting-committees-long.csv")
)

write_csv(
  acus_confirmation_long,
  here("data", "acus-confirmation-committees-long.csv")
)

write_csv(
  acus_agency_committee_links,
  here("data", "acus-agency-committee-links.csv")
)

###############################################################################
# 14. Optional subset: Appropriations committees in the reporting field
#
# This is NOT a separate crosswalk for appropriations approvals.
# It records only Appropriations committees explicitly listed as reporting
# committees in the supplied ACUS column.
###############################################################################

acus_reporting_appropriations <- acus_agency_committee_links |>
  filter(
    relationship_type == "reporting",
    committee_id %in% c("H_APPROPRIATIONS", "S_APPROPRIATIONS")
  )

write_csv(
  acus_reporting_appropriations,
  here("data", "acus-reporting-appropriations-committees.csv")
)

###############################################################################
# 15. Audit unresolved names and field-level completeness
#
# A field is fully mapped only if EVERY committee token maps.
# Missing source fields are distinguished from unmatched names.
###############################################################################

acus_unmatched <- acus_committees_long |>
  filter(
    mapping_status != "mapped",
    mapping_status != "missing_source_field"
  )

acus_missing_fields <- acus_fields |>
  filter(is.na(source_field))

acus_mapping_audit <- acus_committees_long |>
  group_by(
    acus_record_id,
    Agency,
    relationship_type,
    source_field
  ) |>
  summarise(
    n_tokens = sum(!is.na(committee_token)),
    n_mapped_tokens = sum(mapping_status == "mapped"),

    all_committees_mapped = if (all(is.na(source_field))) {
      NA
    } else {
      all(mapping_status == "mapped")
    },

    unresolved_tokens = {
      x <- committee_token[mapping_status != "mapped"]
      x <- unique(x[!is.na(x)])

      if (length(x)) {
        paste(x, collapse = "; ")
      } else {
        NA_character_
      }
    },

    .groups = "drop"
  )

write_csv(
  acus_unmatched,
  here("data", "committee-crosswalk-unmatched-acus.csv")
)

write_csv(
  acus_missing_fields,
  here("data", "acus-missing-committee-fields.csv")
)

write_csv(
  acus_mapping_audit,
  here("data", "acus-committee-mapping-audit.csv")
)

acus_mapping_audit |> filter(all_committees_mapped == F)

acus_mapping_audit |>
  count(relationship_type, all_committees_mapped) |>
  print()

acus_unmatched |>
  distinct(
    relationship_type,
    committee_token,
    chamber,
    mapping_status,
    mapping_note
  ) |>
  print(n = Inf)

###############################################################################
# 16. Save R objects
###############################################################################

save(
  acus_reporting_crosswalk,
  acus_confirmation_crosswalk,
  acus_reporting_lookup,
  acus_confirmation_lookup,
  file = here("data", "acus-committee-crosswalks.rda")
)

save(
  d,
  acus_committees_long,
  acus_reporting_long,
  acus_confirmation_long,
  acus_agency_committee_links,
  acus_reporting_appropriations,
  acus_unmatched,
  acus_mapping_audit,
  file = here("data", "acus-committee-relationships.rda")
)

###############################################################################
# For subsequent membership matching:
#
#   Use committee_id and chamber.
#   Supply an appropriate Congress/time rule separately.
#
# The ACUS file does not acquire a Congress merely because its committee
# names have been harmonized. Historical applicability must be established
# before matching these agency relationships to member–Congress records.
###############################################################################
