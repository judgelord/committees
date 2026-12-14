
###############################################################################
# Map congressional committee members to agencies they oversee.
#
# Final grain:
#   icpsr + congress + chamber + department_agency_acronym
#
# Oversight relationships:
#   reporting: agency reports to a committee
#   confirmation: committee considers appointment confirmations
#
# "Approving appointees" below refers to the confirmation committee relationship,
# not to an individual member's vote or to final Senate confirmation.
#
# Required local files, created by the preceding scripts:
#   data/ACUS.csv
#   data/acus-committee-relationships.rda
#     Must contain acus_committees_long.
#   data/members_committees_combined.rda
#     Must contain the LONG-format members_committees table.
#
# Agency IDs come from the Google Sheets master crosswalk supplied below.
#
# IMPORTANT TIME ASSUMPTION:
# ACUS committee relationships are not Congress-specific in these inputs.
# This script applies the ACUS relationships to every Congress represented
# in the membership data. This is an analytical assumption, NOT verification
# that the agency relationship existed in every historical Congress.
#
# Committee membership means service at any point during that Congress.
# The script cannot establish simultaneous agency oversight and committee
# service within a Congress without dated relationships.
#
# Source-specific committee positions are preserved separately.
# A missing position is NOT interpreted as ordinary member service.
#
# Requires dplyr >= 1.1.1 and authenticated access to the Google Sheet.
###############################################################################

library(tidyverse)
library(here)
library(googlesheets4)

###############################################################################
# 1. Helpers
###############################################################################

load_object <- function(path, object_name) {
  env <- new.env(parent = baseenv())
  load(path, envir = env)

  if (!exists(object_name, envir = env, inherits = FALSE)) {
    stop("Object ", object_name, " was not found in ", path)
  }

  get(object_name, envir = env, inherits = FALSE) |>
    as_tibble()
}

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

collapse_values <- function(x) {
  x <- clean_text(x)
  x <- sort(unique(x[!is.na(x)]))

  if (!length(x)) return(NA_character_)

  paste(x, collapse = ";")
}

collapse_positions <- function(x) {
  tokens <- x |>
    as.character() |>
    str_split("[;|]") |>
    unlist(use.names = FALSE) |>
    clean_text()

  collapse_values(tokens)
}

assert_unique <- function(x, keys, label) {
  duplicates <- x |>
    group_by(across(all_of(keys))) |>
    summarise(n = n(), .groups = "drop") |>
    filter(n > 1)

  if (nrow(duplicates)) {
    print(duplicates)
    stop(label, " is not unique on: ", paste(keys, collapse = ", "))
  }
}

###############################################################################
# 2. Load raw ACUS data and previously mapped committee relationships
#
# Assign IDs before dropping missing agencies, matching the earlier ACUS script.
###############################################################################

d <- read_csv(
  here("data", "ACUS.csv"),
  show_col_types = FALSE
) |>
  mutate(acus_record_id = row_number(),
         `Reporting Committees` = # fix typo
           str_replace(`Reporting Committees`, "S. Science, Space", "H. Science, Space") ) |>
  drop_na(Agency)

acus_committees_long <- load_object(
  here("data", "acus-committee-relationships.rda"),
  "acus_committees_long"
)

require_columns(
  acus_committees_long,
  c(
    "acus_record_id", "Agency", "relationship_type",
    "source_field", "committee_id", "committee_canonical",
    "chamber", "mapping_status"
  ),
  "Mapped ACUS committee relationships"
)

# Verify that the saved ACUS mapping matches the current raw CSV.
# If the CSV has changed, rerun the ACUS committee-mapping script first.
current_fields <- d |>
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
  mutate(source_field = clean_text(source_field))

saved_fields <- acus_committees_long |>
  distinct(
    acus_record_id, Agency, relationship_type, source_field
  ) |>
  mutate(source_field = clean_text(source_field))

field_keys <- c(
  "acus_record_id", "Agency", "relationship_type", "source_field"
)

if (
  nrow(anti_join(current_fields, saved_fields, by = field_keys)) > 0 ||
  nrow(anti_join(saved_fields, current_fields, by = field_keys)) > 0
) {
  stop(
    "Saved ACUS committee mappings do not match the current ACUS.csv. ",
    "Rerun the ACUS committee-mapping script."
  )
}

###############################################################################
# 3. Read and validate the canonical agency crosswalk
#
# This reads the Google Sheet; it does not modify it.
# Multiple ACUS names may map to the same canonical agency ID.
# One ACUS name must not map to multiple canonical agency IDs.
###############################################################################

master_crosswalk <- read_sheet(
  "1lxKi3EsOREE-YoOjPE6nIxzwfyJJYbao2YUji__UR7c"
)

require_columns(
  master_crosswalk,
  c("ACUS_agency", "agency", "department_agency_acronym"),
  "Master agency crosswalk"
)

master_crosswalk <- master_crosswalk |>
  mutate(
    ACUS_agency = coalesce(
      clean_text(ACUS_agency),
      clean_text(agency)
    ),
    department_agency_acronym =
      clean_text(department_agency_acronym)
  ) |>
  filter(!is.na(department_agency_acronym))

agency_crosswalk <- master_crosswalk |>
  filter(
    !is.na(ACUS_agency),
    ACUS_agency %in% d$Agency
  ) |>
  distinct(ACUS_agency, department_agency_acronym)

assert_unique(
  agency_crosswalk,
  "ACUS_agency",
  "ACUS-to-canonical-agency crosswalk"
)

oversight_committee_data <- d |>
  left_join(
    agency_crosswalk,
    by = c("Agency" = "ACUS_agency"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  relocate(
    Agency,
    department_agency_acronym,
    `Reporting Committees`,
    Committeesconfirmingapps
  )

unmatched_agencies <- oversight_committee_data |>
  filter(is.na(department_agency_acronym)) |>
  distinct(Agency)

write_csv(
  unmatched_agencies,
  here("data", "acus-unmatched-agencies.csv")
)

write_csv(
  agency_crosswalk,
  here("data", "acus-canonical-agency-crosswalk.csv")
)

save(
  oversight_committee_data,
  file = here("data", "oversight_committee_data.rda")
)

###############################################################################
# 4. Create canonical agency–committee relationships
#
# Retain unresolved names for review instead of inventing mappings.
# Fully mapped tokens from partially mapped fields are used, but the partial
# coverage is flagged below.
###############################################################################

agency_relationships_detail <- acus_committees_long |>
  left_join(
    agency_crosswalk,
    by = c("Agency" = "ACUS_agency"),
    relationship = "many-to-one",
    na_matches = "never"
  )

relationship_field_coverage <- agency_relationships_detail |>
  group_by(acus_record_id, relationship_type) |>
  summarise(
    field_fully_mapped = all(mapping_status == "mapped"),
    .groups = "drop"
  )

agency_relationships_detail <- agency_relationships_detail |>
  left_join(
    relationship_field_coverage,
    by = c("acus_record_id", "relationship_type"),
    relationship = "many-to-one"
  )

unresolved_agency_relationships <- agency_relationships_detail |>
  filter(
    is.na(department_agency_acronym) |
      mapping_status != "mapped"
  )

write_csv(
  unresolved_agency_relationships,
  here("data", "acus-unresolved-agency-committee-relationships.csv")
)

agency_committee_links <- agency_relationships_detail |>
  filter(
    !is.na(department_agency_acronym),
    mapping_status == "mapped",
    relationship_type %in% c("reporting", "confirmation"),
    chamber %in% c("House", "Senate")
  ) |>
  group_by(
    department_agency_acronym,
    relationship_type,
    chamber,
    committee_id,
    committee_canonical
  ) |>
  summarise(
    ACUS_agency_names = collapse_values(Agency),
    includes_partially_mapped_field = any(!field_fully_mapped),
    .groups = "drop"
  )

###############################################################################
# 5. Load long-format congressional committee memberships
###############################################################################

members_committees <- load_object(
  here("data", "members_committees_combined.rda"),
  "members_committees"
)

require_columns(
  members_committees,
  c(
    "icpsr", "congress", "chamber", "committee_id",
    "bioguide", "positions_sw", "positions_unitedstates",
    "in_stewart", "in_unitedstates"
  ),
  "Combined committee memberships"
)

membership_keys <- c("icpsr", "congress", "chamber", "committee_id")

assert_unique(
  members_committees,
  membership_keys,
  "Combined committee memberships"
)

invalid_memberships <- members_committees |>
  filter(
    is.na(icpsr) |
      is.na(congress) |
      !chamber %in% c("House", "Senate") |
      is.na(committee_id)
  )

save(
  invalid_memberships,
  file = here("data", "oversight-invalid-memberships.rda")
)

membership_input <- members_committees |>
  filter(
    !is.na(icpsr),
    !is.na(congress),
    chamber %in% c("House", "Senate"),
    !is.na(committee_id)
  ) |>
  select(
    all_of(membership_keys),
    bioguide,
    positions_sw,
    positions_unitedstates,
    in_stewart,
    in_unitedstates
  )

###############################################################################
# 6. Explicit temporal assumption
#
# Set FALSE if you require historically verified agency relationships.
# In that case, first construct a Congress-specific agency_committee_links
# table and join using congress in addition to committee_id and chamber.
###############################################################################

apply_acus_relationships_to_all_observed_congresses <- TRUE

if (!apply_acus_relationships_to_all_observed_congresses) {
  stop(
    "Congress-specific agency–committee relationships are required. ",
    "The current ACUS inputs do not establish historical applicability."
  )
}

###############################################################################
# 7. Match members to agencies through their committee memberships
#
# The many-to-many join is intentional:
#   - a committee has many congressional members;
#   - a committee may oversee many agencies;
#   - an agency may have both reporting and confirmation relationships.
#
# Keep this intermediate table for committee-specific position provenance.
###############################################################################

member_agency_committee_detail <- membership_input |>
  inner_join(
    agency_committee_links,
    by = c("committee_id", "chamber"),
    relationship = "many-to-many",
    na_matches = "never"
  ) |>
  mutate(
    committee_position = map2_chr(
      positions_sw,
      positions_unitedstates,
      function(sw, us) collapse_positions(c(sw, us))
    ),

    # Combined positions are a union, not a resolution of source disagreements.
    committee_position_source_disagreement =
      !is.na(positions_sw) &
      !is.na(positions_unitedstates) &
      map_chr(positions_sw, collapse_positions) !=
      map_chr(positions_unitedstates, collapse_positions),

    agency_relationship_time_assumed = TRUE
  )

###############################################################################
# 8. Collapse to member–Congress–chamber–canonical agency
#
# reporting_committee_position / approving_committee_position:
#   Union of observed position labels across the relevant committees/sources.
#
# Source-specific position sets and committee-specific detail are also retained.
# If all relevant source positions are missing, the resulting position is NA.
#
# has_reporting_relationship / has_approving_relationship distinguish
# an observed relationship with an unknown position from no observed relationship.
###############################################################################

member_agency_oversight <- member_agency_committee_detail |>
  group_by(
    icpsr,
    congress,
    chamber,
    department_agency_acronym
  ) |>
  summarise(
    bioguide = collapse_values(bioguide),
    ACUS_agency_names = collapse_values(ACUS_agency_names),

    has_reporting_relationship =
      any(relationship_type == "reporting"),

    has_approving_relationship =
      any(relationship_type == "confirmation"),

    reporting_committee_position = collapse_positions(
      committee_position[relationship_type == "reporting"]
    ),

    approving_committee_position = collapse_positions(
      committee_position[relationship_type == "confirmation"]
    ),

    reporting_committee_position_sw = collapse_positions(
      positions_sw[relationship_type == "reporting"]
    ),

    reporting_committee_position_unitedstates = collapse_positions(
      positions_unitedstates[relationship_type == "reporting"]
    ),

    approving_committee_position_sw = collapse_positions(
      positions_sw[relationship_type == "confirmation"]
    ),

    approving_committee_position_unitedstates = collapse_positions(
      positions_unitedstates[relationship_type == "confirmation"]
    ),

    reporting_committee_ids = collapse_values(
      committee_id[relationship_type == "reporting"]
    ),

    approving_committee_ids = collapse_values(
      committee_id[relationship_type == "confirmation"]
    ),

    reporting_committee_names = collapse_values(
      committee_canonical[relationship_type == "reporting"]
    ),

    approving_committee_names = collapse_values(
      committee_canonical[relationship_type == "confirmation"]
    ),

    n_reporting_committees = n_distinct(
      committee_id[relationship_type == "reporting"]
    ),

    n_approving_committees = n_distinct(
      committee_id[relationship_type == "confirmation"]
    ),

    any_position_source_disagreement =
      any(committee_position_source_disagreement),

    any_membership_from_stewart = any(in_stewart),
    any_membership_from_unitedstates = any(in_unitedstates),

    includes_partially_mapped_acus_field =
      any(includes_partially_mapped_field),

    agency_relationship_time_assumed =
      any(agency_relationship_time_assumed),

    .groups = "drop"
  ) |>
  arrange(icpsr, congress, chamber, department_agency_acronym)

final_keys <- c(
  "icpsr", "congress", "chamber", "department_agency_acronym"
)

assert_unique(
  member_agency_oversight,
  final_keys,
  "Member–agency oversight output"
)

###############################################################################
# 9. Coverage diagnostics
#
# These outputs identify missing links; they do not establish that a member
# had no oversight responsibility or that an agency had no oversight committee.
###############################################################################

memberships_without_agency_links <- membership_input |>
  anti_join(
    agency_committee_links |> distinct(committee_id, chamber),
    by = c("committee_id", "chamber")
  )

agency_links_without_memberships <- agency_committee_links |>
  anti_join(
    membership_input |> distinct(committee_id, chamber),
    by = c("committee_id", "chamber")
  )

write_csv(
  memberships_without_agency_links,
  here("data", "memberships-without-acus-agency-links.csv")
)

write_csv(
  agency_links_without_memberships,
  here("data", "acus-agency-links-without-memberships.csv")
)

member_agency_oversight |>
  count(
    congress,
    chamber,
    has_reporting_relationship,
    has_approving_relationship
  ) |>
  print()

print(unmatched_agencies)

###############################################################################
# 10. Save final output and detailed provenance
#
# The final table contains only member–agency combinations with at least one
# mapped relationship. It is not a complete member × agency panel with zeros.
###############################################################################

write_csv(
  member_agency_oversight,
  here("data", "member_agency_oversight.csv")
)

save(
  member_agency_oversight,
  file = here("data", "member_agency_oversight.rda")
)

save(
  member_agency_committee_detail,
  agency_committee_links,
  unresolved_agency_relationships,
  memberships_without_agency_links,
  agency_links_without_memberships,
  file = here("data", "member_agency_oversight_detail.rda")
)
