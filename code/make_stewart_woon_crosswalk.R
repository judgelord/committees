###############################################################################
# Align Stewart committee names with the existing United States crosswalk.
#
# Required objects:
#   committees: Stewart assignment-level data, including:
#     icpsr, congress, chamber, committee, committeename
#
# Outputs:
#   sw_aligned: Stewart assignments with canonical committee identifiers
#   sw_noncommittee: leadership and "NO COMMITTEE" records
#   sw_unmatched: names that still need review
#   sw_crosswalk: the resulting Stewart name crosswalk
#
# Historical aliases below are longitudinal harmonization choices.
# They do not imply unchanged committee jurisdictions over time.
###############################################################################

library(tidyverse)
library(here)

here::here("code", "make_us_crosswalk.R") |> source()

committees <- load_object(
  here("data", "committees_membership_103-115.rda"),
  "committees"
)

members_committees_us <- load_object(
  here("data", "members_committees.rda"),
  "members_committees"
)

required_sw <- c(
  "icpsr", "congress", "chamber", "committee", "committeename"
)

required_us <- c(
  "committee_raw", "committee_scope", "committee_id",
  "committee_canonical", "committee_family", "entity_type"
)

stopifnot(
  all(required_sw %in% names(committees)),
  all(required_us %in% names(us_crosswalk))
)

###############################################################################
# 1. Conservative normalization.
#
# Preserve substantive wording: do not remove "AND ...", "AFFAIRS", etc.
# Original names are retained separately.
###############################################################################

committee_match_key <- function(x) {
  x |>
    as.character() |>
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
# 2. Build the United States lookup and verify its normalized keys.
###############################################################################

us_lookup <- us_crosswalk |>
  filter(entity_type == "committee") |>
  transmute(
    committee_scope,
    committee_match = committee_match_key(committee_raw),
    committee_id,
    committee_canonical,
    committee_family,
    entity_type
  ) |>
  distinct()

lookup_conflicts <- us_lookup |>
  count(committee_scope, committee_match, name = "n") |>
  filter(n > 1)

if (nrow(lookup_conflicts) > 0) {
  print(lookup_conflicts)
  stop("Normalized United States committee keys are ambiguous.")
}

###############################################################################
# 3. Prepare Stewart records.
#
# committee_scope identifies the committee's scope.
# chamber remains the member's legislative chamber.
# Joint committees therefore retain members from both chambers.
#
# Remove prior alignment columns so this section can be rerun safely.
###############################################################################

noncommittee_labels <- c(
  "SPEAKER",
  "MAJORITY LEADER",
  "MAJORITY WHIP",
  "MINORITY LEADER",
  "MINORITY WHIP",
  "ASSISTANT MINORITY LEADER",
  "NO COMMITTEE"
)

sw_prepared <- committees |>
  select(
    -any_of(c(
      "committee_raw_sw", "committee_scope", "committee_match",
      "committee_id", "committee_canonical", "committee_family",
      "entity_type", "mapping_method", "noncommittee_record",
      "committee_id_alias", "committee_id_additional"
    ))
  ) |>
  mutate(
    committee_raw_sw = committeename,
    chamber = str_to_title(str_squish(chamber)),
    committee_scope = case_when(
      str_detect(
        str_to_upper(committeename),
        "\\([^)]*JOINT"
      ) ~ "Joint",
      TRUE ~ chamber
    ),
    committee_match = committee_match_key(committeename),
    noncommittee_record =
      str_to_upper(str_squish(committeename)) %in%
      noncommittee_labels
  )

sw_noncommittee <- sw_prepared |>
  filter(noncommittee_record)

sw_exact <- sw_prepared |>
  filter(!noncommittee_record) |>
  left_join(
    us_lookup |>
      select(committee_scope, committee_match, committee_id),
    by = c("committee_scope", "committee_match"),
    relationship = "many-to-one",
    na_matches = "never"
  )

###############################################################################
# 4. Historical aliases.
#
# These map historical names to longitudinal committee identities.
# Review against your research design and source documentation.
#
# In particular:
#   HOUSE OVERSIGHT -> House Administration lineage
#   GOVERNMENT REFORM AND OVERSIGHT -> Oversight lineage
#
# These are not the same committee.
###############################################################################

sw_aliases <- tribble(
  ~committee_scope, ~committee_name, ~committee_id_alias,

  "House", "BANKING, FINANCE, AND URBAN AFFAIRS",
  "H_FINANCIAL_SERVICES",

  "House", "BANKING AND FINANCIAL SERVICES",
  "H_FINANCIAL_SERVICES",

  "House", "NATIONAL SECURITY",
  "H_ARMED_SERVICES",

  "House", "EDUCATION AND LABOR",
  "H_EDUCATION",

  "House", "ECONOMIC AND EDUCATIONAL OPPORTUNITIES",
  "H_EDUCATION",

  "House", "EDUCATION AND THE WORKFORCE",
  "H_EDUCATION",

  "House", "EDUCATION AND THE WORKPLACE",
  "H_EDUCATION",

  "House", "COMMERCE",
  "H_ENERGY_COMMERCE",

  "House", "INTERNATIONAL RELATIONS",
  "H_FOREIGN_AFFAIRS",

  "House", "GOVERNMENT OPERATIONS",
  "H_OVERSIGHT",

  "House", "GOVERNMENT REFORM AND OVERSIGHT",
  "H_OVERSIGHT",

  "House", "GOVERNMENT REFORM",
  "H_OVERSIGHT",

  "House", "HOUSE OVERSIGHT",
  "H_HOUSE_ADMINISTRATION",

  "House", "RESOURCES",
  "H_NATURAL_RESOURCES",

  "House", "PUBLIC WORKS AND TRANSPORTATION",
  "H_TRANSPORTATION",

  "House", "SCIENCE",
  "H_SCIENCE",

  "House", "SCIENCE AND TECHNOLOGY",
  "H_SCIENCE",

  "House", "STANDARDS OF OFFICIAL CONDUCT",
  "H_ETHICS",

  "Senate", "GOVERNMENTAL AFFAIRS",
  "S_GOVERNMENTAL_AFFAIRS",

  "Senate", "LABOR AND HUMAN RESOURCES",
  "S_HEALTH_LABOR",

  "Senate", "SMALL BUSINESS",
  "S_SMALL_BUSINESS"
) |>
  mutate(committee_match = committee_match_key(committee_name)) |>
  select(committee_scope, committee_match, committee_id_alias) |>
  distinct()

stopifnot(
  !anyDuplicated(sw_aliases[c("committee_scope", "committee_match")])
)

###############################################################################
# 5. Separate historical/select entities.
#
# Do not force abolished or select committees into current standing committees.
# The select Homeland Security committee gets its own ID.
# Joint annotations in Stewart identify the joint entries below.
###############################################################################

sw_additional <- tribble(
  ~committee_scope, ~committee_name, ~committee_id_additional,
  ~committee_canonical,

  "House", "DISTRICT OF COLUMBIA",
  "H_DISTRICT_COLUMBIA", "DISTRICT OF COLUMBIA",

  "House", "MERCHANT MARINE AND FISHERIES",
  "H_MERCHANT_MARINE", "MERCHANT MARINE AND FISHERIES",

  "House", "POST OFFICE AND CIVIL SERVICE",
  "H_POST_OFFICE", "POST OFFICE AND CIVIL SERVICE",

  "House", "SELECT COMMITTEE ON HOMELAND SECURITY",
  "H_SELECT_HOMELAND_SECURITY", "SELECT COMMITTEE ON HOMELAND SECURITY",

  "House", "ENERGY INDEPENDENCE AND GLOBAL WARMING (SELECT)",
  "H_SELECT_ENERGY_INDEPENDENCE",
  "ENERGY INDEPENDENCE AND GLOBAL WARMING",

  "House", "INVESTIGATE THE VOTING IRREGULARITIES OF AUGUST 2, 2007 (SELECT)",
  "H_SELECT_VOTING_IRREGULARITIES",
  "VOTING IRREGULARITIES OF AUGUST 2, 2007",

  "House", "EVENTS SURROUNDING THE 2012 TERRORIST ATTACK ON BENGHAZI (SELECT)",
  "H_SELECT_BENGHAZI",
  "EVENTS SURROUNDING THE 2012 TERRORIST ATTACK ON BENGHAZI",

  "Joint", "ORGANIZATION OF CONGRESS (JOINT)",
  "J_ORGANIZATION_CONGRESS", "ORGANIZATION OF CONGRESS",

  "Joint", "DEFICIT REDUCTION (JOINT, SELECT)",
  "J_DEFICIT_REDUCTION", "DEFICIT REDUCTION"
) |>
  mutate(
    committee_match = committee_match_key(committee_name),
    committee_family = committee_id_additional,
    entity_type = "committee"
  )

stopifnot(
  !anyDuplicated(sw_additional[c("committee_scope", "committee_match")])
)

###############################################################################
# 6. Apply aliases and additional mappings.
# Stop if overlapping mapping methods disagree.
###############################################################################

sw_mapped <- sw_exact |>
  left_join(
    sw_aliases,
    by = c("committee_scope", "committee_match"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  left_join(
    sw_additional |>
      select(
        committee_scope, committee_match, committee_id_additional
      ),
    by = c("committee_scope", "committee_match"),
    relationship = "many-to-one",
    na_matches = "never"
  )

mapping_conflicts <- sw_mapped |>
  filter(
    (
      !is.na(committee_id) &
        !is.na(committee_id_alias) &
        committee_id != committee_id_alias
    ) |
      (
        !is.na(committee_id) &
          !is.na(committee_id_additional) &
          committee_id != committee_id_additional
      ) |
      (
        !is.na(committee_id_alias) &
          !is.na(committee_id_additional) &
          committee_id_alias != committee_id_additional
      )
  )

if (nrow(mapping_conflicts) > 0) {
  print(mapping_conflicts)
  stop("Committee mapping methods disagree; review before proceeding.")
}

sw_mapped <- sw_mapped |>
  mutate(
    mapping_method = case_when(
      !is.na(committee_id) ~ "normalized_exact",
      !is.na(committee_id_alias) ~ "historical_alias",
      !is.na(committee_id_additional) ~ "separate_historical_entity",
      TRUE ~ "unmatched"
    ),
    committee_id = coalesce(
      committee_id,
      committee_id_alias,
      committee_id_additional
    )
  ) |>
  select(-committee_id_alias, -committee_id_additional)

###############################################################################
# 7. Attach canonical metadata for every matched ID, including aliases.
###############################################################################

committee_metadata <- bind_rows(
  us_lookup |>
    select(
      committee_id, committee_canonical, committee_family, entity_type
    ),
  sw_additional |>
    transmute(
      committee_id = committee_id_additional,
      committee_canonical,
      committee_family,
      entity_type
    )
) |>
  distinct()

metadata_conflicts <- committee_metadata |>
  count(committee_id, name = "n") |>
  filter(n > 1)

if (nrow(metadata_conflicts) > 0) {
  print(metadata_conflicts)
  stop("Canonical committee metadata are inconsistent.")
}

sw_aligned <- sw_mapped |>
  left_join(
    committee_metadata,
    by = "committee_id",
    relationship = "many-to-one",
    na_matches = "never"
  )

# Matching must not multiply or delete assignment records.
stopifnot(
  nrow(sw_aligned) + nrow(sw_noncommittee) == nrow(committees),
  !any(
    !is.na(sw_aligned$committee_id) &
      is.na(sw_aligned$committee_canonical)
  )
)

###############################################################################
# 8. Save the name crosswalk and unmatched-name report.
#
# Unmatched assignments remain in sw_aligned.
# Never deduplicate unrelated unmatched committees under an NA committee_id.
###############################################################################

sw_crosswalk <- sw_aligned |>
  distinct(
    committee_scope,
    committee_raw_sw,
    committee_match,
    committee_id,
    committee_canonical,
    committee_family,
    entity_type,
    mapping_method
  ) |>
  arrange(committee_scope, committee_raw_sw)

sw_unmatched <- sw_aligned |>
  filter(is.na(committee_id)) |>
  count(
    committee_scope,
    committeename,
    committee,
    sort = TRUE
  )

write_csv(
  sw_crosswalk,
  here("data", "committee-crosswalk-stewart.csv")
)

write_csv(
  sw_unmatched,
  here("data", "committee-crosswalk-unmatched-stewart.csv")
)

print(sw_unmatched)

sw_aligned |>
  count(mapping_method, sort = TRUE) |>
  print()

###############################################################################
# For a member–Congress "served at any point" merge, the intended key is:
#   icpsr, congress, chamber, committee_id
#
# First resolve/report missing IDs and unmatched committee names.
# Then distinct() these keys within each source before a one-to-one full_join().
#
# Retain sw_aligned as the detailed assignment table so positions, dates,
# original names, and historical committee versions are not lost.
#
# This crosswalk cannot recover historical United States names overwritten
# by a join to committees-current.yaml. Preserve thomas_id and Congress,
# and use historical directories if historical naming is important.
###############################################################################

