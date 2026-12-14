
###############################################################################
# Merge Stewart–Woon and @UnitedStates committee memberships in LONG format.
#
# Required files:
#   data/committees_membership_103-115.rda
#   data/members_committees.rda
#   data/committee-crosswalk-unitedstates.csv
#   data/committee-crosswalk-stewart.csv
#
# Create the two crosswalk CSV files using the preceding crosswalk scripts.
# This script reads those files rather than relying on workspace objects.
#
# Main output:
#   members_committees: one row per
#     icpsr + congress + chamber + committee_id
#
# This represents membership at ANY POINT during a Congress.
# Source-specific positions are retained as sets attached to each committee.
# Detailed dates and assignment records remain in sw_aligned and us_aligned.
#
# Historical aliases in the crosswalk represent analytical harmonization.
# They do not imply that committee jurisdictions were unchanged over time.
#
# Requires dplyr >= 1.1.1.
# This script has not been executed against  local files.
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

load_object <- function(path, object_name) {
  env <- new.env(parent = baseenv())
  load(path, envir = env)

  if (!exists(object_name, envir = env, inherits = FALSE)) {
    stop("Object ", object_name, " was not found in ", path)
  }

  get(object_name, envir = env, inherits = FALSE) |>
    as_tibble()
}

clean_text <- function(x) {
  x <- str_squish(as.character(x))
  x[x %in% c("", "NA")] <- NA_character_
  x
}

normalize_chamber <- function(x) {
  x <- str_to_lower(clean_text(x))

  case_when(
    x %in% c("house", "h", "rep", "representative") ~ "House",
    x %in% c("senate", "s", "sen", "senator") ~ "Senate",
    x == "joint" ~ "Joint",
    TRUE ~ NA_character_
  )
}

committee_match_key <- function(x) {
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

# Positions are kept as exact tokens; "Other" is not removed as a substring.
normalize_tokens <- function(x, exclude = character()) {
  tokens <- x |>
    as.character() |>
    str_split("[;|]") |>
    unlist(use.names = FALSE) |>
    str_squish()

  tokens <- tokens[
    !is.na(tokens) &
      !tokens %in% c("", "NA", exclude)
  ]

  if (!length(tokens)) return(NA_character_)

  paste(sort(unique(tokens)), collapse = ";")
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
# 2. Load source data and saved crosswalks
###############################################################################

committees <- load_object(
  here("data", "committees_membership_103-115.rda"),
  "committees"
)

members_committees_us <- load_object(
  here("data", "members_committees.rda"),
  "members_committees"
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
  committees,
  c("icpsr", "congress", "chamber", "committee", "committeename"),
  "Stewart data"
)

require_columns(
  members_committees_us,
  c("icpsr", "congress", "bioguide", "chamber", "committee"),
  "United States long-format data"
)

require_columns(
  us_crosswalk,
  c(
    "committee_raw", "committee_scope", "committee_id",
    "committee_canonical", "committee_family", "entity_type"
  ),
  "United States crosswalk"
)

require_columns(
  sw_crosswalk,
  c(
    "committee_scope", "committee_raw_sw", "committee_id",
    "committee_canonical", "committee_family",
    "entity_type", "mapping_method"
  ),
  "Stewart crosswalk"
)

# Optional role columns.
if (!"position" %in% names(committees)) {
  committees$position <- NA_character_
}

if (!"position" %in% names(members_committees_us)) {
  if ("title" %in% names(members_committees_us)) {
    members_committees_us$position <- members_committees_us$title
  } else {
    members_committees_us$position <- NA_character_
  }
}

committees <- committees |>
  mutate(
    icpsr = as.double(icpsr),
    congress = as.integer(congress),
    chamber = normalize_chamber(chamber)
  )

members_committees_us <- members_committees_us |>
  mutate(
    icpsr = as.double(icpsr),
    congress = as.integer(congress),
    bioguide = clean_text(bioguide),
    chamber = normalize_chamber(chamber)
  )

###############################################################################
# 3. Remove known incorrect United States identity pairs BEFORE merging.
#
# This preserves Stewart memberships that might otherwise be attached to,
# and deleted with, an incorrect United States identity.
# Removed records are saved for review.
###############################################################################

bad_pairs <- tribble(
  ~icpsr, ~bioguide,
  22529,  "K000402",
  22341,  "L000602",
  41110,  "L000597",
  21526,  "M001221",
  29373,  "M001226",
  1110,   "L000597",
  92336,  "K000401"
)

us_bad_identity_records <- members_committees_us |>
  semi_join(
    bad_pairs,
    by = c("icpsr", "bioguide"),
    na_matches = "never"
  )

members_committees_us <- members_committees_us |>
  anti_join(
    bad_pairs,
    by = c("icpsr", "bioguide"),
    na_matches = "never"
  )

save(
  us_bad_identity_records,
  file = here("data", "committee-memberships-bad-identities.rda")
)

###############################################################################
# 4. Preserve unresolved member IDs.
#
# Identifier completion belongs in the source-building script.
# Do not rerun name matching on every assignment here: that can duplicate
# records or introduce ambiguous identity matches.
###############################################################################

sw_unresolved <- committees |>
  filter(is.na(icpsr))

sw_unresolved$name |> unique()

us_unresolved <- members_committees_us |>
  filter(is.na(icpsr))

us_unresolved$name |> unique()

save(
  sw_unresolved,
  us_unresolved,
  file = here("data", "committee-memberships-unresolved-members.rda")
)

write_csv(
  us_unresolved |>
    select(any_of(c(
      "congress", "bioguide", "name", "full_name", "wikipedia_id"
    ))) |>
    distinct(),
  here("data", "unitedstates-legislators-missing-icpsr.csv")
)

###############################################################################
# 5. Build validated crosswalk lookups.
#
# Match original names, allowing only case/whitespace differences.
# Historical equivalences are already encoded in the reviewed crosswalk.
###############################################################################

sw_lookup <- sw_crosswalk |>
  filter(!is.na(committee_id)) |>
  transmute(
    committee_scope,
    source_name_key = str_to_upper(clean_text(committee_raw_sw)),
    committee_id,
    mapping_method
  ) |>
  distinct()

us_lookup <- us_crosswalk |>
  transmute(
    source_name_key = str_to_upper(clean_text(committee_raw)),
    committee_scope,
    committee_id,
    entity_type
  ) |>
  distinct()

assert_unique(
  sw_lookup,
  c("committee_scope", "source_name_key"),
  "Stewart crosswalk"
)

assert_unique(
  us_lookup,
  "source_name_key",
  "United States crosswalk"
)

# Metadata must be consistent across both crosswalks.
committee_metadata <- bind_rows(
  us_crosswalk |>
    select(
      committee_id, committee_canonical, committee_family, entity_type
    ),
  sw_crosswalk |>
    filter(!is.na(committee_id)) |>
    select(
      committee_id, committee_canonical, committee_family, entity_type
    )
) |>
  distinct()

assert_unique(
  committee_metadata,
  "committee_id",
  "Canonical committee metadata"
)

###############################################################################
# 6. Align Stewart assignments.
#
# Leadership labels and "NO COMMITTEE" are retained separately.
###############################################################################

noncommittee_labels <- c(
  "SPEAKER", "MAJORITY LEADER", "MAJORITY WHIP",
  "MINORITY LEADER", "MINORITY WHIP",
  "ASSISTANT MINORITY LEADER", "NO COMMITTEE"
)

alignment_columns <- c(
  "committee_scope", "committee_id", "committee_canonical",
  "committee_family", "entity_type", "mapping_method",
  "source_name_key", "noncommittee_record"
)

sw_prepared <- committees |>
  select(-any_of(alignment_columns)) |>
  mutate(
    source_name_key = str_to_upper(clean_text(committeename)),
    committee_scope = case_when(
      str_detect(source_name_key, "\\([^)]*JOINT") ~ "Joint",
      TRUE ~ chamber
    ),
    noncommittee_record = source_name_key %in% noncommittee_labels
  )

sw_noncommittee <- sw_prepared |>
  filter(noncommittee_record)

sw_aligned <- sw_prepared |>
  filter(!noncommittee_record) |>
  left_join(
    sw_lookup,
    by = c("committee_scope", "source_name_key"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  left_join(
    committee_metadata,
    by = "committee_id",
    relationship = "many-to-one",
    na_matches = "never"
  )

stopifnot(
  nrow(sw_aligned) + nrow(sw_noncommittee) == nrow(committees)
)

###############################################################################
# 7. Align United States assignments.
#
# Keep all entity types in the detailed aligned table.
# The main committee comparison excludes subcommittees, caucuses,
# commissions, and task forces.
###############################################################################

us_aligned <- members_committees_us |>
  select(-any_of(alignment_columns)) |>
  mutate(
    source_name_key = str_to_upper(clean_text(committee))
  ) |>
  left_join(
    us_lookup |>
      select(-entity_type),
    by = "source_name_key",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  left_join(
    committee_metadata,
    by = "committee_id",
    relationship = "many-to-one",
    na_matches = "never"
  )

stopifnot(nrow(us_aligned) == nrow(members_committees_us))

###############################################################################
# 8. Report and quarantine assignments unsuitable for the keyed merge.
#
# Missing committee IDs are never grouped together.
# Missing member chambers are not inferred from "Joint" committee scope.
###############################################################################

sw_unmatched <- sw_aligned |>
  filter(is.na(committee_id)) |>
  count(congress, chamber, committeename, committee, sort = TRUE)

us_unmatched <- us_aligned |>
  filter(is.na(committee_id)) |>
  count(congress, chamber, committee, sort = TRUE)

write_csv(
  sw_unmatched,
  here("data", "committee-crosswalk-unmatched-stewart.csv")
)

write_csv(
  us_unmatched,
  here("data", "committee-crosswalk-unmatched-unitedstates.csv")
)

sw_quarantined <- sw_aligned |>
  filter(
    is.na(icpsr) |
      is.na(congress) |
      !chamber %in% c("House", "Senate") |
      is.na(committee_id)
  )

us_quarantined <- us_aligned |>
  filter(
    is.na(icpsr) |
      is.na(congress) |
      !chamber %in% c("House", "Senate") |
      is.na(committee_id)
  )

us_other_entities <- us_aligned |>
  filter(!is.na(entity_type), entity_type != "committee")

save(
  sw_aligned,
  us_aligned,
  sw_noncommittee,
  sw_quarantined,
  us_quarantined,
  us_other_entities,
  file = here("data", "committee-memberships-aligned-detail.rda")
)

###############################################################################
# 9. Check United States member identity conflicts at the Congress level.
#
# Do not silently concatenate conflicting Bioguide IDs.
###############################################################################

us_identity_conflicts <- us_aligned |>
  filter(!is.na(icpsr), !is.na(congress), !is.na(bioguide)) |>
  distinct(icpsr, congress, bioguide) |>
  count(icpsr, congress, name = "n_bioguide") |>
  filter(n_bioguide > 1)

if (nrow(us_identity_conflicts)) {
  write_csv(
    us_aligned |>
      semi_join(
        us_identity_conflicts,
        by = c("icpsr", "congress")
      ),
    here("data", "committee-member-identity-conflicts.csv")
  )

  stop("Multiple Bioguide IDs share an ICPSR–Congress key; review the report.")
}

###############################################################################
# 10. Collapse repeated assignments within EACH committee membership.
#
# Dates and snapshots are intentionally collapsed only in this summary.
# Roles remain attached to their committee, not pooled across committees.
###############################################################################

membership_keys <- c("icpsr", "congress", "chamber", "committee_id")

sw_memberships <- sw_aligned |>
  filter(
    !is.na(icpsr),
    !is.na(congress),
    chamber %in% c("House", "Senate"),
    !is.na(committee_id),
    entity_type == "committee"
  ) |>
  group_by(across(all_of(membership_keys))) |>
  summarise(
    positions_sw = normalize_tokens(position, exclude = "Other"),
    committee_names_sw = normalize_tokens(committeename),
    n_records_sw = n(),
    in_stewart = TRUE,
    .groups = "drop"
  )

us_memberships <- us_aligned |>
  filter(
    !is.na(icpsr),
    !is.na(congress),
    chamber %in% c("House", "Senate"),
    !is.na(committee_id),
    entity_type == "committee"
  ) |>
  group_by(across(all_of(membership_keys))) |>
  summarise(
    bioguide = normalize_tokens(bioguide),
    positions_unitedstates = normalize_tokens(position, exclude = "Other"),
    committee_names_unitedstates = normalize_tokens(committee),
    n_records_unitedstates = n(),
    in_unitedstates = TRUE,
    corrected_unitedstates = FALSE,
    .groups = "drop"
  )

###############################################################################
# 11. Optional committee corrections.
#
# The legacy correction file contains a semicolon-separated committee list
# for each member–Congress. Here that list is treated as an authoritative
# REPLACEMENT for United States memberships in the specified chamber.
#
# Corrections may create memberships but do not invent committee-specific roles.
#
# If the correction file has no chamber column, infer chamber ONLY when the
# sources identify exactly one chamber for that member–Congress.
# Ambiguous or unknown chambers cause an error.
#
# If this is not the intended correction semantics, set this flag to FALSE.
###############################################################################

apply_corrections <- TRUE
correction_path <- here("data", "committee_corrections_116th.csv")

if (apply_corrections) {
  if (!file.exists(correction_path)) {
    stop("Correction file is missing. Set apply_corrections <- FALSE to skip.")
  }

  corrections <- read_csv(
    correction_path,
    show_col_types = FALSE
  )

  require_columns(
    corrections,
    c("icpsr", "congress", "committees"),
    "Committee corrections"
  )

  if (!"chamber" %in% names(corrections)) {
    corrections$chamber <- NA_character_
  }

  corrections <- corrections |>
    transmute(
      icpsr = as.double(icpsr),
      congress = as.integer(congress),
      chamber = normalize_chamber(chamber),
      correction_list = clean_text(committees)
    ) |>
    distinct()

  if (anyNA(corrections$icpsr) || anyNA(corrections$congress)) {
    stop("Corrections must have nonmissing ICPSR and Congress.")
  }

  member_chambers <- bind_rows(
    sw_aligned |> select(icpsr, congress, chamber),
    us_aligned |> select(icpsr, congress, chamber)
  ) |>
    filter(
      !is.na(icpsr), !is.na(congress),
      chamber %in% c("House", "Senate")
    ) |>
    distinct() |>
    group_by(icpsr, congress) |>
    summarise(
      inferred_chamber = if (n() == 1) first(chamber) else NA_character_,
      .groups = "drop"
    )

  corrections <- corrections |>
    left_join(
      member_chambers,
      by = c("icpsr", "congress"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(chamber = coalesce(chamber, inferred_chamber)) |>
    select(-inferred_chamber)

  if (any(!corrections$chamber %in% c("House", "Senate"))) {
    print(corrections |> filter(!chamber %in% c("House", "Senate")))
    stop("Specify a valid chamber for the unresolved correction rows.")
  }

  assert_unique(
    corrections,
    c("icpsr", "congress", "chamber"),
    "Correction lists"
  )

  # Blank lists are ambiguous: require an explicit NO COMMITTEE marker
  # to intentionally replace the existing memberships with an empty set.
  if (anyNA(corrections$correction_list)) {
    stop("Blank correction lists are not allowed; use NO COMMITTEE explicitly.")
  }

  # Build a correction-name dictionary from detailed names, canonical labels,
  # and Stewart's shortened labels.
  correction_dictionary <- bind_rows(
    us_crosswalk |>
      filter(entity_type == "committee") |>
      transmute(
        committee_scope,
        committee_id,
        labels = map2(
          committee_raw, committee_canonical,
          function(raw, canonical) unique(c(raw, canonical))
        )
      ) |>
      unnest_longer(labels) |>
      rename(label = labels),

    sw_crosswalk |>
      filter(!is.na(committee_id), entity_type == "committee") |>
      transmute(
        committee_scope,
        committee_id,
        labels = map2(
          committee_raw_sw, committee_canonical,
          function(raw, canonical) unique(c(raw, canonical))
        )
      ) |>
      unnest_longer(labels) |>
      rename(label = labels),

    sw_aligned |>
      filter(!is.na(committee_id), entity_type == "committee") |>
      transmute(
        committee_scope,
        committee_id,
        label = committee
      )
  ) |>
    mutate(
      correction_key = committee_match_key(label),
      chambers = map(
        committee_scope,
        function(scope) {
          if (is.na(scope)) return(character())
          if (scope == "Joint") return(c("House", "Senate"))
          if (scope %in% c("House", "Senate")) return(scope)
          character()
        }
      )
    ) |>
    unnest_longer(chambers, values_to = "chamber") |>
    filter(!is.na(correction_key)) |>
    distinct(chamber, correction_key, committee_id)


  # IMPORTANT:
  #  corrections are authoritative replacements of entire committee sets.
  # Therefore, if ANY token in a correction group is unresolved, skip the
  # ENTIRE member–Congress–chamber correction and preserve existing memberships.
  #
  # The string "AGRICULTURETURAL RESOURCES" is ambiguous. Do not automatically
  # interpret it as Agriculture, Natural Resources, or both. Check the source
  # and edit the correction CSV to the intended names separated by "|".
  ###############################################################################

  # Change to TRUE only if the correction file's documentation establishes
  # that "0" explicitly means no committee memberships.
  zero_means_no_committee <- FALSE

  correction_group_keys <- c("icpsr", "congress", "chamber")

  leadership_tokens <- c(
    "SPEAKER",
    "MAJORITY LEADER",
    "MINORITY LEADER",
    "MAJORITY WHIP",
    "MINORITY WHIP",
    "ASSISTANT MINORITY LEADER"
  )

  # Add reviewed spelling/name variants here.
  # Short labels such as TRANSPORTATION, EDUCATION, and Senate ENERGY should
  # already be present in correction_dictionary through Stewart's labels.
  correction_aliases <- tribble(
    ~chamber, ~label, ~committee_id,
    "House", "SCIENCE SPACE TECHNOLOGY", "H_SCIENCE"
  ) |>
    mutate(correction_key = committee_match_key(label)) |>
    select(chamber, correction_key, committee_id)

  # Validate alias targets against the canonical metadata.
  unknown_alias_ids <- correction_aliases |>
    anti_join(
      committee_metadata |> distinct(committee_id),
      by = "committee_id"
    )

  if (nrow(unknown_alias_ids)) {
    print(unknown_alias_ids)
    stop("Some correction aliases reference unknown committee IDs.")
  }

  correction_dictionary <- bind_rows(
    correction_dictionary,
    correction_aliases
  ) |>
    distinct(chamber, correction_key, committee_id)

  ###############################################################################
  # Split BOTH delimiter types, normalize tokens, and classify nonmemberships.
  ###############################################################################

  correction_tokens_all <- corrections |>
    mutate(correction_list_original = correction_list) |>
    separate_longer_delim(
      correction_list,
      delim = stringr::regex("[;|]")
    ) |>
    mutate(
      correction_list = clean_text(correction_list),
      correction_key = committee_match_key(correction_list),

      correction_key = if (zero_means_no_committee) {
        if_else(
          correction_key == "0",
          "NO COMMITTEE",
          correction_key
        )
      } else {
        correction_key
      },

      token_status = case_when(
        is.na(correction_key) ~ "empty_token",
        correction_key == "0" ~ "unknown_zero",
        correction_key %in% leadership_tokens ~ "leadership_not_committee",
        correction_key == "NO COMMITTEE" ~ "explicit_no_committee",
        TRUE ~ "committee_candidate"
      )
    ) |>
    distinct(
      icpsr, congress, chamber,
      correction_key,
      .keep_all = TRUE
    )

  ###############################################################################
  # Check dictionary ambiguity ONLY for committee names used in corrections.
  ###############################################################################

  relevant_dictionary <- correction_dictionary |>
    semi_join(
      correction_tokens_all |>
        filter(token_status == "committee_candidate") |>
        distinct(chamber, correction_key),
      by = c("chamber", "correction_key")
    )

  assert_unique(
    relevant_dictionary,
    c("chamber", "correction_key"),
    "Correction-name dictionary"
  )

  correction_tokens_checked <- correction_tokens_all |>
    left_join(
      relevant_dictionary,
      by = c("chamber", "correction_key"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      token_status = case_when(
        token_status == "committee_candidate" &
          is.na(committee_id) ~ "unmatched_committee_name",
        token_status == "committee_candidate" ~ "matched_committee",
        TRUE ~ token_status
      )
    )

  ###############################################################################
  # An explicit NO COMMITTEE marker cannot be mixed with committee memberships.
  # Unresolved tokens invalidate the whole replacement group.
  #
  # Leadership-only corrections are skipped, not interpreted as empty sets.
  # The same conservative rule applies to leadership mixed with memberships:
  # review the source rather than silently dropping part of the correction.
  ###############################################################################

  correction_group_status <- correction_tokens_checked |>
    group_by(across(all_of(correction_group_keys))) |>
    summarise(
      has_unresolved_token = any(
        !token_status %in% c(
          "matched_committee",
          "explicit_no_committee"
        )
      ),
      conflicting_empty_set =
        any(token_status == "explicit_no_committee") &
        any(token_status == "matched_committee"),
      .groups = "drop"
    ) |>
    mutate(
      apply_correction =
        !has_unresolved_token & !conflicting_empty_set
    )

  skipped_correction_groups <- correction_group_status |>
    filter(!apply_correction)

  corrections_review <- correction_tokens_checked |>
    semi_join(
      skipped_correction_groups,
      by = correction_group_keys
    ) |>
    left_join(
      skipped_correction_groups,
      by = correction_group_keys,
      relationship = "many-to-one"
    )

  write_csv(
    corrections_review,
    here("data", "committee-corrections-review.csv")
  )

  print(
    corrections_review |>
      select(
        icpsr, congress, chamber,
        correction_list_original,
        correction_list,
        token_status,
        conflicting_empty_set
      )
  )

  ###############################################################################
  # Restrict the authoritative replacement scope to fully resolved groups.
  #
  # This restriction is essential: otherwise the downstream anti_join() could
  # remove existing memberships for correction groups we have skipped.
  ###############################################################################

  corrections <- corrections |>
    semi_join(
      correction_group_status |> filter(apply_correction),
      by = correction_group_keys
    )

  # Explicit NO COMMITTEE groups remain in corrections, but contribute no
  # membership rows. The downstream replacement therefore removes their
  # existing memberships only when that empty set was explicitly authorized.
  #
  # Drop committee_id here because the subsequent merge-script code joins
  # relevant_dictionary to obtain committee_id again.
  correction_tokens <- correction_tokens_checked |>
    semi_join(
      corrections |> select(all_of(correction_group_keys)),
      by = correction_group_keys
    ) |>
    filter(token_status == "matched_committee") |>
    select(
      icpsr, congress, chamber,
      correction_list, correction_key
    ) |>
    distinct()

  message(
    "Applying ", nrow(corrections),
    " fully resolved correction groups; preserving existing memberships for ",
    nrow(skipped_correction_groups),
    " groups requiring review."
  )


  # Only test dictionary ambiguity for names actually used in corrections.
  relevant_dictionary <- correction_dictionary |>
    semi_join(
      correction_tokens |> distinct(chamber, correction_key),
      by = c("chamber", "correction_key")
    )

  assert_unique(
    relevant_dictionary,
    c("chamber", "correction_key"),
    "Correction-name dictionary"
  )

  corrected_memberships <- correction_tokens |>
    left_join(
      relevant_dictionary,
      by = c("chamber", "correction_key"),
      relationship = "many-to-one",
      na_matches = "never"
    )

  unmatched_corrections <- corrected_memberships |>
    filter(is.na(committee_id))

  if (nrow(unmatched_corrections)) {
    write_csv(
      unmatched_corrections,
      here("data", "committee-corrections-unmatched.csv")
    )
    stop("Some correction names do not map to committee IDs; review the report.")
  }

  corrected_memberships <- corrected_memberships |>
    group_by(across(all_of(membership_keys))) |>
    summarise(
      committee_names_unitedstates = normalize_tokens(correction_list),
      .groups = "drop"
    )

  # Preserve original role/provenance information only for memberships that
  # remain in the authoritative corrected list.
  correction_payload <- corrected_memberships |>
    left_join(
      us_memberships |>
        select(
          all_of(membership_keys),
          bioguide,
          positions_unitedstates,
          n_records_unitedstates
        ),
      by = membership_keys,
      relationship = "one-to-one",
      na_matches = "never"
    ) |>
    mutate(
      in_unitedstates = TRUE,
      corrected_unitedstates = TRUE
    )

  # Replace only the explicitly corrected member–Congress–chamber groups.
  us_memberships <- us_memberships |>
    anti_join(
      corrections |> select(icpsr, congress, chamber),
      by = c("icpsr", "congress", "chamber"),
      na_matches = "never"
    ) |>
    bind_rows(correction_payload)
}

###############################################################################
# 12. Merge memberships on canonical committee identity.
###############################################################################

assert_unique(sw_memberships, membership_keys, "Stewart memberships")
assert_unique(us_memberships, membership_keys, "United States memberships")

members_committees <- full_join(
  sw_memberships,
  us_memberships,
  by = membership_keys,
  relationship = "one-to-one",
  na_matches = "never"
) |>
  left_join(
    committee_metadata,
    by = "committee_id",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    in_stewart = coalesce(in_stewart, FALSE),
    in_unitedstates = coalesce(in_unitedstates, FALSE),
    corrected_unitedstates = coalesce(corrected_unitedstates, FALSE),
    source_coverage = case_when(
      in_stewart & in_unitedstates ~ "both",
      in_stewart ~ "stewart_only",
      TRUE ~ "unitedstates_only"
    )
  ) |>
  arrange(icpsr, congress, chamber, committee_id)

assert_unique(members_committees, membership_keys, "Combined memberships")

###############################################################################
# 13. Add member-level Bioguide IDs, including Stewart-only memberships.
#
# Use the source's nonmissing ICPSR mapping, not committee presence.
# Do not infer an identifier for correction-only people absent from the source.
###############################################################################

member_identifiers <- members_committees_us |>
  filter(!is.na(icpsr), !is.na(congress), !is.na(bioguide)) |>
  distinct(icpsr, congress, bioguide) |>
  rename(bioguide_lookup = bioguide)

assert_unique(
  member_identifiers,
  c("icpsr", "congress"),
  "Member identifiers"
)

members_committees <- members_committees |>
  left_join(
    member_identifiers,
    by = c("icpsr", "congress"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(bioguide = coalesce(bioguide, bioguide_lookup)) |>
  select(-bioguide_lookup) |>
  relocate(
    icpsr, bioguide, congress, chamber,
    committee_id, committee_canonical, source_coverage
  )

###############################################################################
# 14. Discrepancies within the observed overlap of the two source datasets.
#
# "Observed overlap" means that each source reports at least one committee
# for that member–Congress–chamber. It is not a guarantee of complete coverage.
#
# Separately retain all source-only memberships for a broader coverage audit.
###############################################################################

observed_overlap <- inner_join(
  sw_memberships |> distinct(icpsr, congress, chamber),
  us_memberships |> distinct(icpsr, congress, chamber),
  by = c("icpsr", "congress", "chamber"),
  relationship = "one-to-one",
  na_matches = "never"
)

look <- members_committees |>
  semi_join(
    observed_overlap,
    by = c("icpsr", "congress", "chamber")
  ) |>
  filter(source_coverage != "both") |>
  arrange(icpsr, desc(congress), chamber, committee_id)

look

write_csv(
  look,
  here("data", "discrepancies-between-stewart-and-unitedstates.csv")
)

# write_csv(
#   members_committees |> filter(source_coverage != "both"),
#   here("data", "committee-memberships-source-only.csv")
# )

members_committees |>
  count(congress, source_coverage) |>
  knitr::kable() |>
  write_lines("coverage.md")


###############################################################################
# 15. Fix missing bioguide


bio_lookup <- members |> distinct(icpsr, bioguide_id) |> add_count(bioguide_id, sort = T) |>
  filter(n == 1) |>
  mutate(bio_id = bioguide_id) |>
  select(bio_id, icpsr)


members_committees <- members_committees |>
  left_join(bio_lookup) |>
  mutate(bioguide = coalesce(bioguide, bio_id)) |>
  select(-bio_id)



###############################################################################
# 16. Save outputs.
#
# The existing combined file now contains LONG-format memberships.
# Downstream code expecting one row per member–Congress must be updated
# or use the separately saved summary.
###############################################################################

save(
  members_committees,
  file = here("data", "members_committees_combined.rda")
)

write_csv(
  members_committees,
  here("data", "members_committees_combined.csv")
)
