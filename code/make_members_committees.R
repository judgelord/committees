# This script below keeps **one row per source membership record**, rather than collapsing committees and titles by member. It also:
#
# - Preserves the committee’s original name and ID.
# - Keeps committee-specific positions attached to their memberships.
# - Uses explicit join keys and checks for conflicting identifiers.
# - Retains unmatched committee records for review instead of silently dropping them.
# - Resolves missing ICPSRs at the **member–Congress level**, then joins those results back to the membership records.
# - Avoids aggressive committee-name shortening, which can merge different committees.
#
# **Important limitation:** `committees-current.yaml` is a current committee directory, not a historical crosswalk. Historical IDs absent from that directory cannot safely be assumed to be subcommittees. This script saves unmatched records separately; use historical committee directories to resolve them.


library(tidyverse)
library(here)
library(yaml)

# Requires dplyr >= 1.1.1 for join relationship checks.

###############################################################################
# Helpers
###############################################################################

require_columns <- function(data, columns, label) {
  missing <- setdiff(columns, names(data))

  if (length(missing) > 0) {
    stop(
      label, " is missing required columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
}

# YAML committee records can contain nested subcommittee lists.
# Extract only the scalar fields needed for the parent committee directory.
yaml_scalar <- function(record, field) {
  value <- record[[field]]

  if (is.null(value) || length(value) == 0) {
    return(NA_character_)
  }

  if (length(value) != 1 || is.list(value)) {
    stop("Expected a scalar YAML field: ", field, call. = FALSE)
  }

  as.character(value)
}

clean_text <- function(x) {
  x <- str_squish(as.character(x))
  x[x %in% c("", "NA")] <- NA_character_
  x
}

# Conservative formatting only.
# This is NOT a cross-source committee-name crosswalk.
clean_committee_name <- function(x) {
  x |>
    clean_text() |>
    # str_remove_all(".*ommittee on the |.*ommittee on | and.*|,.*|' Affairs| Affairs| Committee|Joint ") |>
    str_to_upper()
}

###############################################################################
# 1. Load membership data without overwriting objects in the workspace
###############################################################################

membership_env <- new.env()

load(
  here("data", "membership_per_congress.rda"),
  envir = membership_env
)

if (!exists(
  "membership_per_congress",
  envir = membership_env,
  inherits = FALSE
)) {
  stop("The RDA file does not contain membership_per_congress.")
}

membership <- membership_env$membership_per_congress |>
  as_tibble()



require_columns(
  membership,
  c("bioguide", "congress", "thomas_id"),
  "membership_per_congress"
)

# Preserve optional fields with a consistent schema.
if (!"name" %in% names(membership)) {
  membership$name <- NA_character_
}

if (!"title" %in% names(membership)) {
  membership$title <- NA_character_
}

if (!"chamber" %in% names(membership)) {
  membership$chamber <- NA_character_
}

# Namespace source fields before joining to metadata.
# All other original membership fields, including dates if present, are retained.
membership <- membership |>
  rename(
    member_name_source = name,
    position_source = title,
    chamber_source = chamber
  ) |>
  mutate(
    source_record_id = row_number(),
    bioguide = clean_text(bioguide),
    thomas_id = clean_text(thomas_id),
    member_name_source = clean_text(member_name_source),
    position_source = clean_text(position_source),
    chamber_source = clean_text(chamber_source)
  )

# Do not collapse or distinct() membership records here:
# repeated assignments can represent different snapshots or service periods.

###############################################################################
# 2. Read the parent committee directory
###############################################################################

committee_yaml <- read_yaml(
  here("data", "committees-current.yaml")
)

committees_current <- map_dfr(
  committee_yaml,
  function(record) {
    tibble(
      thomas_id = yaml_scalar(record, "thomas_id"),
      committee_raw = yaml_scalar(record, "name"),
      committee_type = yaml_scalar(record, "type")
    )
  }
) |>
  mutate(
    across(everything(), clean_text),
    committee_type = str_to_lower(committee_type)
  ) |>
  distinct()

if (anyNA(committees_current$thomas_id)) {
  stop("Some parent committee records have no thomas_id.")
}

committee_id_conflicts <- committees_current |>
  count(thomas_id, name = "n") |>
  filter(n > 1)

if (nrow(committee_id_conflicts) > 0) {
  write_csv(
    committee_id_conflicts,
    here("data", "committee-directory-id-conflicts.csv")
  )

  stop("Committee directory IDs are not unique; inspect the conflict report.")
}

save(
  committees_current,
  file = here("data", "committees_current.rda")
)

###############################################################################
# 3. Attach parent committee metadata
###############################################################################

# Prefix metadata fields temporarily to avoid collisions with membership fields.
committee_lookup <- committees_current |>
  rename(
    directory_committee_raw = committee_raw,
    directory_committee_type = committee_type
  )

committee_membership_all <- membership |>
  left_join(
    committee_lookup,
    by = "thomas_id",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    committee_directory_matched = !is.na(directory_committee_raw)
  )

stopifnot(nrow(committee_membership_all) == nrow(membership))

# These could include subcommittees OR historical parent committees.
# Do not classify all unmatched IDs as subcommittees.
committee_membership_unmatched <- committee_membership_all |>
  filter(!committee_directory_matched)

write_csv(
  committee_membership_unmatched |>
    count(congress, thomas_id, sort = TRUE),
  here("data", "unmatched-committee-ids.csv")
)

save(
  committee_membership_unmatched,
  file = here("data", "committee_membership_unmatched.rda")
)

# Parent committees recognized by the available directory.
committee_membership <- committee_membership_all |>
  filter(committee_directory_matched) |>
  rename(
    committee_raw = directory_committee_raw,
    committee_type = directory_committee_type
  ) |>
  mutate(
    chamber_directory = case_when(
      committee_type == "house" ~ "House",
      committee_type == "senate" ~ "Senate",
      TRUE ~ NA_character_
    ),

    chamber_source = case_when(
      str_to_lower(chamber_source) == "house" ~ "House",
      str_to_lower(chamber_source) == "senate" ~ "Senate",
      TRUE ~ chamber_source
    ),

    # Joint committee membership needs the member's chamber;
    # "Joint" is a committee type, not a legislative chamber.
    chamber = coalesce(chamber_source, chamber_directory),

    chamber_conflict =
      !is.na(chamber_source) &
      !is.na(chamber_directory) &
      chamber_source != chamber_directory,

    committee = clean_committee_name(committee_raw),

    # Preserve the source title without assuming equivalence to Stewart roles.
    position = position_source,
    source = "unitedstates"
  )

write_csv(
  committee_membership |>
    filter(chamber_conflict),
  here("data", "committee-chamber-conflicts.csv")
)

save(
  committee_membership,
  file = here("data", "committee_membership.rda")
)

###############################################################################
# 4. Build a Bioguide -> legislator lookup
###############################################################################

# Explicit ID types prevent identifier parsing inconsistencies.
legislator_col_types <- cols(
  .default = col_guess(),
  bioguide_id = col_character(),
  icpsr_id = col_double()
)

legislators_current <- read_csv(
  here("data", "legislators-current.csv"),
  col_types = legislator_col_types,
  show_col_types = FALSE
)

legislators_historical <- read_csv(
  here("data", "legislators-historical.csv"),
  col_types = legislator_col_types,
  show_col_types = FALSE
)

legislator_records <- bind_rows(
  legislators_current,
  legislators_historical
)

require_columns(
  legislator_records,
  c("bioguide_id", "icpsr_id"),
  "Legislator CSV files"
)

for (column in c("full_name", "wikipedia_id")) {
  if (!column %in% names(legislator_records)) {
    legislator_records[[column]] <- NA_character_
  }
}

# Never choose arbitrarily between conflicting nonmissing ICPSRs.
id_conflicts <- legislator_records |>
  filter(!is.na(bioguide_id), !is.na(icpsr_id)) |>
  distinct(bioguide_id, icpsr_id) |>
  count(bioguide_id, name = "n_icpsr") |>
  filter(n_icpsr > 1)

if (nrow(id_conflicts) > 0) {
  write_csv(
    legislator_records |>
      semi_join(id_conflicts, by = "bioguide_id"),
    here("data", "legislator-icpsr-conflicts.csv")
  )

  stop("Conflicting ICPSRs found for Bioguide IDs; resolve before continuing.")
}

# Metadata can differ between current and historical records.
# Prefer the first nonmissing value; current records appear first.
first_nonmissing <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  as.character(x[[1]])
}

legislator_lookup <- legislator_records |>
  filter(!is.na(bioguide_id)) |>
  group_by(bioguide_id) |>
  summarise(
    icpsr_id = {
      ids <- unique(icpsr_id[!is.na(icpsr_id)])
      if (length(ids) == 0) NA_real_ else ids[[1]]
    },
    full_name = first_nonmissing(clean_text(full_name)),
    wikipedia_id = first_nonmissing(clean_text(wikipedia_id)),
    .groups = "drop"
  )

members_committees <- committee_membership |>
  left_join(
    legislator_lookup,
    by = c("bioguide" = "bioguide_id"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    name = coalesce(full_name, member_name_source),
    icpsr = icpsr_id
  )

stopifnot(nrow(members_committees) == nrow(committee_membership))

###############################################################################
# 5. Explicit manual ICPSR corrections
###############################################################################

# Retained from your original script; this is a supplied correction,
# not an independently verified identifier.
# Match using stable Bioguide ID rather than member name.
manual_icpsr <- tribble(
  ~bioguide, ~icpsr_manual,
  "L000594", 41904
)

members_committees <- members_committees |>
  left_join(
    manual_icpsr,
    by = "bioguide",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    icpsr = coalesce(icpsr, icpsr_manual)
  ) |>
  select(-icpsr_manual)

###############################################################################
# 6. Resolve remaining missing ICPSRs at member–Congress level
###############################################################################

missing_members <- members_committees |>
  filter(is.na(icpsr)) |>
  distinct(bioguide, congress, name, full_name, wikipedia_id) |>
  mutate(
    lookup_name = str_squish(
      paste(
        coalesce(full_name, name, ""),
        coalesce(wikipedia_id, "")
      )
    )
  )

icpsr_candidates <- tibble(
  bioguide = character(),
  congress = members_committees$congress[0],
  icpsr = double()
)

if (nrow(missing_members) > 0) {
  if (requireNamespace("legislators", quietly = TRUE)) {
    icpsr_candidates <- missing_members |>
      filter(lookup_name != "") |>
      legislators::extractMemberName(
        col_name = "lookup_name",
        congress = "congress"
      ) |>
      filter(!is.na(icpsr)) |>
      distinct(bioguide, congress, icpsr)
  } else {
    warning(
      "Package 'legislators' is unavailable. ",
      "Missing ICPSRs will remain unresolved."
    )
  }
}

bad_pairs <- tribble(
  ~icpsr, ~bioguide,
  22529,  "K000402",
  22341,  "L000602",
  41110,  "L000597",
  21526,  "M001221",
  29373,  "M001226",
  1110,   "L000597",
  92336, "K000401"
)

icpsr_candidates <- icpsr_candidates |>
  anti_join(
    bad_pairs,
    by = c("icpsr", "bioguide"),
    na_matches = "never"
  )


# Party switches or ambiguous names can produce several candidates.
# Only accept member–Congress pairs with exactly one candidate ICPSR.
ambiguous_icpsr <- icpsr_candidates |>
  count(bioguide, congress, name = "n_candidates") |>
  filter(n_candidates > 1)

ambiguous_icpsr

write_csv(
  icpsr_candidates |>
    semi_join(
      ambiguous_icpsr,
      by = c("bioguide", "congress")
    ),
  here("data", "ambiguous-icpsr-candidates.csv")
)

icpsr_fixes <- icpsr_candidates |>
  anti_join(
    ambiguous_icpsr,
    by = c("bioguide", "congress")
  ) |>
  rename(icpsr_lookup = icpsr)

members_committees <- members_committees |>
  left_join(
    icpsr_fixes,
    by = c("bioguide", "congress"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    icpsr = coalesce(icpsr, icpsr_lookup)
  ) |>
  select(-icpsr_lookup)

stopifnot(nrow(members_committees) == nrow(committee_membership))

###############################################################################
# 7. Diagnostics
###############################################################################
problems <- members_committees |>
  filter(is.na(icpsr)) |>
  distinct(bioguide, congress, name, full_name, wikipedia_id)

problems
# problems |> view()

write_csv(
  members_committees |>
    filter(is.na(icpsr)) |>
    distinct(bioguide, congress, name, full_name, wikipedia_id),
  here("data", "unitedstates-legislators-missing-icpsr.csv")
)

# Multiple records are not automatically errors:
# they may reflect title changes, snapshots, or service periods.
membership_multiplicity <- members_committees |>
  count(
    bioguide, congress, chamber, thomas_id,
    name = "n_records"
  ) |>
  filter(n_records > 1)

write_csv(
  membership_multiplicity,
  here("data", "unitedstates-membership-multiplicity.csv")
)

members_committees |>
  summarise(
    membership_records = n(),
    members = n_distinct(bioguide, na.rm = TRUE),
    missing_icpsr = sum(is.na(icpsr)),
    missing_chamber = sum(is.na(chamber)),
    chamber_conflicts = sum(chamber_conflict)
  ) |>
  print()

members_committees <- members_committees |>
  mutate(position = replace_na(position, "Other"))

members_committees |>
  count(position, sort = TRUE) |>
  print()

members_committees |> count(congress)

###############################################################################
# 8. Save long-format output
###############################################################################


members_committees <- members_committees |>
  relocate(
    icpsr,
    bioguide,
    name,
    congress,
    chamber,
    thomas_id,
    committee,
    committee_raw,
    position,
    source,
    source_record_id
  ) |>
  arrange(congress, chamber, bioguide, thomas_id, source_record_id)

# Retains your existing file/object names, but changes the output to long format.
save(
  members_committees,
  file = here("data", "members_committees.rda")
)


# current
members_committees$committee |> unique()

# cleaned
text_to_remove <- ".*ommittee on the |.*ommittee on | and.*|,.*|' Affairs| Affairs| Committee|Joint " |> str_to_upper()

members_committees$committee |>
  str_remove_all(text_to_remove) |>
unique()

# stewart
committees$committee |> unique()


### Two adjustments before running

# For the downstream merge script:
# This output has `committee` and `position`, not collapsed `committees` and `titles`.
# For Stewart, use its row-level **`committee` column**, not its member-level `committees` column.

#TODO Keep assignment dates or snapshot dates to distinguish membership changes within a Congress.
