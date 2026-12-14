

###############################################################################
# The second edition no longer has committee data
# Use first edition from Dave's website
# https://my.vanderbilt.edu/davidlewis/data-reports/
# Data
# https://cdn.vanderbilt.edu/t2-my/my-prd/wp-content/uploads/sites/411/2018/07/ACUS0413-51.xlsx
# Codebook
# https://cdn.vanderbilt.edu/t2-my/my-prd/wp-content/uploads/sites/411/2018/07/ACUS-Sourcebook-Codebook-and-Source-Data1.pdf
# Report
# https://www.acus.gov/sites/default/files/documents/Sourcebook%202012%20FINAL_May%202013.pdf
###################################################################
# Download the ACUS Excel workbook, convert the relevant sheet to CSV,
# and apply the reviewed committee-name correction centrally.
#
# Required packages:
#   httr2, readxl, tidyverse, here
#
# The supplied URL is not verified as currently available.
# A browser-style User-Agent may help, but does not guarantee access.
#
# If the server returns 403:
#   Download the workbook manually using your browser and save it as:
#     data/ACUS-sourcebook.xlsx
#   Then rerun this script with download_fresh <- FALSE.
#
# Keep the original workbook and a raw CSV for provenance.
# Both downstream scripts should read the corrected data/ACUS.csv
# without independently applying the correction.
###############################################################################

library(tidyverse)
library(here)
library(httr2)
library(readxl)

dir.create(here("data"), recursive = TRUE, showWarnings = FALSE)


# # first edition website lacks a link to the original data
# # https://www.acus.gov/projects/sourcebook-united-states-executive-agencies-first-edition
# source_url <- paste0(
#   "https://www.acus.gov/sites/default/files/documents/",
#   "ACUS%20Sourcebook%20Data%2061219.xlsx"
# )


# But Dave's website has it https://my.vanderbilt.edu/davidlewis/data-reports/
# Data
source_url <- paste0(
  "https://cdn.vanderbilt.edu/t2-my/my-prd/wp-content/uploads/sites/411/2018/07/ACUS0413-51.xlsx"
)

xlsx_path <- here("data", "ACUS-sourcebook.xlsx")
raw_csv_path <- here("data", "ACUS-raw.csv")
corrected_csv_path <- here("data", "ACUS.csv")

download_fresh <- TRUE

###############################################################################
# 1. Download to a temporary file.
#
# Do not overwrite an existing workbook unless the downloaded file can
# actually be read as an Excel workbook.
###############################################################################

if (download_fresh) {
  temporary_path <- tempfile(fileext = ".xlsx")

  response <- tryCatch(
    {
      request(source_url) |>
        req_user_agent(
          "Mozilla/5.0 (compatible; academic research data download)"
        ) |>
        req_timeout(120) |>
        req_perform(path = temporary_path)
    },
    error = function(e) {
      if (file.exists(temporary_path)) {
        unlink(temporary_path)
      }

      stop(
        "Download failed: ", conditionMessage(e), "\n",
        "If the server refuses access, download the workbook manually ",
        "and save it at:\n", xlsx_path, "\n",
        "Then set download_fresh <- FALSE.",
        call. = FALSE
      )
    }
  )

  workbook_sheets <- tryCatch(
    excel_sheets(temporary_path),
    error = function(e) {
      unlink(temporary_path)

      stop(
        "The downloaded response is not a readable Excel workbook. ",
        "It may be an HTML error page rather than the requested file.",
        call. = FALSE
      )
    }
  )

  copied <- file.copy(
    temporary_path,
    xlsx_path,
    overwrite = TRUE
  )

  unlink(temporary_path)

  if (!copied) {
    stop("Could not save the validated workbook at: ", xlsx_path)
  }
}

if (!file.exists(xlsx_path)) {
  stop("Workbook not found: ", xlsx_path)
}

###############################################################################
# 2. Find a sheet containing the expected ACUS columns.
#
# Assumes the column headers are in the first row.
# If none are found, inspect the workbook and specify sheet/skip explicitly.
###############################################################################

required_columns <- c(
  "Agency",
  "Committeesconfirmingapps",
  "Reporting Committees"
)

sheet_names <- excel_sheets(xlsx_path)

sheet_headers <- map(
  sheet_names,
  function(sheet) {
    read_excel(
      xlsx_path,
      sheet = sheet,
      n_max = 0,
      .name_repair = "unique"
    ) |>
      names() |>
      str_squish()
  }
)

matching_sheets <- sheet_names[
  map_lgl(
    sheet_headers,
    function(columns) all(required_columns %in% columns)
  )
]

if (length(matching_sheets) != 1) {
  print(tibble(
    sheet = sheet_names,
    columns = map_chr(
      sheet_headers,
      function(x) paste(x, collapse = "; ")
    )
  ))

  stop(
    "Could not identify exactly one ACUS data sheet. ",
    "Inspect the workbook and specify the sheet and header row explicitly."
  )
}

acus_raw <- read_excel(
  xlsx_path,
  sheet = "Sheet1",
  guess_max = 10000,
  .name_repair = "unique"
) |>
  rename_with(str_squish)

write_csv(acus_raw, raw_csv_path)

###############################################################################
# 3. Apply the reviewed correction with a LITERAL match.
#
# fixed() is important: "." otherwise means any character in a regex.
# str_replace_all() handles every occurrence.
#
# This is your supplied correction, not an independently verified historical
# committee assignment. Save the affected records for audit.
###############################################################################

typo_text <- "S. Science, Space"
corrected_text <- "H. Science, Space"

correction_audit <- acus_raw |>
  mutate(source_row = row_number()) |>
  filter(
    str_detect(`Reporting Committees`, fixed(typo_text))
  ) |>
  transmute(
    source_row,
    Agency,
    reporting_before = `Reporting Committees`,
    reporting_after = str_replace_all(
      `Reporting Committees`,
      fixed(typo_text),
      corrected_text
    )
  )

acus_corrected <- acus_raw |>
  mutate(
    `Reporting Committees` = str_replace_all(
      `Reporting Committees`,
      fixed(typo_text),
      corrected_text
    )
  )

write_csv(
  correction_audit,
  here("data", "ACUS-source-correction-audit.csv")
)

write_csv(acus_corrected, corrected_csv_path)

###############################################################################
# 4. Read the standardized CSV exactly as downstream scripts should.
#
# Assign row IDs before dropping missing agencies.
# Do not reapply the typo correction in downstream scripts.
###############################################################################

d <- read_csv(
  corrected_csv_path,
  show_col_types = FALSE
) |>
  mutate(acus_record_id = row_number()) |>
  drop_na(Agency)

message(
  "Saved raw data to: ", raw_csv_path, "\n",
  "Saved corrected data to: ", corrected_csv_path, "\n",
  "Reviewed correction affected ", nrow(correction_audit), " rows."
)

###############################################################################
# After refreshing ACUS.csv:
#   1. Rerun the ACUS committee-mapping script.
#   2. Rerun the member–agency oversight script.
#
# Downloading this supplied historical workbook again does not establish
# that it is the latest ACUS dataset.
###############################################################################
