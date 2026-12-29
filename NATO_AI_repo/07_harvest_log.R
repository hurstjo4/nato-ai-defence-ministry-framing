# =============================================================================
# 07_harvest_log.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Build a one-row-per-harvest-file log of what was collected from each
#   country's defence-ministry website. The log is the "paper trail" for the
#   data collection: how many pages were fetched, how many failed, how many
#   mention AI, and how many of those have a readable date in 2021 or later.
#
# WHAT IT READS
#   Every file named harvest_<Country>.rds in the project folder. Each file was
#   created by the harvest functions (helpers.R) and holds one row per page:
#     url      - the page address
#     source   - where the page came from (news, press release, sitemap, ...)
#     failed   - TRUE if the page could not be downloaded
#     chars    - length of the page text
#     year     - publication year we could read from the page (NA if none)
#     ai       - TRUE if the page text mentions AI (country-language terms)
#     defence  - TRUE if the page belongs to the defence ministry
#     text     - the page text (kept only for pages that mention AI)
#   Some older files lack some of these columns; the code below handles that.
#
# WHAT IT WRITES
#   harvest_log.csv in the same folder (open in Excel or R).
#
# HOW TO RUN
#   1. Open the NATO AI project in RStudio (so the working directory is right).
#   2. Run this whole file (Source button, or Cmd+Shift+Enter).
# =============================================================================

# ---- 1. Load packages --------------------------------------------------------
# tidyverse = data handling (dplyr, purrr, stringr, readr); urltools is not
# needed, we pull the website name out of the URL with a simple pattern instead.
library(tidyverse)

# ---- 2. Find the harvest files ----------------------------------------------
# list.files() returns every file in the folder whose name starts with
# "harvest_" and ends in ".rds".
files <- list.files("harvest", pattern = "^harvest_.*\\.rds$", recursive = TRUE, full.names = TRUE)

# The two "UStest" files were practice runs for the US harvest, not real data,
# so we drop them from the log.
files <- files[!str_detect(basename(files), "^harvest_UStest")]

# ---- 3. A function that summarises ONE harvest file -------------------------
# Input : the file name (a string).  Output: a one-row table of counts.
summarise_harvest <- function(f) {

  # Read the saved table of pages.
  d <- readRDS(f)

  # Country name = the file name without the "harvest_" start and ".rds" end.
  country <- str_remove_all(basename(f), "^harvest_|\\.rds$")

  # Older files have no "defence" column. Where it is missing, every page is
  # treated as a defence-ministry page (that is how those files were built).
  if (!"defence" %in% names(d)) d$defence <- TRUE

  # Older files have no "failed" column either; NA means "not recorded".
  if (!"failed" %in% names(d)) d$failed <- NA

  # Older files have no "source" column; fill with NA so the code below works.
  if (!"source" %in% names(d)) d$source <- NA_character_

  # Make sure year is a whole number so we can compare it with 2021.
  d <- d |> mutate(year = as.integer(year))

  # The website (host name) of each page, e.g. "www.mod.gov.al".
  # str_match() pulls the text between "://" and the next "/".
  d <- d |> mutate(host = str_match(url, "^https?://([^/]+)")[, 2])

  # The two most common hosts for this country, written as "host (count)".
  top_hosts <- d |> count(host, sort = TRUE) |> slice_head(n = 2) |>
    transmute(x = str_c(host, " (", n, ")")) |> pull(x) |> str_c(collapse = "; ")

  # How the pages were obtained (news, press, ...), written as "type: count".
  source_types <- d |> filter(!is.na(source)) |> count(source) |>
    transmute(x = str_c(source, ": ", n)) |> pull(x) |> str_c(collapse = "; ")

  # AI pages and their years. coalesce(..., FALSE) turns NA into FALSE so that
  # pages that failed to download are simply not counted as AI pages.
  is_ai      <- coalesce(d$ai, FALSE)
  is_defence <- coalesce(d$defence, TRUE)
  ai_years   <- d$year[is_ai & is_defence]

  # One-row result.
  tibble(
    file                    = basename(f),
    country                 = country,
    pages_fetched           = nrow(d),                        # all rows in the file
    failed                  = sum(d$failed %in% TRUE),         # download failures
    ai_pages                = sum(is_ai),                      # any page mentioning AI
    ai_pages_defence        = sum(is_ai & is_defence),         # AI pages on defence sites
    ai_pages_dated_2021plus = sum(is_ai & is_defence & d$year >= 2021, na.rm = TRUE),
    year_min_ai             = if (all(is.na(ai_years))) NA_integer_ else min(ai_years, na.rm = TRUE),
    year_max_ai             = if (all(is.na(ai_years))) NA_integer_ else max(ai_years, na.rm = TRUE),
    top_hosts               = top_hosts,
    source_types            = source_types
  )
}

# ---- 4. Run it on every file and stack the results --------------------------
# map_dfr() applies the function to each file name and binds the rows together.
log <- map_dfr(files, summarise_harvest)

# ---- 5. Add the columns the author fills in by hand -------------------------
# These facts are not stored inside the files, so they start blank:
#   method          - sitemap / Internet Archive / official feed / manual
#   collection_date - the day the harvest was run
#   notes           - caveats (France: about a third of pages are real news
#                     pages; Belgium: site only has 2025-26 material; ...)
log <- log |> mutate(method = "", collection_date = "", notes = "")

# ---- 6. Save and print ------------------------------------------------------
# write_excel_csv() writes UTF-8 with a marker so Excel on Mac shows accented
# characters correctly.
write_excel_csv(log, "harvest_log.csv")

# Show the counts in the console so they can be checked against the paper.
print(log |> select(country, pages_fetched, failed, ai_pages_defence,
                    ai_pages_dated_2021plus), n = Inf)
