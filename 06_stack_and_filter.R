# =============================================================================
# 06_stack_and_filter.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Combine the per-country harvest files into ONE table of pages that mention
#   AI on defence-ministry websites. This is the table every later step uses.
#
# READS   harvest_<Country>.rds  (one file per country, made by harvest3())
# WRITES  all_hits.rds           (one row per AI page: country, url, year, text)
#
# STEPS
#   1. Pick the right harvest files (drop practice runs and superseded pulls).
#   2. Read each file into a common shape and tag it with its country.
#   3. Stack them, keep only AI pages that are on defence-ministry sites, and
#      remove duplicate addresses within a country.
# =============================================================================

library(tidyverse)

# ---- 1. Which files to use ---------------------------------------------------
fs <- list.files("harvest", pattern = "^harvest_.*\\.rds$", recursive = TRUE, full.names = TRUE)
# Leave out:
#   harvest_UStest*.rds        practice runs for the US harvest
#   harvest_Luxembourg.rds     an early pull of the whole government site
#   harvest_LuxembourgGov.rds  the whole Luxembourg government site; Luxembourg's
#                              real source is the defence directorate site
#                              (harvest_LuxembourgDefence.rds)
fs <- fs[!str_detect(basename(fs), "^harvest_UStest|^harvest_Luxembourg\\.rds$|^harvest_LuxembourgGov\\.rds$")]

# ---- 2. Read one file into a standard shape ---------------------------------
rd <- \(f) {
  d <- readRDS(f)
  # Some older files have no "defence" column; treat all their pages as defence
  # pages (that is how those files were built).
  if (!"defence" %in% names(d)) d$defence <- TRUE
  d |>
    # The country name is the file name without "harvest_" and ".rds".
    mutate(country = str_remove_all(basename(f), "^harvest_|\\.rds$"),
           year = as.integer(year)) |>
    # Keep only the columns every file shares (any_of ignores missing ones).
    select(any_of(c("country", "url", "source", "year", "ai", "text", "chars", "defence")))
}

# ---- 3. Stack, filter, de-duplicate -----------------------------------------
all_h <- map_dfr(fs, rd) |>
  # Two files hold the same country under a different file name; give them the
  # country name used everywhere else.
  mutate(country = recode(country,
                          LuxembourgDefence = "Luxembourg",
                          NorthMacedoniaOld = "North Macedonia")) |>
  # ai %in% TRUE keeps pages that mention AI (and drops pages that failed, NA).
  # coalesce(defence, TRUE) keeps defence-ministry pages; Sweden's harvest
  # covers the whole government site, so its saved defence flag removes the
  # pages of other ministries.
  filter(ai %in% TRUE, coalesce(defence, TRUE)) |>
  # The same address can appear twice (e.g. in two lists); keep one per country.
  distinct(country, url, .keep_all = TRUE)

# ---- 4. Check and save ------------------------------------------------------
# Counts per country: total AI pages, how many have a year, how many are 2021+.
# (These feed the cut-off rule: 10 or more AI pages dated 2021+ to be coloured.)
all_h |>
  group_by(country) |>
  summarise(ai_pages = n(), dated = sum(!is.na(year)), dated_2021plus = sum(year >= 2021, na.rm = TRUE)) |>
  arrange(desc(dated_2021plus)) |>
  print(n = Inf)

saveRDS(all_h, "all_hits.rds")
