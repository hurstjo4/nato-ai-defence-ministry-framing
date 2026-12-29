# =============================================================================
# 02_harvest_sitemap_countries.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Harvest the countries whose defence-ministry sitemap (script 01) lists the
#   news / press pages directly: Netherlands, Estonia, Sweden, Italy (first
#   method, harvest()) and Belgium, Denmark, Germany, North Macedonia (second
#   method, harvest2()).
#
# FOR EVERY PAGE THE CODE:
#   1. downloads it politely (a few pages at a time, pauses between batches);
#   2. keeps only the main article text (menus, footers, scripts removed);
#   3. reads the publication year (address first, then the printed date);
#   4. checks whether the text mentions AI in the country's language(s)
#      (full phrases such as "kunstmatige intelligentie", machine learning,
#      autonomous weapons) OR the capital-letter abbreviation (AI, IA, KI, UI);
#   5. keeps the full text ONLY for pages that mention AI, to save disk space.
#   Progress is saved after every chunk, so an interrupted run can simply be
#   started again and continues where it stopped.
#
# READS   sitemap_urls.rds (from 01_sitemaps.R)
# WRITES  harvest_<Country>.rds, one file per country
# =============================================================================

source("00_helpers.R")
results <- readRDS("sitemap_urls.rds")

# Safety check: the sitemap table must contain what we expect, otherwise stop.
stopifnot(length(urls_for("Netherlands", "/nieuws/")) > 500,
          length(urls_for("Italy", "/primopiano/")) > 1000)

# ---- A. First method: Netherlands, Estonia, Sweden, Italy --------------------
# Netherlands: all pages under /nieuws/ (news).
nl <- harvest("Netherlands", urls_for("Netherlands", "/nieuws/"),
              "kunstmatige intelligentie|autonome wapen|machine learning")

# Estonia: every page on the Estonian-language site (English pages, "/en/",
# are excluded so each item is counted once, in Estonian).
est <- harvest("Estonia", urls_for("Estonia", "kaitseministeerium.ee/", exclude = "/en/"),
               "tehisintellekt|tehisaru|masinõp|autonoomse[a-zõäöü]* relva")

# Sweden: press releases 2021-2026 from the whole-government site
# (regeringen.se). Because this site covers ALL ministries, a page counts as a
# defence-ministry page only if its text contains "Försvarsdepartementet"
# (Ministry of Defence); the result is saved in the `defence` column.
swe <- harvest("Sweden", urls_for("Sweden", "/pressmeddelanden/202[1-6]/"),
               "artificiell intelligens|autonoma vapen|maskininlärning",
               defence_pat = "Försvarsdepartementet")

# Italy: the "primo piano" (front page) items listed in the sitemap.
# Italian pages carry no machine-readable date; see 05_date_fixes.R.
ita <- harvest("Italy", urls_for("Italy", "/primopiano/"),
               "intelligenza artificiale|apprendimento automatico|armi autonome|\\bIA\\b")

# Summary of the four runs
bind_rows(Netherlands = nl, Estonia = est, Sweden = swe, Italy = ita, .id = "country") |>
  group_by(country) |>
  summarise(pages = n(), failed = sum(is.na(year) & is.na(ai)),
            ai_hits = sum(ai & defence, na.rm = TRUE),
            hits_2021_on = sum(ai & defence & year >= 2021, na.rm = TRUE),
            hits_undated = sum(ai & defence & is.na(year), na.rm = TRUE)) |> print()

# ---- B. Second method: Belgium, Denmark, Germany, North Macedonia ------------
# make_targets() picks each country's news/press addresses out of the sitemap.
# Belgium: Dutch and French news pages.
bel_t <- bind_rows(make_targets("Belgium", "/nl/news/", "news (nl)"),
                   make_targets("Belgium", "/fr/news/", "news (fr)"))
# Denmark: Danish news ("nyheder").
den_t <- make_targets("Denmark", "/da/nyheder/", "news")
# Germany: current news ("aktuelles") and press ("presse").
ger_t <- bind_rows(make_targets("Germany", "/de/aktuelles/", "news"),
                   make_targets("Germany", "/de/presse/", "press"))
# North Macedonia: media centre ("medija-centar") pages on the current site.
nmk_t <- make_targets("North Macedonia", "medija-centar", "news")

# Safety check on the list sizes
stopifnot(nrow(bel_t) > 400, nrow(den_t) > 1500, nrow(ger_t) > 2500, nrow(nmk_t) > 300)

bel <- harvest2("Belgium", bel_t,
                "intelligence artificielle|artificiële intelligentie|kunstmatige intelligentie|machine learning|armes autonomes|autonome wapens",
                "\\bAI\\b|\\bIA\\b")
den <- harvest2("Denmark", den_t,
                "kunstig intelligens|maskinlæring|autonome våben", "\\bAI\\b")
ger <- harvest2("Germany", ger_t,
                "künstliche[nrms]? Intelligenz|maschinelles Lernen|autonome Waffen", "\\bKI\\b|\\bAI\\b")
nmk <- harvest2("North Macedonia", nmk_t,
                "вештачк\\w+ интелигенц\\w+|машинско учење|автономно оружје", "\\bAI\\b")

# Summary: hits dated 2021 on, undated, and before 2021, per country
bind_rows(list(Belgium = bel, Denmark = den, Germany = ger, `North Macedonia` = nmk), .id = "country") |>
  group_by(country) |>
  summarise(pages = n(), failed = sum(failed), ai_hits = sum(ai, na.rm = TRUE),
            hits_2021_on = sum(ai & year >= 2021, na.rm = TRUE),
            hits_undated = sum(ai & is.na(year), na.rm = TRUE),
            hits_pre2021 = sum(ai & year < 2021, na.rm = TRUE),
            median_chars = median(chars, na.rm = TRUE))
