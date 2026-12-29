# =============================================================================
# 01_sitemaps.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Step 1 of the data collection: for each NATO member, find the official
#   defence-ministry website and collect the page addresses the site itself
#   publishes in its public sitemap (sitemap.xml). A sitemap is the list a site
#   gives to search engines on purpose, so reading it is the polite way to find
#   pages. Countries whose site publishes no usable sitemap are handled in
#   scripts 03 and 04 (page-list crawling or the Internet Archive).
#
# READS   input/nato_sites.csv   one row per country: ministry site, the AI
#                                phrase in that country's language, how the site
#                                can be read (plain / browser / blocked)
#         input/sitemaps.csv     the sitemap address found for each country
# WRITES  sitemap_urls.rds       every address + last-modified date + country
#
# REQUIRES  tidyverse, httr2, xml2, stringi
# NOTE      Iceland has no defence ministry (its government site is used only
#           to record that fact); it is not analysed.
# =============================================================================

source("00_helpers.R")
library(stringi)

# ---- 1. Read the two input lists --------------------------------------------
nato     <- read_csv("input/nato_sites.csv",  show_col_types = FALSE)
sitemaps <- read_csv("input/sitemaps.csv",    show_col_types = FALSE)

# ---- 2. A function that reads a sitemap (and any sitemaps inside it) --------
# A sitemap is either a list of pages ("urlset") or a list of other sitemaps
# ("sitemapindex"). This function handles both: for an index it calls itself on
# each sub-sitemap. Some sitemaps are compressed (.gz); those are unzipped first.
# On any error it returns an empty table instead of stopping.
collect_urls <- function(u) {
  tryCatch({
    Sys.sleep(0.3)                                   # polite pause before every request
    r <- request(u) |> req_user_agent(ua) |> req_timeout(60) |> req_perform()
    raw <- resp_body_raw(r)
    # 0x1f 0x8b are the first two bytes of every gzip file
    if (raw[1] == as.raw(0x1f) && raw[2] == as.raw(0x8b)) raw <- memDecompress(raw, type = "gzip")
    doc <- read_xml(raw) |> xml_ns_strip()
    if (xml_name(xml_root(doc)) == "sitemapindex") {
      kids <- xml_text(xml_find_all(doc, "//sitemap/loc"))
      map(kids, collect_urls) |> list_rbind()
    } else {
      nodes <- xml_find_all(doc, "//url")
      tibble(url = xml_text(xml_find_first(nodes, "loc")),
             lastmod = xml_text(xml_find_first(nodes, "lastmod")))
    }
  }, error = \(e) tibble(url = character(), lastmod = character()))
}

# ---- 3. Which countries to read from a sitemap -------------------------------
# Montenegro, the UK and the US are collected another way (a news-list crawl,
# the GOV.UK search interface, and the Internet Archive), so they are skipped.
todo <- sitemaps |>
  filter(!country %in% c("Montenegro", "United Kingdom", "United States")) |>
  left_join(nato |> select(country, ai_term), by = "country")

# ---- 4. Read every sitemap and stack the results ----------------------------
results <- map2(todo$sitemap_url, todo$country, \(u, cn) collect_urls(u) |> mutate(country = cn)) |>
  list_rbind()

# ---- 5. Flag addresses that contain the AI phrase (quick screen only) --------
# Many sites put the topic in the web address (e.g. /artificial-intelligence-...).
# make_pattern() builds a search pattern from the country's AI phrase in three
# forms: transliterated to plain letters, the native spelling, and the English
# words. This is only a screen of addresses; the real test is on page text.
make_pattern <- function(term) {
  ascii  <- stri_trans_general(term, "Any-Latin; Latin-ASCII") |> str_to_lower() |> str_replace_all(" ", "[-_]")
  native <- str_to_lower(term) |> str_replace_all(" ", "[-_]")
  paste(c(ascii, native, "artificial[-_]intelligence"), collapse = "|")
}
pat <- todo |> mutate(pattern = map_chr(ai_term, make_pattern)) |> select(country, pattern)

results <- results |>
  left_join(pat, by = "country") |>
  mutate(decoded = str_to_lower(URLdecode(url)),
         ai_hit  = str_detect(decoded, pattern))

# ---- 6. Save and summarise ---------------------------------------------------
saveRDS(results, "sitemap_urls.rds")
results |> group_by(country) |>
  summarise(total_pages = n(), ai_in_address = sum(ai_hit)) |>
  print(n = 40)
