# =============================================================================
# 04_harvest_archive_countries.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Harvest the countries whose defence-ministry websites cannot be read
#   directly by an automated program (they return "403 forbidden", a
#   JavaScript gate, or similar) or that publish no complete list of old news.
#   For these we do NOT try to get around the block. Instead we use the
#   INTERNET ARCHIVE (web.archive.org), which keeps public copies of the very
#   same pages, plus official feeds where a site offers one:
#     - the Archive's CDX index lists every saved copy of a site's pages;
#     - the page is then read from  web.archive.org/web/<timestamp>id_/<address>
#       (the "id_" form returns the original page without the Archive's banner);
#     - requests are slow and small (2 at a time, 3 second pauses).
#   Because the Archive does not hold every page, counts from these countries
#   are MINIMUMS. This is disclosed in the methods note.
#
#   Countries: United States, Portugal, Hungary, Turkey, Canada, Finland,
#   Lithuania, Greece, France, North Macedonia (older site), Luxembourg
#   (defence directorate site).
#
# In the saved files, `url` is the page's REAL address and `cap_year` is the
# year the Archive captured it; `year` is the publication year read from the page.
# WRITES  harvest_<Country>.rds
# =============================================================================

source("00_helpers.R")

# ---- Shared: monthly/yearly CDX queries --------------------------------------
# cdx_month(): ask the Archive for pages matching `pat` captured in month `ym`
# (e.g. "202403"); retries 3 times; returns ts (capture time) and original address.
cdx_month <- function(pat, ym) {
  r <- tryCatch(
    request("https://web.archive.org/cdx/search/cdx") |> req_user_agent(ua) |> req_timeout(60) |>
      req_retry(max_tries = 3) |>
      req_url_query(url = pat, output = "json", fl = "timestamp,original", filter = "statuscode:200",
                    collapse = "urlkey", from = ym, to = ym, limit = "2000") |>
      req_perform() |> resp_body_json(),
    error = function(e) NULL)
  if (is.null(r)) return(tibble(ts = character(), original = character(), n_raw = NA_integer_))
  rows <- r[map_chr(r, 1) != "timestamp"]
  if (length(rows) == 0) return(tibble(ts = character(), original = character(), n_raw = 0L))
  tibble(ts = map_chr(rows, 1), original = map_chr(rows, 2), n_raw = length(rows))
}
months <- format(seq(as.Date("2021-01-01"), as.Date("2026-12-01"), by = "month"), "%Y%m")

# ---- UNITED STATES -----------------------------------------------------------
# Department of Defense / War news releases and stories, defense.gov and war.gov.
# Month by month (the index returns at most 2,000 rows per query).
pats <- c("defense.gov/News/Releases/Release/Article/*", "war.gov/News/Releases/Release/Article/*",
          "defense.gov/News/News-Stories/Article/*", "war.gov/News/News-Stories/Article/*")
grid <- expand_grid(pat = pats, ym = months)
us_all <- map2(grid$pat, grid$ym, \(p, m) {
  Sys.sleep(1.5)
  out <- cdx_month(p, m) |> mutate(pat = p, ym = m)
  message(p, " ", m, ": ", nrow(out))
  out
}) |> bind_rows()
# Early 2021 used older address patterns.
old <- expand_grid(pat = c("defense.gov/Newsroom/Releases/Release/Article/*", "defense.gov/Explore/News/Article/*"), ym = months[1:8])
us_old <- map2(old$pat, old$ym, \(p, m) { Sys.sleep(1.5); cdx_month(p, m) |> mutate(pat = p, ym = m) }) |> bind_rows()
# One row per article id (earliest capture), with the Archive address to fetch.
us_t <- bind_rows(select(us_all, ts, original), select(us_old, ts, original)) |>
  mutate(id = str_match(original, "Article/(?:%20|\\s)?(\\d{5,})/")[, 2]) |>
  filter(!is.na(id)) |> arrange(ts) |> distinct(id, .keep_all = TRUE) |>
  transmute(url = original, fetch = paste0("https://web.archive.org/web/", ts, "id_/", original),
            source = if_else(str_detect(original, "Releases|Newsroom"), "press", "news"))
# Article ids below 2390000 date from before 2021, so only newer ids are fetched.
us_t <- us_t |> mutate(id = as.integer(str_match(url, "Article/(?:%20|\\s)?(\\d{5,})/")[, 2]))
us_run <- us_t |> filter(id >= 2390000) |> select(url, fetch, source)
pat_us <- "artificial intelligence|machine learning|autonomous weapons?"
# Year: the printed date ("Mar. 4, 2024") if found, otherwise the capture year.
us_h <- harvest3("United States", us_run, pat_us, "\\bAI\\b", year_fn = get_year_us, use_cap = TRUE)

# ---- PORTUGAL ----------------------------------------------------------------
# defesa.gov.pt refuses automated requests, so pages come from the Archive.
get_year_pt <- function(txt) as.integer(str_match(str_sub(txt, 1, 1200), "\\b\\d{1,2} de (?:janeiro|fevereiro|mar[cç]o|abril|maio|junho|julho|agosto|setembro|outubro|novembro|dezembro) de (20[0-2][0-9])")[, 2])
pat_pt <- "intelig[eê]ncia artificial|aprendizagem autom[aá]tica|aprendizado de m[aá]quina|armas aut[oó]nomas"
x <- request("https://web.archive.org/cdx/search/cdx") |> req_user_agent(ua) |> req_timeout(120) |>
  req_url_query(url = "defesa.gov.pt/pt/comunicacao/noticias/Paginas/*", output = "json", fl = "timestamp,original",
                filter = "statuscode:200", collapse = "urlkey", from = "2021", limit = "2000") |>
  req_perform() |> resp_body_json()
x <- tibble(ts = map_chr(x[-1], 1), original = map_chr(x[-1], 2))
pt_t <- x |> filter(!str_detect(original, "_layouts|_vti")) |> distinct(original, .keep_all = TRUE) |>
  transmute(url = original, fetch = paste0("https://web.archive.org/web/", ts, "id_/", original), source = "news")
# A second section of the site ("noticias_fa", armed-forces news):
r <- request("https://web.archive.org/cdx/search/cdx") |> req_user_agent(ua) |> req_timeout(180) |>
  req_url_query(url = "defesa.gov.pt/*", output = "json", fl = "timestamp,original",
                filter = c("statuscode:200", "original:.*Paginas/[^/]*\\.aspx$"), collapse = "urlkey",
                from = "2021", limit = "5000", .multi = "explode") |>
  req_perform() |> resp_body_json()
z <- tibble(ts = map_chr(r[-1], 1), original = map_chr(r[-1], 2))
pt_t2 <- z |> filter(str_detect(original, "/pt/comunicacao/noticias_fa/Paginas/"), !str_detect(original, "_layouts|_vti")) |>
  distinct(original, .keep_all = TRUE) |>
  transmute(url = original, fetch = paste0("https://web.archive.org/web/", ts, "id_/", original), source = "news_fa")
pt_h <- harvest3("Portugal", bind_rows(pt_t, pt_t2), pat_pt, "\\bIA\\b|\\bAI\\b", year_fn = get_year_pt, use_cap = FALSE)

# ---- HUNGARY -----------------------------------------------------------------
# honvedelem.hu: all captured pages from 2021, then only /hirek/ (news) items.
r <- request("https://web.archive.org/cdx/search/cdx") |> req_user_agent(ua) |> req_timeout(240) |>
  req_url_query(url = "honvedelem.hu/*", output = "json", fl = "timestamp,original",
                filter = c("statuscode:200", "mimetype:text/html"), collapse = "urlkey", from = "2021",
                limit = "50000", .multi = "explode") |>
  req_perform() |> resp_body_json()
hv <- tibble(ts = map_chr(r[-1], 1), original = map_chr(r[-1], 2))
hk <- hv |> filter(str_detect(original, "honvedelem\\.hu/hirek/"))
get_year_hu <- function(txt) as.integer(str_match(str_sub(txt, 1, 800), "(20[0-2][0-9])\\. (?:január|február|március|április|május|június|július|augusztus|szeptember|október|november|december) \\d{1,2}")[, 2])
pat_hu <- "mesterséges intelligencia|gépi tanulás|autonóm fegyver\\w*"
hu_t <- hk |> arrange(ts) |> mutate(base = str_remove(original, "\\?.*$")) |> distinct(base, .keep_all = TRUE) |>
  transmute(url = base, fetch = paste0("https://web.archive.org/web/", ts, "id_/", original), source = "news")
hu_h <- harvest3("Hungary", hu_t, pat_hu, "\\bAI\\b", year_fn = get_year_hu, use_cap = FALSE)

# ---- TURKEY ------------------------------------------------------------------
# msb.gov.tr lists news with a "load more" button (ordinary page script).
# A browser (chromote) clicks the button, as a visitor would, and the item
# addresses are collected; older items come from the Archive.
library(chromote)
collect_more2 <- function(url, btn_js, wait = 4, max_clicks = 800) {
  b <- ChromoteSession$new(); b$Page$navigate(url); Sys.sleep(8); prev <- -1; same <- 0
  for (k in seq_len(max_clicks)) {
    n <- b$Runtime$evaluate("document.querySelectorAll('a').length")$result$value
    message("click ", k, ": ", n, " links")
    same <- if (identical(n, prev)) same + 1 else 0
    if (same >= 2) break                                  # no new links twice in a row = list is complete
    prev <- n
    b$Runtime$evaluate(paste0("var x=", btn_js, "; if(x){x.scrollIntoView(); x.click();}"))
    Sys.sleep(wait)
  }
  html <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  b$close()
  read_html(html) |> html_elements("a") |> html_attr("href") |> na.omit() |> unique()
}
tr_all <- collect_more2("https://www.msb.gov.tr/Basin-ve-Yayin/Haberler", "document.querySelector('a.tum-haberler-devami')", wait = 4, max_clicks = 800)
tr_items <- tr_all |> str_subset("^/SlaytHaber/") |> unique()
saveRDS(tr_items, "tr_items.rds")
tk <- request("https://web.archive.org/cdx/search/cdx") |> req_user_agent(ua) |> req_timeout(240) |>
  req_url_query(url = "msb.gov.tr/SlaytHaber/*", output = "json", fl = "timestamp,original",
                filter = c("statuscode:200", "mimetype:text/html"), collapse = "urlkey", from = "2021",
                limit = "50000", .multi = "explode") |>
  req_perform() |> resp_body_json()
tk_t <- tibble(ts = map_chr(tk[-1], 1), original = map_chr(tk[-1], 2))
pat_tr <- "yapay zek\\w*|makine öğren\\w*|otonom silah\\w*"
tr_date <- function(h) as.Date(str_match(page_text(h), "Tarih:\\s*(\\d{2}\\.\\d{2}\\.\\d{4})")[, 2], "%d.%m.%Y")
get_year_tr <- function(txt) as.integer(str_match(str_sub(txt, 1, 600), "Tarih:\\s*\\d{2}\\.\\d{2}\\.(20[0-2][0-9])")[, 2])
tr_live <- tibble(url = paste0("https://www.msb.gov.tr", tr_items), source = "news_live")
tr_arch <- tk_t |> filter(str_detect(original, "SlaytHaber/[0-9a-f]")) |> mutate(id = str_extract(original, "SlaytHaber/[0-9a-f-]+")) |>
  filter(!id %in% str_extract(tr_live$url, "SlaytHaber/[0-9a-f-]+")) |> distinct(id, .keep_all = TRUE) |>
  transmute(url = original, fetch = paste0("https://web.archive.org/web/", ts, "id_/", original), source = "news_archive")
tr_h <- harvest4("Turkey", tr_live, pat_tr, "\\bAI\\b|\\bYZ\\b", page_text, tr_date)       # items still on the live site
tr_h <- harvest3("Turkey", tr_arch, pat_tr, "\\bAI\\b|\\bYZ\\b", year_fn = get_year_tr, use_cap = FALSE)  # older items, from the Archive
# Archived pages sometimes print the date as dd.mm.yyyy elsewhere in the first 500 characters.
tr_h <- tr_h |> mutate(year = coalesce(year, as.integer(str_match(str_sub(text, 1, 500), "\\b\\d{2}\\.\\d{2}\\.(20[0-2][0-9])\\b")[, 2])))
saveRDS(tr_h, hfile("Turkey"))

# ---- CANADA ------------------------------------------------------------------
# canada.ca blocks automated page requests, but the Government of Canada
# publishes an official news feed (Atom) of every department's releases.
x <- request("https://api.io.canada.ca/io-server/gc/news/en/v2") |>
  req_url_query(sort = "publishedDate", orderBy = "desc", pick = 60000, format = "atom") |>
  req_user_agent(ua) |> req_timeout(300) |> req_perform() |> resp_body_string()
l <- str_extract_all(x, "(?<=<id>)https://www\\.canada\\.ca/en/department-national-defence/[^<]+") |> unlist()
ca_items <- tibble(url = l, entry = str_extract_all(x, "(?s)<entry>.*?</entry>")[[1]] |> keep(\(e) str_detect(e, "department-national-defence/"))) |>
  mutate(date = as.Date(str_sub(str_extract(entry, "(?<=<updated>)[^<]+"), 1, 10)),
         year = as.integer(str_extract(url, "(?<=news/)\\d{4}")),
         cat = str_extract(entry, '(?<=<category term=")[^"]+'))
saveRDS(ca_items, "ca_items.rds")
pat_ca <- "artificial intelligence|machine learning|autonomous weapons?"
# Page text is read from the Archive copy nearest the feed date.
ca_t <- ca_items |> filter(year >= 2021) |>
  transmute(url, fetch = paste0("https://web.archive.org/web/", format(date, "%Y%m%d"), "120000id_/", url), source = cat)
ca_h <- harvest3("Canada", ca_t, pat_ca, "\\bAI\\b", year_fn = get_year_us, use_cap = FALSE)
# Where the page shows no date, use the year in the feed address.
ca_h <- ca_h |> left_join(ca_items |> select(url, feed_year = year), by = "url") |>
  mutate(year = coalesce(year, feed_year)) |> select(-feed_year)
saveRDS(ca_h, hfile("Canada"))

# ---- FINLAND -----------------------------------------------------------------
# defmin.fi: captured news pages, one Archive query per year with waiting and
# retrying (the index is slow for this site).
cdx_fi3 <- \(pat, yr) {
  for (k in 1:6) {
    r <- tryCatch(request("https://web.archive.org/cdx/search/cdx") |>
                    req_url_query(url = pat, output = "json", fl = "timestamp,original", filter = "statuscode:200",
                                  collapse = "urlkey", from = yr, to = yr, limit = 50000) |>
                    req_user_agent(ua) |> req_timeout(300) |> req_perform() |> resp_body_json(simplifyVector = TRUE), error = \(e) NULL)
    if (!is.null(r)) break
    message(yr, " ", pat, ": try ", k, " failed, waiting 5 min"); Sys.sleep(300) }
  if (is.null(r) || length(r) < 2) { message(yr, " ", pat, ": NO DATA"); return(tibble(ts = character(), original = character())) }
  m <- tibble(ts = r[-1, 1], original = r[-1, 2]); message(yr, " ", pat, ": ", nrow(m), " rows"); Sys.sleep(20); m }
yrs <- as.character(2021:2026)
fi_all2 <- bind_rows(map_dfr(yrs, \(y) cdx_fi3("defmin.fi/ajankohtaista/*", y)), map_dfr(yrs, \(y) cdx_fi3("defmin.fi/-/*", y)))
# Old site items end in ".<id>.news"; new site items sit under "/-/".
fi_t2 <- fi_all2 |>
  mutate(clean = original |> str_remove("[?#].*$") |> str_remove("%23.*$"),
         key = coalesce(str_extract(clean, "(?<=\\.)\\d+(?=\\.news$)"), str_extract(clean, "/-/.+$"))) |>
  filter(!is.na(key), !str_detect(clean, "/en/|/sv/|/documents/")) |> arrange(ts) |> distinct(key, .keep_all = TRUE) |>
  transmute(url = clean, key, fetch = paste0("https://web.archive.org/web/", ts, "id_/", clean),
            source = if_else(str_detect(clean, "/-/"), "news_new", "news_old"), cap_year = as.integer(str_sub(ts, 1, 4)))
pat_fi <- "tekoäly\\w*|koneoppi\\w*|autonomis\\w+ ase\\w*"
get_year_fi <- function(txt) as.integer(str_match(str_sub(txt, 1, 250), "\\b\\d{2}\\.\\d{2}\\.(20[0-2][0-9])\\b")[, 2])
# Old-site items below id 11600 predate 2021 (checked on a calibration sample); keep newer ones.
fi_go <- fi_t2 |> mutate(id = suppressWarnings(as.integer(key))) |> filter(source == "news_new" | id >= 11600) |> select(url, fetch, source)
fi_h <- harvest3("Finland", fi_go, pat_fi, "\\bAI\\b", year_fn = get_year_fi, use_cap = FALSE)
# Fill years from any dd.mm.yyyy date in the first 2000 characters.
fi_h <- fi_h |> mutate(year = coalesce(year, as.integer(str_match(str_sub(text, 1, 2000), "\\b\\d{1,2}\\.\\d{1,2}\\.(20[0-2][0-9])")[, 2])))
saveRDS(fi_h, hfile("Finland"))

# ---- LITHUANIA ---------------------------------------------------------------
# kam.lt: captured root-level news pages (Lithuanian).
li <- request("https://web.archive.org/cdx/search/cdx") |>
  req_url_query(url = "kam.lt/*", output = "json", fl = "timestamp,original", filter = "statuscode:200",
                collapse = "urlkey", from = 2021, limit = 20000) |>
  req_user_agent(ua) |> req_timeout(300) |> req_retry(max_tries = 3) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
lu <- tibble(ts = li[-1, 1], u = li[-1, 2])
root <- lu |> filter(str_detect(u, "^https?://(www\\.)?kam\\.lt/[^/?#]+/?$"),
                     !str_detect(u, "wp-|kategorija|cdn-cgi|feed|^https?://(www\\.)?kam\\.lt/(en|lt)/?$"))
lt_t <- root |>
  mutate(clean = str_remove(u, "[?#].*$") |> str_replace("^http://", "https://") |> str_replace("//www\\.", "//") |> str_replace("/?$", "/")) |>
  arrange(ts) |> distinct(clean, .keep_all = TRUE) |>
  transmute(url = clean, fetch = paste0("https://web.archive.org/web/", ts, "id_/", u), source = "news_lt", cap_year = as.integer(str_sub(ts, 1, 4)))
pat_lt <- "dirbtin\\w+ intelekt\\w*|mašinin\\w+ mokym\\w+|autonomin\\w+ ginkl\\w*"
get_year_lt <- function(txt) as.integer(str_match(str_sub(txt, 1, 2000), "\\b(20[0-2][0-9])-\\d{2}-\\d{2}\\b")[, 2])
lt_h <- harvest3("Lithuania", lt_t, pat_lt, "\\bAI\\b|\\bDI\\b", year_fn = get_year_lt, use_cap = FALSE)
# After reading the undated AI pages by hand, four were NOT news items about
# the ministry (an address book, a personal profile, etc.) and are dropped; the
# rest get the year from the Lithuanian date format "2023 m. kovo 4".
drop_lt <- c("nacionalinis-koordinavimo-centras", "kiek-tavyje-partizano", "viceministre-orijana-masale", "nespausiu")
lt_h <- lt_h |> filter(!str_detect(url, paste(drop_lt, collapse = "|"))) |>
  mutate(year = coalesce(year, as.integer(str_match(str_sub(text, 1, 2500), "(20[0-2][0-9]) m\\. [[:alpha:]]+ \\d{1,2}")[, 2])))
saveRDS(lt_h, hfile("Lithuania"))

# ---- GREECE ------------------------------------------------------------------
# mod.mil.gr: captured root-level Greek news pages. (The ministry's other
# domain, ypetha.gr, has a self-signed security certificate and was left alone;
# TLS verification is never switched off.)
g <- request("https://web.archive.org/cdx/search/cdx") |>
  req_url_query(url = "mod.mil.gr/*", output = "json", fl = "timestamp,original",
                filter = c("statuscode:200", "mimetype:text/html"), collapse = "urlkey", from = 2021, limit = 60000, .multi = "explode") |>
  req_user_agent(ua) |> req_timeout(400) |> req_retry(max_tries = 3) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
gu <- tibble(ts = g[-1, 1], u = g[-1, 2])
gr_el <- gu |> filter(str_detect(u, "^https?://(www\\.)?mod\\.mil\\.gr/[^/?#]+/?$"),
                      !str_detect(u, "wp-|category|page|feed|cdn-cgi|^https?://(www\\.)?mod\\.mil\\.gr/(en|videos|photos|anakoinoseis[^/]*)/?$"))
gr_t <- gr_el |>
  mutate(clean = str_remove(u, "[?#].*$") |> str_replace("^http://", "https://") |> str_replace("//www\\.", "//") |> str_replace("/?$", "/")) |>
  arrange(ts) |> distinct(clean, .keep_all = TRUE) |>
  transmute(url = clean, fetch = paste0("https://web.archive.org/web/", ts, "id_/", u), source = "news_gr", cap_year = as.integer(str_sub(ts, 1, 4)))
pat_gr <- "τεχνητ\\w+ νοημοσ[υύ]ν\\w+|μηχανικ\\w+ μ[αά]θησ\\w+|αυτ[οό]νομ\\w+ [οό]πλ\\w+"
get_year_gr <- function(txt) as.integer(str_match(str_sub(txt, 1, 2000), "(?:\\b\\d{1,2} [[:alpha:]]+ |\\b\\d{1,2}/\\d{1,2}/)(20[0-2][0-9])\\b")[, 2])
gr_h <- harvest3("Greece", gr_t, pat_gr, "\\bAI\\b", year_fn = get_year_gr, use_cap = FALSE)
gr_h <- gr_h |> mutate(year = coalesce(year, as.integer(str_match(text, "\\b\\d{1,2} [[:alpha:]]+, (20[0-2][0-9])\\b")[, 2])))
saveRDS(gr_h, hfile("Greece"))

# ---- FRANCE ------------------------------------------------------------------
# defense.gouv.fr serves a JavaScript gate to automated requests, so the Archive
# copies of the "actualites" (news) pages are used. Only about one third of the
# archived copies are real article pages (the rest are the gate page); this is
# disclosed in the methods note.
pat_fr <- "intelligence artificielle|apprentissage automatique|armes? (l[ée]tale?s? )?autonomes?|syst[èe]mes? d.armes? l[ée]tal"
x <- request("https://web.archive.org/cdx/search/cdx") |>
  req_url_query(url = "defense.gouv.fr/actualites/*", output = "json", fl = "timestamp,original",
                filter = c("statuscode:200", "mimetype:text/html"), collapse = "urlkey", from = 2021, limit = 30000, .multi = "explode") |>
  req_user_agent(ua) |> req_timeout(400) |> req_retry(max_tries = 3) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
fa <- tibble(ts = x[-1, 1], u = x[-1, 2])
fr_go <- fa |>
  mutate(cl = u |> str_remove("[?#].*$") |> str_replace("^http://", "https://") |> str_replace("//defense", "//www.defense") |> str_remove("/$")) |>
  arrange(ts) |> distinct(cl, .keep_all = TRUE) |>
  filter(str_detect(u, "^https://"), str_detect(cl, "/actualites/[^/]+$")) |>
  transmute(url = cl, fetch = paste0("https://web.archive.org/web/", ts, "id_/", u), source = "actualites", cap_year = as.integer(str_sub(ts, 1, 4)))
fr_h <- harvest3("France", fr_go, pat_fr, "\\bIA\\b|\\bAI\\b", year_fn = get_year_fr)
# How many archived pages are real articles (chars >= 400)?
fr_h |> mutate(real = !failed & chars >= 400) |>
  summarise(pages = n(), real_pages = sum(real), ai_hits = sum(ai, na.rm = TRUE),
            hits_2021_on = sum(ai & year >= 2021, na.rm = TRUE), hits_undated = sum(ai & is.na(year), na.rm = TRUE)) |> print(width = Inf)

# ---- NORTH MACEDONIA (older website) -----------------------------------------
# The ministry's earlier site (root-level news pages) from the Archive, in
# Macedonian, Albanian and English.
o <- request("https://web.archive.org/cdx/search/cdx") |>
  req_url_query(url = "mod.gov.mk/*", output = "json", fl = "timestamp,original",
                filter = c("statuscode:200", "mimetype:text/html"), collapse = "urlkey", from = 2021, to = 2024, limit = 30000, .multi = "explode") |>
  req_user_agent(ua) |> req_timeout(300) |> req_retry(max_tries = 3) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
ou <- tibble(ts = o[-1, 1], u = o[-1, 2]) |> mutate(cl = str_remove(u, "[?#].*$")) |> distinct(cl, .keep_all = TRUE)
nm_old <- ou |> filter(str_detect(cl, "^https?://(www\\.)?mod\\.gov\\.mk/[^/]+/?$"),
                       !str_detect(cl, "wp-|category|tag|page|feed|find|/en/|/sq/|cdn-cgi|mod\\.gov\\.mk/(en|sq|mk-MK)/?$")) |>
  mutate(cl = str_replace(cl, "^http://", "https://") |> str_replace("//mod", "//www.mod") |> str_replace("/?$", "/")) |>
  distinct(cl, .keep_all = TRUE)
nm_t <- nm_old |> transmute(url = cl, fetch = paste0("https://web.archive.org/web/", ts, "id_/", u), source = "news_old_site", cap_year = as.integer(str_sub(ts, 1, 4)))
pat_nm <- "artificial intelligence|machine learning|autonomous weapon|inteligjenc\\w+ artificial\\w+|вештачк\\w+ интелигенц\\w+|машинско учење"
get_year_nm <- function(txt) as.integer(str_match(str_sub(txt, 1, 800), "\\b[[:alpha:]]+ \\d{1,2}, (20[0-2][0-9])\\b")[, 2])
nm_h <- harvest3("NorthMacedoniaOld", nm_t, pat_nm, "\\bAI\\b", year_fn = get_year_nm)

# ---- LUXEMBOURG (defence directorate site) -----------------------------------
# defense.gouvernement.lu: Archive copies of the news pages (2021 on) plus the
# site's current public RSS feed for anything newer. Addresses carry the year
# ("...%2B2023%2B..."), which is used as the publication year.
# (Earlier pulls of the whole-government site, harvest_Luxembourg.rds and
# harvest_LuxembourgGov.rds, were exploratory and are NOT used in the study.)
d <- request("https://web.archive.org/cdx/search/cdx") |>
  req_url_query(url = "defense.gouvernement.lu/*", output = "json", fl = "timestamp,original",
                filter = c("statuscode:200", "mimetype:text/html"), collapse = "urlkey", from = 2021, limit = 30000, .multi = "explode") |>
  req_user_agent(ua) |> req_timeout(300) |> req_retry(max_tries = 3) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
du <- tibble(ts = d[-1, 1], u = d[-1, 2]) |> mutate(cl = str_remove(u, "[?#].*$")) |> distinct(cl, .keep_all = TRUE)
rs <- request("https://defense.gouvernement.lu/fr/actualites.rss") |> req_user_agent(ua) |> req_perform() |> resp_body_string() |> read_xml()
it <- xml_find_all(rs, "//item")
pat_lu <- "intelligence artificielle|apprentissage automatique|armes? autonomes?|künstliche[nrms]? Intelligenz"
lu_a <- du |>
  filter(str_detect(cl, "defense\\.gouvernement\\.lu/fr/"),
         str_detect(cl, "actualites\\.gouvernement%2Bfr%2Bactualites|actualites\\.gouvernement2024%2Bfr%2Bactualites")) |>
  mutate(key = str_extract(cl, "(?<=toutes_actualites%2B).+$"), yr = as.integer(str_extract(key, "(?<=%2B)20\\d{2}"))) |>
  filter(yr >= 2021) |> arrange(ts) |> distinct(key, .keep_all = TRUE) |>
  transmute(url = cl, fetch = paste0("https://web.archive.org/web/", ts, "id_/", u), source = "defence_site_archive", key)
lu_r <- tibble(link = xml_text(xml_find_first(it, "link"))) |> filter(str_detect(link, "/fr/")) |>
  mutate(key = str_extract(link, "(?<=toutes_actualites%2B).+$")) |> filter(!key %in% lu_a$key) |>
  transmute(url = link, fetch = link, source = "defence_site_live", key)
lu_t <- bind_rows(lu_a, lu_r)
lu_h <- harvest3("LuxembourgDefence", lu_t, pat_lu, "\\bIA\\b|\\bAI\\b|\\bKI\\b", year_fn = \(t) NA_integer_)
lu_h <- lu_h |> mutate(year = as.integer(str_extract(url, "(?<=%2B)20\\d{2}(?=%2B)")))
saveRDS(lu_h, hfile("LuxembourgDefence"))
