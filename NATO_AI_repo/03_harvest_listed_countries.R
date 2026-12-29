# =============================================================================
# 03_harvest_listed_countries.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Harvest the countries whose news items cannot be read from a sitemap and are
#   instead found by walking the site's own public "page 1, 2, 3 ..." news lists
#   (or an official search/feed). For each country the code:
#     1. requests the list pages politely (pause between requests; stops when a
#        list page adds nothing new);
#     2. keeps only addresses that look like news/press items;
#     3. hands the addresses to the harvesters (see 02_... for what they do).
#
#   Countries: Norway, Slovenia, Poland, Slovakia, Czechia, Latvia, Croatia,
#   Spain, Albania, Montenegro, Romania, United Kingdom, Bulgaria.
#
# READS   sitemap_urls.rds (only for context; not used by these countries)
# WRITES  harvest_<Country>.rds, one file per country
#
# GOOD-CITIZEN NOTES
#   - Only public list pages are requested, with 0.5-1 second pauses.
#   - robots.txt was checked for the Czech, Slovak and Hungarian sites; no
#     access controls were bypassed anywhere.
#   - UK pages come from the official GOV.UK search interface (an open API).
# =============================================================================

source("00_helpers.R")
results <- readRDS("sitemap_urls.rds")

# Small helper used by every summary below: the same set of counts per country.
summ <- function(d) d |> summarise(pages = n(), failed = sum(failed), ai_hits = sum(ai, na.rm = TRUE),
                                   hits_2021_on = sum(ai & year >= 2021, na.rm = TRUE),
                                   hits_undated = sum(ai & is.na(year), na.rm = TRUE),
                                   hits_pre2021 = sum(ai & year < 2021, na.rm = TRUE),
                                   median_chars = median(chars, na.rm = TRUE))

# ---- NORWAY ------------------------------------------------------------------
# The Ministry of Defence news list on regjeringen.no, pages 0-73.
no_pages <- paste0("https://www.regjeringen.no/no/aktuelt/flere-saker-fra-departementet/id2947373/?ownerid=380&page=", 0:73)
no_links <- map(no_pages, \(u) { Sys.sleep(0.5); get_links(u) }) |> unlist()
# Words in an address that mark NON-news sections (menus, calendar, video ...)
skip <- "/(nyheter|nett-tv|taler_artikler|kalender|pressekontakter|dialog-med-stortinget|einnsyn|jobb-i-departementene|svar-til-stortinget|flere-saker-fra-departementet)/"
no_t <- tibble(href = unique(no_links)) |>
  filter(str_detect(href, "^/no/aktuelt/[^/]+/id\\d+/?$"), !str_detect(href, skip)) |>
  transmute(url = paste0("https://www.regjeringen.no", href), source = "news")
stopifnot(nrow(no_t) > 300)
nor <- harvest2("Norway", no_t, "kunstig intelligens|maskinlæring|autonome våpen", "\\bKI\\b|\\bAI\\b")
summ(nor)

# ---- SLOVENIA ----------------------------------------------------------------
# News list for the Ministry of Defence (org 30) on gov.si, 20 items per page.
si_pages <- paste0("https://www.gov.si/novice/?org%5B0%5D=30&start=", seq(0, 1380, by = 20))
si_links <- map(si_pages, \(u) { Sys.sleep(0.5); get_links(u) }) |> unlist()
# Keep dated news addresses from 2021-2026 only.
si_t <- tibble(href = unique(si_links)) |>
  filter(str_detect(href, "^/novice/20[0-9]{2}-[0-9]{2}-[0-9]{2}-")) |>
  filter(str_detect(href, "^/novice/202[1-6]-")) |>
  transmute(url = paste0("https://www.gov.si", href), source = "news")
stopifnot(nrow(si_t) > 400)
svn <- harvest2("Slovenia", si_t,
                "umetn\\w+ inteligenc\\w+|strojn\\w+ učenj\\w+|avtonomn\\w+ oro\\w+", "\\bUI\\b|\\bAI\\b")
summ(svn)

# ---- POLAND ------------------------------------------------------------------
# News list of the Ministry of National Defence on gov.pl, pages 1-199.
pl_pages <- paste0("https://www.gov.pl/web/obrona-narodowa/aktualnosci5?page=", 1:199, "&size=10")
pl_links <- map(pl_pages, \(u) { Sys.sleep(0.5); get_links(u) }) |> unlist()
pl_t <- tibble(href = unique(str_remove(pl_links, "^https://www\\.gov\\.pl"))) |>
  filter(str_detect(href, "^/web/obrona-narodowa/[^/?#]+$"),
         !str_detect(href, "aktualnosci|kontakt|mapa-strony|deklaracja")) |>
  transmute(url = paste0("https://www.gov.pl", href), source = "news")
stopifnot(nrow(pl_t) > 500)
pol <- harvest2("Poland", pl_t,
                "sztuczn\\w+ inteligencj\\w+|uczeni\\w+ maszynow\\w+|autonomiczn\\w+ broni?|broń autonomiczn\\w+|broni autonomiczn\\w+",
                "\\bAI\\b")
summ(pol)

# ---- SLOVAKIA (three passes; each adds pages to the same file) ---------------
# Pass 1: crawl three public lists (press-release archive, press releases,
# news) page by page until a page adds nothing new.
sk_crawl <- function(base, max_pages = 400) {
  out <- list(); seen <- character()
  for (p in 0:max_pages) {
    u <- if (p == 0) base else paste0(base, "?page=", p)
    l <- get_links(u); Sys.sleep(0.5)
    items <- unique(l[str_detect(l, "^/[0-9]+-sk/[^/]+/$")])
    new <- setdiff(items, seen)
    if (p > 0 && length(new) == 0) break          # nothing new: the list has ended
    seen <- union(seen, items)
    out[[length(out) + 1]] <- tibble(page = p, href = items)
  }
  bind_rows(out)
}
sk_all <- bind_rows(
  sk_crawl("https://www.mosr.sk/41702-sk/archiv-tlacovych-sprav/") |> mutate(source = "press archive"),
  sk_crawl("https://www.mosr.sk/54416-sk/tlacove-spravy/") |> mutate(source = "press"),
  sk_crawl("https://www.mosr.sk/29066-sk/aktuality/") |> mutate(source = "news"))
# Links that appear on many list pages are menu links, so keep only addresses
# that appear on at most 2 list pages.
sk_t <- sk_all |>
  group_by(href) |> filter(n_distinct(page) <= 2) |> slice(1) |> ungroup() |>
  transmute(url = paste0("https://www.mosr.sk", href), source)
svk <- harvest2("Slovakia", sk_t,
                "umel\\w+ inteligenci\\w+|strojov\\w+ učeni\\w+|autonómn\\w+ zbra\\w+", "\\bAI\\b|\\bUI\\b")
summ(svk)

# Pass 2: the ministry's own public search box, one search per AI phrase.
sk_search <- function(term, max_pages = 100) {
  base <- paste0("https://www.mosr.sk/46068-sk/vysledky-vyhladavania/?search=", URLencode(term, reserved = TRUE))
  out <- list(); seen <- character()
  for (p in 0:max_pages) {
    u <- if (p == 0) base else paste0(base, "&page=", p)
    l <- get_links(u); Sys.sleep(0.5)
    items <- unique(l[str_detect(l, "^/[0-9]+-sk/[^/]+/$")])
    new <- setdiff(items, seen)
    if (p > 0 && length(new) == 0) break
    seen <- union(seen, items)
    out[[length(out) + 1]] <- tibble(term = term, page = p, href = items)
  }
  bind_rows(out)
}
terms <- c("umelá inteligencia", "umelej inteligencie", "umelú inteligenciu", "umelou inteligenciou",
           "strojové učenie", "autonómne zbrane", "AI")
sk_s <- map(terms, sk_search) |> bind_rows()
# Drop addresses that appear in every search (menu links) or on many pages.
sk_s2 <- sk_s |>
  group_by(href) |> filter(n_distinct(term) < length(terms), n_distinct(page) <= 3) |> slice(1) |> ungroup() |>
  transmute(url = paste0("https://www.mosr.sk", href), source = "search")
sk_new <- sk_s2 |> filter(!url %in% readRDS(hfile("Slovakia"))$url)   # only pages not yet harvested
svk <- harvest2("Slovakia", sk_new,
                "umel\\w+ inteligenci\\w+|strojov\\w+ učeni\\w+|autonómn\\w+ zbra\\w+", "\\bAI\\b|\\bUI\\b")

# Pass 3: the current "aktuality" (news) list and the press archive, walked page
# by page; stops when two pages in a row are empty or ids fall below 46500.
# This pass reads the year from the top of the page text only (no address
# fallback), so it uses its own year function.
get_year_sk <- function(url, txt) { yrs <- as.integer(str_extract_all(str_sub(txt, 1, 300), "\\b20[0-2][0-9]\\b")[[1]]); yrs <- yrs[!is.na(yrs) & yrs <= 2026]; if (length(yrs) > 0) yrs[1] else NA_integer_ }
sk_pages <- function(base, max_pages = 600) {
  get <- \(p) { Sys.sleep(1); tryCatch(peek(paste0("https://www.mosr.sk", base, "?page=", p))$href, error = \(e) character()) }
  p0 <- get(0); p1 <- get(1); menu <- intersect(p0, p1); out <- list(); empty <- 0   # links on page 0 AND 1 = menu
  for (p in 0:max_pages) {
    h <- if (p == 0) p0 else if (p == 1) p1 else get(p)
    it <- setdiff(h[str_detect(h, "^(https://www\\.mosr\\.sk)?/\\d+-sk/[^/?#]+/?$")], menu) |> str_remove("^https://www\\.mosr\\.sk")
    ids <- as.integer(str_extract(it, "\\d+")); out[[length(out) + 1]] <- it
    message(base, " page ", p, ": ", length(it), " items")
    if (length(it) == 0) { empty <- empty + 1; if (empty >= 2) break } else { empty <- 0; if (max(ids, na.rm = TRUE) < 46500) break } }
  unique(unlist(out)) }
sk_a <- sk_pages("/54297-sk/aktuality/"); sk_b <- sk_pages("/41702-sk/archiv-tlacovych-sprav/")
sk_new <- tibble(url = paste0("https://www.mosr.sk", unique(c(sk_a, sk_b)))) |> mutate(fetch = url, source = "news_list")
pat_sk <- "umel\\w+ inteligenci\\w+|strojov\\w+ učeni\\w+|autonómn\\w+ zbra\\w+"
sk_h <- harvest3("Slovakia", sk_new, pat_sk, "\\bAI\\b|\\bUI\\b", year_fn = \(t) get_year_sk("", t))

# ---- CZECHIA -----------------------------------------------------------------
# News list (pgid 304), pages 1-1081 (the site's robots.txt was read first).
cz_pages <- paste0("https://www.mo.gov.cz/scripts/detail.php?pgid=304&conn=9687&pg=", 1:1081)
cz_links <- map(cz_pages, \(u) { Sys.sleep(0.5); get_links(u) }) |> unlist()
cz_t <- tibble(href = unique(cz_links)) |>
  filter(str_detect(href, "^/informacni-servis/zpravodajstvi/[^/]+/$")) |>
  transmute(url = paste0("https://www.mo.gov.cz", href), source = "news")
stopifnot(nrow(cz_t) > 1000)
cze <- harvest2("Czechia", cz_t,
                "uměl\\w+ inteligenc\\w+|strojov\\w+ učen\\w+|autonomn\\w+ zbra\\w+", "\\bAI\\b|\\bUI\\b")
summ(cze)

# ---- LATVIA ------------------------------------------------------------------
# News list pages 0-872, read in parallel (links_par).
lv_l <- links_par(paste0("https://www.mod.gov.lv/lv/zinas?page=", 0:872))
lv_t <- tibble(page = rep(seq_along(lv_l), lengths(lv_l)), href = unlist(lv_l)) |>
  filter(str_detect(href, "^/lv/zinas/[^/?#]+$")) |>
  group_by(href) |> filter(n_distinct(page) <= 2) |> slice(1) |> ungroup() |>   # drop repeated menu links
  transmute(url = paste0("https://www.mod.gov.lv", href), source = "news")
stopifnot(nrow(lv_t) > 2000)
lat <- harvest2("Latvia", lv_t,
                "mākslīg\\w+ intelekt\\w+|mašīnmācī\\w+|autonom\\w+ ieroč\\w+", "\\bAI\\b")
summ(lat)

# ---- CROATIA -----------------------------------------------------------------
# Three categories (news, press releases, announcements), ~600 list pages each.
cat_pages <- function(cat, n) paste0("https://www.morh.hr/kategorija/vijesti-najave-priopcenja/", cat, "/",
                                     c("", paste0("page/", 2:n, "/")))
hr_pages <- c(cat_pages("vijesti", 599), cat_pages("priopcenja", 600), cat_pages("najave", 600))
hr_l <- links_par(hr_pages)
hr_t <- tibble(page = rep(seq_along(hr_l), lengths(hr_l)), href = unlist(hr_l)) |>
  mutate(href = str_remove(href, "^https://www\\.morh\\.hr")) |>
  filter(str_detect(href, "^/[^/?#]+/$"), !str_detect(href, "^/(kategorija|page|o-ministarstvu|kontakt)/")) |>
  group_by(href) |> filter(n_distinct(page) <= 2) |> slice(1) |> ungroup() |>
  transmute(url = paste0("https://www.morh.hr", href), source = "news")
stopifnot(nrow(hr_t) > 1000)
hrv <- harvest2("Croatia", hr_t,
                "umjetn\\w+ inteligencij\\w+|strojn\\w+ učenj\\w+|autonomn\\w+ oružj\\w+", "\\bUI\\b|\\bAI\\b")
summ(hrv)

# ---- SPAIN -------------------------------------------------------------------
# The press-note archive is organised by month: .../notasPrensa/<year>/<month>/
es_months <- paste0("https://www.defensa.gob.es/gabinete/notasPrensa/", rep(2021:2026, each = 12), "/", sprintf("%02d", 1:12), "/")
es_l <- links_par(es_months)
es_t <- tibble(page = rep(es_months, lengths(es_l)), href = unlist(es_l)) |>
  mutate(url = map2_chr(href, page, \(h, p) xml2::url_absolute(h, p))) |>   # make relative links absolute
  filter(str_detect(url, "/gabinete/notasPrensa/20[0-9]{2}/[0-9]{2}/DGC[-_][^/]+\\.html$")) |>
  distinct(url) |> mutate(source = "press")
stopifnot(nrow(es_t) > 500)
esp <- harvest2("Spain", es_t,
                "inteligencia artificial|aprendizaje autom[aá]tico|armas aut[oó]nomas", "\\bIA\\b|\\bAI\\b")
summ(esp)

# ---- ALBANIA -----------------------------------------------------------------
# Two lists: news ("lajme", 5 items per step) and press statements
# ("deklarata-per-shtyp", 7 per step), read with ?start=<offset>.
al_crawl <- function(base, step, max_pages = 400) {
  out <- list(); seen <- character()
  for (i in 0:max_pages) {
    l <- get_links(paste0(base, "?start=", i * step)); Sys.sleep(0.5)
    items <- unique(l[str_detect(l, "/[0-9]{3,5}-[^/]+$")])
    if (i > 0 && length(setdiff(items, seen)) == 0) break
    seen <- union(seen, items)
    out[[length(out) + 1]] <- tibble(page = i, href = items)
  }
  bind_rows(out)
}
al_all <- bind_rows(
  al_crawl("https://www.mod.gov.al/newsroom/lajme", 5) |> mutate(source = "news"),
  al_crawl("https://www.mod.gov.al/newsroom/deklarata-per-shtyp", 7) |> mutate(source = "press"))
al_t <- al_all |> group_by(href) |> filter(n_distinct(page) <= 2) |> slice(1) |> ungroup() |>
  transmute(url = paste0("https://www.mod.gov.al", href), source)
stopifnot(nrow(al_t) > 300)
alb <- harvest2("Albania", al_t,
                "inteligjenc\\w+ artificial\\w+|mësim\\w+ (i |e )?makin\\w+|arm\\w+ autonom\\w+", "\\bAI\\b|\\bIA\\b")
summ(alb)

# ---- MONTENEGRO --------------------------------------------------------------
# Ministry of Defence news on gov.me (organisation 12), read page by page.
mn_base <- "https://www.gov.me/vijesti?sort=published_at&ou=12&at=1&at=10"
out <- list(); seen <- character()
for (i in 0:600) {
  l <- get_links(if (i == 0) mn_base else paste0(mn_base, "&page=", i)); Sys.sleep(0.5)
  items <- unique(l[str_detect(l, "^/clanak/")])
  if (i > 1 && length(setdiff(items, seen)) == 0) break
  seen <- union(seen, items)
  out[[length(out) + 1]] <- tibble(page = i, href = items)
}
mn_t <- bind_rows(out) |>
  group_by(href) |> filter(n_distinct(page) <= 2) |> slice(1) |> ungroup() |>
  transmute(url = paste0("https://www.gov.me", href), source = "news")
stopifnot(nrow(mn_t) > 300)
mne <- harvest2("Montenegro", mn_t,
                "v(je|e)štačk\\w+ inteligencij\\w+|umjetn\\w+ inteligencij\\w+|mašinsk\\w+ učenj\\w+|autonomn\\w+ oružj\\w+", "\\bAI\\b")
# Montenegrin pages print "Objavljeno: dd. mm. yyyy"; use it to fill missing years.
mn <- readRDS(hfile("Montenegro")) |>
  mutate(year = coalesce(as.integer(year),
                         as.integer(str_match(str_sub(text, 1, 1500), "Objavljeno:\\s*\\d{1,2}\\.\\s?\\d{1,2}\\.\\s?(20\\d{2})")[, 2])))
saveRDS(mn, hfile("Montenegro"))

# ---- ROMANIA -----------------------------------------------------------------
# Press releases are numbered; ids 16700-19523 were requested one by one
# (the sitemap was empty and the list page offered no paging).
ro_t <- tibble(url = paste0("https://www.mapn.ro/cpresa/", 16700:19523, "_a"), source = "press")
pat_ro <- "inteligen\\w+ artificial\\w+|înv\\w+ automat\\w+|arm\\w+ autonom\\w+"
ro_h <- harvest2("Romania", ro_t, pat_ro, "\\bAI\\b|\\bIA\\b")
summ(ro_h)

# ---- UNITED KINGDOM ----------------------------------------------------------
# Official GOV.UK search interface (open API): Ministry of Defence news stories
# and press releases from 2021-01-01, 100 per request.
uk_get <- function(start) {
  req <- request("https://www.gov.uk/api/search.json") |> req_user_agent(ua) |> req_timeout(60) |>
    req_url_query(filter_organisations = "ministry-of-defence", count = 100, start = start,
                  order = "public_timestamp", fields = "link,public_timestamp",
                  filter_public_timestamp = "from:2021-01-01") |>
    req_url_query(filter_content_store_document_type = c("news_story", "press_release"), .multi = "explode")
  resp_body_json(req_perform(req))
}
uk_rows <- list(); s <- 0
repeat {
  js <- uk_get(s)
  if (length(js$results) == 0) break
  uk_rows[[length(uk_rows) + 1]] <- tibble(link = map_chr(js$results, "link"))
  s <- s + 100; Sys.sleep(0.5)
  if (s >= js$total) break
}
uk_t <- bind_rows(uk_rows) |> distinct(link) |>
  transmute(url = paste0("https://www.gov.uk", link), source = "news")
stopifnot(nrow(uk_t) > 1000)
ukk <- harvest2("United Kingdom", uk_t, "artificial intelligence|machine learning|autonomous weapons?", "\\bAI\\b")
summ(ukk)     # UK years that are still missing are filled in 05_date_fixes.R

# ---- BULGARIA ----------------------------------------------------------------
# news pages are numbered /news5800 ... /news9766. Pages have no printed date,
# so the date is recovered from the page itself (see hexdate / bdate below).
# getb(): the article body is the <div class="col-12 col-md-10 offset-md-1">.
getb <- function(h) read_html(h) |> html_element(xpath = "//div[@class='col-12 col-md-10 offset-md-1']") |> html_text2() |> str_squish()
# hexdate(): a file name inside the page ("news/<8 hex digits>...") begins with
# a Unix time stamp written in hexadecimal; convert it to a date.
hexdate <- function(h) { x <- str_match(h, "news/([0-9a-f]{8})[0-9a-f]{5}")[, 2]; as.Date(as.POSIXct(strtoi(x, 16L), origin = "1970-01-01", tz = "UTC")) }
# bdate(): prefer a gallery path such as galleries/2023/20230412 (a real date);
# otherwise fall back on hexdate().
bdate <- function(h) { g <- str_match(h, "galleries/20\\d\\d/(20\\d{6})")[, 2]
                       if (!is.na(g)) as.Date(g, "%Y%m%d") else hexdate(h) }
pat_bg <- "изкуствен\\w* интелект\\w*|машинно обучение|автономн\\w+ оръжи\\w+"
bg_t <- tibble(url = paste0("https://www.mod.bg/news", 5800:9766), source = "news")
bg_h <- harvest4("Bulgaria", bg_t, pat_bg, "\\bAI\\b|\\bИИ\\b", getb, bdate)
bg_h |> summarise(pages = n(), failed = sum(failed), ai_hits = sum(ai, na.rm = TRUE),
                  hits_2021_on = sum(ai & year >= 2021, na.rm = TRUE), hits_undated = sum(ai & is.na(year), na.rm = TRUE),
                  hits_pre2021 = sum(ai & year < 2021, na.rm = TRUE), median_chars = median(chars, na.rm = TRUE))
