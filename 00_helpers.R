# =============================================================================
# 00_helpers.R
# -----------------------------------------------------------------------------
# PURPOSE
#   The shared tools used by every country harvest. Load this file first with
#       source("00_helpers.R")
#   It only DEFINES things (settings and functions); running it downloads nothing.
#
# REQUIRES (install once with install.packages(...)):
#   tidyverse, httr2 (web requests), rvest and xml2 (read web pages)
#
# GOOD-CITIZEN RULES BUILT INTO HOW THESE ARE USED
#   - Only public pages are requested, a few at a time, with a pause between
#     batches (the `workers` and `pause` settings below).
#   - robots.txt and access controls are respected; blocked sites are NOT forced.
#     Where a site refuses automated access, the pages are taken from the
#     Internet Archive (web.archive.org copies of the same public page),
#     an official feed, or collected by hand.
# =============================================================================

library(tidyverse)
library(httr2)
library(rvest)
library(xml2)

# ---- hfile(): where each country's harvest file lives ------------------------
# Harvest files are kept in harvest/<region>/harvest_<country>.rds.
# Every harvester and every script that reads or saves a harvest uses this.
region_of <- c(
  Estonia = "Baltic", Latvia = "Baltic", Lithuania = "Baltic",
  Denmark = "Nordic", Finland = "Nordic", Norway = "Nordic", Sweden = "Nordic",
  Czechia = "Central_Eastern", Hungary = "Central_Eastern", Poland = "Central_Eastern",
  Slovakia = "Central_Eastern", Romania = "Central_Eastern", Bulgaria = "Central_Eastern",
  Albania = "Balkans", Croatia = "Balkans", Montenegro = "Balkans", Slovenia = "Balkans",
  `North Macedonia` = "Balkans", NorthMacedoniaOld = "Balkans",
  Belgium = "Western", France = "Western", Germany = "Western", Netherlands = "Western",
  `United Kingdom` = "Western", Luxembourg = "Western", LuxembourgDefence = "Western",
  LuxembourgGov = "Western",
  Greece = "Southern", Italy = "Southern", Portugal = "Southern", Spain = "Southern",
  Turkey = "Southern",
  Canada = "North_America", `United States` = "North_America")
hfile <- function(cn) {
  region <- unname(region_of[cn]); if (is.na(region)) region <- "Other"
  dir.create(file.path("harvest", region), recursive = TRUE, showWarnings = FALSE)
  file.path("harvest", region, paste0("harvest_", cn, ".rds"))
}

# ---- ua: the "browser name" sent with every request --------------------------
# Web servers see this label. It is a standard desktop-browser label: the requests
# were NOT labelled as a research crawler. This is disclosed in README.md and the
# paper's methods note. robots.txt and access controls were still respected.
ua <-
"Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"

# ---- page_text(): turn raw HTML into clean readable text ---------------------
# Input : the HTML of one page (a long string).
# Output: the page's main text as one line (extra spaces squeezed), or NA if the
#         page could not be read.
page_text <-
function(html) {
    # Try to parse the HTML; if it is broken, return NA instead of crashing.
    doc <- tryCatch(read_html(html), error = function(e) NULL)
    if (is.null(doc)) return(NA_character_)
    # Remove menus, footers, side bars, scripts and styles so that only the
    # article body is left (menus repeat on every page and would add noise).
    xml_remove(xml_find_all(doc, "//nav|//footer|//aside|//script|//style"))
    # Take the text of the first of these that exists: <main>, <article>, <body>.
    for (sel in c("main", "article", "body")) {
        nd <- html_element(doc, sel)
        if (!inherits(nd, "xml_missing")) return(str_squish(html_text2(nd)))
    }
    NA_character_
}

# ---- harvest3(): download a list of pages and flag the ones that mention AI ---
# cn       : country name, used for the save file (harvest_<cn>.rds)
# targets  : table with columns  url (the page's real address),
#            fetch (the address actually requested, which differs from url when
#            the copy comes from the Internet Archive) and source (page type)
# pat      : regular expression of AI terms in the country's language(s)
# abbr     : regular expression for abbreviations such as AI / IA / KI
#            (matched case-sensitively so "ai" inside words does not count)
# year_fn  : function that reads the publication year from the page text
# use_cap  : TRUE = if no year is found on the page, use the year the Archive
#            captured it (cap_year); FALSE = leave the year missing
# workers  : how many pages to request at the same time (kept small = polite)
# chunk    : how many pages to fetch before saving progress to disk
# pause    : seconds to wait between chunks
#
# RESUMABLE: pages already saved in harvest/<region>/harvest_<cn>.rds are skipped, so if the run
# stops (internet drops, laptop sleeps) just run it again and it continues.
harvest3 <-
function(cn, targets, pat, abbr, year_fn, use_cap = FALSE, workers = 2, chunk = 100, pause = 3) {
    file <- hfile(cn)
    # Load earlier progress if the file exists; keep only the successful pages
    # so failed pages are retried.
    done <- if (file.exists(file)) readRDS(file) else tibble(url = character())
    if (nrow(done) > 0 && "failed" %in% names(done)) done <- done |> filter(!failed)
    # Pages still to fetch = everything not already done.
    todo <- targets |> filter(!url %in% done$url)
    message(cn, ": ", nrow(todo), " pages to fetch")
    if (nrow(todo) == 0) return(done)
    # Work through the to-do list one chunk at a time.
    for (i in split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / chunk))) {
        ch <- todo[i, ]
        # Build one request per page (90 s time limit, one automatic retry).
        reqs <- map(ch$fetch, \(u) request(u) |> req_user_agent(ua) |> req_timeout(90) |> req_retry(max_tries = 2))
        # Send them, `workers` at a time; on_error = "continue" means one bad
        # page does not stop the others.
        resps <- req_perform_parallel(reqs, max_active = workers, on_error = "continue", progress = FALSE)
        # Turn each response into clean text (NA if the request failed).
        txt <- map_chr(resps, \(r) { if (!inherits(r, "httr2_response")) return(NA_character_)
            page_text(tryCatch(resp_body_string(r), error = function(e) "")) })
        # If the page came from the Archive, the address holds a 14-digit
        # capture timestamp; its first 4 digits are the capture year.
        cap_year <- as.integer(str_sub(str_match(ch$fetch, "/web/(\\d{14})id_")[, 2], 1, 4))
        # Year read from the page text by the country's own year function.
        ty <- map_int(txt, \(t) if (is.na(t)) NA_integer_ else as.integer(year_fn(t)))
        # One row per page: did it fail, how long is it, what year, does it
        # mention AI. The full text is kept ONLY for AI pages (saves space).
        new <- ch |> transmute(url, source, failed = is.na(txt), chars = nchar(txt),
                               year = if (use_cap) coalesce(ty, cap_year) else ty, cap_year,
                               ai = if_else(is.na(txt), NA, str_detect(txt, regex(pat, ignore_case = TRUE)) | str_detect(txt, abbr)),
                               defence = TRUE, text = if_else(ai %in% TRUE, txt, NA_character_))
        # Add to what we have and save after EVERY chunk, then wait politely.
        done <- bind_rows(done, new); saveRDS(done, file)
        message(cn, ": ", nrow(done), " pages done"); Sys.sleep(pause)
    }
    done
}

# ---- French example: AI search terms and a year reader -----------------------
# pat_fr: French phrases for AI (artificial intelligence, machine learning,
#         autonomous / lethal weapons).
pat_fr <-
"intelligence artificielle|apprentissage automatique|armes? (l[ée]tale?s? )?autonomes?|syst[èe]mes? d.armes? l[ée]tal"
# get_year_fr(): finds "publié le 12 mars 2023" in the first 1500 characters
# and returns the year (2023). Returns NA if that wording is not there.
get_year_fr <-
function(txt) as.integer(str_match(str_sub(txt, 1, 1500), "(?i)publi[ée] le\\s*:?\\s*\\d{1,2}(?:er)? [[:alpha:]éû]+ (20[0-2][0-9])")[, 2])

# ---- Small checking tools used while building each harvest -------------------
# chk(u): download one page and show its text length and first 160 characters,
#         to see whether page_text() is picking up the real article.
chk <-
function(u) { h <- request(u) |> req_user_agent(ua) |> req_timeout(45) |> req_perform() |> resp_body_string(); tibble(u = u, chars = nchar(page_text(h)), start = str_sub(page_text(h), 1, 160)) }
# t1(u): request a page once and report only the status code and size (e.g.
#        "200 52429 chars" or "403 ..."). Never stops on an error.
t1 <-
\(u) tryCatch({ r <- request(u) |> req_user_agent(ua) |> req_timeout(30) |> req_error(is_error = \(r) FALSE) |> req_perform(); paste(resp_status(r), nchar(resp_body_string(r)), "chars") }, error = \(e) conditionMessage(e))
# peek(u): list all the links on one page, to see how a site is organised.
peek <-
function(u) { r <- request(u) |> req_user_agent(ua) |> req_timeout(45) |> req_perform(); tibble(href = read_html(resp_body_string(r)) |> html_elements("a") |> html_attr("href")) |> filter(!is.na(href)) |> distinct() }

# =============================================================================
# MORE SHARED TOOLS (added from the console history of the actual runs)
# =============================================================================

# ---- get_links(): all links on ONE page -------------------------------------
# Returns a character vector of unique link addresses (href) on the page, or an
# empty vector if the page cannot be loaded. Used to walk through "page 1, 2,
# 3 ..." lists of news items.
get_links <- function(u) {
  r <- tryCatch(request(u) |> req_user_agent(ua) |> req_timeout(45) |> req_perform(), error = function(e) NULL)
  if (is.null(r)) return(character())
  read_html(resp_body_string(r)) |> html_elements("a") |> html_attr("href") |> na.omit() |> unique()
}

# ---- links_par(): links on MANY pages, three requests at a time --------------
# Same idea as get_links() but faster: it requests the list pages in parallel
# (3 at once, in chunks of 150, with a 1 second pause between chunks).
links_par <- function(urls) {
  out <- list()
  for (ch in split(urls, ceiling(seq_along(urls) / 150))) {
    reqs <- map(ch, \(u) request(u) |> req_user_agent(ua) |> req_timeout(45))
    resps <- req_perform_parallel(reqs, max_active = 3, on_error = "continue", progress = FALSE)
    out <- c(out, map(resps, \(r) {
      if (!inherits(r, "httr2_response")) return(character())
      read_html(tryCatch(resp_body_string(r), error = function(e) "<html></html>")) |>
        html_elements("a") |> html_attr("href") |> na.omit() |> unique()
    }))
    Sys.sleep(1)
  }
  out
}

# ---- make_targets(): pick one country's news addresses out of the sitemap ----
# `results` (made in 01_sitemaps.R) holds every address from the country's
# sitemap. This keeps the ones whose address matches `url_pat` and labels them.
make_targets <- function(cn, url_pat, source) {
  tibble(url = unique(results$url[results$country == cn & str_detect(results$url, url_pat)]),
         source = source)
}

# ---- urls_for(): same idea, returns just the address list --------------------
# `exclude` optionally drops addresses that match another pattern (e.g. "/en/").
urls_for <- function(cn, url_pat, exclude = NULL) {
  u <- results |> filter(country == cn, str_detect(url, url_pat)) |> pull(url)
  if (!is.null(exclude)) u <- u[!str_detect(u, exclude)]
  unique(u)
}

# ---- fetch_item(): download ONE page and return its main text (first version)-
# Used by harvest() below. Removes menus, footers, scripts; prefers <main>,
# then <article>, then <body>. On any error returns NA text.
fetch_item <- function(u) {
  Sys.sleep(0.5)
  tryCatch({
    page <- request(u) |> req_user_agent(ua) |> req_timeout(30) |> req_perform() |> resp_body_html()
    html_elements(page, "nav, footer, aside, script, style") |> xml_remove()
    node <- html_element(page, "main")
    if (inherits(node, "xml_missing")) node <- html_element(page, "article")
    if (inherits(node, "xml_missing")) node <- html_element(page, "body")
    tibble(url = u, text = html_text2(node))
  }, error = \(e) tibble(url = u, text = NA_character_))
}

# ---- get_year(): publication year for the first-generation harvests ----------
# Looks for a year in the address (e.g. /2023/05/), then a numeric date in the
# text (12.03.2023), then a written date (12 March 2023). NA if none found.
get_year <- function(url, txt) {
  y <- str_match(url, "/(20\\d{2})[-/]?\\d{2}")[, 2]
  if (is.na(y)) y <- str_match(txt, "\\b\\d{1,2}[./-]\\d{1,2}[./-](20\\d{2})\\b")[, 2]
  if (is.na(y)) y <- str_match(txt, "\\b\\d{1,2}\\.?\\s+\\p{L}{3,12}\\s+(20\\d{2})\\b")[, 2]
  as.integer(y)
}

# ---- harvest(): first-generation harvester (Netherlands, Estonia, Sweden, Italy)
# Fetches pages one at a time (fetch_item), 200 per chunk, saving after each chunk.
# defence_pat: for sites that mix several ministries (Sweden) - a text pattern
# that a page must contain to count as a defence-ministry page.
harvest <- function(cn, urls, pat, defence_pat = NULL) {
  file <- hfile(cn)
  done <- if (file.exists(file)) readRDS(file) else tibble(url = character(), text = character(),
                                                          year = integer(), ai = logical(), defence = logical())
  todo <- setdiff(urls, done$url)
  message(cn, ": ", length(todo), " pages to fetch")
  for (ch in split(todo, ceiling(seq_along(todo) / 200))) {
    new <- map(ch, fetch_item) |> list_rbind() |>
      mutate(year = map2_int(url, text, get_year),
             ai = str_detect(text, regex(pat, ignore_case = TRUE)) | str_detect(text, "\\bAI\\b"),
             defence = if (is.null(defence_pat)) TRUE else str_detect(text, defence_pat),
             text = if_else(ai %in% TRUE, text, NA_character_))
    done <- bind_rows(done, new)
    saveRDS(done, file)
    message(cn, ": ", nrow(done), " pages done")
  }
  done
}

# ---- get_year2(): year from the top of the page text, then the address -------
get_year2 <- function(url, txt) {
  yrs <- as.integer(str_extract_all(str_sub(txt, 1, 300), "\\b20[0-2][0-9]\\b")[[1]])
  yrs <- yrs[!is.na(yrs) & yrs <= 2026]
  if (length(yrs) > 0) return(yrs[1])
  as.integer(str_match(url, "/(20[0-2][0-9])[-/]?\\d{2}")[, 2])
}

# ---- harvest2(): second-generation harvester (the workhorse) -----------------
# targets: table with url and source. Downloads 3 pages at a time, 150 per
# chunk, saves after each chunk, 1 s pause. Year comes from get_year2().
harvest2 <- function(cn, targets, pat, abbr) {
  file <- hfile(cn)
  done <- if (file.exists(file)) readRDS(file) else tibble()
  todo <- targets |> filter(!url %in% done$url)
  message(cn, ": ", nrow(todo), " pages to fetch")
  if (nrow(todo) == 0) return(done)
  for (i in split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / 150))) {
    ch <- todo[i, ]
    reqs <- map(ch$url, \(u) request(u) |> req_user_agent(ua) |> req_timeout(45))
    resps <- req_perform_parallel(reqs, max_active = 3, on_error = "continue", progress = FALSE)
    txt <- map_chr(resps, \(r) {
      if (!inherits(r, "httr2_response")) return(NA_character_)
      page_text(tryCatch(resp_body_string(r), error = function(e) ""))
    })
    new <- ch |> mutate(
      failed  = is.na(txt),
      chars   = nchar(txt),
      year    = map2_int(url, txt, get_year2),
      ai      = if_else(failed, NA, str_detect(txt, regex(pat, ignore_case = TRUE)) | str_detect(txt, abbr)),
      defence = TRUE,
      text    = if_else(ai %in% TRUE, txt, NA_character_))
    done <- bind_rows(done, new)
    saveRDS(done, file)
    message(cn, ": ", nrow(done), " pages done")
    Sys.sleep(1)
  }
  done
}

# ---- harvest4(): harvester for sites with their own text and date readers ----
# text_fn(html) returns the article text; date_fn(html) returns its date.
# Used where the generic page_text()/year readers do not work (Bulgaria, and
# Turkey's live news list).
harvest4 <- function(cn, targets, pat, abbr, text_fn, date_fn, workers = 3, chunk = 150, pause = 1) {
  file <- hfile(cn)
  done <- if (file.exists(file)) readRDS(file) else tibble(url = character())
  todo <- targets |> filter(!url %in% done$url)
  message(cn, ": ", nrow(todo), " pages to fetch")
  if (nrow(todo) == 0) return(done)
  for (i in split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / chunk))) {
    ch <- todo[i, ]
    reqs <- map(ch$url, \(u) request(u) |> req_user_agent(ua) |> req_timeout(45))
    resps <- req_perform_parallel(reqs, max_active = workers, on_error = "continue", progress = FALSE)
    html <- map_chr(resps, \(r) if (inherits(r, "httr2_response")) tryCatch(resp_body_string(r), error = \(e) NA_character_) else NA_character_)
    txt <- map_chr(html, \(h) if (is.na(h)) NA_character_ else text_fn(h))
    dt <- as.Date(map_dbl(html, \(h) if (is.na(h)) NA_real_ else as.numeric(date_fn(h))), origin = "1970-01-01")
    new <- ch |> transmute(url, source, failed = is.na(txt), chars = nchar(txt), date = dt,
                           year = as.integer(format(dt, "%Y")),
                           ai = if_else(is.na(txt), NA, str_detect(txt, regex(pat, ignore_case = TRUE)) | str_detect(txt, abbr)),
                           defence = TRUE, text = if_else(ai %in% TRUE, txt, NA_character_))
    done <- bind_rows(done, new); saveRDS(done, file)
    message(cn, ": ", nrow(done), " pages done"); Sys.sleep(pause)
  }
  done
}

# ---- Year readers shared by several countries --------------------------------
# US / Canada style dates such as "Mar. 4, 2024" in the first 1500 characters.
get_year_us <- function(txt) {
  m <- str_match(str_sub(txt, 1, 1500),
                 "(Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)[a-z]*\\.? +\\d{1,2}, +(20[0-2][0-9])")[, 3]
  as.integer(m)
}
