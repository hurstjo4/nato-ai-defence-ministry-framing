# =============================================================================
# 05_date_fixes.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Some harvested pages mention AI but have no readable publication year. Where
#   an OFFICIAL source gives the date, fill it in. Nothing is guessed: a page
#   that cannot be dated from its own address or an official record stays
#   undated and goes to the second ("including undated pages") map.
#
#   Denmark     year is in the address:  /nyheder/2023/...
#   UK          GOV.UK's public content API returns "first_published_at".
#   Luxembourg  year is in the address:  ...%2B2023%2B...
#   Italy       cannot be dated (see note below); stays undated.
#
#   (Other countries were already fixed inside their own harvest script:
#    Montenegro in 03, Turkey/Canada/Finland/Lithuania/Greece in 04.)
#
# READS/WRITES  harvest_Denmark.rds, harvest_United Kingdom.rds,
#               harvest_LuxembourgDefence.rds  (each saved back with a year)
# =============================================================================

source("00_helpers.R")

# ---- Denmark: year from the web address --------------------------------------
dk <- readRDS(hfile("Denmark")) |>
  mutate(year = coalesce(as.integer(year), as.integer(str_extract(url, "(?<=/nyheder/)20\\d{2}"))))
saveRDS(dk, hfile("Denmark"))

# ---- United Kingdom: first-published year from the GOV.UK content API --------
# First, the cheap fix: some pages print "Published 4 March 2023" in the text.
uk <- readRDS(hfile("United Kingdom")) |>
  mutate(y2 = as.integer(str_match(text, "Published\\s+\\d{1,2} [A-Za-z]+ (20\\d{2})")[, 2]),
         year = coalesce(as.integer(year), y2))
# Then, for every AI page that is still undated, ask the API (1 request per
# second). https://www.gov.uk/<path> -> https://www.gov.uk/api/content/<path>
idx <- which(uk$ai %in% TRUE & is.na(uk$year))
for (i in idx) {
  j <- request(str_replace(uk$url[i], "https://www.gov.uk", "https://www.gov.uk/api/content")) |>
    req_user_agent(ua) |> req_timeout(60) |> req_error(is_error = \(r) FALSE) |> req_perform()
  if (resp_status(j) == 200) uk$year[i] <- as.integer(str_match(resp_body_string(j), '"first_published_at":"(\\d{4})')[, 2])
  Sys.sleep(1)
}
saveRDS(uk, hfile("United Kingdom"))

# ---- Luxembourg: year from the web address -----------------------------------
lx <- readRDS(hfile("LuxembourgDefence"))
lx$year <- coalesce(lx$year, as.integer(str_match(lx$url, "%2B(20\\d\\d)%2B")[, 2]))
saveRDS(lx, hfile("LuxembourgDefence"))

# ---- Italy: NOT dated (documented limitation) --------------------------------
# difesa.it page numbers do not follow the calendar, the pages carry no
# machine-readable date, the Internet Archive holds no copies, and the
# /primo-piano/ list returns "403 forbidden" (not bypassed). The 68 undated
# Italian AI pages therefore appear only on the second map.

# ---- Check: AI pages per country by year class -------------------------------
for (cn in c("Denmark", "United Kingdom", "LuxembourgDefence")) {
  d <- readRDS(hfile(cn))
  cat(cn, ": AI pages", sum(d$ai, na.rm = TRUE), "| dated 2021+", sum(d$ai & d$year >= 2021, na.rm = TRUE),
      "| undated", sum(d$ai & is.na(d$year), na.rm = TRUE), "\n")
}
