# =============================================================================
# 12_figures.R
# Builds every figure for the paper from the classifier output.
#
# READS   results/sentences_scored.rds   (from 11_classifier.R)
#         sentences_en.rds               (page address for every sentence)
# WRITES  figures/*.png (300 dpi) and figures/*.svg (vector)
#         results/figure_scores_main.csv, results/figure_scores_with_undated.csv
#
# FIGURES
#   fig1_map_nato.*         share of AI sentences that are supportive: Europe map with a North America inset
#   fig1b_map_with_undated.*  same, but undated pages are included
#   fig2_support_caution.*  supportive and cautious share per country, 95% intervals
#   fig3_topic_mix.*        what the AI sentences are about, per country
#   fig4_caution_by_topic.* share cautious within each topic, 95% intervals
#   fig5_topic_by_region.*  topic mix pooled by region
#
# RULES BUILT IN
#   - A country is coloured only if it has at least 10 AI pages dated 2021+.
#     10-12 pages get a dagger (low confidence).
#   - Grey (#b3b3b3) = below the cutoff. Two legend labels:
#       "Fewer than 10 AI pages"  and  "Not enough data".
#   - 95% intervals come from resampling whole PAGES (same method as 11_classifier.R).
#   - Colours: topics use the first three slots of a colour-blind-checked palette
#     (blue, orange, aqua); the map uses a red (low) to green (high) ramp.
#
# FIRST-TIME SETUP (once, in the R console):
#   install.packages(c("tidyverse", "sf", "rnaturalearth", "rnaturalearthdata", "ggnewscale", "svglite", "patchwork"))
#
# =============================================================================

library(tidyverse)
library(sf)
library(rnaturalearth)
library(ggnewscale)
library(patchwork)
sf::sf_use_s2(FALSE)

# ---- 0. SETTINGS ---------------------------------------------------------------
proj        <- getwd()   # run from the project folder (open the .Rproj file)
res         <- file.path(proj, "results")
fig_dir     <- file.path(proj, "figures")
dir.create(fig_dir, showWarnings = FALSE)
file_scored <- file.path(res, "sentences_scored.rds")
file_all    <- file.path(proj, "sentences_en.rds")

first_year   <- 2021   # main figures use pages dated this year or later
min_pages    <- 10     # fewer AI pages than this = grey on the map, no estimate shown
low_conf_max <- 12     # 10-12 pages = coloured but marked with a dagger
B            <- 2000   # page resamples for the 95% intervals
seed         <- 42
set.seed(seed)

topic_levels <- c("operations", "support", "governance")
topic_cols   <- c(operations = "#257de0", support = "#f47230", governance = "#00b894")
topic_labels <- c(operations = "Operations", support = "Support", governance = "Governance")
ink          <- "#2b2b2b"
grey_below   <- "#b3b3b3"

# Countries with no usable data at all (agreed list); every other NATO member that
# is missing or under the cutoff is labelled "Fewer than 10 AI pages".
no_data <- c("Belgium", "Montenegro", "Iceland")

nato <- tribble(
  ~country,          ~iso3,  ~region,
  "Estonia",         "EST",  "Baltic",
  "Latvia",          "LVA",  "Baltic",
  "Lithuania",       "LTU",  "Baltic",
  "Denmark",         "DNK",  "Nordic",
  "Finland",         "FIN",  "Nordic",
  "Norway",          "NOR",  "Nordic",
  "Sweden",          "SWE",  "Nordic",
  "Iceland",         "ISL",  "Nordic",
  "Belgium",         "BEL",  "Western Europe",
  "France",          "FRA",  "Western Europe",
  "Germany",         "DEU",  "Western Europe",
  "Netherlands",     "NLD",  "Western Europe",
  "United Kingdom",  "GBR",  "Western Europe",
  "Luxembourg",      "LUX",  "Western Europe",
  "Czechia",         "CZE",  "Central & Eastern Europe",
  "Hungary",         "HUN",  "Central & Eastern Europe",
  "Poland",          "POL",  "Central & Eastern Europe",
  "Slovakia",        "SVK",  "Central & Eastern Europe",
  "Romania",         "ROU",  "Central & Eastern Europe",
  "Bulgaria",        "BGR",  "Central & Eastern Europe",
  "Albania",         "ALB",  "Balkans",
  "Croatia",         "HRV",  "Balkans",
  "Montenegro",      "MNE",  "Balkans",
  "Slovenia",        "SVN",  "Balkans",
  "North Macedonia", "MKD",  "Balkans",
  "Greece",          "GRC",  "Southern Europe",
  "Italy",           "ITA",  "Southern Europe",
  "Portugal",        "PRT",  "Southern Europe",
  "Spain",           "ESP",  "Southern Europe",
  "Turkey",          "TUR",  "Southern Europe",
  "Canada",          "CAN",  "North America",
  "United States",   "USA",  "North America"
)

# ---- 1. DATA -------------------------------------------------------------------
scored   <- readRDS(file_scored) |> mutate(sid = as.integer(sid))
page_key <- readRDS(file_all) |> transmute(sid = as.integer(sid), url)

# Count each distinct sentence once per country (repeated sidebar lines, press-release copies).
dedupe_sent <- function(d) {
  d |> mutate(.k = str_squish(str_to_lower(english))) |>
    distinct(country, .k, .keep_all = TRUE) |>
    select(-.k)
}

# 'about' = sentences that are about AI; 'pages' = number of AI pages per country.
prep <- function(include_undated = FALSE) {
  d <- scored |> left_join(page_key, by = "sid") |> filter(!is.na(url))
  d <- if (include_undated) filter(d, is.na(year) | year >= first_year)
       else                 filter(d, !is.na(year), year >= first_year)
  list(about = d |> filter(stance != "not_about_ai") |> dedupe_sent(),
       pages = d |> group_by(country) |> summarise(ai_pages = n_distinct(url), .groups = "drop"))
}

# Share supportive / cautious with a 95% interval from resampling whole pages.
boot_country <- function(d) {
  pg <- d |> group_by(url) |>
    summarise(n = n(), s = sum(stance == "supportive"), c = sum(stance == "cautious"),
              .groups = "drop")
  m <- nrow(pg)
  draws <- replicate(B, {
    i <- sample.int(m, m, replace = TRUE)
    c(sum(pg$s[i]) / sum(pg$n[i]), sum(pg$c[i]) / sum(pg$n[i]))
  })
  tibble(n_sentences = sum(pg$n),
         p_supp = sum(pg$s) / sum(pg$n),
         lo_supp = unname(quantile(draws[1, ], .025)), hi_supp = unname(quantile(draws[1, ], .975)),
         p_caut = sum(pg$c) / sum(pg$n),
         lo_caut = unname(quantile(draws[2, ], .025)), hi_caut = unname(quantile(draws[2, ], .975)))
}

scores_for <- function(p) {
  p$about |> group_by(country) |> group_modify(~ boot_country(.x)) |> ungroup() |>
    left_join(p$pages, by = "country") |>
    mutate(eligible = ai_pages >= min_pages,
           low_conf = ai_pages <= low_conf_max,
           label    = if_else(low_conf, paste0(country, " \u2020"), country))
}

p_main <- prep(FALSE); sc_main <- scores_for(p_main)
p_und  <- prep(TRUE);  sc_und  <- scores_for(p_und)
write_csv(sc_main, file.path(res, "figure_scores_main.csv"))
write_csv(sc_und,  file.path(res, "figure_scores_with_undated.csv"))
cat("\nCountries coloured on the main map:", sum(sc_main$eligible), "\n")

elig_c <- sc_main |> filter(eligible) |> pull(country)

# ---- 2. SHARED LOOK --------------------------------------------------------------
theme_fig <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.3),
        axis.title = element_text(colour = "#555555"),
        axis.text  = element_text(colour = ink),
        strip.text = element_text(colour = ink, face = "bold"),
        plot.title = element_text(colour = ink, face = "bold", size = 11),
        plot.caption = element_text(colour = "#666666", size = 7.5, hjust = 0),
        plot.caption.position = "plot", plot.title.position = "plot",
        legend.position = "top", legend.justification = "left")

save_fig <- function(p, name, w, h) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  # vector copy; skipped (PNG still saved) if svglite cannot load
  if (requireNamespace("svglite", quietly = TRUE))
    try(ggsave(file.path(fig_dir, paste0(name, ".svg")), p, width = w, height = h), silent = TRUE)
}

cap_src <- paste0("Source: NATO members' defence-ministry websites (and Internet Archive copies), pages dated ",
                  first_year, " or later.\nAI sentences classified with a fine-tuned ConfliBERT model.")
cap_ci  <- "Whiskers: 95% intervals from resampling pages. \u2020 = 10\u201312 AI pages (low confidence)."

# ---- 3. FIGURE 1: MAPS -------------------------------------------------------------
world <- ne_countries(scale = "medium", returnclass = "sf") |> select(adm0_a3)

map_status <- function(sc) {
  nato |>
    left_join(sc |> select(country, p_supp, ai_pages, low_conf, eligible), by = "country") |>
    mutate(status = case_when(!is.na(eligible) & eligible ~ "scored",
                              country %in% no_data        ~ "Not enough data",
                              TRUE                        ~ "Fewer than 10 AI pages"))
}

# Names the countries behind the two grey legend entries (the swatches look identical).
gray_note <- function(sc) {
  ms <- map_status(sc)
  f <- function(x) paste(ms$country[ms$status == x], collapse = ", ")
  paste0("Grey: fewer than 10 AI pages = ", f("Fewer than 10 AI pages"),
         "; not enough data = ", f("Not enough data"), ".")
}

small_c <- c("Luxembourg", "Albania", "Slovenia", "Croatia")   # labels bigger than the country: dark text

draw_map <- function(sc, xlim, ylim, crs, labels = FALSE, title = NULL,
                     legend = TRUE, caption = TRUE, label_size = 2.2, hide = character(0), src = cap_src) {
  w <- world |> left_join(map_status(sc), by = c("adm0_a3" = "iso3")) |>
    mutate(status = if_else(country %in% hide, NA_character_, status))
  g <- ggplot() +
    geom_sf(data = filter(w, is.na(status)), fill = "#f2f2f2", colour = "white", linewidth = 0.15) +
    geom_sf(data = filter(w, !is.na(status), status != "scored"),
            aes(fill = status), colour = "white", linewidth = 0.25) +
    scale_fill_manual(name = NULL,
                      values = c("Fewer than 10 AI pages" = grey_below, "Not enough data" = grey_below),
                      guide = guide_legend(order = 2)) +
    new_scale_fill() +
    geom_sf(data = filter(w, status == "scored"),
            aes(fill = p_supp), colour = "white", linewidth = 0.25) +
    scale_fill_gradientn(name = "Share of AI sentences\nthat are supportive",
                         colours = c("#d73027", "#fc8d59", "#ffffbf", "#91cf60", "#1a9850"),   # red (low) to green (high), heat-index style
                         limits = c(0, 1), labels = scales::label_percent(),
                         guide = guide_colourbar(order = 1, barwidth = 0.7, barheight = 6)) +
    coord_sf(crs = crs, default_crs = sf::st_crs(4326), xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(title = title,
         caption = if (caption) paste0(src, "\n", gray_note(sc), " \u2020 = 10\u201312 AI pages (low confidence).")) +
    theme_void(base_size = 10) +
    theme(plot.title = element_text(colour = ink, face = "bold", size = 11),
          plot.caption = element_text(colour = "#666666", size = 7.5, hjust = 0),
          plot.caption.position = "plot", plot.title.position = "plot",
          legend.position = if (legend) "right" else "none",
          legend.title = element_text(size = 8.5),
          plot.margin = margin(6, 6, 6, 6))
  if (labels) {
    box <- sf::st_bbox(c(xmin = xlim[1], xmax = xlim[2], ymin = ylim[1], ymax = ylim[2]),
                       crs = sf::st_crs(4326))
    lab <- suppressWarnings(
      w |> filter(status == "scored") |> sf::st_crop(box) |> sf::st_point_on_surface())
    lab <- lab |> mutate(lbl = paste0(round(100 * p_supp), "%", if_else(low_conf, "\u2020", "")),
                         txt = "#222222")   # dark text reads on every colour of the red-green ramp
    g <- g + geom_sf_text(data = lab, aes(label = lbl, colour = txt), size = label_size, show.legend = FALSE) +
      scale_colour_identity()
  }
  g
}

crs_europe <- "+proj=laea +lat_0=52 +lon_0=15 +datum=WGS84"
crs_na     <- "+proj=laea +lat_0=50 +lon_0=-100 +datum=WGS84"

# Europe map (west edge pushed out into the Atlantic) with North America as an inset.
make_fig1 <- function(sc, title, src = cap_src) {
  eu <- draw_map(sc, c(-62, 45), c(34, 72), crs_europe, labels = TRUE, title = title,
                 hide = c("Canada", "United States"), src = src)   # shown in the inset instead
  na <- draw_map(sc, c(-170, -50), c(24, 72), crs_na, labels = TRUE,
                 legend = FALSE, caption = FALSE, label_size = 3) +
    theme(plot.background = element_rect(fill = "white", colour = "#bbbbbb", linewidth = 0.3))
  eu + inset_element(na, left = 0, bottom = 0, right = 0.30, top = 0.24)
}

save_fig(make_fig1(sc_main, "How supportive is each member's public language about AI?"),
         "fig1_map_nato", 9, 6.6)
save_fig(make_fig1(sc_und, "Share supportive, undated pages included",
                   src = paste0("Source: NATO members' defence-ministry websites (and Internet Archive copies), pages dated ", first_year,
                                " or later PLUS pages with no readable date.\nAI sentences classified with a fine-tuned ConfliBERT model.")),
         "fig1b_map_with_undated", 9, 6.6)

# ---- 4. FIGURE 2: SUPPORT AND CAUTION BY COUNTRY ---------------------------------
dw <- sc_main |> filter(eligible) |> arrange(p_supp) |> mutate(label = factor(label, levels = label))
long2 <- bind_rows(
  dw |> transmute(label, measure = "Share supportive", est = p_supp, lo = lo_supp, hi = hi_supp),
  dw |> transmute(label, measure = "Share cautious",   est = p_caut, lo = lo_caut, hi = hi_caut)) |>
  mutate(measure = factor(measure, levels = c("Share supportive", "Share cautious")))

f2 <- ggplot(long2, aes(est, label)) +
  geom_linerange(aes(xmin = lo, xmax = hi), colour = "#8a8a8a", linewidth = 0.6) +
  geom_point(colour = ink, size = 2.4) +
  facet_wrap(~ measure, scales = "free_x") +
  scale_x_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0.02, 0.05))) +
  labs(x = "Share of AI sentences (each panel has its own scale)", y = NULL,
       title = "Share of AI sentences that are supportive and cautious, by country",
       caption = paste0(cap_src, "\n", cap_ci,
                        "\nA cautious share of 0% means no cautious sentence was found; real uncertainty is larger than the empty interval.")) +
  theme_fig
save_fig(f2, "fig2_support_caution", 8, 7)

# ---- 5. FIGURE 3: TOPIC MIX BY COUNTRY --------------------------------------------
tp <- p_main$about |>
  filter(country %in% elig_c, !is.na(topic)) |>
  count(country, topic) |>
  complete(country, topic = topic_levels, fill = list(n = 0L)) |>
  group_by(country) |> mutate(share = n / sum(n)) |> ungroup() |>
  mutate(topic = factor(topic, levels = topic_levels))

ord3 <- tp |> filter(topic == "operations") |> arrange(share) |> pull(country)
lab_map <- sc_main |> select(country, label) |> deframe()
tp3 <- tp |> mutate(label = factor(lab_map[country], levels = lab_map[ord3]))

f3 <- ggplot(tp3, aes(share, label, fill = topic)) +
  geom_col(width = 0.78, colour = "white", linewidth = 0.4, position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = topic_cols, labels = topic_labels, name = NULL) +
  scale_x_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Share of the country's AI sentences", y = NULL,
       title = "What members talk about when they talk about AI",
       caption = paste0(cap_src, "\n\u2020 = 10\u201312 AI pages (low confidence).")) +
  theme_fig + theme(panel.grid.major.y = element_blank())
save_fig(f3, "fig3_topic_mix", 8, 7)

# ---- 6. FIGURE 4: CAUTION BY TOPIC (all eligible countries pooled) -----------------
pool <- p_main$about |> filter(country %in% elig_c, !is.na(topic))
pg4 <- pool |> group_by(url, topic) |>
  summarise(n = n(), c = sum(stance == "cautious"), .groups = "drop")
N  <- xtabs(n ~ url + topic, pg4)[, topic_levels, drop = FALSE]
Cm <- xtabs(c ~ url + topic, pg4)[, topic_levels, drop = FALSE]
est4 <- colSums(Cm) / colSums(N)
dr4 <- replicate(B, {
  i <- sample.int(nrow(N), nrow(N), replace = TRUE)
  colSums(Cm[i, , drop = FALSE]) / colSums(N[i, , drop = FALSE])
})
d4 <- tibble(topic = factor(topic_levels, levels = rev(topic_levels)),
             est = as.numeric(est4[topic_levels]),
             lo = apply(dr4, 1, quantile, probs = .025)[topic_levels],
             hi = apply(dr4, 1, quantile, probs = .975)[topic_levels],
             n  = as.numeric(colSums(N)[topic_levels]))

f4 <- ggplot(d4, aes(est, topic, colour = topic)) +
  geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.8) +
  geom_point(size = 3) +
  scale_colour_manual(values = topic_cols, guide = "none") +
  scale_y_discrete(labels = function(x) paste0(topic_labels[x], "\n(n = ", d4$n[match(x, d4$topic)], ")")) +
  scale_x_continuous(labels = scales::label_percent(), limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Share of the topic's sentences that are cautious", y = NULL,
       title = "Where does caution appear?",
       caption = paste0(cap_src, "\nAll countries with an estimate, pooled (larger countries count for more).\n",
                        "Whiskers: 95% intervals from resampling pages.")) +
  theme_fig + theme(panel.grid.major.y = element_blank())
save_fig(f4, "fig4_caution_by_topic", 7, 3.8)

# ---- 7. FIGURE 5: TOPIC MIX BY REGION ----------------------------------------------
# Each country counts equally inside its region (otherwise the UK or US would swamp it).
reg <- tp |> left_join(nato |> select(country, region), by = "country") |>
  group_by(region, topic) |> summarise(share = mean(share), .groups = "drop") |>
  left_join(tp |> distinct(country) |> left_join(nato, by = "country") |> count(region, name = "k"),
            by = "region") |>
  mutate(region_lab = paste0(region, " (", k, ")"))
ord5 <- reg |> filter(topic == "operations") |> arrange(share) |> pull(region_lab)
reg <- reg |> mutate(region_lab = factor(region_lab, levels = ord5))

f5 <- ggplot(reg, aes(share, region_lab, fill = topic)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.4, position = position_stack(reverse = TRUE)) +
  scale_fill_manual(values = topic_cols, labels = topic_labels, name = NULL) +
  scale_x_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Average share of AI sentences (each country counts equally)", y = NULL,
       title = "Topic mix by region",
       caption = paste0(cap_src, "\nNumber of countries in brackets; countries with fewer than 10 AI pages are left out.")) +
  theme_fig + theme(panel.grid.major.y = element_blank())
save_fig(f5, "fig5_topic_by_region", 8, 4.2)

cat("\nDone. Figures saved in:", fig_dir, "\n")
print(list.files(fig_dir))
