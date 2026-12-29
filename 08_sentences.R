# =============================================================================
# 08_sentences.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Turn the page-level table (all_hits.rds) into a SENTENCE-level table: for
#   every AI page, pull out each sentence that mentions AI, together with the
#   sentence before and after it (context), and detect the language of the
#   sentence.
#
# READS   all_hits.rds   (from 06_stack_and_filter.R)
# WRITES  sentences_raw.rds  one row per AI sentence:
#           page, country, url, year, sentence, context, lang, sid
#
# HOW A SENTENCE IS FOUND
#   1. The page text is split into sentences with the Unicode sentence-boundary
#      rules in the stringi package (works in every language).
#   2. A sentence counts as an AI sentence if it contains an AI phrase in any of
#      the 25 languages (pat_all) OR a capital-letter AI abbreviation
#      (AI, IA, KI, UI, YZ, DI) as a whole word (abbr_all).
#   3. The context column is that sentence plus one sentence on each side.
#
# COUNTRIES DROPPED HERE: Belgium, Montenegro, Slovakia and North Macedonia.
#   They have too few AI pages to score; they are drawn gray on the map.
# =============================================================================

library(tidyverse)
all_h <- readRDS("all_hits.rds")

# ---- 1. The AI phrases, one pattern for all languages ------------------------
# \\w is "any letter"; [nrms]? lets German endings (künstliche/-n/-r/-m/-s) match.
pat_all <- "artificial intelligence|machine learning|autonomous weapon|intelligence artificielle|apprentissage automatique|armes? (létale?s? )?autonomes?|künstliche[nrms]? Intelligenz|maschinelles Lernen|inteligencia artificial|inteligência artificial|intelligenza artificiale|kunstig intelligens|artificiell intelligens|kunstmatige intelligentie|tekoäly\\w*|tehisintellekt\\w*|tehisaru|mākslīg\\w+ intelekt\\w*|dirbtin\\w+ intelekt\\w*|uměl\\w+ inteligenc\\w*|umel\\w+ inteligenci\\w*|umetn\\w+ inteligenc\\w*|umjetn\\w+ inteligencij\\w*|sztuczn\\w+ inteligencj\\w*|mesterséges intelligencia\\w*|inteligen\\w+ artificial\\w*|inteligjenc\\w+ artificial\\w*|изкуствен\\w* интелект\\w*|вештачк\\w+ интелигенц\\w*|τεχνητ\\w+ νοημοσ[υύ]ν\\w*|yapay zek\\w*|makine öğren\\w*|koneoppi\\w*|strojov\\w+ učeni\\w*"
# Added after the first pass left a few pages unmatched: autonomous-weapon
# phrases in other languages, and Estonian "masinõpe" (machine learning).
pat_all <- paste0(pat_all, "|autonome[nrms]? Waffen\\w*|autonomn\\w+ zbra\\w*|autonomní\\w* zbraň\\w*|autonoomse\\w* relv\\w*|autonóm\\w* fegyver\\w*|armas autónomas|armi autonome|autonome våben|autonoma vapen|autonomn\\w+ oružj\\w*|autonomi\\w* silah\\w*|autonomin\\w+ ginkl\\w*|автономн\\w+ оръжи\\w*|αυτ[οό]νομ\\w+ [οό]πλ\\w+")
pat_all <- paste0(pat_all, "|masinõpp\\w*")
# AI abbreviations in capital letters, as whole words only.
abbr_all <- "\\b(AI|IA|KI|UI|YZ|DI)\\b"

# ---- 2. Split one page into AI sentences + context ---------------------------
sp <- function(t) {
  s <- stringi::stri_split_boundaries(t, type = "sentence")[[1]] |> str_squish()
  s <- s[nchar(s) > 0]
  i <- which(str_detect(s, regex(pat_all, ignore_case = TRUE)) | str_detect(s, abbr_all))
  tibble(sentence = s[i],
         context  = map_chr(i, \(k) paste(s[max(1, k - 1):min(length(s), k + 1)], collapse = " ")))
}

# ---- 3. Apply to every page of the countries that are scored -----------------
gray <- c("Belgium", "Montenegro", "Slovakia", "North Macedonia")
base <- all_h |> filter(!country %in% gray) |> mutate(page = row_number())
sents <- base |> mutate(r = map(text, sp)) |> select(page, country, url, year, r) |> unnest(r)

# Check: every page should yield at least one sentence (expected: 0 unmatched).
cat("unmatched pages:", sum(!base$page %in% sents$page), "| sentences:", nrow(sents), "\n")

# ---- 4. Detect the language of each sentence --------------------------------
# cld2 returns a two-letter code. A few look-alike codes are merged into the
# country language actually used on these sites (Bosnian -> Croatian, Galician
# -> Portuguese, Catalan -> Spanish).
if (!requireNamespace("cld2", quietly = TRUE)) install.packages("cld2")
sents <- sents |> mutate(lang = cld2::detect_language(sentence))
sents <- sents |> mutate(sid = row_number(),                       # sentence id used everywhere later
                         lang = case_match(lang, "bs" ~ "hr", "gl" ~ "pt", "ca" ~ "es", .default = lang))
saveRDS(sents, "sentences_raw.rds")

# Counts for the methods note
sents |> count(country, name = "sentences") |> arrange(desc(sentences)) |> print(n = 30)
sents |> count(lang, sort = TRUE) |> print(n = 40)
