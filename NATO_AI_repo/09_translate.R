# =============================================================================
# 09_translate.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Machine-translate every non-English AI sentence into English (so one
#   classifier can score all countries), then build a spot-check file so the
#   translations can be read before any hand coding.
#
# READS   sentences_raw.rds       (from 08_sentences.R)
# WRITES  translations.rds        sid + english (saved after every batch)
#         sentences_en.rds        sentences_raw + english + ok_ai flag
#         spotcheck_30_per_language.csv / .xlsx   30 random sentences per
#                                 language, original beside translation
#
# HOW
#   polyglotr::google_translate() with source language "auto", one sentence at
#   a time, 50 sentences per batch, 2 seconds between batches. Failed sentences
#   are left NA and retried the next time the script runs (resumable).
#   English sentences are copied unchanged.
# =============================================================================

library(tidyverse)
sents <- readRDS("sentences_raw.rds")

# ---- 1. Which sentences need translating -------------------------------------
# Not English, or language unknown (NA).
need <- sents |> filter(is.na(lang) | lang != "en")

# ---- 2. Translate in batches, saving after each batch ------------------------
tr_file <- "translations.rds"
done <- if (file.exists(tr_file)) readRDS(tr_file) |> filter(!is.na(english)) else tibble(sid = integer(), english = character())
todo <- need |> filter(!sid %in% done$sid)
message(nrow(todo), " sentences to translate")
for (ch in split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / 50))) {
  b <- todo[ch, ]
  out <- map_chr(b$sentence, \(s) tryCatch(
    as.character(unlist(polyglotr::google_translate(s, target_language = "en", source_language = "auto")))[1],
    error = \(e) NA_character_))
  done <- bind_rows(done, tibble(sid = b$sid, english = out))
  saveRDS(done, tr_file)
  message(nrow(done), " / ", nrow(need), " done (", sum(is.na(out)), " failed in this batch)")
  Sys.sleep(2)
}

# ---- 3. Join translations back to the sentences ------------------------------
tr <- readRDS("translations.rds")
se <- sents |>
  left_join(tr, by = "sid") |>
  # English sentences are their own translation.
  mutate(english = if_else(!is.na(lang) & lang == "en", sentence, english),
         # Did the AI term survive translation? (a quick quality check)
         ok_ai = str_detect(english, regex("artificial intell|\\bAI\\b|\\bA\\.I\\.|machine learning|autonom|algorithm", ignore_case = TRUE)))
cat("missing english:", sum(is.na(se$english)),
    "| unchanged non-English:", sum(se$lang != "en" & se$english == se$sentence, na.rm = TRUE), "\n")
saveRDS(se, "sentences_en.rds")

# Share of translated sentences that kept an AI term, per language
se |> group_by(lang) |> summarise(n = n(), ai_term_kept = round(100 * mean(ok_ai), 0)) |>
  arrange(ai_term_kept) |> print(n = 30)

# ---- 4. Spot-check file: 30 random sentences per language --------------------
# Read the English column; flag any that are garbled BEFORE hand coding starts.
set.seed(42)
se |> filter(lang != "en" | is.na(lang)) |> group_by(lang) |> slice_sample(n = 30) |> ungroup() |>
  select(lang, country, sid, original = sentence, english) |>
  write_csv("spotcheck_30_per_language.csv")
if (!requireNamespace("writexl", quietly = TRUE)) install.packages("writexl")
read_csv("spotcheck_30_per_language.csv", show_col_types = FALSE) |> writexl::write_xlsx("spotcheck_30_per_language.xlsx")
