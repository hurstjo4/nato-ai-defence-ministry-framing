# =============================================================================
# 10_coding_sample.R
# -----------------------------------------------------------------------------
# PURPOSE
#   Draw the ~400 sentences that are labelled by hand and used to train and
#   test the classifier, and write the coding sheet.
#
# READS   sentences_en.rds     (from 09_translate.R)
# WRITES  coding_sample.rds / .csv / .xlsx
#
# SAMPLING RULES
#   - Only sentences from pages dated 2021 or later.
#   - Identical sentences within a country are counted once.
#   - 15 random sentences per country (so each country counts equally), then
#     random extras (1 per country, then a random subset) to reach 400.
#   - set.seed(7) makes the draw repeatable.
#
# THE CODING SHEET HAS THESE COLUMNS TO FILL IN
#   label         supportive / cautious / neutral   (leave BLANK if not about AI)
#   topic         operations / support / governance (leave BLANK if not about AI)
#   not_about_ai  "yes" only if the sentence is not about AI itself
# =============================================================================

library(tidyverse)
se <- readRDS("sentences_en.rds")

# ---- 1. The pool to sample from ----------------------------------------------
pool <- se |> filter(year >= 2021) |> distinct(country, sentence, .keep_all = TRUE)
cat("pool:", nrow(pool), "sentences after dropping repeats\n")

# ---- 2. Draw the sample -------------------------------------------------------
set.seed(7)
s1 <- pool |> group_by(country) |> slice_sample(n = 15) |> ungroup()     # 15 per country (fewer where a country has fewer)
ex <- pool |> filter(!sid %in% s1$sid) |> group_by(country) |> slice_sample(n = 1) |> ungroup() |>
  slice_sample(n = max(0, 400 - nrow(s1)))                               # extras to reach 400
samp <- bind_rows(s1, ex) |> slice_sample(prop = 1) |>                   # shuffle the order
  mutate(label = "", topic = "", not_about_ai = "")
saveRDS(samp, "coding_sample.rds")
samp |> count(country, name = "n") |> arrange(n) |> print(n = 30)
cat("total:", nrow(samp), "\n")

# ---- 3. Write the coding sheet (Excel, with drop-down menus) -----------------
if (!requireNamespace("openxlsx", quietly = TRUE)) install.packages("openxlsx")
library(openxlsx)
d <- samp |> transmute(sid, label, topic, not_about_ai, country, year, english, original = sentence)
wb <- createWorkbook(); addWorksheet(wb, "coding"); writeData(wb, "coding", d)
addStyle(wb, "coding", createStyle(wrapText = TRUE, valign = "top"), rows = 1:(nrow(d) + 1), cols = 1:8, gridExpand = TRUE)
setColWidths(wb, "coding", cols = 1:8, widths = c(7, 14, 14, 14, 14, 7, 70, 70))
r <- 2:(nrow(d) + 1)
dataValidation(wb, "coding", cols = 2, rows = r, type = "list", value = '"supportive,cautious,neutral"')
dataValidation(wb, "coding", cols = 3, rows = r, type = "list", value = '"operations,support,governance"')
dataValidation(wb, "coding", cols = 4, rows = r, type = "list", value = '"yes"')
freezePane(wb, "coding", firstRow = TRUE, firstActiveCol = 2)
saveWorkbook(wb, "coding_sheet.xlsx", overwrite = TRUE)
