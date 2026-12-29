# =============================================================================
# 11_classifier.R
# Fine-tune ConfliBERT on the hand-labelled sentences, test it on a hold-out set,
# score every other sentence, and build the country scores with margins of error.
#
# WHAT THIS SCRIPT DOES, IN ORDER
#   1. Reads the hand-coded sheets in labels/ (650 labelled sentences in total).
#   2. Sets aside about 48 of them as a TEST set. The model never sees these in training.
#   3. Fine-tunes ConfliBERT on the rest to predict:
#        (a) STANCE  = supportive / neutral / cautious / not_about_ai   (4 classes)
#        (b) TOPIC   = operations / support / governance                (3 classes,
#                      trained only on sentences that ARE about AI)
#   4. Scores the test sentences and prints accuracy, macro-F1, and a confusion
#      matrix, next to a "always guess the most common class" baseline.
#   5. Scores every sentence that was NOT hand-labelled.
#   6. Merges hand labels (where they exist) with model predictions (everywhere
#      else) and writes country scores: share supportive and margin of error.
#
# RUN FROM THE PROJECT FOLDER: set the working directory to the folder that holds
# labels/, sentences_en.rds and results/ (in RStudio: open the .Rproj file).
# Result used in the paper: bare sentence only (use_context = FALSE).
# Reported accuracy comes from the 5-fold cross-validation in section 8.
#
# FIRST-TIME SETUP (run once in the R console, not part of the script):
#   install.packages(c("tidyverse", "readxl", "reticulate"))
#   reticulate::install_miniconda()          # skip if you already have conda
#   reticulate::conda_create("conflibert", python_version = "3.11")
#   reticulate::conda_install("conflibert",
#       c("torch", "transformers", "numpy"), pip = TRUE)
# Then restart R and run this script from the top.
# =============================================================================

library(tidyverse)
library(readxl)
library(reticulate)

# ---- 0. SETTINGS you may want to change -------------------------------------
proj        <- getwd()                                   # project folder = current working directory
file_400    <- file.path(proj, "labels", "400_Trainer.xlsx")        # your 400 coded sentences
file_blind  <- file.path(proj, "labels", "blind_50_for_Josh.xlsx")  # your 50 blind-sheet labels
file_all    <- file.path(proj, "sentences_en.rds")        # every extracted sentence
file_extra  <- file.path(proj, "labels", c("clutter_50_to_label.xlsx", "label_150_more.xlsx")) # extra labelled sentences (optional)

res         <- file.path(proj, "results")                # where outputs are written
dir.create(res, showWarnings = FALSE)

model_name  <- "snowood1/ConfliBERT-scr-uncased"   # the ConfliBERT version its authors prefer
n_test      <- 50     # sentences held out for testing
epochs      <- 6      # passes over the training sentences
lr          <- 3e-5   # learning rate
batch_size  <- 16
max_len     <- 192    # sentence + its context longer than this many word-pieces are cut
use_context <- FALSE  # TRUE = the model also reads the sentence before and after (in English)
file_ctx    <- file.path(proj, "context_en.rds")   # cache of translated contexts (resumable)
seed        <- 42     # one seed everywhere so results can be reproduced

set.seed(seed)
use_condaenv("conflibert", required = TRUE)       # the Python we installed above

# ---- 1. READ THE HAND LABELS ------------------------------------------------
# Both sheets have: sid, label, topic, not_about_ai, country, year, english ...
# 'not_about_ai' = "yes" means the sentence is not about AI itself (label/topic blank).
read_codes <- function(f) {
  read_excel(f, col_types = "text") |>
    transmute(sid          = as.integer(sid),
              label        = label,
              topic        = topic,
              not_about_ai = not_about_ai,
              country      = country,
              year         = suppressWarnings(as.integer(as.numeric(year))),
              english      = english)
}
hand <- bind_rows(read_codes(file_400), read_codes(file_blind)) |>
  filter(!is.na(sid), !is.na(english))

# OPTIONAL extra sheet: ~50 menu / link-headline sentences you label (mostly "not_about_ai").
# Only rows you have actually finished are used: either not_about_ai = "yes",
# or both a label and a topic filled in.
for (f in file_extra[file.exists(file_extra)]) {
  extra <- read_codes(f) |>
    filter(!is.na(sid), !is.na(english),
           not_about_ai %in% "yes" | (!is.na(label) & !is.na(topic))) |>
    filter(!sid %in% hand$sid)
  cat("Extra labelled sentences added from", basename(f), ":", nrow(extra), "\n")
  hand <- bind_rows(hand, extra)
}

# Safety checks: stop with a clear message if anything looks wrong.
stopifnot("duplicate sids in the two sheets" = !any(duplicated(hand$sid)))
bad <- hand |> filter(is.na(not_about_ai), is.na(label) | is.na(topic))
if (nrow(bad) > 0) stop("These sids are about AI but have no label/topic: ",
                        paste(bad$sid, collapse = ", "))
bad2 <- hand |> filter(not_about_ai %in% "yes", !is.na(label) | !is.na(topic))
if (nrow(bad2) > 0) stop("These sids are marked not-about-AI but still have a label/topic: ",
                         paste(bad2$sid, collapse = ", "))

# STANCE has 4 classes; TOPIC only exists for sentences that are about AI.
hand <- hand |>
  mutate(stance = if_else(not_about_ai %in% "yes", "not_about_ai", label))

stance_levels <- c("supportive", "neutral", "cautious", "not_about_ai")
topic_levels  <- c("operations", "support", "governance")

cat("\nHand-labelled sentences:", nrow(hand), "\n")
print(table(hand$stance))
print(table(hand$topic, useNA = "ifany"))

# ---- 2. SPLIT: 50 TEST, REST TRAIN -------------------------------------------
# Stratified by stance so the small 'cautious' class appears in both parts.
test_ids <- hand |>
  group_by(stance) |>
  slice_sample(prop = n_test / nrow(hand)) |>
  ungroup() |>
  pull(sid)
hand <- hand |> mutate(split = if_else(sid %in% test_ids, "test", "train"))
cat("\nTrain:", sum(hand$split == "train"), " Test:", sum(hand$split == "test"), "\n")
print(table(hand$split, hand$stance))

train <- filter(hand, split == "train")
test  <- filter(hand, split == "test")

# ---- 3. THE PYTHON TRAINER (called from R) -----------------------------------
# One function: fine-tune the model on (texts, labels), then return class
# probabilities for each set of sentences in 'pred_sets'. Written in plain
# PyTorch so it does not depend on a particular 'Trainer' version.
py_run_string("
import torch, random, numpy as np
from transformers import AutoTokenizer, AutoModelForSequenceClassification
from transformers import get_linear_schedule_with_warmup

def fit_predict(train_texts, train_y, n_classes, pred_sets, model_name,
                epochs, lr, batch_size, max_len, seed):
    random.seed(seed); np.random.seed(seed); torch.manual_seed(seed)
    if torch.backends.mps.is_available():   dev = torch.device('mps')   # Apple silicon
    elif torch.cuda.is_available():         dev = torch.device('cuda')
    else:                                   dev = torch.device('cpu')
    print('device:', dev)

    tok   = AutoTokenizer.from_pretrained(model_name)
    model = AutoModelForSequenceClassification.from_pretrained(
                model_name, num_labels=n_classes).to(dev)

    y = np.array(train_y, dtype=np.int64)
    # Small classes (e.g. 'cautious') get a bigger weight so the model does not
    # simply ignore them. Square root keeps the weights gentle.
    counts  = np.bincount(y, minlength=n_classes).astype(float)
    weights = torch.tensor((counts.sum() / (n_classes * np.maximum(counts, 1))) ** 0.5,
                           dtype=torch.float32).to(dev)
    loss_fn = torch.nn.CrossEntropyLoss(weight=weights)

    opt   = torch.optim.AdamW(model.parameters(), lr=lr, weight_decay=0.01)
    steps = epochs * int(np.ceil(len(y) / batch_size))
    sched = get_linear_schedule_with_warmup(opt, int(0.1 * steps), steps)

    texts = list(train_texts)
    for ep in range(epochs):
        model.train()
        order = np.random.permutation(len(y))
        total = 0.0
        for i in range(0, len(y), batch_size):
            idx = order[i:i + batch_size]
            enc = tok([texts[j] for j in idx], padding=True, truncation=True,
                      max_length=max_len, return_tensors='pt').to(dev)
            out  = model(**enc)
            loss = loss_fn(out.logits, torch.tensor(y[idx]).to(dev))
            loss.backward()
            torch.nn.utils.clip_grad_norm_(model.parameters(), 1.0)
            opt.step(); sched.step(); opt.zero_grad()
            total += loss.item() * len(idx)
        print('epoch', ep + 1, 'of', epochs, ' training loss', round(total / len(y), 4))

    model.eval()
    results = []
    for texts_p in pred_sets:
        texts_p = list(texts_p)
        probs = []
        with torch.no_grad():
            for i in range(0, len(texts_p), 32):
                enc = tok(texts_p[i:i + 32], padding=True, truncation=True,
                          max_length=max_len, return_tensors='pt').to(dev)
                p = torch.softmax(model(**enc).logits, dim=-1).cpu().numpy()
                probs.append(p)
        results.append(np.vstack(probs) if probs else np.zeros((0, n_classes)))
    del model
    return results
")

# Helper: train in Python, hand back R matrices of class probabilities.
fit_predict <- function(train_text, train_class, levels_vec, pred_text_list) {
  y0 <- as.integer(factor(train_class, levels = levels_vec)) - 1L   # Python counts from 0
  res <- py$fit_predict(
    train_texts = as.list(train_text),
    train_y     = as.list(y0),
    n_classes   = length(levels_vec),
    pred_sets   = lapply(pred_text_list, as.list),
    model_name  = model_name,
    epochs      = as.integer(epochs),
    lr          = lr,
    batch_size  = as.integer(batch_size),
    max_len     = as.integer(max_len),
    seed        = as.integer(seed))
  lapply(res, function(m) { m <- as.matrix(m); colnames(m) <- levels_vec; m })
}

# ---- 4. SCORE THE 50 TEST SENTENCES + EVERY UNLABELLED SENTENCE --------------
all_sent <- readRDS(file_all) |>
  mutate(sid = as.integer(sid),
         year = suppressWarnings(as.integer(as.numeric(year))))
# ---- 3b. ENGLISH CONTEXT FOR EVERY SENTENCE ----------------------------------
# The model used to see only the bare sentence. Many of your labels depended on the
# sentence before and after (the 'context' column), so now it reads both:
#   "<sentence> [SEP] <sentence before + sentence + sentence after, in English>"
# Contexts are stored in the original language, so non-English ones are machine-
# translated ONCE here (same method as 09_translate.R) and cached in context_en.rds.
# If R stops, just run again: it resumes where it left off.
ctx_todo <- all_sent |> filter(!is.na(context), is.na(lang) | lang != "en")
ctx_done <- if (file.exists(file_ctx)) readRDS(file_ctx) |> filter(!is.na(context_en)) else
  tibble(sid = integer(), context_en = character())
todo <- ctx_todo |> filter(!sid %in% ctx_done$sid, use_context)   # translates only when use_context = TRUE
cat("\nContexts to translate:", nrow(todo), "of", nrow(ctx_todo), "non-English\n")
for (ch in split(seq_len(nrow(todo)), ceiling(seq_len(nrow(todo)) / 50))) {
  b <- todo[ch, ]
  out <- map_chr(str_trunc(b$context, 700, ellipsis = ""), \(s) tryCatch(
    as.character(unlist(polyglotr::google_translate(s, target_language = "en", source_language = "auto")))[1],
    error = \(e) NA_character_))
  ctx_done <- bind_rows(ctx_done, tibble(sid = b$sid, context_en = out))
  saveRDS(ctx_done |> filter(!is.na(context_en)), file_ctx)
  message(sum(!is.na(ctx_done$context_en)), " / ", nrow(ctx_todo), " contexts done (",
          sum(is.na(out)), " failed in this batch)")
  Sys.sleep(2)
}
ctx_tbl <- all_sent |> left_join(ctx_done |> filter(!is.na(context_en)), by = "sid") |>
  transmute(sid, ctx = if_else(!is.na(lang) & lang == "en", context, context_en))
ctx_lookup <- setNames(ctx_tbl$ctx, ctx_tbl$sid)
cat("Sentences with no usable context (sentence only):", sum(is.na(ctx_tbl$ctx)), "\n")

# Text the model reads for a data frame with columns sid + english.
inp <- function(d) {
  ctx <- unname(ctx_lookup[as.character(d$sid)])
  ctx <- if_else(is.na(ctx), "", str_squish(ctx))
  if_else(use_context & ctx != "", paste(d$english, "[SEP]", ctx), d$english)
}

unlabelled <- all_sent |> filter(!sid %in% hand$sid)
cat("\nSentences to score (not hand-labelled):", nrow(unlabelled), "\n")

# ---- 4a. STANCE model --------------------------------------------------------
cat("\n=== Training STANCE model ===\n")
stance_out <- fit_predict(inp(train), train$stance, stance_levels,
                          list(inp(test), inp(unlabelled)))
test_stance_p <- stance_out[[1]]
unl_stance_p  <- stance_out[[2]]

# ---- 4b. TOPIC model (about-AI sentences only) ------------------------------
cat("\n=== Training TOPIC model ===\n")
train_t <- filter(train, stance != "not_about_ai")
topic_out <- fit_predict(inp(train_t), train_t$topic, topic_levels,
                         list(inp(test), inp(unlabelled)))
test_topic_p <- topic_out[[1]]
unl_topic_p  <- topic_out[[2]]

# ---- 5. HOW GOOD IS IT? (test set only) -------------------------------------
# accuracy   = share of test sentences where model and you agree
# macro-F1   = average of per-class F1 scores (treats small classes fairly)
# baseline   = accuracy you would get by always guessing the most common class
evaluate <- function(truth, pred, levels_vec, name) {
  truth <- factor(truth, levels = levels_vec); pred <- factor(pred, levels = levels_vec)
  cm <- table(truth = truth, predicted = pred)
  prec <- diag(cm) / pmax(colSums(cm), 1)
  rec  <- diag(cm) / pmax(rowSums(cm), 1)
  f1   <- ifelse(prec + rec == 0, 0, 2 * prec * rec / (prec + rec))
  cat("\n---", name, "---\n")
  cat("accuracy :", round(mean(truth == pred), 3), "\n")
  cat("macro-F1 :", round(mean(f1), 3), "\n")
  cat("baseline :", round(max(table(truth)) / length(truth), 3), "(always the most common class)\n")
  print(cm)
  print(round(rbind(precision = prec, recall = rec, f1 = f1), 2))
  invisible(list(cm = cm, accuracy = mean(truth == pred), macro_f1 = mean(f1)))
}
test$stance_pred <- stance_levels[max.col(test_stance_p)]
ev_stance <- evaluate(test$stance, test$stance_pred, stance_levels, "STANCE (4 classes), test set")

test_about <- test$stance != "not_about_ai"
test$topic_pred <- topic_levels[max.col(test_topic_p)]
ev_topic <- evaluate(test$topic[test_about], test$topic_pred[test_about],
                     topic_levels, "TOPIC (3 classes), test set, about-AI sentences only")

# Save the test-set results so they can go in the paper / appendix.
write_csv(test |> select(sid, country, english, stance, stance_pred, topic, topic_pred),
          file.path(res, "classifier_test_results.csv"))

# ---- 6. ATTACH PREDICTIONS TO THE UNLABELLED SENTENCES ----------------------
unlabelled <- unlabelled |>
  mutate(stance        = stance_levels[max.col(unl_stance_p)],
         stance_conf   = apply(unl_stance_p, 1, max),
         topic         = topic_levels[max.col(unl_topic_p)],
         topic_conf    = apply(unl_topic_p, 1, max),
         source        = "model")
hand_out <- hand |> mutate(source = "hand")

# One table: hand labels where we have them, model predictions everywhere else.
scored <- bind_rows(
  hand_out |> select(sid, country, year, english, stance, topic, source),
  unlabelled |> select(sid, country, year, english, stance, topic, source, stance_conf, topic_conf)
) |>
  mutate(topic = if_else(stance == "not_about_ai", NA_character_, topic))
saveRDS(scored, file.path(res, "sentences_scored.rds"))
write_csv(scored, file.path(res, "sentences_scored.csv"))
cat("\nSaved sentences_scored.rds / .csv:", nrow(scored), "sentences\n")

# ---- 6b. COUNT EACH DISTINCT SENTENCE ONCE PER COUNTRY ----------------------
# Sidebar headlines and repeated press-release lines appear on dozens of pages.
# Without this step one repeated sentence can swamp a country's score (it did for Denmark).
dedupe_sent <- function(d) {
  d |> mutate(.k = str_squish(str_to_lower(english))) |>
    distinct(country, .k, .keep_all = TRUE) |>
    select(-.k)
}

# ---- 7. COUNTRY SCORES --------------------------------------------------------
# Main map = sentences from pages with a readable date in 2021 or later.
# Score    = supportive / all sentences that are about AI.
# ME       = 1.96 * sqrt(p * (1 - p) / n)   (95% margin of error)
country_scores <- scored |>
  filter(!is.na(year), year >= 2021, stance != "not_about_ai") |>
  dedupe_sent() |>
  group_by(country) |>
  summarise(n_sentences = n(),
            n_supportive = sum(stance == "supportive"),
            n_neutral    = sum(stance == "neutral"),
            n_cautious   = sum(stance == "cautious"),
            p_supportive = n_supportive / n_sentences,
            p_cautious   = n_cautious / n_sentences,
            me_supportive = 1.96 * sqrt(p_supportive * (1 - p_supportive) / n_sentences),
            .groups = "drop") |>
  arrange(desc(p_supportive))
write_csv(country_scores, file.path(res, "country_scores.csv"))
print(country_scores, n = 40)

# Spread across countries (for the "aligned" definition): highest minus lowest.
cat("\nSpread in share supportive (max - min):",
    round(100 * (max(country_scores$p_supportive) - min(country_scores$p_supportive)), 1),
    "points\n")
cat("\nDone. Paste the printed output above (training loss, test-set tables, country scores).\n")


# =============================================================================
# PART 2 (added after the first run): MORE TRUSTWORTHY TESTING + HONEST MARGINS
# Run this part AFTER the sections above have run in the same R session
# (it reuses 'hand', 'scored', 'all_sent', fit_predict(), evaluate() and the settings).
# =============================================================================

# ---- 8. 5-FOLD CROSS-VALIDATION ON ALL HAND-LABELLED SENTENCES -----------
# Why: one 48-sentence test set is small and noisy. Here every one of the hand-labelled
# sentences gets a turn as test data: split into 5 groups ("folds"), train on 4,
# predict the 5th, repeat. The pooled predictions are a far steadier
# estimate of how well the model matches your labels. Takes ~10 trainings, so
# expect a while (go get coffee).
set.seed(seed)
hand <- hand |>
  group_by(stance) |>
  mutate(fold = sample(rep_len(1:5, n()))) |>   # folds balanced within each stance
  ungroup()

cv_stance <- rep(NA_character_, nrow(hand))
cv_topic  <- rep(NA_character_, nrow(hand))
for (k in 1:5) {
  cat("\n=== Cross-validation fold", k, "of 5 ===\n")
  tr <- hand |> filter(fold != k);  te <- hand |> filter(fold == k)
  tr_t <- tr |> filter(stance != "not_about_ai")
  p_s <- fit_predict(inp(tr),   tr$stance,   stance_levels, list(inp(te)))[[1]]
  p_t <- fit_predict(inp(tr_t), tr_t$topic,  topic_levels,  list(inp(te)))[[1]]
  cv_stance[hand$fold == k] <- stance_levels[max.col(p_s)]
  cv_topic[hand$fold == k]  <- topic_levels[max.col(p_t)]
}
hand$cv_stance <- cv_stance
hand$cv_topic  <- cv_topic

# Cohen's kappa = agreement beyond chance (1 = perfect, 0 = chance).
kappa <- function(a, b, lv) {
  a <- factor(a, levels = lv); b <- factor(b, levels = lv)
  po <- mean(a == b)
  pe <- sum(table(a) * table(b)) / length(a)^2
  (po - pe) / (1 - pe)
}
ev_cv_stance <- evaluate(hand$stance, hand$cv_stance, stance_levels,
                         "STANCE, 5-fold cross-validation (all hand labels)")
cat("kappa vs your labels:", round(kappa(hand$stance, hand$cv_stance, stance_levels), 2), "\n")
about <- hand$stance != "not_about_ai"
ev_cv_topic <- evaluate(hand$topic[about], hand$cv_topic[about], topic_levels,
                        "TOPIC, 5-fold cross-validation (about-AI sentences)")
cat("kappa vs your labels:", round(kappa(hand$topic[about], hand$cv_topic[about], topic_levels), 2), "\n")

# Save every sentence where the model and you disagree, so we can review them.
write_csv(hand |> filter(stance != cv_stance | (stance != "not_about_ai" & topic != cv_topic)) |>
            select(sid, country, english, stance, cv_stance, topic, cv_topic),
          file.path(res, "cv_disagreements.csv"))

# ---- 9. CLUTTER CHECK: is any country's score inflated by page junk? ---------
# Menu text, "Share / Subscribe" buttons, link headlines and file titles should be
# 'not_about_ai'. If the model scores them as about-AI, a country's share
# supportive can be inflated. Quick flag: model-scored sentences that look like clutter.
clutter_pat <- "Share|Subscribe|Latest news|Menu|pdf|Download|Facebook|LinkedIn|Spotlight|Published|Publicerad|Gallery"
chk <- scored |>
  filter(source == "model", stance != "not_about_ai", !is.na(year), year >= 2021) |>
  mutate(looks_clutter = str_detect(english, clutter_pat) | nchar(english) > 450)
clutter_by_country <- chk |>
  group_by(country) |>
  summarise(n = n(), n_clutter_like = sum(looks_clutter),
            pct_clutter_like = round(100 * mean(looks_clutter), 1), .groups = "drop") |>
  arrange(desc(pct_clutter_like))
print(clutter_by_country, n = 40)

# A random sample of 20 Denmark sentences the model called SUPPORTIVE, so you can eyeball them.
set.seed(seed)
cat("\n--- 20 random Denmark sentences scored 'supportive' by the model ---\n")
den <- scored |> filter(country == "Denmark", source == "model", stance == "supportive") |>
  slice_sample(n = 20)
for (i in seq_len(nrow(den))) cat(den$sid[i], "|", str_trunc(den$english[i], 220), "\n")
write_csv(den |> select(sid, country, year, english, stance, topic),
          file.path(res, "denmark_supportive_sample.csv"))

# ---- 10. MARGINS OF ERROR THAT RESPECT PAGES ----------------------------------
# Sentences from the same page are not independent (a page full of AI hype gives
# many supportive sentences). So we resample whole PAGES, not sentences, 2000 times
# per country and take the middle 95%. This is wider and more honest than 1.96*sqrt(p(1-p)/n).
page_key <- all_sent |> select(sid, url)
sc <- scored |> left_join(page_key, by = "sid") |>
  filter(!is.na(year), year >= 2021, stance != "not_about_ai", !is.na(url)) |>
  dedupe_sent()

boot_country <- function(d, B = 2000) {
  pg <- d |> group_by(url) |>
    summarise(n = n(), s = sum(stance == "supportive"), c = sum(stance == "cautious"),
              .groups = "drop")
  m <- nrow(pg)
  draws <- replicate(B, { i <- sample.int(m, m, replace = TRUE)
                          c(sum(pg$s[i]) / sum(pg$n[i]), sum(pg$c[i]) / sum(pg$n[i])) })
  tibble(n_pages = m, n_sentences = sum(pg$n),
         p_supportive = sum(pg$s) / sum(pg$n),
         lo_supportive = quantile(draws[1, ], .025), hi_supportive = quantile(draws[1, ], .975),
         p_cautious = sum(pg$c) / sum(pg$n),
         lo_cautious = quantile(draws[2, ], .025), hi_cautious = quantile(draws[2, ], .975))
}
set.seed(seed)
country_scores_pages <- sc |> group_by(country) |> group_modify(~ boot_country(.x)) |>
  ungroup() |> arrange(desc(p_supportive))
write_csv(country_scores_pages, file.path(res, "country_scores_page_level.csv"))
print(country_scores_pages |> mutate(across(where(is.double), ~ round(.x, 3))), n = 40)
cat("\nDone with Part 2. Paste the printed output (CV tables, clutter table, Denmark sample, page-level scores).\n")


# =============================================================================
# PART 3 (EXPLORATORY ROBUSTNESS CHECK, NOT USED FOR THE PAPER'S NUMBERS):
# CORRECT THE MODEL'S KNOWN BIAS. The correction overshoots and widens the
# cross-country gap, so the paper reports the uncorrected scores.
# Run AFTER Part 2 in the same R session (uses 'hand' with cv_stance, 'scored',
# 'all_sent', dedupe_sent(), stance_levels, seed).
# =============================================================================

# ---- 11. BIAS-CORRECTED COUNTRY SCORES ---------------------------------------
# Why: the cross-validation shows the model calls some neutral sentences
# "supportive" (and misses some cautious / not-about-AI ones). We know how often
# each mistake happens (row = your label, column = what the model said), so we can
# undo it in the model-scored sentences: observed predicted counts = true counts
# times the mistake rates, solved backwards for the true counts. Hand-labelled
# sentences are already right and are added in as they are.
# Caveat: the mistake rates come from 500 labels, so they are themselves estimates;
# the intervals below (resampling whole pages) do not include that extra uncertainty.
C <- unclass(table(truth = factor(hand$stance,    levels = stance_levels),
                   pred  = factor(hand$cv_stance, levels = stance_levels)))
C <- C / rowSums(C)                      # C[i, j] = P(model says j | your label is i)
cat("\nMistake rates used for the correction (rows = your label, columns = model):\n")
print(round(C, 2))

correct_counts <- function(q) {          # q = predicted counts (4 classes) from the model
  n <- sum(q)
  if (n == 0) return(rep(0, length(q)))
  pi <- tryCatch(solve(t(C), q / n), error = function(e) q / n)
  pi <- pmax(pi, 0)                      # a share cannot be negative
  pi <- pi / sum(pi)
  pi * n
}
count4 <- function(x) sapply(stance_levels, function(s) sum(x == s))

sc2 <- scored |> left_join(all_sent |> select(sid, url), by = "sid") |>
  filter(!is.na(year), year >= 2021, !is.na(url)) |>
  dedupe_sent()

adj_country <- function(d, B = 2000) {
  pm <- do.call(rbind, lapply(split(d, d$url), function(z) count4(z$stance[z$source == "model"])))
  ph <- do.call(rbind, lapply(split(d, d$url), function(z) count4(z$stance[z$source == "hand"])))
  m  <- nrow(pm)
  est <- function(i) {
    t <- correct_counts(colSums(pm[i, , drop = FALSE])) + colSums(ph[i, , drop = FALSE])
    about <- sum(t[1:3])                 # supportive + neutral + cautious
    c(t[1] / about, t[3] / about)
  }
  raw   <- colSums(pm) + colSums(ph)
  point <- est(seq_len(m))
  draws <- replicate(B, est(sample.int(m, m, replace = TRUE)))
  tibble(n_pages = m,
         n_sentences = sum(raw[1:3]),
         p_supportive_raw = raw[1] / sum(raw[1:3]),
         p_supportive_adj = point[1],
         lo_adj = quantile(draws[1, ], .025), hi_adj = quantile(draws[1, ], .975),
         p_cautious_adj = point[2])
}
set.seed(seed)
country_scores_adj <- sc2 |> group_by(country) |> group_modify(~ adj_country(.x)) |>
  ungroup() |> arrange(desc(p_supportive_adj))
write_csv(country_scores_adj, file.path(res, "country_scores_adjusted.csv"))
print(country_scores_adj |> mutate(across(where(is.double), ~ round(.x, 3))), n = 40)
cat("\nSpread in corrected share supportive (max - min):",
    round(100 * (max(country_scores_adj$p_supportive_adj) - min(country_scores_adj$p_supportive_adj)), 1),
    "points\n")
cat("\nDone with Part 3 (exploratory; not used for the paper's numbers).\n")
