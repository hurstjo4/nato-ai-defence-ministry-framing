[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25761428.svg)](https://doi.org/10.5281/zenodo.25761428)

# How NATO members publicly frame AI on their defence-ministry websites

Code and shareable data for a descriptive study of how NATO members talk about
artificial intelligence on their defence-ministry websites (news and press pages,
including Internet Archive copies of the same public pages).

Author: Joshua D. Hurst, Michigan State University.

## What the study does
1. For each NATO member, collect public news/press pages from the defence ministry
   site and find every page that mentions AI.
2. Split those pages into AI sentences; machine-translate non-English sentences
   into English.
3. Hand-label 650 sentences (stance: supportive / neutral / cautious / not about AI;
   topic: operations / support / governance).
4. Fine-tune ConfliBERT on the hand labels and score all remaining sentences.
5. Country score = share of its AI sentences that are supportive, with 95%
   intervals from resampling pages. Maps and figures show the results.

The study is descriptive. It speaks to differences in how members publicly frame AI
on these sites, not to their policies, behaviour or intentions.

## Scripts (run from the project folder, in order)
| Script | What it does |
|---|---|
| 00_helpers.R | Shared tools: polite page download, text extraction, AI-term detection, the harvesters. |
| 01_sitemaps.R | Reads each ministry's public sitemap. |
| 02_harvest_sitemap_countries.R | Harvests countries read from sitemaps. |
| 03_harvest_listed_countries.R | Harvests countries read from the site's own news lists. |
| 04_harvest_archive_countries.R | Harvests sites that refuse automated access, using Internet Archive copies and official feeds. |
| 05_date_fixes.R | Fills publication years from official sources. Nothing is guessed. |
| 06_stack_and_filter.R | Stacks all countries; keeps pages that mention AI. |
| 07_harvest_log.R | Writes harvest_log.csv (pages fetched, failed, AI pages per country). |
| 08_sentences.R | Extracts every AI sentence with its context; detects language. |
| 09_translate.R | Machine-translates non-English sentences; writes a spot-check file. |
| 10_coding_sample.R | Draws the sentences for hand coding. |
| 11_classifier.R | Fine-tunes ConfliBERT, reports accuracy, scores sentences, builds country scores. |
| 12_figures.R | Builds the maps and charts in figures/. |

Every script opens with a plain-language description of what it reads and writes.

## Reproducing the results without re-harvesting
The harvest (scripts 01-10) depends on live websites and the Internet Archive and
takes many hours; page counts can drift. To reproduce the classifier results and
figures from the shared data, you only need:
`labels/`, `sentences_en.rds` and (for figures) `results/sentences_scored.rds`.
Open the project folder, then run `11_classifier.R` and `12_figures.R`.
11_classifier.R needs a Python environment named "conflibert"
(Python 3.11 with torch, transformers, numpy); setup commands are in its header.

Status of the harvest scripts (01-10): they produced the data used in the paper, but
they were reorganised afterwards (harvest files now live in harvest/<region>/) and the
reorganised versions have not been re-run end to end. If one fails, please open an issue.
Scripts 11 and 12 were re-run from this folder and reproduce the results and figures.

## What is and is not shared
Shared: all code, input lists (input/), the hand labels (labels/), the extracted AI
sentences (sentences_en.rds), scored sentences and country scores (results/),
the harvest log, and the figures.
Not shared: full-page text (all_hits.rds, harvest/) and the large sitemap list, to
avoid republishing the websites' content. Every shared sentence carries its page
address in sentences_en.rds so it can be checked at the source.

## Packages
tidyverse, httr2, rvest, xml2, stringi, chromote, cld2, polyglotr, openxlsx, writexl,
readxl, reticulate, sf, rnaturalearth, rnaturalearthdata, ggnewscale, patchwork,
svglite (optional, for SVG copies). R 4.6 on macOS (Apple silicon) was used.

## Data collection and measurement notes (read before using the numbers)
- Requests were sent with a standard desktop-browser User-Agent label, not labelled as
  a research crawler (see `ua` in 00_helpers.R). They were slow and few (pauses of
  0.5 to 3 seconds). robots.txt and access controls were respected; no blocked site was
  forced. Blocked sites were read through the Internet Archive, official feeds, or
  by hand. SSL certificate checking was never turned off.
- Counts for countries read through the Internet Archive are minimums.
- France: about one third of archived pages were real articles. Belgium: the site
  only covers 2025-26. Montenegro: little before 2023. Canada: 61 pages could not be
  retrieved from the archive. Luxembourg: the source is the defence directorate site.
  Iceland has no defence ministry.
- A country is coloured only if it has at least 10 AI pages dated 2021 or later;
  10-12 pages are marked as low confidence. Slovakia and North Macedonia (fewer than
  10 pages) and Belgium, Montenegro and Iceland (not enough data) are left grey.
- Hand labels were first drafted by Claude (an AI assistant) and then corrected by the
  author, row by row. The 150 newest labels were pre-filled by Claude and reviewed
  by the author. There is a single human coder. Sentences about civilian AI projects
  are labelled "not about AI".
- Classifier accuracy (5-fold cross-validation on all 650 labels): stance 65.7%
  (macro-F1 0.64, kappa 0.49); topic 75.2% (macro-F1 0.74, kappa 0.61). The model
  leans toward calling sentences supportive. Treat country scores as estimates: big
  gaps between countries are reliable, small gaps between neighbours are not.
- Rerunning 11_classifier.R does not give bit-identical numbers (training on a Mac GPU
  is not fully deterministic). A rerun from the shared files gave stance accuracy 63.7%
  and topic accuracy 74.0%, and country shares supportive moved by up to about a point
  (UK 84.7% vs 84.1%). The files in results/ and figures/ are from the original run used
  in the paper.
- Adding the neighbouring sentences as context did not help (kept off:
  `use_context <- FALSE` in 11_classifier.R). A bias-correction step in
  11_classifier.R (Part 3) is exploratory and not used for the paper's numbers.

## Testing the code
See HOW_TO.md.
