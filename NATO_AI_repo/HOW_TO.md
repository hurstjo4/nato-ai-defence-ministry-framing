# HOW TO: run and test the code

## Setup (once)
1. Install R (4.6 was used) and RStudio. Open the project folder (the .Rproj file).
2. Check the working directory is the project folder: `getwd()`
3. Install packages:
       install.packages(c("tidyverse", "httr2", "rvest", "xml2", "stringi", "chromote",
                          "cld2", "polyglotr", "openxlsx", "writexl", "readxl",
                          "reticulate", "sf", "rnaturalearth", "rnaturalearthdata",
                          "ggnewscale", "patchwork", "svglite"))
4. For 11_classifier.R only, create the Python environment (commands are in that
   script's header).

## Fast path: reproduce results and figures from the shared data
       source("11_classifier.R")   # needs labels/ and sentences_en.rds
       source("12_figures.R")      # writes figures/ and results/figure_scores_*.csv
If R asks to restart after a package update, restart (Cmd+Shift+0) and run again.

## Full path: re-harvest (slow; plugged in, not sleeping)
Test in a COPY of the folder so existing files are never touched.
Run in order, one at a time:
       01_sitemaps.R, 02_harvest_sitemap_countries.R, 03_harvest_listed_countries.R,
       04_harvest_archive_countries.R (slowest), 05_date_fixes.R,
       06_stack_and_filter.R, 07_harvest_log.R, 08_sentences.R, 09_translate.R,
       10_coding_sample.R
If a run stops (internet drops), run the same script again: it continues.
Harvest files are written to harvest/<region>/harvest_<country>.rds.

## How to know it worked
- 07_harvest_log.R prints a table; compare with harvest_log.csv. Counts can differ a
  little because live websites change.
- 06_stack_and_filter.R: the US should have the most AI pages.
- 08_sentences.R should print "unmatched pages: 0".
- 11_classifier.R: cross-validation stance accuracy near 65% (kappa near 0.49).

## Rules the code follows (do not change)
- No access control or robots.txt is bypassed.
- Blocked sites are read only through the Internet Archive, an official feed, or by hand.
- Requests are slow and few (pauses of 0.5 to 3 seconds).
- SSL certificate checking is never turned off.
