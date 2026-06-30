library(tidyverse)
library(furrr)

plan(multisession, workers = 8)

# Rebuilds the full per-day price panel directly from the raw daily scrape
# snapshots (data/available_cars/*.RDS), which now cover through 2022-03-08 --
# later than either the manuscript's stated cutoff (2022-03-14) or the cutoff
# hardcoded in the existing survival-setup code (2022-03-01). This panel is
# the shared input for the censoring (01), delisting-assumption (02), and
# price-change (03) robustness checks.

clean_id <- function(x) {
  x <- gsub(".*-", "", x)
  gsub(".*/", "", x)
}

raw_panel_df <- list.files("data/available_cars/", full.names = TRUE) %>%
  future_map(function(f) {
    date <- str_extract(f, "\\d{4}-\\d{2}-\\d{2}")
    readRDS(f) %>%
      transmute(
        id = clean_id(url_to_car),
        date = as.Date(date),
        price = as.numeric(str_remove_all(price, "\\D"))
      )
  }, .progress = TRUE) %>%
  bind_rows() %>%
  distinct(id, date, .keep_all = TRUE)

FINAL_OBSERVATION_DATE <- max(raw_panel_df$date)
cat("Final observation date (latest raw scrape):", as.character(FINAL_OBSERVATION_DATE), "\n")
cat("Total panel rows:", nrow(raw_panel_df), " Unique ids:", n_distinct(raw_panel_df$id), "\n")

download_days <- sort(unique(raw_panel_df$date))
saveRDS(download_days, "robustness_data/00_download_days.rds")

id_summary_df <- raw_panel_df %>%
  arrange(id, date) %>%
  group_by(id) %>%
  summarise(
    date_start = min(date),
    date_end = max(date),
    n_obs = n(),
    min_price = min(price, na.rm = TRUE),
    max_price = max(price, na.rm = TRUE),
    final_price = last(price),
    initial_price = first(price),
    n_price_changes = sum(diff(price) != 0, na.rm = TRUE),
    dates = list(date),
    .groups = "drop"
  ) %>%
  mutate(
    duration = as.numeric(date_end - date_start),
    censored_active_at_cutoff = date_end == FINAL_OBSERVATION_DATE,
    price_change = max_price / min_price
  )

# Repost/relisting proxy: among the calendar days the scraper actually ran
# (download_days) between an id's first and last appearance, did the listing
# disappear for a contiguous run of >= 3 scraped days and then reappear?
# This is only a proxy (same url_to_car id reappearing after a gap) -- it
# cannot distinguish "buyer fell through, relisted same ad" from genuine
# scrape misses, but it is the best signal available from this archive.
flag_reposts <- function(dates, all_download_days) {
  obs_days <- all_download_days[all_download_days >= min(dates) & all_download_days <= max(dates)]
  present <- obs_days %in% dates
  if (length(present) < 2) return(FALSE)
  # run-length of FALSE (absent) gaps strictly inside the id's observed window
  rl <- rle(present)
  any(rl$lengths[rl$values == FALSE] >= 3)
}

id_summary_df <- id_summary_df %>%
  mutate(suspected_repost = map_lgl(dates, flag_reposts, all_download_days = download_days)) %>%
  select(-dates)

cat("\nIds active at final observation date (right-censored candidates):", sum(id_summary_df$censored_active_at_cutoff), "\n")
cat("Ids with suspected repost/relisting gap (>=3 scraped days missing mid-window):", sum(id_summary_df$suspected_repost), "\n")
cat("Ids with any price change:", sum(id_summary_df$n_price_changes > 0), "out of", nrow(id_summary_df), "\n")

dir.create("robustness_data", showWarnings = FALSE)
write_rds(raw_panel_df, "robustness_data/00_raw_price_panel.rds", compress = "gz")
write_rds(id_summary_df, "robustness_data/00_id_summary.rds", compress = "gz")
saveRDS(FINAL_OBSERVATION_DATE, "robustness_data/00_final_observation_date.rds")
