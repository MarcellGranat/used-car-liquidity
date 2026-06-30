library(tidyverse)

# Statistical description of re-listing (repost) behaviour: how long does a
# car disappear from the site before reappearing, and how many days was it
# listed before the first gap? Tests the 14-day mandatory re-upload hypothesis
# common on Hungarian used-car platforms.
#
# "suspected_repost" flag in 00_id_summary.rds marks cars whose listing was
# absent for >= 3 consecutive scraped days while still within their calendar
# window.

id_summary   <- readRDS("robustness_data/00_id_summary.rds")
download_days <- readRDS("robustness_data/00_download_days.rds")
message("Loading raw panel ", Sys.time())
raw_panel    <- readRDS("robustness_data/00_raw_price_panel.rds")
message("Raw panel loaded ", Sys.time())

repost_ids <- id_summary %>% filter(suspected_repost) %>% pull(id)
cat("Cars with suspected repost:", length(repost_ids), "\n")

repost_panel <- raw_panel %>%
  filter(id %in% repost_ids) %>%
  arrange(id, date)

# For each repost car compute details of every qualifying gap (>= 3 absent
# scraped days) within its calendar window. Returns one row per gap.
compute_gaps <- function(car_dates, all_download_days) {
  obs_days <- all_download_days[
    all_download_days >= min(car_dates) & all_download_days <= max(car_dates)
  ]
  present <- obs_days %in% car_dates
  if (length(present) < 2) return(NULL)
  rl <- rle(present)
  positions <- cumsum(c(1L, rl$lengths[-length(rl$lengths)]))
  gap_idx <- which(!rl$values & rl$lengths >= 3L)
  if (length(gap_idx) == 0L) return(NULL)
  map_dfr(gap_idx, function(i) {
    start_pos <- positions[i]
    end_pos   <- start_pos + rl$lengths[i] - 1L
    gap_start <- obs_days[start_pos]
    gap_end   <- obs_days[end_pos]
    # How many calendar days was the car listed before this gap started?
    days_before <- as.numeric(gap_start - obs_days[1L])
    # Calendar width of the gap (from first absent to last absent scraped day)
    gap_calendar_days <- as.numeric(gap_end - gap_start)
    tibble(
      gap_start            = gap_start,
      gap_end              = gap_end,
      days_listed_before   = days_before,
      gap_calendar_days    = gap_calendar_days,
      gap_scraped_days     = rl$lengths[i]   # absent scraped-day count
    )
  })
}

message("Computing gap details ", Sys.time())
gap_df <- repost_panel %>%
  group_by(id) %>%
  summarise(
    gaps = list(compute_gaps(date, download_days)),
    .groups = "drop"
  ) %>%
  unnest(gaps)

message("Gap details computed, n=", nrow(gap_df), " gaps across ", n_distinct(gap_df$id), " cars")

# -- Summary statistics -------------------------------------------------------
first_gap_df <- gap_df %>%
  group_by(id) %>%
  slice_min(gap_start, n = 1, with_ties = FALSE) %>%
  ungroup()

summary_stats <- list(
  n_repost_cars        = n_distinct(gap_df$id),
  n_total_gaps         = nrow(gap_df),
  days_before_median   = median(first_gap_df$days_listed_before),
  days_before_mean     = mean(first_gap_df$days_listed_before),
  days_before_sd       = sd(first_gap_df$days_listed_before),
  days_before_q25      = quantile(first_gap_df$days_listed_before, 0.25),
  days_before_q75      = quantile(first_gap_df$days_listed_before, 0.75),
  gap_calendar_median  = median(gap_df$gap_calendar_days),
  gap_calendar_mean    = mean(gap_df$gap_calendar_days),
  gap_calendar_sd      = sd(gap_df$gap_calendar_days),
  gap_calendar_q25     = quantile(gap_df$gap_calendar_days, 0.25),
  gap_calendar_q75     = quantile(gap_df$gap_calendar_days, 0.75)
)
print(as_tibble(summary_stats))

# -- Histogram / tabulation around the 14-day hypothesis ---------------------
cat("\nDistribution of days listed before first gap (binned by week):\n")
first_gap_df %>%
  mutate(week_bin = cut(days_listed_before, breaks = seq(0, 112, by = 7),
                        include.lowest = TRUE, right = FALSE)) %>%
  count(week_bin) %>%
  print(n = 30)

cat("\nProportion with first gap starting within [10, 18] days (14-day hypothesis):\n")
within_14 <- mean(first_gap_df$days_listed_before >= 10 & first_gap_df$days_listed_before <= 18)
cat(round(within_14 * 100, 1), "% of first gaps start 10-18 days after initial listing\n")

# -- Write outputs -----------------------------------------------------------
dir.create("robustness_data", showWarnings = FALSE)

write_csv(
  as_tibble(summary_stats),
  "robustness_data/11_relist_gap_summary.csv"
)

write_csv(
  first_gap_df %>% select(id, days_listed_before, gap_calendar_days),
  "robustness_data/11_relist_first_gap.csv"
)

write_lines(
  c(
    "Re-listing gap statistics -- note",
    "===================================",
    str_glue("Suspected repost cars (>= 3 absent scraped days within calendar window): {length(repost_ids)}"),
    str_glue("  = {round(length(repost_ids)/nrow(id_summary)*100,1)}% of all {nrow(id_summary)} ids"),
    str_glue("Median calendar days listed before first gap: {round(summary_stats$days_before_median,1)}"),
    str_glue("Mean +/- SD: {round(summary_stats$days_before_mean,1)} +/- {round(summary_stats$days_before_sd,1)}"),
    str_glue("IQR [Q1, Q3]: [{round(summary_stats$days_before_q25,1)}, {round(summary_stats$days_before_q75,1)}]"),
    str_glue("Proportion of first gaps starting 10-18 days after listing: {round(within_14*100,1)}%"),
    str_glue("  (tests the '14-day mandatory re-upload' hypothesis)"),
    "",
    "Gap calendar duration (all gaps):",
    str_glue("  Median: {round(summary_stats$gap_calendar_median,1)} days"),
    str_glue("  Mean +/- SD: {round(summary_stats$gap_calendar_mean,1)} +/- {round(summary_stats$gap_calendar_sd,1)}"),
    str_glue("  IQR: [{round(summary_stats$gap_calendar_q25,1)}, {round(summary_stats$gap_calendar_q75,1)}]"),
    "",
    "Interpretation: a concentration of first-gap starts around day 14 would",
    "support the platform's 14-day mandatory re-upload rule. The gap calendar",
    "duration reflects how long sellers wait before re-uploading their listing.",
    "See 12_duration_calendar_vs_available.R for the Cox robustness check."
  ),
  "robustness_data/11_relist_gap_note.txt"
)

message("Done ", Sys.time())
