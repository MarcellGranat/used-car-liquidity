library(tidyverse)

# Produces a wide robustness summary table.
# Columns  = each model variant tested across checks.
# Row group 1 = model aspect labels (what changes per column).
# Row group 2 = ML R², HR (price variable, exponentiated), C-index.
#
# Baseline: right-censored KNN/XGBoost price-to-value Cox specification.
# Equivalent duplicate reference columns from the censoring, imputation, and
# survival-model blocks are collapsed into the single Baseline column.
#
# Run from project root. Outputs:
#   robustness_data/summary_table.csv   (wide, one col per model variant)
#   robustness_data/summary_table.tex   (LaTeX tabular, landscape)
#   robustness_data/summary_table_article.tex (two article-ready split tables)

# ---------------------------------------------------------------------------
# 1. Read result CSVs
# ---------------------------------------------------------------------------
safe_csv <- function(p) if (file.exists(p)) read_csv(p, show_col_types = FALSE) else NULL

res_01     <- safe_csv("robustness_data/01_02_censoring_delisting_comparison.csv")
res_03     <- safe_csv("robustness_data/03_price_change_comparison.csv")
res_07_ml  <- safe_csv("robustness_data/07_imputation_ml_comparison.csv")
res_08     <- safe_csv("robustness_data/08_ensemble_benchmark.csv")
res_12     <- safe_csv("robustness_data/12_duration_definition_comparison.csv")
res_13     <- safe_csv("robustness_data/13_month_vs_quarter_comparison.csv")
res_14_ml  <- safe_csv("robustness_data/14_mice_imputation_ml_comparison.csv")
res_15     <- safe_csv("robustness_data/15_cox_price_vs_ratio_rsf.csv")
res_13_cox <- safe_csv("robustness_data/13_cox_quarter_month.csv")
res_16     <- safe_csv("robustness_data/16_imputation_rightcensored.csv")
res_17     <- safe_csv("robustness_data/17_ensemble_rightcensored.csv")
res_18     <- safe_csv("robustness_data/18_duration_weighted_price.csv")
res_19     <- safe_csv("robustness_data/19_price_range_90_110.csv")

pull_val <- function(df, row_expr, col) {
  if (is.null(df)) return(NA_real_)
  v <- df %>% filter({{ row_expr }}) %>% pull({{ col }})
  if (length(v) == 0) NA_real_ else v[[1]]
}

baseline_tuning_rsq <- 0.95234754

# ---------------------------------------------------------------------------
# 2. Column definitions: one tibble row per model variant
#    Aspect columns = character; metric columns = numeric
# ---------------------------------------------------------------------------
models <- tribble(
  ~group,              ~id,  ~censoring,                 ~selling_time,     ~offer_price,       ~imputation,              ~time_ctrl,           ~price_model, ~price_var,              ~surv_model,
  "Baseline",          "Baseline", "right-censored",     "end-start",       "last",             "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  # Censoring checks (01/02)
  "Censoring",         "C1", "sold only",                "end-start",       "last",             "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  "Censoring",         "C2", "censored, excl. reposts",  "end-start",       "last",             "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  # Price measurement checks (03)
  "Price used",        "P1", "sold only (fixed price)",  "end-start",       "last (fixed)",     "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  "Price used",        "P2", "censored",                 "end-start",       "initial",          "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  "Price used",        "P3", "censored",                 "end-start",       "average",          "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  "Price used",        "P4", "censored",                 "end-start",       "final",            "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  # Duration-weighted average price (script 18)
  "Price used",        "P5",  "right-censored",          "end-start",       "duration-wtd avg", "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  "Price used",        "P6",  "sold only",               "end-start",       "duration-wtd avg", "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  # Imputation checks: Baseline already covers KNN with the right-censored setup.
  "Imputation",        "I1", "right-censored",           "end-start",       "last",             "median/mode + miss.",     "rolling",            "XGBoost",    "price-to-value",        "Cox",
  "Imputation",        "I2", "right-censored",           "end-start",       "last",             "MICE (m=5)",             "rolling",            "XGBoost",    "price-to-value",        "Cox",
  # Duration definition (script 12, right-censored); D1 dropped (identical to Baseline)
  "Duration",          "D1", "right-censored",           "days on site",    "last",             "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "Cox",
  # Time control in ML (13)
  "Time control",     "T1",  "right-censored",            "end-start",       "last",             "kNN",                    "quarter dummy",      "XGBoost",    "price-to-value",        "Cox",
  "Time control",     "T2",  "right-censored",            "end-start",       "last",             "kNN",                    "month dummy",        "XGBoost",    "price-to-value",        "Cox",
  # Price variable & survival model type (script 15, right-censored); Baseline already covers Cox with price_diff.
  "Survival model",   "S1",  "right-censored",           "end-start",       "last",             "kNN",                    "rolling",            "-",          "offer price",           "Cox",
  "Survival model",   "S2",  "right-censored",           "end-start",       "last",             "kNN",                    "rolling",            "XGBoost",    "price-to-value",        "RSF",
  "Survival model",   "S3",  "right-censored",           "end-start",       "last",             "kNN",                    "rolling",            "-",          "offer price",           "RSF",
  # Ensemble ML (script 17, right-censored)
  "Ensemble ML",      "E1",  "right-censored",           "end-start",       "last",             "kNN",                    "rolling",            "ensemble",   "price-to-value",        "Cox",
  # Price-range restriction: 90–110% only (script 19)
  "Price range",      "R1",  "right-censored",           "end-start",       "last",             "kNN",                    "rolling",            "XGBoost",    "price-to-value (5-95%)",  "Cox",
  "Price range",      "R2",  "right-censored",           "end-start",       "last",             "kNN",                    "rolling",            "XGBoost",    "price-to-value (5-95%)",  "RSF"
)

# ---------------------------------------------------------------------------
# 3. Assign metric values
# ---------------------------------------------------------------------------
models <- models %>% mutate(
  ml_rsq = case_when(
    id == "I1" ~ pull_val(res_07_ml, str_detect(imputation, "median"), rsq),
    id == "I2" ~ pull_val(res_14_ml, str_detect(imputation, "MICE"), rsq),
    id == "T1" ~ pull_val(res_13, str_detect(method, "quarter"), rsq_mean),
    id == "T2" ~ pull_val(res_13, str_detect(method, "month"), rsq_mean),
    id %in% c("S1", "S3") ~ NA_real_,   # offer_price only — no ML step
    id == "E1" ~ NA_real_,   # ML R² not separately evaluated for the XGBoost+ranger simple average
    id %in% c("R1","R2") ~ baseline_tuning_rsq,
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"), ml_rsq),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),     ml_rsq),
    TRUE        ~ baseline_tuning_rsq
  ),
  hr = case_when(
    id == "Baseline" ~ pull_val(res_15, str_detect(label, "baseline"), hr),
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"), hr_per_1sd),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "excluding"), hr_per_1sd),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"), hr_per_1sd),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"), hr_per_1sd),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"), hr_per_1sd),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"), hr_per_1sd),
    # I1-I2: right-censored Cox (script 16)
    id == "I1" ~ pull_val(res_16, str_detect(imputation, "median"), hr_per_1sd),
    id == "I2" ~ pull_val(res_16, str_detect(imputation, "MICE"), hr_per_1sd),
    # D1: right-censored (script 12 updated)
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "available"), hr_price_diff),
    # T1/T2 use global models with time dummies.
    id == "T1" ~ pull_val(res_13_cox, str_detect(label, "quarter"), hr_per_1sd),
    id == "T2" ~ pull_val(res_13_cox, str_detect(label, "month"),   hr_per_1sd),
    # S1-S3: right-censored (script 15 updated)
    id == "S1" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), hr),
    id == "S2" ~ pull_val(res_15, str_detect(label, "price_diff") & str_detect(model, "RSF"), hr),
    id == "S3" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "RSF"), hr),
    # E1: ensemble right-censored (script 17)
    id == "E1" ~ pull_val(res_17, TRUE, hr_per_1sd),
    # P5/P6: duration-weighted price (script 18)
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"), hr_per_1sd),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),      hr_per_1sd),
    # R1/R2: price range 90-110% (script 19)
    id == "R1" ~ pull_val(res_19, str_detect(scenario, "Cox"), hr_per_1sd),
    id == "R2" ~ NA_real_
  ),
  concordance = case_when(
    id == "Baseline" ~ pull_val(res_15, str_detect(label, "baseline"), concordance_cv),
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"), concordance),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "excluding"), concordance),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"), concordance),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"), concordance),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"), concordance),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"), concordance),
    # I1-I2: right-censored concordance (script 16)
    id == "I1" ~ pull_val(res_16, str_detect(imputation, "median"), concordance),
    id == "I2" ~ pull_val(res_16, str_detect(imputation, "MICE"), concordance),
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "available"), concordance),
    id == "T1" ~ pull_val(res_13_cox, str_detect(label, "quarter"), concordance),
    id == "T2" ~ pull_val(res_13_cox, str_detect(label, "month"),   concordance),
    id == "S1" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), concordance_cv),
    id == "S2" ~ pull_val(res_15, str_detect(label, "price_diff") & str_detect(model, "RSF"), concordance_cv),
    id == "S3" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "RSF"), concordance_cv),
    id == "E1" ~ pull_val(res_17, TRUE, concordance),
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"), concordance),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),      concordance),
    id == "R1" ~ pull_val(res_19, str_detect(scenario, "Cox"), concordance_cv),
    id == "R2" ~ pull_val(res_19, str_detect(scenario, "RSF"), concordance_cv)
  ),
  # ML n: sold-population observations with ML fair prices
  ml_n = case_when(
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"), ml_n),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),     ml_n),
    id %in% c("T1","T2") ~ pull_val(res_13, str_detect(method, "rolling"), n_obs),
    id %in% c("R1","R2") ~ 563479L,
    TRUE ~ 563479L   # main rolling-window pipeline (df nrow)
  ),
  # Cox model n (total rows) and n_events
  cox_n = case_when(
    id == "Baseline" ~ pull_val(res_15, str_detect(label, "baseline"), n),
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"),       n),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "excluding"),        n),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"),      n),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"),          n),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"),          n),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"),            n),
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"), n),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),     n),
    id == "I1" ~ pull_val(res_16, str_detect(imputation, "median"), n),
    id == "I2" ~ pull_val(res_16, str_detect(imputation, "MICE"),   n),
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "available"), n),
    id == "T1" ~ pull_val(res_13_cox, str_detect(label, "quarter"), n),
    id == "T2" ~ pull_val(res_13_cox, str_detect(label, "month"),   n),
    id == "S1" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), n),
    id == "S2" ~ pull_val(res_15, str_detect(label, "price_diff") & str_detect(model, "RSF"), n),
    id == "S3" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "RSF"), n),
    id == "E1" ~ pull_val(res_17, TRUE, n),
    id == "R1" ~ pull_val(res_19, str_detect(scenario, "Cox"), n),
    id == "R2" ~ pull_val(res_19, str_detect(scenario, "RSF"), n)
  ),
  cox_events = case_when(
    id == "Baseline" ~ pull_val(res_15, str_detect(label, "baseline"), n_events),
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"),       n_events),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "excluding"),        n_events),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"),      n_events),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"),          n_events),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"),          n_events),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"),            n_events),
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"), n_events),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),     n_events),
    id == "I1" ~ pull_val(res_16, str_detect(imputation, "median"), n_events),
    id == "I2" ~ pull_val(res_16, str_detect(imputation, "MICE"),   n_events),
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "available"), n_events),
    id == "T1" ~ pull_val(res_13_cox, str_detect(label, "quarter"), n_events),
    id == "T2" ~ pull_val(res_13_cox, str_detect(label, "month"),   n_events),
    id == "S1" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), n_events),
    id == "S2" ~ pull_val(res_15, str_detect(label, "price_diff") & str_detect(model, "RSF"), n_events),
    id == "S3" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "RSF"), n_events),
    id == "E1" ~ pull_val(res_17, TRUE, n_events),
    id == "R1" ~ pull_val(res_19, str_detect(scenario, "Cox"), n_events),
    id == "R2" ~ pull_val(res_19, str_detect(scenario, "RSF"), n_events)
  ),
  # Schoenfeld residuals PH test p-values (price_diff-specific and global)
  ph_pval = case_when(
    id == "Baseline" ~ pull_val(res_15, str_detect(label, "baseline"), ph_pval),
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"),       ph_pval),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "excluding"),        ph_pval),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"),      ph_pval),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"),          ph_pval),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"),          ph_pval),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"),            ph_pval),
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"),  ph_pval),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),       ph_pval),
    id == "I1" ~ pull_val(res_16, str_detect(imputation, "median"), ph_pval),
    id == "I2" ~ pull_val(res_16, str_detect(imputation, "MICE"),   ph_pval),
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "available"), ph_pval),
    id == "T1" ~ pull_val(res_13_cox, str_detect(label, "quarter"), ph_pval),
    id == "T2" ~ pull_val(res_13_cox, str_detect(label, "month"),   ph_pval),
    id == "S1" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), ph_pval),
    id %in% c("S2","S3") ~ NA_real_,
    id == "E1" ~ pull_val(res_17, TRUE, ph_pval),
    id == "R1" ~ pull_val(res_19, str_detect(scenario, "Cox"), ph_pval),
    id == "R2" ~ NA_real_
  ),
  ph_global = case_when(
    id == "Baseline" ~ pull_val(res_15, str_detect(label, "baseline"), ph_global),
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"),       ph_global),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "excluding"),        ph_global),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"),      ph_global),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"),          ph_global),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"),          ph_global),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"),            ph_global),
    id == "P5" ~ pull_val(res_18, str_detect(scenario, "right-censored"),  ph_global),
    id == "P6" ~ pull_val(res_18, str_detect(scenario, "sold only"),       ph_global),
    id == "I1" ~ pull_val(res_16, str_detect(imputation, "median"), ph_global),
    id == "I2" ~ pull_val(res_16, str_detect(imputation, "MICE"),   ph_global),
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "available"), ph_global),
    id == "T1" ~ pull_val(res_13_cox, str_detect(label, "quarter"), ph_global),
    id == "T2" ~ pull_val(res_13_cox, str_detect(label, "month"),   ph_global),
    id == "S1" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), ph_global),
    id %in% c("S2","S3") ~ NA_real_,
    id == "E1" ~ pull_val(res_17, TRUE, ph_global),
    id == "R1" ~ pull_val(res_19, str_detect(scenario, "Cox"), ph_global),
    id == "R2" ~ NA_real_
  )
)

# ---------------------------------------------------------------------------
# 4. Build the wide table
# ---------------------------------------------------------------------------
fmt <- function(x, d = 3) ifelse(is.na(x), "--", formatC(round(x, d), digits = d, format = "f"))

fmt_n <- function(x) ifelse(is.na(x), "—", formatC(as.integer(x), big.mark = ",", format = "d"))

aspect_labels <- c(
  "Censoring", "Selling time", "Offer price", "Imputation",
  "Time control", "Price model", "Price variable", "Survival model",
  "price-to-value $N$", "$N$", "Events",
  "price-to-value $R^2$", "HR", "Concordance",
  "PH p (price_diff)", "PH p (global)"
)

make_row <- function(aspect_name, values) {
  tibble(Aspect = aspect_name, !!!setNames(as.list(values), models$id))
}

wide_table <- bind_rows(
  make_row("Censoring",      models$censoring),
  make_row("Selling time",   models$selling_time),
  make_row("Offer price",    models$offer_price),
  make_row("Imputation",     models$imputation),
  make_row("Time control",   models$time_ctrl),
  make_row("Price model",    models$price_model),
  make_row("Price variable", models$price_var),
  make_row("Survival model", models$surv_model),
  make_row("price-to-value $N$", fmt_n(models$ml_n)),
  make_row("$N$",            fmt_n(models$cox_n)),
  make_row("Events",         fmt_n(models$cox_events)),
  make_row("price-to-value $R^2$",    fmt(models$ml_rsq)),
  make_row("HR",                  fmt(models$hr)),
  make_row("Concordance",         fmt(models$concordance)),
  make_row("PH p (price_diff)",   fmt(models$ph_pval,  d = 4)),
  make_row("PH p (global)",       fmt(models$ph_global, d = 4))
)

# ---------------------------------------------------------------------------
# 5. Print to console
# ---------------------------------------------------------------------------
cat("\n=== ROBUSTNESS SUMMARY TABLE ===\n")
cat("Baseline: right-censored KNN/XGBoost price-to-value Cox specification. Group labels: C=Censoring | P=Price-used | I=Imputation | D=Duration | T=Time-control | S=Survival-model | E=Ensemble\n")

group_header <- c(
  "Aspect",
  setNames(models$group, models$id)
) %>% paste(collapse = " | ")
cat(group_header, "\n")
cat(strrep("-", 130), "\n")

print(as.data.frame(wide_table), row.names = FALSE)

# ---------------------------------------------------------------------------
# 6. Export CSV
# ---------------------------------------------------------------------------
dir.create("robustness_data", showWarnings = FALSE)
write_csv(wide_table, "robustness_data/summary_table.csv")
cat("\nSaved: robustness_data/summary_table.csv\n")

# ---------------------------------------------------------------------------
# 7. Export LaTeX
# ---------------------------------------------------------------------------
n_models <- nrow(models)

group_col_ranges <- models %>%
  mutate(col_idx = row_number() + 1L) %>%
  mutate(group_run = cumsum(group != lag(group, default = first(group)))) %>%
  group_by(group_run, group) %>%
  summarise(first = min(col_idx), last = max(col_idx), .groups = "drop") %>%
  arrange(first)

cmidrules <- group_col_ranges %>%
  mutate(rule = sprintf("\\cmidrule(lr){%d-%d}", first, last)) %>%
  pull(rule) %>% paste(collapse = "")

group_header_tex <- group_col_ranges %>%
  mutate(cell = sprintf("\\multicolumn{%d}{c}{%s}", last - first + 1, group)) %>%
  pull(cell) %>% paste(collapse = " & ")

id_header_tex  <- paste(models$id,    collapse = " & ")
col_spec       <- paste0("l", paste(rep("c", n_models), collapse = ""))

sep_row_idx <- which(wide_table$Aspect == "price-to-value $N$") - 1L

body_rows <- seq_len(nrow(wide_table)) %>% map_chr(function(i) {
  row_vals <- unlist(wide_table[i, ])
  paste(row_vals, collapse = " & ")
})

body_tex <- c(
  body_rows[seq_len(sep_row_idx)],
  "\\midrule",
  body_rows[(sep_row_idx + 1):length(body_rows)]
)

tex <- c(
  "% Auto-generated by robustness/summary_table.R",
  "% Baseline: right-censored KNN/XGBoost price-to-value Cox specification",
  "\\begin{landscape}",
  "\\begin{table}[htbp]",
  "\\centering\\small",
  sprintf("\\caption{Robustness checks: %d model variants. Baseline is the right-censored KNN/XGBoost price-to-value Cox specification. Price-to-value $N$ = price-to-value estimation set size; Cox obs = total Cox model rows; Events = sold listings.}", n_models),
  "\\label{tab:robustness_summary}",
  sprintf("\\begin{tabular}{%s}", col_spec),
  "\\toprule",
  sprintf(" & %s \\\\", group_header_tex),
  cmidrules,
  sprintf("Aspect & %s \\\\", id_header_tex),
  "\\midrule",
  paste(body_tex, collapse = " \\\\\n"),
  " \\\\",
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{table}",
  "\\end{landscape}"
)

writeLines(tex, "robustness_data/summary_table.tex")
cat("Saved: robustness_data/summary_table.tex\n")

# ---------------------------------------------------------------------------
# 8. Export article-ready split LaTeX table with two panels
# ---------------------------------------------------------------------------
article_rows <- wide_table %>%
  filter(!Aspect %in% c("PH p (price_diff)", "PH p (global)"))

article_panels <- list(
  list(ids = models$id[1:10], suffix = "A"),
  list(ids = models$id[11:nrow(models)], suffix = "B")
)

tex_cell <- function(x) {
  x_chr <- as.character(x)
  x_chr <- str_replace_all(x_chr, fixed("%"), "\\\\%")
  x_chr
}

build_article_panel <- function(panel) {
  ids <- panel$ids
  split_models <- models %>% filter(id %in% ids)
  split_rows <- article_rows %>%
    select(Aspect, all_of(ids)) %>%
    mutate(across(everything(), tex_cell))
  col_spec <- paste0("p{2.0cm}", paste(rep("p{1.48cm}", length(ids)), collapse = ""))
  body <- seq_len(nrow(split_rows)) %>% map_chr(function(i) {
    paste0(paste(unlist(split_rows[i, ]), collapse = " & "), " \\\\")
  })
  result_start_idx <- which(split_rows$Aspect == "price-to-value $N$")
  body <- append(body, "\\noalign{\\vskip 0.12em}\\hline\\noalign{\\vskip 0.12em}", after = result_start_idx - 1L)
  n_cols <- length(ids) + 1L
  c(
    sprintf("\\begin{tabular}{%s}", col_spec),
    sprintf("\\multicolumn{%d}{l}{\\textbf{Panel %s}}\\\\[0.08em]", n_cols, panel$suffix),
    "\\hline",
    sprintf("Aspect & %s \\\\", paste(split_models$id, collapse = " & ")),
    "\\hline",
    body,
    "\\hline",
    "\\end{tabular}"
  )
}

article_panel_tex <- article_panels %>%
  map(build_article_panel)

article_tex <- c(
  "\\begin{sidewaystable}[p]",
  "\\color{red}",
  "\\caption{Robustness checks for the price-to-value effect in survival models. HR denotes the hazard ratio for the standardized price-to-value variable; values below one imply longer expected selling times at higher price-to-value ratios.}",
  "\\label{tab:robustness_summary}",
  "\\centering",
  "\\tiny",
  "\\renewcommand{\\arraystretch}{0.78}",
  "\\setlength{\\tabcolsep}{2.6pt}",
  article_panel_tex[[1]],
  "\\vspace{0.45em}",
  article_panel_tex[[2]],
  "\\end{sidewaystable}"
)

writeLines(article_tex, "robustness_data/summary_table_article.tex")
cat("Saved: robustness_data/summary_table_article.tex\n")

message("Done ", Sys.time())
