library(tidyverse)

# Produces a wide robustness summary table.
# Columns  = each model variant tested across checks.
# Row group 1 = model aspect labels (what changes per column).
# Row group 2 = ML R², HR (price variable, exponentiated), C-index.
#
# Run from project root. Outputs:
#   robustness_data/summary_table.csv   (wide, one col per model variant)
#   robustness_data/summary_table.tex   (LaTeX tabular, landscape)

# ---------------------------------------------------------------------------
# 1. Read result CSVs
# ---------------------------------------------------------------------------
safe_csv <- function(p) if (file.exists(p)) read_csv(p, show_col_types = FALSE) else NULL

res_01     <- safe_csv("robustness_data/01_02_censoring_delisting_comparison.csv")
res_03     <- safe_csv("robustness_data/03_price_change_comparison.csv")
res_07_ml  <- safe_csv("robustness_data/07_imputation_ml_comparison.csv")
res_07_cox <- safe_csv("robustness_data/07_imputation_cox_comparison.csv")
res_08     <- safe_csv("robustness_data/08_ensemble_benchmark.csv")
res_12     <- safe_csv("robustness_data/12_duration_definition_comparison.csv")
res_13     <- safe_csv("robustness_data/13_month_vs_quarter_comparison.csv")
res_14_ml  <- safe_csv("robustness_data/14_mice_imputation_ml_comparison.csv")
res_14_cox <- safe_csv("robustness_data/14_mice_imputation_cox_comparison.csv")
res_15     <- safe_csv("robustness_data/15_cox_price_vs_ratio_rsf.csv")

pull_val <- function(df, row_expr, col) {
  if (is.null(df)) return(NA_real_)
  v <- df %>% filter({{ row_expr }}) %>% pull({{ col }})
  if (length(v) == 0) NA_real_ else v[[1]]
}

ml_rsq_baseline <- pull_val(res_08, model == "boost_tree" & !is_ensemble, rsq_mean)

# ---------------------------------------------------------------------------
# 2. Column definitions: one tibble row per model variant
#    Aspect columns = character; metric columns = numeric
# ---------------------------------------------------------------------------
models <- tribble(
  ~group,              ~id,  ~censoring,                 ~selling_time,     ~offer_price,       ~imputation,              ~time_ctrl,           ~price_var,          ~surv_model,
  # Censoring checks (01/02)
  "Censoring",         "C1", "sold only",                "end−start",       "last",             "KNN",                    "rolling",            "price_diff",        "Cox",
  "Censoring",         "C2", "right-censored",           "end−start",       "last",             "KNN",                    "rolling",            "price_diff",        "Cox",
  "Censoring",         "C3", "censored, excl. reposts",  "end−start",       "last",             "KNN",                    "rolling",            "price_diff",        "Cox",
  # Price measurement checks (03)
  "Price used",        "P1", "sold only (fixed price)",  "end−start",       "last (fixed)",     "KNN",                    "rolling",            "price_diff",        "Cox",
  "Price used",        "P2", "censored",                 "end−start",       "initial",          "KNN",                    "rolling",            "price_diff",        "Cox",
  "Price used",        "P3", "censored",                 "end−start",       "average",          "KNN",                    "rolling",            "price_diff",        "Cox",
  "Price used",        "P4", "censored",                 "end−start",       "final",            "KNN",                    "rolling",            "price_diff",        "Cox",
  # Imputation checks (07 & 14)
  "Imputation",        "I1", "sold only",                "end−start",       "last",             "KNN",                    "rolling",            "price_diff",        "Cox",
  "Imputation",        "I2", "sold only",                "end−start",       "last",             "median/mode + miss.",     "rolling",            "price_diff",        "Cox",
  "Imputation",        "I3", "sold only",                "end−start",       "last",             "MICE (m=5)",             "rolling",            "price_diff",        "Cox",
  # Duration definition (12)
  "Duration",          "D1", "sold only",                "end−start",       "last",             "KNN",                    "rolling",            "price_diff",        "Cox",
  "Duration",          "D2", "sold only",                "days on site",    "last",             "KNN",                    "rolling",            "price_diff",        "Cox",
  # Time control in ML (13)
  "Time ctrl (ML)",   "T1",  "sold only",                "end−start",       "last",             "KNN",                    "rolling per chunk",  "—",                 "—",
  "Time ctrl (ML)",   "T2",  "sold only",                "end−start",       "last",             "KNN",                    "quarter dummy",      "—",                 "—",
  "Time ctrl (ML)",   "T3",  "sold only",                "end−start",       "last",             "KNN",                    "month dummy",        "—",                 "—",
  # Price variable & survival model type (15)
  "Survival model",   "S1",  "sold only",                "end−start",       "last",             "KNN",                    "rolling",            "price_diff",        "Cox",
  "Survival model",   "S2",  "sold only",                "end−start",       "last",             "KNN",                    "rolling",            "offer_price (raw)", "Cox",
  "Survival model",   "S3",  "sold only",                "end−start",       "last",             "KNN",                    "rolling",            "price_diff",        "RSF",
  "Survival model",   "S4",  "sold only",                "end−start",       "last",             "KNN",                    "rolling",            "offer_price (raw)", "RSF"
)

# ---------------------------------------------------------------------------
# 3. Assign metric values
# ---------------------------------------------------------------------------
models <- models %>% mutate(
  ml_rsq = case_when(
    id == "I1" ~ pull_val(res_07_ml, imputation == "KNN (baseline)", rsq),
    id == "I2" ~ pull_val(res_07_ml, str_detect(imputation, "median"), rsq),
    id == "I3" ~ pull_val(res_14_ml, str_detect(imputation, "MICE"), rsq),
    id == "T1" ~ pull_val(res_13, str_detect(method, "rolling"), rsq_mean),
    id == "T2" ~ pull_val(res_13, str_detect(method, "quarter"), rsq_mean),
    id == "T3" ~ pull_val(res_13, str_detect(method, "month"), rsq_mean),
    id %in% c("S2", "S4") ~ NA_real_,  # offer_price only — no ML step in pipeline
    TRUE        ~ ml_rsq_baseline
  ),
  hr = case_when(
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"), hr_per_1sd),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "^right-censored"), hr_per_1sd),
    id == "C3" ~ pull_val(res_01, str_detect(scenario, "excluding"), hr_per_1sd),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"), hr_per_1sd),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"), hr_per_1sd),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"), hr_per_1sd),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"), hr_per_1sd),
    id == "I1" ~ pull_val(res_07_cox, imputation == "KNN (baseline)", hr_per_1sd),
    id == "I2" ~ pull_val(res_07_cox, str_detect(imputation, "median"), hr_per_1sd),
    id == "I3" ~ pull_val(res_14_cox, str_detect(imputation, "MICE"), hr_per_1sd),
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "calendar"), hr_price_diff),
    id == "D2" ~ pull_val(res_12, str_detect(scenario, "available"), hr_price_diff),
    id %in% c("T1","T2","T3") ~ NA_real_,
    id == "S1" ~ pull_val(res_15, str_detect(label, "baseline"), hr),
    id == "S2" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), hr),
    id == "S3" ~ pull_val(res_15, str_detect(label, "price_diff") & str_detect(model, "RSF"), hr),
    id == "S4" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "RSF"), hr)
  ),
  concordance = case_when(
    id == "C1" ~ pull_val(res_01, str_detect(scenario, "^baseline"), concordance),
    id == "C2" ~ pull_val(res_01, str_detect(scenario, "^right-censored"), concordance),
    id == "C3" ~ pull_val(res_01, str_detect(scenario, "excluding"), concordance),
    id == "P1" ~ pull_val(res_03, str_detect(scenario, "fixed-price"), concordance),
    id == "P2" ~ pull_val(res_03, str_detect(scenario, "initial"), concordance),
    id == "P3" ~ pull_val(res_03, str_detect(scenario, "average"), concordance),
    id == "P4" ~ pull_val(res_03, str_detect(scenario, "final"), concordance),
    id %in% c("I1","I2","I3") ~ NA_real_,
    id == "D1" ~ pull_val(res_12, str_detect(scenario, "calendar"), concordance),
    id == "D2" ~ pull_val(res_12, str_detect(scenario, "available"), concordance),
    id %in% c("T1","T2","T3") ~ NA_real_,
    id == "S1" ~ pull_val(res_15, str_detect(label, "baseline"), concordance),
    id == "S2" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "Cox"), concordance),
    id == "S3" ~ pull_val(res_15, str_detect(label, "price_diff") & str_detect(model, "RSF"), concordance),
    id == "S4" ~ pull_val(res_15, str_detect(label, "offer_price") & str_detect(model, "RSF"), concordance)
  )
)

# ---------------------------------------------------------------------------
# 4. Build the wide table
# ---------------------------------------------------------------------------
fmt <- function(x, d = 3) ifelse(is.na(x), "—", formatC(round(x, d), digits = d, format = "f"))

aspect_labels <- c(
  "Censoring", "Selling time", "Offer price", "Imputation",
  "Time ctrl (ML)", "Price variable", "Survival model",
  "ML R²", "HR", "Concordance"
)

# Build one row per aspect as a named vector, then bind
make_row <- function(aspect_name, values) {
  tibble(Aspect = aspect_name, !!!setNames(as.list(values), models$id))
}

wide_table <- bind_rows(
  make_row("Censoring",      models$censoring),
  make_row("Selling time",   models$selling_time),
  make_row("Offer price",    models$offer_price),
  make_row("Imputation",     models$imputation),
  make_row("Time ctrl (ML)", models$time_ctrl),
  make_row("Price variable", models$price_var),
  make_row("Survival model", models$surv_model),
  make_row("ML R²",          fmt(models$ml_rsq)),
  make_row("HR",             fmt(models$hr)),
  make_row("Concordance",    fmt(models$concordance))
)

# ---------------------------------------------------------------------------
# 5. Print to console
# ---------------------------------------------------------------------------
cat("\n=== ROBUSTNESS SUMMARY TABLE ===\n")
cat("Group labels: C=Censoring | P=Price-used | I=Imputation | D=Duration | T=Time-ctrl | S=Survival-model\n")

# Print group header
group_header <- c(
  "Aspect",
  setNames(models$group, models$id)
) %>% paste(collapse = " | ")
cat(group_header, "\n")
cat(strrep("-", 120), "\n")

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

# Column-group cmidrule spans
group_col_ranges <- models %>%
  mutate(col_idx = row_number() + 1L) %>%   # +1 for the Aspect column
  group_by(group) %>%
  summarise(first = min(col_idx), last = max(col_idx), .groups = "drop")

cmidrules <- group_col_ranges %>%
  mutate(rule = sprintf("\\cmidrule(lr){%d-%d}", first, last)) %>%
  pull(rule) %>% paste(collapse = "")

group_header_tex <- group_col_ranges %>%
  mutate(cell = sprintf("\\multicolumn{%d}{c}{%s}", last - first + 1, group)) %>%
  pull(cell) %>% paste(collapse = " & ")

id_header_tex  <- paste(models$id,    collapse = " & ")
col_spec       <- paste0("l", paste(rep("c", n_models), collapse = ""))

sep_row_idx <- which(wide_table$Aspect == "ML R²") - 1L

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
  "\\begin{landscape}",
  "\\begin{table}[htbp]",
  "\\centering\\small",
  sprintf("\\caption{Robustness checks: %d model variants}", n_models),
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

message("Done ", Sys.time())
