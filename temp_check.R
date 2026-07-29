lines <- readLines("robustness/20_redraw_figures.R")
writeLines(lines[1:141], "temp_run.R")
cat("
overlap_check <- coef_plot_df %>% 
  dplyr::select(term, model, estimate, conf.low, conf.high) %>%
  tidyr::pivot_wider(names_from = model, values_from = c(estimate, conf.low, conf.high))

coef_s1_wide <- coef_plot_df %>% dplyr::filter(model == 'Cox (S1)') %>% dplyr::select(term, est_s1=estimate, low_s1=conf.low, high_s1=conf.high)
coef_r1_wide <- coef_plot_df %>% dplyr::filter(model == 'Cox / Inter-ventile (R1)') %>% dplyr::select(term, est_r1=estimate, low_r1=conf.low, high_r1=conf.high)

joined <- dplyr::inner_join(coef_s1_wide, coef_r1_wide, by='term')
non_overlap <- joined %>% dplyr::filter(high_s1 < low_r1 | high_r1 < low_s1)

print('Non-overlapping terms:')
print(non_overlap)
", file="temp_run.R", append=TRUE)
