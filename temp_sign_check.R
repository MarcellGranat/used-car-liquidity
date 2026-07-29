lines <- readLines("robustness/20_redraw_figures.R")
writeLines(lines[1:141], "temp_sign_check_eval.R")
cat("
coef_s1_est <- coef_plot_df %>% dplyr::filter(model == 'Cox (S1)') %>% dplyr::select(term, est_s1=estimate)
coef_r1_est <- coef_plot_df %>% dplyr::filter(model == 'Cox / Inter-ventile (R1)') %>% dplyr::select(term, est_r1=estimate)

joined_est <- dplyr::inner_join(coef_s1_est, coef_r1_est, by='term')
sign_switch <- joined_est %>% dplyr::filter(sign(est_s1) != sign(est_r1))

print('Terms with sign switch:')
print(sign_switch)
", file="temp_sign_check_eval.R", append=TRUE)
