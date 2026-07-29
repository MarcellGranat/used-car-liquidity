lines <- readLines("robustness/20_redraw_figures.R")
# extract just the setup part up to term selection
writeLines(lines[1:110], "temp_check_features_eval.R")
cat("
print('Selected terms in S1:')
print(terms_s1)

# we can just print the coefficients from cox_s1
coefs <- broom::tidy(cox_s1) %>% select(term, estimate)
print('Coefficients:')
print(as.data.frame(coefs))
", file="temp_check_features_eval.R", append=TRUE)
