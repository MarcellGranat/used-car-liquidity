main.tex is the manuscript we sent to the journal and we got back the critics from it. The final goal is to execute the required robustness tests. Please write the codes in robustness/ and save all outputs in robustness_data/

Add reviewer-requested robustness checks with minimal changes to the existing pipeline. Do not rewrite the main methodology unless strictly necessary. Keep the current baseline specification intact, and add alternative specifications, diagnostic outputs, and sensitivity tables around it.
Implement the following as additional robustness modules or optional pipeline steps.
1. Censoring robustness
- Keep the existing baseline if needed.
- Add an alternative survival dataset where listings active at the final observation date are right-censored.
- In this robustness version:
  - event = 1 for observed delisting/sale
  - event = 0 for listings still active at the final observation date
  - duration_end = final_observation_date for censored observations
- Output a comparison table between the original baseline and the right-censored specification.
2. Delisting assumption robustness
- Add sensitivity scenarios for the interpretation of delistings.
- Do not replace the main assumption globally.
- Estimate and compare Cox models under:
  - baseline assumption
  - right-censor active end-window listings
  - exclude or censor suspicious reposts/deletions if identifiable
- Save coefficients, standard errors, hazard ratios, and sample sizes in one robustness table.
3. Price-change robustness
- Keep the fixed-price sample as the main specification.
- Add a robustness check that includes listings with price changes if the data allow it.
- If time-varying covariates are easy to construct, create a time-varying price-to-value specification.
- Otherwise, add a simpler robustness specification using initial price, final price, or average listing price.
- Output a comparison of the Cox results for:
  - fixed-price listings only
  - listings with price changes included
4. Supervised-learning target clarification
- Do not change the model structure.
- Add variable names, comments, or documentation making clear that the ML target is observed offer price, not directly observed transaction value.
- Keep existing outputs, but add an explicit note where price_to_value is constructed:
  price_to_value = observed_offer_price / predicted_offer_price
5. Inflation robustness
- Keep the existing rolling-subsample method.
- Add a benchmark ML specification that includes listing month or quarter as a time predictor.
- Compare predictive performance against the current rolling approach using the existing metrics, such as R2, RMSE, and MAE.
- Save the comparison as an additional robustness table.
6. MCA interpretability appendix output
- Do not replace MCA.
- Add an output table showing the top category loadings or contributions for the first few MCA dimensions.
- This should be an appendix/diagnostic table only.
- Save it as CSV or LaTeX-ready table.
7. Imputation robustness
- Keep KNN imputation as the baseline.
- Add one simpler imputation benchmark, such as median/mode imputation plus missingness indicators.
- Re-run the relevant ML and Cox steps with this alternative imputation.
- Output a robustness table comparing the main coefficients and predictive metrics.
8. Ensemble benchmark
- Keep XGBoost or the current best model as the main model.
- Add a simple ensemble benchmark using the average prediction from the existing candidate ML models.
- Do not restructure the whole ML training system.
- Report the ensemble’s R2, RMSE, and MAE next to the existing model comparison table.
9. Proportional hazards diagnostic
- Add a Cox proportional hazards assumption test using scaled Schoenfeld residuals.
- Report global and covariate-level tests.
- Specifically report the result for price_to_value.
- If violations are found, do not redesign the whole model; add a diagnostic note/table and, if easy, one robustness model with a time interaction or stratification.
10. Seller-pricing interpretation robustness
- Do not rewrite the paper’s framework.
- Add a helper function for interpretation:
  simulate_survival_by_offer_price(vehicle_features, candidate_offer_prices)
- The function should:
  - predict the vehicle’s offer-price benchmark using the existing ML model
  - compute price_to_value for each candidate offer price
  - generate the corresponding predicted survival curve or expected/median time-to-sale if available
- This is for interpretation only, not a replacement of the main model.
11. Minor consistency check
- Check the SVM hyperparameter table.
- If the model is described as linear SVM, remove RBF sigma.
- If RBF sigma is used, relabel it as RBF SVM.
General implementation rules:
- Preserve the current baseline pipeline.
- Add robustness checks as optional flags, separate scripts, or additional pipeline targets.
- Avoid large refactors.
- Save all new outputs under a robustness or appendix output folder.
- Each robustness result should include sample size, main coefficient or hazard ratio for price_to_value, standard error/confidence interval, and the relevant predictive metric if applicable.
