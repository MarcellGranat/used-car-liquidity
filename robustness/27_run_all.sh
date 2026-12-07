#!/bin/bash
# Runs robustness/27_full_population_kfold_fold.R for every (scenario, fold)
# pair sequentially, one fresh Rscript process per pair (process isolation).
# Safe to re-run: each fold script skips if its output CSV already exists.
set -e
cd "$(dirname "$0")/.."

for scenario in price_diff offer_price range; do
  for fold in 1 2 3 4 5; do
    echo "=== $scenario fold $fold $(date) ==="
    Rscript robustness/27_full_population_kfold_fold.R "$scenario" "$fold" \
      >> "robustness_data/27_run_${scenario}.log" 2>&1
  done
done

echo "=== aggregating $(date) ==="
Rscript robustness/27_aggregate.R
echo "=== done $(date) ==="
