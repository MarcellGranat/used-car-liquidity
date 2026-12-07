#!/bin/bash
# Full 8-combo offer_price aorsf tuning grid on a 300,000-row subsample,
# one fresh Rscript process per combo. price_diff already has a complete
# 8/8 grid at full population (robustness/24_*), so this only targets
# offer_price, whose full-population grid is missing 3/8 combos (OOM).
set -e
cd "$(dirname "$0")/.."

# combo mtry min_node_size num_trees (matches robustness/24_aorsf_full_population_tuning.R's grid)
COMBOS=(
  "1 9 3 100"
  "2 9 3 200"
  "3 9 20 100"
  "4 9 20 200"
  "5 29 3 100"
  "6 29 3 200"
  "7 29 20 100"
  "8 29 20 200"
)

for combo in "${COMBOS[@]}"; do
  read -r id mtry min_node trees <<< "$combo"
  echo "=== offer_price combo $id (mtry=$mtry, min_node=$min_node, trees=$trees) $(date) ===" >> robustness_data/28_run_offer_price.log
  Rscript robustness/28_aorsf_tuning_300k_single_combo.R offer_price "$id" "$mtry" "$min_node" "$trees" \
    >> robustness_data/28_run_offer_price.log 2>&1
done

echo "=== 300k grid done $(date) ===" >> robustness_data/28_run_offer_price.log
