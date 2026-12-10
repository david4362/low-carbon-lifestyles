# Cap annual person-category totals at the 99th percentile for `_other` and
# financial categories in both emissions and spending, and export the cap
# thresholds to `p99_cap_thresholds.csv`.
#
# Unit of observation:
#   - `selected_emissions`, `selected_spending`: one row per participant x month x category

.caps <- apply_p99_caps(selected_emissions, selected_spending, output)
selected_emissions <- .caps$emissions
selected_spending  <- .caps$spending
cat(sprintf("  P99 caps applied to %d categories. Capped: %d (co2e), %d (kr)\n",
            length(.caps$target_categories_co2e),
            .caps$n_capped_co2e, .caps$n_capped_kr))
rm(.caps)
