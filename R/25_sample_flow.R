# Exclude participants whose share of spending on credit-card transfers exceeds
# the default threshold, then export the sequential sample-flow table to
# `sample_flow.csv`.
#
# Unit of observation:
#   - `selected_aids`: one identifier per eligible analytical participant
#   - `flow_table`: one row per sequential inclusion filter

output_dir       <- output
sample_flow_data <- filtered
n_starting       <- length(unique(users$aid))
cat(sprintf("  Selected aids: %d | Month-user pairs: %d\n",
            length(selected_aids), nrow(selected_months)))

n_before_cc <- length(selected_aids)
cc_excluded_aids <- compute_cc_excluded_aids(
  monthly_spending, selected_aids, selected_months, CC_SHARE_THRESHOLD_DEFAULT
)
cat(sprintf("  Credit card share > %.0f%%: excluding %d (%.1f%%)\n",
            CC_SHARE_THRESHOLD_DEFAULT * 100, length(cc_excluded_aids),
            100 * length(cc_excluded_aids) / length(selected_aids)))
selected_aids <- setdiff(selected_aids, cc_excluded_aids)
cat(sprintf("  Remaining sample after cc exclusion: %d\n", length(selected_aids)))

filter_labels <- c(
  "valid_aids_adults"            = "Household with >1 adult",
  "valid_aids_consecutivemonths" = "<12 consecutive qualifying months",
  "valid_aids_income"            = "Missing income linkage in selected months",
  "valid_aids_min_income"        = "Insufficient mean income (legacy filter)",
  "random_sample"                = "Not in random sample",
  "not_vegan"                    = "Vegan diet",
  "not_seperate_house"           = "Lives in separate house",
  "not_unknown_edu"              = "Unknown education level",
  "all_aids"                     = "Missing data across sources"
)

flow_order  <- names(sample_flow_data)
all_ids     <- unique(users$aid)
current_ids <- all_ids
flow_table  <- data.frame(
  Filter          = flow_order,
  N_excluded_step = integer(length(flow_order)),
  N_remaining     = integer(length(flow_order))
)
for (i in seq_along(flow_order)) {
  next_ids <- intersect(current_ids,
                        setdiff(all_ids, sample_flow_data[[flow_order[i]]]))
  flow_table$N_excluded_step[i] <- length(setdiff(current_ids, next_ids))
  flow_table$N_remaining[i]     <- length(next_ids)
  current_ids <- next_ids
}
flow_table$Description <- filter_labels[flow_table$Filter]
flow_table <- rbind(flow_table, data.frame(
  Filter          = "credit_card_share",
  N_excluded_step = n_before_cc - length(selected_aids),
  N_remaining     = length(selected_aids),
  Description     = sprintf("Credit-card-transfer share above %.0f%%",
                            100 * CC_SHARE_THRESHOLD_DEFAULT)
))

cat("  Starting N:", n_starting, "\n")
print(flow_table)
write.csv(flow_table, file.path(output, "sample_flow.csv"), row.names = FALSE)
cat("  Saved: sample_flow.csv\n\n")
