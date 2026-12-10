# Reselect participants and 12-month windows at each threshold for
# uncategorized spending. Keep environmental self-identity on the scale from
# the main sample, and rebuild controls, flying status, and 99th-percentile
# caps for each sample.

local({
  fixed_ids <- if (exists("sample_aids")) unique(sample_aids) else unique(users$aid)
  fixed_filter_names <- setdiff(names(sample_flow_data),
                                c("valid_aids_consecutivemonths", "valid_aids_income"))
  for (name in fixed_filter_names) fixed_ids <- setdiff(fixed_ids, sample_flow_data[[name]])

  candidate_spending <- monthly_spending[monthly_spending$aid %in% fixed_ids, , drop = FALSE]
  candidate_emissions <- monthly_emissions[monthly_emissions$aid %in% fixed_ids, , drop = FALSE]
  baseline_months <- as.data.frame(selected_months[selected_months$aid %in% selected_aids,
                                                    c("aid", "date"), drop = FALSE])
  thresholds <- unique(c(max_cost_uncategorized, 0.05, 0.10, 0.15, 0.20))
  if (isTRUE(use_income_linkage_filter)) {
    warning("The upstream income-linkage rule retains participants with a missing income record; confirm its intended meaning.")
  }
  result_rows <- list()
  status_rows <- list()
  audit_rows <- list()

  for (threshold in thresholds) {
    cat(sprintf("  Reselecting at uncategorized threshold %.0f%%...\n", 100 * threshold))
    # Pass `-Inf` for `min_consumption` because the main filter applies no
    # separate monthly minimum on spending.
    months <- select_uncat_months(candidate_spending, threshold = threshold,
                                   window = consecutive_months, min_consumption = -Inf)
    months <- as.data.frame(months)

    if (isTRUE(apply_measurement_error_filters)) {
      quality_data <- merge(as.data.frame(candidate_spending), months,
                            by = c("aid", "date"), sort = FALSE)
      quality_data$cost_value <- ifelse(quality_data$category %in% non_cost_categories,
                                        0, quality_data$kr)
      quality_data$transfer_value <- ifelse(quality_data$category %in% transfer_like_categories,
                                            quality_data$kr, 0)
      quality_sums <- aggregate(cbind(cost_value, transfer_value) ~ aid + date,
                                data = quality_data, FUN = sum, na.rm = TRUE)
      cost_rows <- quality_data[!quality_data$category %in% non_cost_categories, ]
      quality_max <- aggregate(kr ~ aid + date, data = cost_rows, FUN = max, na.rm = TRUE)
      quality <- merge(quality_sums, quality_max, by = c("aid", "date"), all.x = TRUE)
      quality$transfer_share <- ifelse(quality$cost_value > 0,
                                       quality$transfer_value / quality$cost_value, NA_real_)
      quality$max_share <- ifelse(quality$cost_value > 0,
                                  quality$kr / quality$cost_value, NA_real_)
      keep <- is.finite(quality$transfer_share) & is.finite(quality$max_share) &
        quality$transfer_share <= max_transfer_like_share &
        quality$max_share <= max_single_category_share
      months <- merge(months, quality[keep, c("aid", "date")], by = c("aid", "date"), sort = FALSE)
      quality_counts <- table(as.character(months$aid))
      months <- months[as.character(months$aid) %in%
                         names(quality_counts)[quality_counts == consecutive_months], , drop = FALSE]
    }

    eligible_ids <- intersect(fixed_ids, unique(months$aid))
    if (isTRUE(use_income_linkage_filter)) {
      income_months <- merge(as.data.frame(monthly_incomes[, c("aid", "date", "income")]), months,
                             by = c("aid", "date"), all.y = TRUE, sort = FALSE)
      eligible_ids <- intersect(eligible_ids, unique(income_months$aid[is.na(income_months$income)]))
    }
    excluded_cc <- compute_cc_excluded_aids(candidate_spending, eligible_ids, months,
                                            CC_SHARE_THRESHOLD_DEFAULT)
    eligible_ids <- setdiff(eligible_ids, excluded_cc)
    months <- months[months$aid %in% eligible_ids, , drop = FALSE]

    month_index <- as.integer(format(months$date, "%Y")) * 12L + as.integer(format(months$date, "%m"))
    participant_windows <- split(month_index, as.character(months$aid))
    complete_windows <- vapply(participant_windows, function(x) {
      length(x) == consecutive_months && !anyDuplicated(x) && all(diff(sort(x)) == 1L)
    }, logical(1))
    incomplete_windows <- sum(!complete_windows)
    shared_ids <- intersect(eligible_ids, selected_aids)
    overlap <- merge(months, baseline_months, by = c("aid", "date"), sort = FALSE)
    overlap_counts <- table(as.character(overlap$aid))
    matched_months <- setNames(rep.int(0L, length(shared_ids)), as.character(shared_ids))
    matched_months[names(overlap_counts)] <- as.integer(overlap_counts)
    is_baseline <- isTRUE(all.equal(threshold, max_cost_uncategorized))
    sample_matches <- if (is_baseline) setequal(eligible_ids, selected_aids) else NA
    month_keys <- paste(as.character(months$aid), as.character(months$date), sep = "\r")
    baseline_keys <- paste(as.character(baseline_months$aid), as.character(baseline_months$date), sep = "\r")
    windows_match <- if (is_baseline) setequal(month_keys, baseline_keys) else NA

    audit <- data.frame(
      threshold = threshold, baseline_threshold = is_baseline,
      before_credit_card_n = length(eligible_ids) + length(excluded_cc),
      credit_card_excluded_n = length(excluded_cc), eligible_n = length(eligible_ids),
      retained_from_baseline = length(shared_ids),
      added_vs_baseline = length(setdiff(eligible_ids, selected_aids)),
      removed_vs_baseline = length(setdiff(selected_aids, eligible_ids)),
      retained_same_window = sum(matched_months == consecutive_months),
      retained_changed_window = sum(matched_months != consecutive_months),
      incomplete_selected_windows = incomplete_windows,
      incomplete_emissions_windows = NA_integer_,
      baseline_sample_matches = sample_matches, baseline_windows_match = windows_match,
      capped_emissions_person_categories = NA_integer_, capped_spending_person_categories = NA_integer_
    )

    if (length(eligible_ids) == 0 || incomplete_windows > 0 ||
        (is_baseline && (!sample_matches || !windows_match))) {
      audit_rows[[length(audit_rows) + 1L]] <- audit
      write.csv(do.call(rbind, audit_rows), file.path(output, "sensitivity_uncat_window_audit.csv"),
                row.names = FALSE)
      stop("The reselected sample or windows failed the uncategorized audit; inspect sensitivity_uncat_window_audit.csv.")
    }

    spending <- merge(as.data.frame(candidate_spending[candidate_spending$aid %in% eligible_ids, ]),
                      months, by = c("aid", "date"), sort = FALSE)
    emissions <- merge(as.data.frame(candidate_emissions[candidate_emissions$aid %in% eligible_ids, ]),
                       months, by = c("aid", "date"), sort = FALSE)
    emission_months <- unique(emissions[, c("aid", "date")])
    emission_counts <- table(as.character(emission_months$aid))
    observed_months <- setNames(rep.int(0L, length(eligible_ids)), as.character(eligible_ids))
    observed_months[names(emission_counts)] <- as.integer(emission_counts)
    audit$incomplete_emissions_windows <- sum(observed_months != consecutive_months)
    if (audit$incomplete_emissions_windows > 0) {
      audit_rows[[length(audit_rows) + 1L]] <- audit
      write.csv(do.call(rbind, audit_rows), file.path(output, "sensitivity_uncat_window_audit.csv"),
                row.names = FALSE)
      stop("Reselected emissions do not cover every chosen month; inspect sensitivity_uncat_window_audit.csv.")
    }

    sensitivity_esi <- as.data.frame(esi[esi$aid %in% eligible_ids, , drop = FALSE])
    new_ids <- intersect(setdiff(eligible_ids, sensitivity_esi$aid), survey$aid)
    if (length(new_ids) > 0) {
      projected <- as.data.frame(project_esi(survey, new_ids, esi_main))
      sensitivity_esi <- rbind(sensitivity_esi, projected)
    }
    sensitivity_users <- users[users$aid %in% eligible_ids, , drop = FALSE]
    sensitivity_controls <- build_control_data(sensitivity_users, monthly_incomes, months, eligible_ids)
    sensitivity_targets <- build_target_data(sensitivity_users, emissions, sensitivity_esi, sensitivity_controls)
    caps <- apply_p99_caps(emissions, spending)
    audit$capped_emissions_person_categories <- caps$n_capped_co2e
    audit$capped_spending_person_categories <- caps$n_capped_kr
    audit_rows[[length(audit_rows) + 1L]] <- audit
    person <- merge(as.data.frame(aggregate_person_co2e(caps$emissions)),
                    as.data.frame(sensitivity_targets), by = "aid", all.x = TRUE, sort = FALSE)
    controls <- ctrl_var_names(sensitivity_controls)

    for (lifestyle in LIFESTYLES) {
      for (outcome in c("total", paste0("indirect_", lifestyle))) {
        fitted <- tryCatch(fit_robust(make_interaction_formula(outcome, lifestyle, controls),
                                      person, glance = TRUE), error = identity)
        status <- data.frame(threshold = threshold, lifestyle = lifestyle, outcome = outcome,
                             eligible_n = length(eligible_ids), model_n = NA_integer_,
                             status = "ok", detail = "", baseline_matches_main = NA)
        if (inherits(fitted, "error")) {
          status$status <- "failed"
          status$detail <- conditionMessage(fitted)
          status_rows[[length(status_rows) + 1L]] <- status
          next
        }
        terms <- c(paste0(lifestyle, "TRUE"), paste0("esi:", lifestyle, "TRUE"))
        indices <- match(terms, fitted$variable)
        status$model_n <- fitted$model_n[1]
        if (anyNA(indices) || any(!is.finite(fitted$estimate[indices])) ||
            any(!is.finite(fitted$stderr[indices])) || any(!is.finite(fitted$p[indices]))) {
          status$status <- "incomplete"
          status$detail <- "A requested lifestyle coefficient or its inference is missing."
          status_rows[[length(status_rows) + 1L]] <- status
          next
        }

        if (is_baseline) {
          label_index <- (match(lifestyle, LIFESTYLES) - 1L) * 3L + if (outcome == "total") 1L else 3L
          reference <- lm_models_df[lm_models_df$model_name == interaction_model_labels[label_index], ]
          reference_indices <- match(terms, reference$term)
          status$baseline_matches_main <- !anyNA(reference_indices) &&
            isTRUE(all.equal(fitted$estimate[indices], reference$estimate[reference_indices], tolerance = 1e-7)) &&
            isTRUE(all.equal(fitted$stderr[indices], reference$std.error[reference_indices], tolerance = 1e-7)) &&
            isTRUE(all.equal(fitted$p[indices], reference$p.value[reference_indices], tolerance = 1e-7)) &&
            all(fitted$model_n[indices] == reference$model_n[reference_indices])
          if (!status$baseline_matches_main) {
            status$status <- "baseline_mismatch"
            status$detail <- "The reselected baseline model differs from the main model."
          }
        }
        status_rows[[length(status_rows) + 1L]] <- status
        result_rows[[length(result_rows) + 1L]] <- data.frame(
          threshold = threshold, lifestyle = lifestyle, outcome = outcome,
          N = fitted$model_n[indices], variable = fitted$variable[indices],
          estimate = fitted$estimate[indices], stderr = fitted$stderr[indices],
          t = fitted$t[indices], p = fitted$p[indices]
        )
      }
    }
  }

  results <- if (length(result_rows) > 0) do.call(rbind, result_rows) else
    data.frame(threshold = numeric(), lifestyle = character(), outcome = character(),
               N = integer(), variable = character(), estimate = numeric(),
               stderr = numeric(), t = numeric(), p = numeric())
  status <- do.call(rbind, status_rows)
  audit <- do.call(rbind, audit_rows)
  write.csv(audit, file.path(output, "sensitivity_uncat_window_audit.csv"), row.names = FALSE)
  write.csv(status, file.path(output, "sensitivity_uncat_model_status.csv"), row.names = FALSE)
  write.csv(results, file.path(output, "sensitivity_uncat_threshold.csv"), row.names = FALSE)
  if (any(status$status != "ok")) {
    stop("An uncategorized sensitivity model failed or differed from the main baseline; inspect sensitivity_uncat_model_status.csv.")
  }
  cat("  Saved: sensitivity_uncat_threshold.csv, sensitivity_uncat_window_audit.csv, sensitivity_uncat_model_status.csv\n")
})
