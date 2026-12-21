# Reselect participants and 12-month windows at each uncategorized-spending
# threshold (5%, 10%, 15%, 20%), keeping ESI on the main sample's scale and
# rebuilding controls, flying status, and P99 caps at each threshold. Writes
# `sensitivity_uncat_threshold.csv`, `sensitivity_uncat_window_audit.csv`, and
# `sensitivity_uncat_model_status.csv` to `output`.
#
# Unit of observation:
#   - `person`: one row per reselected participant at a given threshold

local({
  # Start from participants passing all non-window filters (single-adult
  # household, random sample, known education, matched DeSO density).
  fixed_ids = unique(users$aid)
  for (name in setdiff(names(sample_flow_data), c("valid_aids_consecutivemonths", "valid_aids_income"))) {
    fixed_ids = setdiff(fixed_ids, sample_flow_data[[name]])
  }

  candidate_spending  = monthly_spending  |> filter(aid %in% fixed_ids)
  candidate_emissions = monthly_emissions |> filter(aid %in% fixed_ids)
  baseline_months     = selected_months   |> filter(aid %in% selected_aids) |> select(aid, date)
  thresholds          = unique(c(max_cost_uncategorized, 0.05, 0.10, 0.15, 0.20))

  result_rows = list()
  status_rows = list()
  audit_rows  = list()

  for (threshold in thresholds) {
    cat(sprintf("  Reselecting at uncategorized threshold %.0f%%...\n", 100 * threshold))
    months = select_uncat_months(
      candidate_spending,
      threshold       = threshold,
      window          = consecutive_months,
      min_consumption = NULL
    )

    eligible_ids = intersect(fixed_ids, unique(months$aid))
    eligible_ids = compute_window_income(scb_incomes, monthly_incomes, months, eligible_ids) |>
      filter(!is.na(monthly_income)) |>
      pull(aid)
    excluded_cc  = compute_cc_excluded_aids(
      candidate_spending, eligible_ids, months, CC_SHARE_THRESHOLD_DEFAULT
    )
    eligible_ids = setdiff(eligible_ids, excluded_cc)
    months       = months |> filter(aid %in% eligible_ids)

    # Audit window completeness and baseline parity against the main sample.
    month_index         = as.integer(format(months$date, "%Y")) * 12L + as.integer(format(months$date, "%m"))
    participant_windows = split(month_index, as.character(months$aid))
    complete_windows    = vapply(participant_windows, function(x) {
      length(x) == consecutive_months && !anyDuplicated(x) && all(diff(sort(x)) == 1L)
    }, logical(1))
    incomplete_windows = sum(!complete_windows)

    shared_ids     = intersect(eligible_ids, selected_aids)
    overlap_counts = inner_join(months, baseline_months, by = c("aid", "date")) |> count(aid)
    matched_months = setNames(rep.int(0L, length(shared_ids)), as.character(shared_ids))
    matched_months[as.character(overlap_counts$aid)] <- as.integer(overlap_counts$n)

    is_baseline    = isTRUE(all.equal(threshold, max_cost_uncategorized))
    sample_matches = if (is_baseline) setequal(eligible_ids, selected_aids) else NA
    month_keys     = paste(as.character(months$aid), as.character(months$date), sep = "\r")
    baseline_keys  = paste(as.character(baseline_months$aid), as.character(baseline_months$date), sep = "\r")
    windows_match  = if (is_baseline) setequal(month_keys, baseline_keys) else NA

    audit = data.frame(
      threshold                          = threshold,
      baseline_threshold                 = is_baseline,
      before_credit_card_n               = length(eligible_ids) + length(excluded_cc),
      credit_card_excluded_n             = length(excluded_cc),
      eligible_n                         = length(eligible_ids),
      retained_from_baseline             = length(shared_ids),
      added_vs_baseline                  = length(setdiff(eligible_ids, selected_aids)),
      removed_vs_baseline                = length(setdiff(selected_aids, eligible_ids)),
      retained_same_window               = sum(matched_months == consecutive_months),
      retained_changed_window            = sum(matched_months != consecutive_months),
      incomplete_selected_windows        = incomplete_windows,
      incomplete_emissions_windows       = NA_integer_,
      baseline_sample_matches            = sample_matches,
      baseline_windows_match             = windows_match,
      capped_emissions_person_categories = NA_integer_,
      capped_spending_person_categories  = NA_integer_
    )

    if (length(eligible_ids) == 0 || incomplete_windows > 0 ||
        (is_baseline && (!sample_matches || !windows_match))) {
      audit_rows[[length(audit_rows) + 1L]] <- audit
      write.csv(do.call(rbind, audit_rows),
                file.path(output, "sensitivity_uncat_window_audit.csv"), row.names = FALSE)
      stop("The reselected sample or windows failed the uncategorized audit; inspect sensitivity_uncat_window_audit.csv.")
    }

    spending  = candidate_spending  |> filter(aid %in% eligible_ids) |> semi_join(months, by = c("aid", "date"))
    emissions = candidate_emissions |> filter(aid %in% eligible_ids) |> semi_join(months, by = c("aid", "date"))

    emission_counts = emissions |> distinct(aid, date) |> count(aid)
    observed_months = setNames(rep.int(0L, length(eligible_ids)), as.character(eligible_ids))
    observed_months[as.character(emission_counts$aid)] <- as.integer(emission_counts$n)
    audit$incomplete_emissions_windows <- sum(observed_months != consecutive_months)
    if (audit$incomplete_emissions_windows > 0) {
      audit_rows[[length(audit_rows) + 1L]] <- audit
      write.csv(do.call(rbind, audit_rows),
                file.path(output, "sensitivity_uncat_window_audit.csv"), row.names = FALSE)
      stop("Reselected emissions do not cover every chosen month; inspect sensitivity_uncat_window_audit.csv.")
    }

    # Retain main-sample ESI scores for existing participants and project newly
    # eligible survey respondents onto the main ESI factor solution.
    sensitivity_esi = esi |> filter(aid %in% eligible_ids)
    new_ids         = intersect(setdiff(eligible_ids, sensitivity_esi$aid), survey$aid)
    if (length(new_ids) > 0) {
      sensitivity_esi = bind_rows(sensitivity_esi, project_esi(survey, new_ids, esi_main))
    }

    sensitivity_users    = users |> filter(aid %in% eligible_ids)
    sensitivity_controls = build_control_data(
      sensitivity_users, scb_incomes, monthly_incomes, months, eligible_ids
    )
    sensitivity_targets  = build_target_data(sensitivity_users, emissions, sensitivity_esi, sensitivity_controls)
    caps                 = apply_p99_caps(emissions, spending)

    audit$capped_emissions_person_categories <- caps$n_capped_co2e
    audit$capped_spending_person_categories  <- caps$n_capped_kr
    audit_rows[[length(audit_rows) + 1L]] <- audit

    person   = aggregate_person_co2e(caps$emissions) |> left_join(sensitivity_targets, by = "aid")
    controls = ctrl_var_names(sensitivity_controls)

    for (lifestyle in LIFESTYLES) {
      for (outcome in c("total", paste0("indirect_", lifestyle))) {
        fitted = tryCatch(
          fit_robust(make_interaction_formula(outcome, lifestyle, controls), person, glance = TRUE),
          error = identity
        )
        status = data.frame(
          threshold = threshold, lifestyle = lifestyle, outcome = outcome,
          eligible_n = length(eligible_ids), model_n = NA_integer_,
          status = "ok", detail = "", baseline_matches_main = NA
        )
        if (inherits(fitted, "error")) {
          status$status <- "failed"
          status$detail <- conditionMessage(fitted)
          status_rows[[length(status_rows) + 1L]] <- status
          next
        }

        terms   = c(paste0(lifestyle, "TRUE"), paste0("esi:", lifestyle, "TRUE"))
        indices = match(terms, fitted$variable)
        status$model_n <- fitted$model_n[1]
        if (anyNA(indices) || any(!is.finite(fitted$estimate[indices])) ||
            any(!is.finite(fitted$stderr[indices])) || any(!is.finite(fitted$p[indices]))) {
          status$status <- "incomplete"
          status$detail <- "A requested lifestyle coefficient or its inference is missing."
          status_rows[[length(status_rows) + 1L]] <- status
          next
        }

        if (is_baseline) {
          label_index       = (match(lifestyle, LIFESTYLES) - 1L) * 3L + if (outcome == "total") 1L else 3L
          reference         = lm_models_df[lm_models_df$model_name == interaction_model_labels[label_index], ]
          reference_indices = match(terms, reference$term)
          status$baseline_matches_main <- !anyNA(reference_indices) &&
            isTRUE(all.equal(fitted$estimate[indices], reference$estimate[reference_indices], tolerance = 1e-7)) &&
            isTRUE(all.equal(fitted$stderr[indices],   reference$std.error[reference_indices], tolerance = 1e-7)) &&
            isTRUE(all.equal(fitted$p[indices],        reference$p.value[reference_indices], tolerance = 1e-7)) &&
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

  results = if (length(result_rows) > 0) {
    do.call(rbind, result_rows)
  } else {
    data.frame(threshold = numeric(), lifestyle = character(), outcome = character(),
               N = integer(), variable = character(), estimate = numeric(),
               stderr = numeric(), t = numeric(), p = numeric())
  }
  status = do.call(rbind, status_rows)
  audit  = do.call(rbind, audit_rows)
  write.csv(audit,   file.path(output, "sensitivity_uncat_window_audit.csv"), row.names = FALSE)
  write.csv(status,  file.path(output, "sensitivity_uncat_model_status.csv"), row.names = FALSE)
  write.csv(results, file.path(output, "sensitivity_uncat_threshold.csv"),    row.names = FALSE)
  if (any(status$status != "ok")) {
    stop("An uncategorized sensitivity model failed or differed from the main baseline; inspect sensitivity_uncat_model_status.csv.")
  }
  cat("  Saved: sensitivity_uncat_threshold.csv, sensitivity_uncat_window_audit.csv, sensitivity_uncat_model_status.csv\n")
})
