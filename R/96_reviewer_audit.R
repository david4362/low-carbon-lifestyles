# Check sample counts, model missingness, benchmark formulas, and category
# exclusions across the pipeline outputs. The exported tables contain only
# aggregate counts and model summaries, with no participant IDs.

local({
  model_sets <- list(
    list(family = "additive", unit = "co2e", models = add_co2e_res$models,
         comparison = co2e_res$models, data = lm_data),
    list(family = "interaction", unit = "co2e", models = co2e_res$models,
         comparison = add_co2e_res$models, data = lm_data),
    list(family = "additive", unit = "kr", models = add_kr_res$models,
         comparison = kr_res$models, data = lm_data_kr),
    list(family = "interaction", unit = "kr", models = kr_res$models,
         comparison = add_kr_res$models, data = lm_data_kr)
  )

  model_rows <- list()
  missing_rows <- list()
  for (set in model_sets) {
    person_data <- as.data.frame(set$data)
    for (i in seq_along(set$models)) {
      model <- set$models[[i]]
      full_frame <- model.frame(formula(model), data = person_data, na.action = na.pass)
      complete_rows <- sum(complete.cases(full_frame))
      model_rows[[length(model_rows) + 1L]] <- data.frame(
        family = set$family,
        unit = set$unit,
        model_name = names(set$models)[i],
        pre_credit_card_n = n_before_cc,
        credit_card_excluded_n = n_before_cc - length(selected_aids),
        sample_flow_before_credit_card = flow_table$N_remaining[nrow(flow_table) - 1L],
        eligible_n = length(unique(selected_aids)),
        eligible_n_reported_in_manuscript = 1297L,
        person_data_rows = nrow(person_data),
        person_data_unique_ids = length(unique(person_data$aid)),
        complete_case_rows = complete_rows,
        model_n = nobs(model),
        model_n_reported_in_manuscript = 1296L,
        same_cases_as_other_model_family = identical(
          rownames(model.frame(model)), rownames(model.frame(set$comparison[[i]]))
        )
      )
      missing_counts <- vapply(full_frame, function(x) sum(is.na(x)), integer(1))
      missing_rows[[length(missing_rows) + 1L]] <- data.frame(
        family = set$family,
        unit = set$unit,
        model_name = names(set$models)[i],
        variable = names(missing_counts),
        missing_rows = unname(missing_counts)
      )
    }
  }
  model_audit <- do.call(rbind, model_rows)
  model_audit$eligible_matches_manuscript <-
    model_audit$eligible_n == model_audit$eligible_n_reported_in_manuscript
  model_audit$model_matches_manuscript <-
    model_audit$model_n == model_audit$model_n_reported_in_manuscript
  model_audit$one_row_per_person <-
    model_audit$person_data_rows == model_audit$person_data_unique_ids
  model_audit$model_n_matches_complete_rows <-
    model_audit$model_n == model_audit$complete_case_rows
  model_audit$sample_flow_matches_pre_credit_card <-
    model_audit$sample_flow_before_credit_card == model_audit$pre_credit_card_n
  write.csv(model_audit, file.path(output, "review_sample_model_audit.csv"),
            row.names = FALSE)
  write.csv(do.call(rbind, missing_rows), file.path(output, "review_model_missingness.csv"),
            row.names = FALSE)

  plot_values <- read.csv(file.path(output, "waterfall_plot_values.csv"))
  labels <- c(no_car = "Car-free", no_flying = "Flight-free", no_meat = "Meat-free")
  benchmark_rows <- list()
  for (i in seq_along(LIFESTYLES)) {
    lifestyle <- LIFESTYLES[i]
    term <- paste0(lifestyle, "TRUE")
    direct_index <- 3 * i - 1
    indirect_index <- 3 * i
    total_index <- 3 * i - 2
    coefficient <- function(models, index) unname(coef(models[[index]])[term])

    focal_spending <- coefficient(add_kr_res$models, direct_index)
    non_focal_spending <- coefficient(add_kr_res$models, indirect_index)
    total_spending <- coefficient(add_kr_res$models, total_index)
    focal_emissions <- coefficient(add_co2e_res$models, direct_index)
    non_focal_emissions <- coefficient(add_co2e_res$models, indirect_index)
    total_emissions <- coefficient(add_co2e_res$models, total_index)

    non_adopters <- intensity_data[
      !is.na(intensity_data[[lifestyle]]) & !intensity_data[[lifestyle]], , drop = FALSE
    ]
    suffix <- sub("no_", "", lifestyle)
    non_focal_kr <- sum(non_adopters[[paste0("indirect_", suffix, "_kr")]])
    non_focal_co2e <- sum(non_adopters[[paste0("indirect_", suffix, "_co2e")]])
    intensity <- non_focal_co2e / non_focal_kr
    benchmark <- -focal_spending * intensity
    exported <- benchmark_table[benchmark_table$Lifestyle == lifestyle, , drop = FALSE]
    plotted <- plot_values[plot_values$category == labels[[lifestyle]] &
                             plot_values$scenario == "average", , drop = FALSE]

    benchmark_rows[[i]] <- data.frame(
      lifestyle = lifestyle,
      non_adopter_n = nrow(non_adopters),
      non_adopter_non_focal_spending_kr = non_focal_kr,
      non_adopter_non_focal_emissions_kg = non_focal_co2e,
      non_adopter_non_focal_intensity = intensity,
      additive_total_spending_kr = total_spending,
      additive_focal_spending_kr = focal_spending,
      additive_non_focal_spending_kr = non_focal_spending,
      additive_total_emissions_kg = total_emissions,
      additive_focal_emissions_kg = focal_emissions,
      additive_non_focal_emissions_kg = non_focal_emissions,
      spending_decomposition_difference_kr = total_spending - focal_spending - non_focal_spending,
      emissions_decomposition_difference_kg = total_emissions - focal_emissions - non_focal_emissions,
      benchmark_kg = benchmark,
      benchmark_positive = is.finite(benchmark) && benchmark > 0,
      spending_decomposition_matches = isTRUE(all.equal(total_spending, focal_spending + non_focal_spending)),
      emissions_decomposition_matches = isTRUE(all.equal(total_emissions, focal_emissions + non_focal_emissions)),
      benchmark_export_matches = isTRUE(all.equal(exported$Predicted_rebound_kg,
                                                   round(benchmark, 0))),
      focal_spending_export_matches = isTRUE(all.equal(exported$Direct_saving_SEK,
                                                        round(-focal_spending, 0))),
      indirect_emissions_export_matches = isTRUE(all.equal(exported$Observed_indirect_kg,
                                                            round(non_focal_emissions, 0))),
      figure_direct_matches = isTRUE(all.equal(plotted$direct, -focal_emissions / 1000)),
      figure_indirect_matches = isTRUE(all.equal(plotted$indirect, -non_focal_emissions / 1000)),
      figure_benchmark_matches = isTRUE(all.equal(plotted$rebound_non_focal, benchmark / 1000)),
      figure_marker_matches = isTRUE(all.equal(plotted$rebound_plot_x,
                                                (-focal_emissions - benchmark) / 1000))
    )
  }
  benchmark_audit <- do.call(rbind, benchmark_rows)
  write.csv(benchmark_audit, file.path(output, "review_benchmark_components.csv"),
            row.names = FALSE)

  categories <- intersect(unique(as.character(selected_spending$category)),
                          union(non_cost_categories, non_purchase_categories))
  category_rows <- lapply(categories, function(category) {
    rows <- !is.na(selected_spending$category) & selected_spending$category == category
    nonzero <- rows & !is.na(selected_spending$kr) & selected_spending$kr != 0
    data.frame(
      category = category,
      included_in_spending_models = !category %in% non_cost_categories,
      included_in_benchmark_spending = !category %in% non_purchase_categories,
      spending_kr = sum(selected_spending$kr[rows], na.rm = TRUE),
      missing_spending_rows = sum(is.na(selected_spending$kr[rows])),
      participants_with_nonzero_spending = length(unique(selected_spending$aid[nonzero]))
    )
  })
  category_audit <- do.call(rbind, category_rows)
  write.csv(category_audit, file.path(output, "review_spending_category_audit.csv"),
            row.names = FALSE)

  window_audit <- read.csv(file.path(output, "sensitivity_uncat_window_audit.csv"))
  if (any(window_audit$incomplete_selected_windows > 0 | window_audit$incomplete_emissions_windows > 0)) {
    warning("Uncategorized sensitivity has incomplete windows; inspect sensitivity_uncat_window_audit.csv.")
  }
  checks <- c("spending_decomposition_matches", "emissions_decomposition_matches",
              "benchmark_export_matches", "focal_spending_export_matches",
              "indirect_emissions_export_matches", "figure_direct_matches",
              "figure_indirect_matches", "figure_benchmark_matches", "figure_marker_matches")
  if (any(!as.matrix(benchmark_audit[, checks]))) {
    warning("Benchmark or figure values disagree; inspect review_benchmark_components.csv.")
  }
  if (any(!model_audit$one_row_per_person | !model_audit$model_n_matches_complete_rows |
          !model_audit$sample_flow_matches_pre_credit_card)) {
    warning("Sample flow or model counts need review; inspect review_sample_model_audit.csv.")
  }
  if (any(!benchmark_audit$benchmark_positive)) {
    warning("A re-spending benchmark is non-positive; review the signed spending gap and TOST margin.")
  }
  if (any(category_audit$included_in_spending_models != category_audit$included_in_benchmark_spending &
          category_audit$participants_with_nonzero_spending > 0)) {
    warning("Spending models and benchmark intensity use different category exclusions; inspect review_spending_category_audit.csv.")
  }
  warning("Alternative credit-card-transfer thresholds are not fitted by the current pipeline.")
  cat("  Saved: review_sample_model_audit.csv, review_model_missingness.csv, review_benchmark_components.csv, review_spending_category_audit.csv\n")
})
