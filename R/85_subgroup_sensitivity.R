# Test three-way interactions between lifestyle, environmental self-identity,
# and either income quartile or major-city residence. Writes
# `sensitivity_income_quartile.csv` and `sensitivity_urban_rural.csv` to
# `output`.
#
# Unit of observation:
#   - `sensitivity_data`: one row per analytical participant

local({
  run_threeway <- function(moderator_var, file_label, sens_data) {
    out <- tibble()
    # Drop controls that are collinear with the current moderator.
    ctrl <- if (moderator_var == "major_city") setdiff(ctrl_vars, "major_city") else
      if (moderator_var == "factor(income_quartile)") setdiff(ctrl_vars, c("income_centered", "income_missing")) else
      ctrl_vars
    for (lf in LIFESTYLES) {
      f  <- as.formula(paste("total_co2e ~ esi *", lf, "*", moderator_var, "+",
                             paste(ctrl, collapse = "+")))
      rb <- tryCatch(fit_robust(f, sens_data, glance = TRUE), error = function(e) {
        cat("  Warning: model failed for", lf, "\n"); NULL
      })
      if (is.null(rb)) next
      out <- bind_rows(out, tibble(
        lifestyle = lf, N = rb$model_n,
        variable = rb$variable, estimate = rb$estimate,
        stderr = rb$stderr, t = rb$t, p = rb$p
      ))
      tw <- rb |> filter(grepl(":", variable),
                         grepl(sub("factor\\((.*)\\)", "\\1", moderator_var), variable),
                         grepl("esi", variable))
      if (nrow(tw) > 0) {
        cat(sprintf("  %s: 3-way interactions (lifestyle x ESI x %s):\n",
                    lf, sub("factor\\((.*)\\)", "\\1", moderator_var)))
        for (i in seq_len(nrow(tw))) {
          cat(sprintf("    %s: est = %.1f, p = %.4f\n",
                      tw$variable[i], tw$estimate[i], tw$p[i]))
        }
      }
    }
    write.csv(out, file.path(output, file_label), row.names = FALSE)
    cat(sprintf("  Saved: %s\n", file_label))
  }

  income_quartiles <- desc_data |>
    transmute(aid, monthly_income = monthly_income_selected_months) |>
    filter(!is.na(monthly_income)) |>
    mutate(income_quartile = ntile(monthly_income, 4)) |>
    select(aid, income_quartile)

  sensitivity_data <- aggregate_person_co2e(selected_emissions) |>
    transmute(aid, total_co2e = total) |>
    left_join(target_data, by = "aid") |>
    left_join(income_quartiles, by = "aid")

  run_threeway("factor(income_quartile)", "sensitivity_income_quartile.csv", sensitivity_data)
  run_threeway("major_city",              "sensitivity_urban_rural.csv",     sensitivity_data)
  cat("\n")
})
