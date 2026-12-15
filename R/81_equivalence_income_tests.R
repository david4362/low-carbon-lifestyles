# Run two one-sided equivalence tests (TOST) on indirect emissions using the
# proportional re-spending benchmark as the equivalence margin, and fit
# income x lifestyle interaction models. Writes `equivalence_tests.csv` and
# `income_lifestyle_interactions.csv` to `output`.
#
# Unit of observation:
#   - `person_co2e`: one row per analytical participant

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(sandwich)
  library(lmtest)
})

cat("\n========== EQUIVALENCE (TOST) + INCOME x LIFESTYLE TESTS ==========\n\n")

ctrl_vars   = ctrl_var_names(control_data)
person_co2e = aggregate_person_co2e(selected_emissions) |>
  left_join(target_data, by = "aid")

# Read the proportional re-spending benchmark from `55_benchmark_baselines.R`
# and use its absolute value as the symmetric equivalence margin.
benchmark_export = read.csv(file.path(output, "rebound_benchmark.csv"))
margin_lookup = data.frame(
  lifestyle = benchmark_export$Lifestyle,
  margin_kg = abs(benchmark_export$Predicted_rebound_kg)
)
if (any(benchmark_export$Predicted_rebound_kg <= 0, na.rm = TRUE)) {
  warning("A benchmark is non-positive; its absolute value is used as the TOST margin.")
}
cat("Equivalence margins from rebound_benchmark.csv (proportional re-spending):\n")
print(margin_lookup)
cat("\n")

# Evaluate two one-sided tests around zero within +/- margin and return the
# matched 90% confidence interval and one-sided rebound-exclusion p-value.
.tost_one = function(est, se, df, margin) {
  t_lower = (est + margin) / se
  p_lower = pt(t_lower, df, lower.tail = FALSE)
  t_upper = (est - margin) / se
  p_upper = pt(t_upper, df, lower.tail = TRUE)
  p_tost  = max(p_lower, p_upper)
  tcrit90 = qt(0.95, df)
  tibble(
    estimate_kg       = est,
    se_kg             = se,
    df                = df,
    margin_kg         = margin,
    ci90_low_kg       = est - tcrit90 * se,
    ci90_high_kg      = est + tcrit90 * se,
    p_tost            = p_tost,
    equivalent        = p_tost < 0.05,
    p_exclude_rebound = p_upper
  )
}

equiv_rows = list()
cat("--- Part A: Equivalence (TOST) on indirect emissions (headline additive model) ---\n")
for (ls in LIFESTYLES) {
  dv  = paste0("indirect_", ls)
  rb  = fit_robust(make_additive_formula(dv, ls, ctrl_vars), person_co2e, glance = TRUE)
  m   = attr(rb, "model")
  i   = match(paste0(ls, "TRUE"), rb$variable)
  est = rb$estimate[i]
  se  = rb$stderr[i]
  df  = df.residual(m)
  margin = margin_lookup$margin_kg[margin_lookup$lifestyle == ls]
  # A TOST requires a strictly positive equivalence margin; stop rather than
  # substituting an arbitrary default if the benchmark is zero or non-finite.
  if (length(margin) != 1 || !is.finite(margin) || margin <= 0) {
    stop("A unique positive benchmark magnitude is required for ", ls, ".")
  }
  res = .tost_one(est, se, df, margin) |> mutate(lifestyle = ls, .before = 1)
  equiv_rows[[length(equiv_rows) + 1L]] <- res
  cat(sprintf("  %-10s indirect = %7.1f kg (90%% CI %7.1f, %7.1f) | margin +/-%5.0f | TOST p=%.3f%s | exclude-rebound p=%.3f%s\n",
              ls, est, res$ci90_low_kg, res$ci90_high_kg, margin,
              res$p_tost, sig_stars(res$p_tost), res$p_exclude_rebound, sig_stars(res$p_exclude_rebound)))
}
equivalence_tests = bind_rows(equiv_rows)
write.csv(equivalence_tests, file.path(output, "equivalence_tests.csv"), row.names = FALSE)
cat("  Saved: equivalence_tests.csv\n\n")

# Standardize centered income by the SD among participants with observed income;
# retain `income_missing` so mean-imputed rows do not distort the income slope.
inc_sd = sd(person_co2e$income_centered[person_co2e$income_missing == 0], na.rm = TRUE)
person_co2e$income_z <- person_co2e$income_centered / inc_sd

.income_formula = function(outcome, lifestyle) {
  ctrl2 = setdiff(ctrl_vars, "income_centered")
  rhs   = paste(c(paste("income_z *", lifestyle), "esi", ctrl2), collapse = " + ")
  as.formula(paste(outcome, "~", rhs))
}

inc_rows = list()
cat("--- Part B: Income x lifestyle two-way interaction (per 1 SD income) ---\n")
for (ls in LIFESTYLES) {
  for (tp in c("total", "direct", "indirect")) {
    dv       = if (tp == "total") "total" else paste0(tp, "_", ls)
    rb       = fit_robust(.income_formula(dv, ls), person_co2e, glance = TRUE)
    ls_term  = paste0(ls, "TRUE")
    inc_term = "income_z"
    ix_term  = paste0("income_z:", ls, "TRUE")
    grab = function(v) {
      i = match(v, rb$variable)
      c(est = rb$estimate[i], se = rb$stderr[i], p = rb$p[i])
    }
    l   = grab(ls_term)
    inc = grab(inc_term)
    ix  = grab(ix_term)
    inc_rows[[length(inc_rows) + 1L]] <- tibble(
      lifestyle = ls, outcome = tp, n = nobs(attr(rb, "model")),
      lifestyle_est = l["est"],   lifestyle_p = l["p"],
      income_est    = inc["est"], income_p    = inc["p"],
      income_x_lifestyle_est = ix["est"], income_x_lifestyle_p = ix["p"]
    )
    cat(sprintf("  %-10s %-8s | %s=%7.0f(p=%.3f%s) income=%6.1f(p=%.3f%s) income x %s=%7.1f(p=%.3f%s)\n",
                ls, tp, ls, l["est"], l["p"], sig_stars(l["p"]),
                inc["est"], inc["p"], sig_stars(inc["p"]),
                ls, ix["est"], ix["p"], sig_stars(ix["p"])))
  }
}
income_lifestyle_interactions = bind_rows(inc_rows)
write.csv(income_lifestyle_interactions,
          file.path(output, "income_lifestyle_interactions.csv"), row.names = FALSE)
cat("  Saved: income_lifestyle_interactions.csv\n\n")
