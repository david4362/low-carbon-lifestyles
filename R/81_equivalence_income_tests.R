# Run two one-sided equivalence tests on indirect effects of each lifestyle
# and fit interaction models of income and lifestyle. Source this script after
# `40_interactions.R` and after `rebound_benchmark.csv` exists in `output`.
# This script writes `equivalence_tests.csv` and
# `income_lifestyle_interactions.csv` to `output`.

suppressPackageStartupMessages({
  library(dplyr); library(stringr); library(sandwich); library(lmtest); library(broom)
})

if (!exists("selected_emissions") || !exists("target_data") || !exists("control_data"))
  stop("Run 81_equivalence_income_tests.R after 10_load_data.R, 30_stat_vars.R and 40_interactions.R")
if (!exists("output") || is.null(output)) output <- get0("output_dir", ifnotfound = ".")

cat("\n========== EQUIVALENCE (TOST) + INCOME x LIFESTYLE TESTS ==========\n\n")

ctrl_vars <- ctrl_var_names(control_data)
sig <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, ".", ""))))

# Build the participant table that matches the additive models in
# `40_interactions.R`.
person_co2e <- aggregate_person_co2e(selected_emissions) |>
  left_join(target_data, by = "aid")

# Read the benchmark for proportional re-spending and use its absolute value
# as the symmetric equivalence margin for each lifestyle.
benchmark_path <- file.path(output, "rebound_benchmark.csv")
benchmark_export <- read.csv(benchmark_path)
margin_lookup <- data.frame(lifestyle = benchmark_export$Lifestyle,
                            margin_kg = abs(benchmark_export$Predicted_rebound_kg))
if (any(benchmark_export$Predicted_rebound_kg <= 0, na.rm = TRUE)) {
  warning("A benchmark is non-positive; its absolute value is used as the TOST margin.")
}
cat("Equivalence margins from rebound_benchmark.csv (proportional re-spending):\n")
print(margin_lookup)
cat("\n")

# Compute two one-sided equivalence tests around zero within the specified
# margin and return a 90 percent confidence interval. The upper test checks
# whether the effect is smaller than the positive benchmark.
.tost_one <- function(est, se, df, margin) {
  t_lower <- (est + margin) / se
  p_lower <- pt(t_lower, df, lower.tail = FALSE)
  t_upper <- (est - margin) / se
  p_upper <- pt(t_upper, df, lower.tail = TRUE)
  p_tost  <- max(p_lower, p_upper)
  tcrit90 <- qt(0.95, df)
  tibble(
    estimate_kg    = est,
    se_kg          = se,
    df             = df,
    margin_kg      = margin,
    ci90_low_kg    = est - tcrit90 * se,
    ci90_high_kg   = est + tcrit90 * se,
    p_tost         = p_tost,
    equivalent     = p_tost < 0.05,
    p_exclude_rebound = p_upper
  )
}

equiv_rows <- list()
cat("--- Part A: Equivalence (TOST) on indirect emissions (headline additive model) ---\n")
for (ls in LIFESTYLES) {
  dv  <- paste0("indirect_", ls)
  rb  <- fit_robust(make_additive_formula(dv, ls, ctrl_vars), person_co2e, glance = TRUE)
  m   <- attr(rb, "model")
  trm <- paste0(ls, "TRUE")
  i   <- match(trm, rb$variable)
  est <- rb$estimate[i]; se <- rb$stderr[i]; df <- df.residual(m)
  margin <- margin_lookup$margin_kg[margin_lookup$lifestyle == ls]
  if (length(margin) != 1 || !is.finite(margin) || margin <= 0)
    stop("A unique positive benchmark magnitude is required for ", ls, ".")
  res <- .tost_one(est, se, df, margin) |> mutate(lifestyle = ls, .before = 1)
  equiv_rows[[length(equiv_rows) + 1L]] <- res
  cat(sprintf("  %-10s indirect = %7.1f kg (90%% CI %7.1f, %7.1f) | margin +/-%5.0f | TOST p=%.3f%s | exclude-rebound p=%.3f%s\n",
              ls, est, res$ci90_low_kg, res$ci90_high_kg, margin,
              res$p_tost, sig(res$p_tost), res$p_exclude_rebound, sig(res$p_exclude_rebound)))
}
equivalence_tests <- bind_rows(equiv_rows)
write.csv(equivalence_tests, file.path(output, "equivalence_tests.csv"), row.names = FALSE)
cat("  Saved: equivalence_tests.csv\n\n")

# Standardize centered income by the standard deviation among participants
# with observed income. Keep `income_missing` in the model so that
# mean-imputed values do not distort the income slope.
inc_sd <- sd(person_co2e$income_centered[person_co2e$income_missing == 0], na.rm = TRUE)
if (!is.finite(inc_sd) || inc_sd == 0) inc_sd <- 1
person_co2e$income_z <- person_co2e$income_centered / inc_sd

# Replace raw centered income with standardized income while keeping
# environmental self-identity as a control variable.
.income_formula <- function(outcome, lifestyle) {
  ctrl2 <- setdiff(ctrl_vars, "income_centered")
  rhs <- paste(c(paste("income_z *", lifestyle), "esi", ctrl2), collapse = " + ")
  as.formula(paste(outcome, "~", rhs))
}

inc_rows <- list()
cat("--- Part B: Income x lifestyle two-way interaction (per 1 SD income) ---\n")
for (ls in LIFESTYLES) {
  for (tp in c("total", "direct", "indirect")) {
    dv <- if (tp == "total") "total" else paste0(tp, "_", ls)
    rb <- fit_robust(.income_formula(dv, ls), person_co2e, glance = TRUE)
    ls_term  <- paste0(ls, "TRUE")
    inc_term <- "income_z"
    ix_term  <- paste0("income_z:", ls, "TRUE")
    grab <- function(v) { i <- match(v, rb$variable)
                          c(est = rb$estimate[i], se = rb$stderr[i], p = rb$p[i]) }
    l  <- grab(ls_term); inc <- grab(inc_term); ix <- grab(ix_term)
    inc_rows[[length(inc_rows) + 1L]] <- tibble(
      lifestyle = ls, outcome = tp, n = attr(rb, "model") |> nobs(),
      lifestyle_est = l["est"],  lifestyle_p = l["p"],
      income_est    = inc["est"], income_p   = inc["p"],
      income_x_lifestyle_est = ix["est"], income_x_lifestyle_p = ix["p"]
    )
    cat(sprintf("  %-10s %-8s | %s=%7.0f(p=%.3f%s) income=%6.1f(p=%.3f%s) income x %s=%7.1f(p=%.3f%s)\n",
        ls, tp, ls, l["est"], l["p"], sig(l["p"]),
        inc["est"], inc["p"], sig(inc["p"]),
        ls, ix["est"], ix["p"], sig(ix["p"])))
  }
}
income_lifestyle_interactions <- bind_rows(inc_rows)
write.csv(income_lifestyle_interactions,
          file.path(output, "income_lifestyle_interactions.csv"), row.names = FALSE)
cat("  Saved: income_lifestyle_interactions.csv\n\n")
