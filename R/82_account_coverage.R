# Test whether differences in the number of connected bank accounts alter
# the estimated lifestyle or environmental self-identity effects.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

if (!"nr-of-bank-accounts" %in% names(selected_users)) {
  stop("82_account_coverage.R requires users$`nr-of-bank-accounts`.")
}

account_lookup <- selected_users |>
  transmute(aid, bank_accounts = as.numeric(`nr-of-bank-accounts`))

account_conflicts <- account_lookup |>
  filter(is.finite(bank_accounts)) |>
  group_by(aid) |>
  summarise(n_values = n_distinct(bank_accounts), .groups = "drop") |>
  filter(n_values > 1)
if (nrow(account_conflicts) > 0) {
  stop("Conflicting connected-account counts found for ",
       nrow(account_conflicts), " participants.")
}

account_lookup <- account_lookup |>
  group_by(aid) |>
  summarise(
    bank_accounts = if (all(is.na(bank_accounts))) NA_real_
                    else first(na.omit(bank_accounts)),
    .groups = "drop"
  ) |>
  mutate(
    bank_accounts = if_else(bank_accounts >= 1, bank_accounts, NA_real_),
    account_group = factor(
      case_when(
        bank_accounts == 1 ~ "1",
        bank_accounts == 2 ~ "2",
        bank_accounts == 3 ~ "3",
        bank_accounts >= 4 ~ "4+",
        TRUE ~ NA_character_
      ),
      levels = c("1", "2", "3", "4+")
    )
  )

annual_income <- selected_incomes |>
  semi_join(selected_months, by = c("aid", "date")) |>
  group_by(aid, date) |>
  summarise(income = sum(income, na.rm = TRUE), .groups = "drop") |>
  group_by(aid) |>
  summarise(annual_income = 12 * mean(income, na.rm = TRUE),
            income_months_observed = n(), .groups = "drop") |>
  mutate(annual_income = if_else(is.finite(annual_income) & annual_income > 0,
                                 annual_income, NA_real_))

account_data <- aggregate_person_co2e(selected_emissions) |>
  left_join(
    aggregate_person_kr(selected_spending, drop_non_cost = TRUE) |>
      select(aid, observed_annual_spending = total),
    by = "aid"
  ) |>
  left_join(target_data, by = "aid") |>
  left_join(account_lookup, by = "aid") |>
  left_join(annual_income, by = "aid") |>
  mutate(
    spending_income_ratio = if_else(
      annual_income > 0, observed_annual_spending / annual_income, NA_real_
    )
  )

# Exclude months with missing income from the mean rather than treating them
# as zero.
income_months <- account_data$income_months_observed
income_months[is.na(income_months)] <- 0L
income_months_summary <- as.data.frame(table(income_months),
                                       responseName = "participants")
names(income_months_summary)[1] <- "income_months_observed"
write.csv(income_months_summary,
          file.path(output, "account_coverage_income_months.csv"),
          row.names = FALSE)

account_descriptives <- bind_rows(lapply(LIFESTYLES, function(lifestyle) {
  account_data |>
    mutate(adopter = .data[[lifestyle]]) |>
    group_by(adopter) |>
    summarise(
      n = n(),
      n_accounts_observed = sum(!is.na(bank_accounts)),
      mean_accounts = mean(bank_accounts, na.rm = TRUE),
      median_accounts = median(bank_accounts, na.rm = TRUE),
      share_one_account = mean(bank_accounts == 1, na.rm = TRUE),
      share_three_plus = mean(bank_accounts >= 3, na.rm = TRUE),
      mean_spending_income_ratio = mean(spending_income_ratio, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(lifestyle = lifestyle, .before = 1)
}))
write.csv(account_descriptives,
          file.path(output, "account_coverage_descriptives.csv"),
          row.names = FALSE)

balance_fits <- lapply(LIFESTYLES, function(lifestyle) {
  formula <- as.formula(paste(
    "bank_accounts ~", paste(c("esi", lifestyle, ctrl_vars), collapse = " + ")
  ))
  status <- data.frame(
    section = "balance", model_family = "balance", lifestyle = lifestyle,
    outcome = "bank_accounts", specification = "Covariate-adjusted balance",
    n_input = nrow(account_data),
    n_complete = sum(complete.cases(account_data[, all.vars(formula), drop = FALSE])),
    model_n = NA_integer_, status = "ok", detail = ""
  )
  robust <- tryCatch(fit_robust(formula, account_data, glance = TRUE),
                     error = identity)
  if (inherits(robust, "error")) {
    status$status <- "failed"
    status$detail <- conditionMessage(robust)
    return(list(rows = tibble(), status = status))
  }
  rows <- robust |>
    filter(variable %in% c("esi", paste0(lifestyle, "TRUE"))) |>
    transmute(
      lifestyle, variable, estimate, stderr, t, p,
      N = model_n
    )
  status$model_n <- unique(robust$model_n)[1]
  missing_terms <- setdiff(c("esi", paste0(lifestyle, "TRUE")), rows$variable)
  if (length(missing_terms) > 0) {
    status$status <- "incomplete"
    status$detail <- paste("Missing terms:", paste(missing_terms, collapse = ", "))
  } else if (any(!is.finite(rows$estimate) | !is.finite(rows$stderr) | !is.finite(rows$p))) {
    status$status <- "incomplete"
    status$detail <- "A requested coefficient or its inference is not finite."
  }
  list(rows = rows, status = status)
})
account_balance <- bind_rows(lapply(balance_fits, `[[`, "rows"))
write.csv(account_balance, file.path(output, "account_coverage_balance.csv"),
          row.names = FALSE)

coverage_formula <- function(outcome, lifestyle, family, account_term = NULL) {
  lifestyle_term <- if (family == "additive") lifestyle
                    else paste("esi *", lifestyle)
  rhs <- c("esi", lifestyle_term, ctrl_vars, account_term)
  rhs <- unique(rhs[nzchar(rhs)])
  as.formula(paste(outcome, "~", paste(rhs, collapse = " + ")))
}

fit_coverage_spec <- function(data, outcome, lifestyle, family,
                              specification, account_term = NULL) {
  required <- unique(c(outcome, "esi", lifestyle, ctrl_vars,
                       if (!is.null(account_term)) account_term))
  model_data <- data |>
    filter(if_all(all_of(required), ~ !is.na(.))) |>
    droplevels()
  status <- data.frame(
    section = "coverage", model_family = family, lifestyle = lifestyle,
    outcome = outcome, specification = specification,
    n_input = nrow(data), n_complete = nrow(model_data),
    model_n = NA_integer_, status = "ok", detail = ""
  )
  if (nrow(model_data) < 30) {
    status$status <- "skipped"
    status$detail <- "Fewer than 30 complete cases."
    return(list(rows = tibble(), status = status))
  }
  if (identical(account_term, "account_group") &&
      nlevels(model_data$account_group) < 2) {
    status$status <- "skipped"
    status$detail <- "Fewer than two connected-account groups."
    return(list(rows = tibble(), status = status))
  }

  robust <- tryCatch(
    fit_robust(coverage_formula(outcome, lifestyle, family, account_term),
               model_data, glance = TRUE),
    error = identity
  )
  if (inherits(robust, "error")) {
    status$status <- "failed"
    status$detail <- conditionMessage(robust)
    return(list(rows = tibble(), status = status))
  }
  key_terms <- c("esi", paste0(lifestyle, "TRUE"))
  if (family == "interaction") key_terms <- c(key_terms, paste0("esi:", lifestyle, "TRUE"))
  rows <- robust |>
    filter(variable %in% key_terms) |>
    transmute(
      model_family = family,
      lifestyle,
      outcome,
      specification,
      variable,
      N = model_n,
      estimate, stderr, t, p,
      conf.low = estimate - 1.96 * stderr,
      conf.high = estimate + 1.96 * stderr
    )
  status$model_n <- unique(robust$model_n)[1]
  missing_terms <- setdiff(key_terms, rows$variable)
  if (length(missing_terms) > 0) {
    status$status <- "incomplete"
    status$detail <- paste("Missing terms:", paste(missing_terms, collapse = ", "))
  } else if (any(!is.finite(rows$estimate) | !is.finite(rows$stderr) | !is.finite(rows$p))) {
    status$status <- "incomplete"
    status$detail <- "A requested coefficient or its inference is not finite."
  }
  list(rows = rows, status = status)
}

coverage_fits <- list()
for (family in c("additive", "interaction")) {
  for (lifestyle in LIFESTYLES) {
    for (outcome_type in c("total", "direct", "indirect")) {
      outcome <- if (outcome_type == "total") "total"
                 else paste0(outcome_type, "_", lifestyle)
      complete_data <- account_data |>
        filter(!is.na(bank_accounts))

      coverage_fits[[length(coverage_fits) + 1L]] <- fit_coverage_spec(
        complete_data, outcome, lifestyle, family, "Reference (account-observed sample)"
      )
      coverage_fits[[length(coverage_fits) + 1L]] <- fit_coverage_spec(
        complete_data, outcome, lifestyle, family, "+ connected accounts (linear)",
        "bank_accounts"
      )
      coverage_fits[[length(coverage_fits) + 1L]] <- fit_coverage_spec(
        complete_data, outcome, lifestyle, family, "+ connected-account fixed effects",
        "account_group"
      )

      for (group in levels(account_lookup$account_group)) {
        coverage_fits[[length(coverage_fits) + 1L]] <- fit_coverage_spec(
          filter(complete_data, account_group == group),
          outcome, lifestyle, family, paste0("Account stratum: ", group)
        )
      }
      for (bounds in list(c(0.50, 1.50), c(0.25, 2.00))) {
        coverage_fits[[length(coverage_fits) + 1L]] <- fit_coverage_spec(
          filter(complete_data,
                 spending_income_ratio >= bounds[[1]],
                 spending_income_ratio <= bounds[[2]]),
          outcome, lifestyle, family,
          sprintf("Observed spending %.0f-%.0f%% of annual income",
                  100 * bounds[[1]], 100 * bounds[[2]])
        )
      }
    }
  }
}

account_model_status <- do.call(rbind, c(lapply(balance_fits, `[[`, "status"),
                                         lapply(coverage_fits, `[[`, "status")))
write.csv(account_model_status,
          file.path(output, "account_coverage_model_status.csv"), row.names = FALSE)
account_robustness <- bind_rows(lapply(coverage_fits, `[[`, "rows"))
if (nrow(account_robustness) == 0) {
  stop("No account-coverage models produced coefficients; see account_coverage_model_status.csv.")
}
reference_estimates <- account_robustness |>
  filter(specification == "Reference (account-observed sample)") |>
  select(model_family, lifestyle, outcome, variable,
         reference_estimate = estimate)
account_robustness <- account_robustness |>
  left_join(reference_estimates,
            by = c("model_family", "lifestyle", "outcome", "variable")) |>
  mutate(
    change_from_reference = estimate - reference_estimate,
    pct_change_in_magnitude = if_else(
      abs(reference_estimate) > .Machine$double.eps,
      100 * (abs(estimate) - abs(reference_estimate)) /
        abs(reference_estimate),
      NA_real_
    )
  )
write.csv(account_robustness,
          file.path(output, "account_coverage_robustness.csv"),
          row.names = FALSE)

cat(sprintf(
  "  Connected accounts observed for %d/%d participants; median %.1f.\n",
  sum(!is.na(account_data$bank_accounts)), nrow(account_data),
  median(account_data$bank_accounts, na.rm = TRUE)
))
cat("  Saved: account_coverage_descriptives.csv, account_coverage_balance.csv, account_coverage_robustness.csv\n")
cat("  Saved: account_coverage_income_months.csv, account_coverage_model_status.csv\n")
if (any(account_model_status$status == "skipped")) {
  warning("Some account-coverage specifications were skipped; see account_coverage_model_status.csv.")
}
if (any(account_model_status$status %in% c("failed", "incomplete"))) {
  stop("Account-coverage specifications failed or lack coefficients; see account_coverage_model_status.csv.")
}
