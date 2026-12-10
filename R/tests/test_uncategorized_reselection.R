# Test sample reselection, baseline agreement, and incomplete-window errors
# in `83_uncategorized_sensitivity.R` without TRE data.
setwd("R")
source("00_constants.R")
consecutive_months <- 12L
max_cost_uncategorized <- UNCAT_THRESHOLD_DEFAULT
apply_measurement_error_filters <- FALSE
use_income_linkage_filter <- FALSE
users <- data.frame(aid = LETTERS[1:6], no_car = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE),
                    no_flying = c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE),
                    no_meat = c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE))
dates <- seq(as.Date("2022-01-01"), by = "month", length.out = 13)
monthly_spending <- expand.grid(aid = users$aid, date = dates, stringsAsFactors = FALSE)
monthly_spending$category <- "other.kr"
monthly_spending$kr <- 1
monthly_emissions <- monthly_spending
monthly_emissions$category <- "other.co2e"
monthly_emissions$co2e <- 1
monthly_incomes <- data.frame(aid = character(), date = as.Date(character()), income = numeric())
sample_flow_data <- list(valid_aids_adults = character(),
                         valid_aids_consecutivemonths = character(),
                         random_sample = "F", not_unknown_edu = character(), all_aids = character())
selected_aids <- c("A", "B", "C")
window <- function(aid, shifted = FALSE) {
  data.frame(aid = aid, date = dates[if (shifted) 2:13 else 1:12])
}
selected_months <- do.call(rbind, lapply(selected_aids, window))
esi <- data.frame(aid = selected_aids, esi = c(-1, 0, 1))
survey <- data.frame(aid = users$aid)
esi_main <- list()
projection_calls <- character()
control_windows <- list()
target_windows <- list()
cap_windows <- list()

select_uncat_months <- function(monthly_spending, threshold, window, min_consumption) {
  stopifnot(window == consecutive_months, identical(min_consumption, -Inf))
  ids <- if (threshold == 0.05) c("A", "C") else if (threshold == 0.10) c("A", "B", "C") else
    if (threshold == 0.15) c("A", "B", "C", "D") else c("A", "B", "C", "D", "E")
  ids <- intersect(ids, unique(monthly_spending$aid))
  do.call(rbind, lapply(ids, function(id) {
    start <- if (id == "A" && threshold != 0.10) 2L else 1L
    data.frame(aid = id, date = dates[start:(start + 11L)])
  }))
}
compute_cc_excluded_aids <- function(monthly_spending, aids, months, threshold) intersect(aids, "E")
project_esi <- function(survey, aids, esi_main) {
  projection_calls <<- union(projection_calls, aids)
  data.frame(aid = aids, esi = 0)
}
build_control_data <- function(users, monthly_incomes, months, aids) {
  control_windows[[length(control_windows) + 1L]] <<- months
  data.frame(aid = aids, x = seq_along(aids))
}
build_target_data <- function(users, emissions, esi, control_data) {
  target_windows[[length(target_windows) + 1L]] <<- unique(emissions[, c("aid", "date")])
  result <- merge(control_data, users[, c("aid", LIFESTYLES)], by = "aid", all.x = TRUE)
  merge(result, esi, by = "aid", all.x = TRUE)
}
apply_p99_caps <- function(emissions, spending) {
  cap_windows[[length(cap_windows) + 1L]] <<- unique(emissions[, c("aid", "date")])
  list(emissions = emissions, spending = spending, n_capped_co2e = 0L, n_capped_kr = 0L)
}
aggregate_person_co2e <- function(emissions) {
  ids <- unique(emissions$aid)
  data.frame(aid = ids, total = 1, indirect_no_car = 1,
             indirect_no_flying = 1, indirect_no_meat = 1)
}
ctrl_var_names <- function(data) setdiff(names(data), "aid")
make_interaction_formula <- function(outcome, lifestyle, controls) {
  as.formula(paste(outcome, "~ esi *", lifestyle, "+", paste(controls, collapse = "+")))
}
fit_robust <- function(formula, data, glance) {
  lifestyle <- intersect(LIFESTYLES, all.vars(formula))
  data.frame(variable = c("esi", paste0(lifestyle, "TRUE"), paste0("esi:", lifestyle, "TRUE")),
             estimate = c(0.1, -0.5, 0.2), stderr = c(0.2, 0.3, 0.4),
             t = c(0.5, -1.6, 0.5), p = c(0.6, 0.1, 0.6), model_n = nrow(data))
}
lm_models_df <- do.call(rbind, lapply(seq_along(LIFESTYLES), function(i) {
  lifestyle <- LIFESTYLES[i]
  do.call(rbind, lapply(c("total", "indirect"), function(outcome) {
    label_index <- (i - 1L) * 3L + if (outcome == "total") 1L else 3L
    fitted <- fit_robust(make_interaction_formula(outcome, lifestyle, "x"),
                         data.frame(aid = selected_aids), TRUE)
    data.frame(model_name = interaction_model_labels[label_index], term = fitted$variable,
               estimate = fitted$estimate, std.error = fitted$stderr,
               p.value = fitted$p, model_n = fitted$model_n)
  }))
}))

output <- tempfile("uncat-reselection-")
dir.create(output)
invisible(capture.output(source("83_uncategorized_sensitivity.R")))
audit <- read.csv(file.path(output, "sensitivity_uncat_window_audit.csv"))
status <- read.csv(file.path(output, "sensitivity_uncat_model_status.csv"))
results <- read.csv(file.path(output, "sensitivity_uncat_threshold.csv"))
baseline <- audit[audit$baseline_threshold, ]
strict <- audit[audit$threshold == 0.05, ]
relaxed <- audit[audit$threshold == 0.15, ]
widest <- audit[audit$threshold == 0.20, ]
stopifnot(baseline$baseline_sample_matches, baseline$baseline_windows_match,
          strict$retained_changed_window > 0, strict$removed_vs_baseline > 0,
          relaxed$added_vs_baseline > 0, widest$credit_card_excluded_n > 0,
          all(audit$incomplete_selected_windows == 0), all(audit$incomplete_emissions_windows == 0),
          all(status$status == "ok"), all(status$baseline_matches_main[status$threshold == 0.10]),
          !anyDuplicated(results[c("threshold", "lifestyle", "outcome", "variable")]),
          "D" %in% projection_calls, !"F" %in% projection_calls,
          setequal(control_windows[[2]]$date[control_windows[[2]]$aid == "A"], dates[2:13]),
          setequal(target_windows[[2]]$date[target_windows[[2]]$aid == "A"], dates[2:13]),
          setequal(cap_windows[[2]]$date[cap_windows[[2]]$aid == "A"], dates[2:13]),
          "D" %in% target_windows[[3]]$aid)

original_survey <- survey
survey <- survey[survey$aid != "D", , drop = FALSE]
projection_calls <- character()
invisible(capture.output(source("83_uncategorized_sensitivity.R")))
stopifnot(!"D" %in% projection_calls)
survey <- original_survey

original_spending <- monthly_spending
apply_measurement_error_filters <- TRUE
max_transfer_like_share <- 0.4
max_single_category_share <- 1
monthly_spending$category[monthly_spending$aid == "D" & monthly_spending$date == dates[1]] <- "transfer_to_creditcard.kr"
invisible(capture.output(source("83_uncategorized_sensitivity.R")))
quality_audit <- read.csv(file.path(output, "sensitivity_uncat_window_audit.csv"))
stopifnot(quality_audit$added_vs_baseline[quality_audit$threshold == 0.15] == 0,
          quality_audit$baseline_sample_matches[quality_audit$baseline_threshold])
monthly_spending <- original_spending
apply_measurement_error_filters <- FALSE

use_income_linkage_filter <- TRUE
invisible(capture.output(suppressWarnings(source("83_uncategorized_sensitivity.R"))))
income_audit <- read.csv(file.path(output, "sensitivity_uncat_window_audit.csv"))
stopifnot(income_audit$baseline_sample_matches[income_audit$baseline_threshold])
use_income_linkage_filter <- FALSE

original_selector <- select_uncat_months
select_uncat_months <- function(monthly_spending, threshold, window, min_consumption) {
  result <- original_selector(monthly_spending, threshold, window, min_consumption)
  if (threshold == 0.15) result <- result[!(result$aid == "D" & result$date == dates[1]), ]
  result
}
invisible(capture.output(failure <- tryCatch(source("83_uncategorized_sensitivity.R"), error = identity)))
stopifnot(inherits(failure, "error"))
failed_audit <- read.csv(file.path(output, "sensitivity_uncat_window_audit.csv"))
stopifnot(any(failed_audit$incomplete_selected_windows > 0))

select_uncat_months <- original_selector
original_emissions <- monthly_emissions
monthly_emissions <- monthly_emissions[!(monthly_emissions$aid == "D" & monthly_emissions$date == dates[1]), ]
invisible(capture.output(failure <- tryCatch(source("83_uncategorized_sensitivity.R"), error = identity)))
stopifnot(inherits(failure, "error"))
failed_audit <- read.csv(file.path(output, "sensitivity_uncat_window_audit.csv"))
stopifnot(any(failed_audit$incomplete_emissions_windows > 0, na.rm = TRUE))
monthly_emissions <- original_emissions

original_fit <- fit_robust
fit_robust <- function(formula, data, glance) {
  if (nrow(data) == 4) stop("Test model failure.")
  original_fit(formula, data, glance)
}
invisible(capture.output(failure <- tryCatch(source("83_uncategorized_sensitivity.R"), error = identity)))
stopifnot(inherits(failure, "error"))
failed_models <- read.csv(file.path(output, "sensitivity_uncat_model_status.csv"))
stopifnot(any(failed_models$status == "failed"))
fit_robust <- original_fit

original_baseline <- lm_models_df
lm_models_df$estimate[2] <- lm_models_df$estimate[2] + 1
invisible(capture.output(failure <- tryCatch(source("83_uncategorized_sensitivity.R"), error = identity)))
stopifnot(inherits(failure, "error"))
failed_models <- read.csv(file.path(output, "sensitivity_uncat_model_status.csv"))
stopifnot(any(failed_models$status == "baseline_mismatch"))
lm_models_df <- original_baseline

original_selected <- selected_aids
selected_aids <- c(selected_aids, "D")
invisible(capture.output(failure <- tryCatch(source("83_uncategorized_sensitivity.R"), error = identity)))
stopifnot(inherits(failure, "error"))
failed_audit <- read.csv(file.path(output, "sensitivity_uncat_window_audit.csv"))
stopifnot(!failed_audit$baseline_sample_matches[failed_audit$baseline_threshold])
selected_aids <- original_selected
unlink(output, recursive = TRUE)
cat("Uncategorized reselection checks passed.\n")
