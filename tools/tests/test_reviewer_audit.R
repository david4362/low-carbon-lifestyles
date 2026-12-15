# Verify that `R/96_reviewer_audit.R` and `R/56_benchmark_bootstrap.R` catch
# benchmark/figure mismatches and restore `.Random.seed`.
setwd("R")
set.seed(91)
n = 90L
LIFESTYLES = c("no_car", "no_flying", "no_meat")
LIFESTYLE_DISPLAY_LABELS = c(no_car = "Car-free", no_flying = "Flight-free", no_meat = "Meat-free")
selected_aids = seq_len(n)
n_before_cc = n + 1L
flow_table = data.frame(N_remaining = c(n_before_cc, n))
ctrl_vars = "x"
base = data.frame(aid = selected_aids, esi = rnorm(n), x = rnorm(n),
                  no_car = sample(c(TRUE, FALSE), n, TRUE),
                  no_flying = sample(c(TRUE, FALSE), n, TRUE),
                  no_meat = sample(c(TRUE, FALSE), n, TRUE))
base$esi[1] <- NA_real_
make_person_data = function() {
  d = base
  d$direct_no_car    <- rnorm(n)
  d$direct_no_flying <- rnorm(n)
  d$direct_no_meat   <- rnorm(n)
  d$total            <- rnorm(n)
  for (lf in LIFESTYLES) d[[paste0("indirect_", lf)]] <- d$total - d[[paste0("direct_", lf)]]
  d
}
lm_data    = make_person_data()
lm_data_kr = make_person_data()
make_models = function(data, interaction, unit) {
  labels = c("Car ownership", "Air travel", "Diet")
  result = list()
  for (i in seq_along(LIFESTYLES)) {
    lf = LIFESTYLES[i]
    for (outcome in c("total", "direct", "indirect")) {
      response = if (outcome == "total") "total" else paste0(outcome, "_", lf)
      rhs      = if (interaction) paste("esi *", lf, "+ x") else paste("esi +", lf, "+ x")
      name     = paste(tools::toTitleCase(outcome), if (unit == "co2e") "emissions" else "kr", labels[i])
      result[[name]] <- lm(as.formula(paste(response, "~", rhs)), data = data)
    }
  }
  result
}
add_co2e_res = list(models = make_models(lm_data,    FALSE, "co2e"))
co2e_res     = list(models = make_models(lm_data,    TRUE,  "co2e"))
add_kr_res   = list(models = make_models(lm_data_kr, FALSE, "kr"))
kr_res       = list(models = make_models(lm_data_kr, TRUE,  "kr"))
non_cost_categories     = c("deposit.kr", "savings.kr")
non_purchase_categories = c("savings.kr", "transfer.kr")
selected_spending = data.frame(
  aid      = selected_aids,
  category = rep(c("deposit.kr", "savings.kr", "transfer.kr"), length.out = n),
  kr       = runif(n)
)
intensity_data = base[c("aid", LIFESTYLES)]
for (s in c("car", "flying", "meat")) {
  intensity_data[[paste0("indirect_", s, "_kr")]]   <- runif(n, 100, 1000)
  intensity_data[[paste0("indirect_", s, "_co2e")]] <- runif(n, 2, 20)
}
benchmark_table = data.frame()
plot_values     = data.frame()
for (i in seq_along(LIFESTYLES)) {
  lf            = LIFESTYLES[i]
  term          = paste0(lf, "TRUE")
  focal_kr      = unname(coef(add_kr_res$models[[3 * i - 1]])[[term]])
  focal_co2e    = unname(coef(add_co2e_res$models[[3 * i - 1]])[[term]])
  indirect_co2e = unname(coef(add_co2e_res$models[[3 * i]])[[term]])
  non_adopters  = intensity_data[!intensity_data[[lf]], ]
  s             = sub("no_", "", lf)
  intensity     = sum(non_adopters[[paste0("indirect_", s, "_co2e")]]) /
    sum(non_adopters[[paste0("indirect_", s, "_kr")]])
  benchmark = -focal_kr * intensity
  benchmark_table = rbind(benchmark_table, data.frame(
    Lifestyle = lf, Direct_saving_SEK = round(-focal_kr),
    Predicted_rebound_kg = round(benchmark), Observed_indirect_kg = round(indirect_co2e)))
  plot_values = rbind(plot_values, data.frame(
    category = LIFESTYLE_DISPLAY_LABELS[[lf]], scenario = "average", direct = -focal_co2e / 1000,
    indirect = -indirect_co2e / 1000, rebound_non_focal = benchmark / 1000,
    rebound_plot_x = (-focal_co2e - benchmark) / 1000))
}
output = tempfile("review-audit-")
dir.create(output)
write.csv(plot_values, file.path(output, "waterfall_plot_values.csv"), row.names = FALSE)
write.csv(data.frame(incomplete_selected_windows = 0, incomplete_emissions_windows = 0),
          file.path(output, "sensitivity_uncat_window_audit.csv"), row.names = FALSE)
suppressWarnings(source("96_reviewer_audit.R"))
audit       = read.csv(file.path(output, "review_benchmark_components.csv"))
model_audit = read.csv(file.path(output, "review_sample_model_audit.csv"))
stopifnot(all(audit$benchmark_export_matches), all(audit$figure_benchmark_matches),
          all(audit$figure_marker_matches), all(model_audit$model_n_matches_complete_rows),
          all(model_audit$same_cases_as_other_model_family))
bad_plot = plot_values
bad_plot$rebound_plot_x[1] <- bad_plot$rebound_plot_x[1] + 1
write.csv(bad_plot, file.path(output, "waterfall_plot_values.csv"), row.names = FALSE)
invisible(capture.output(suppressWarnings(source("96_reviewer_audit.R"))))
bad_audit = read.csv(file.path(output, "review_benchmark_components.csv"))
stopifnot(!bad_audit$figure_marker_matches[1])
write.csv(plot_values, file.path(output, "waterfall_plot_values.csv"), row.names = FALSE)
saved = benchmark_table
benchmark_table$Predicted_rebound_kg[1] <- benchmark_table$Predicted_rebound_kg[1] + 1
seed_before = .Random.seed
failure = tryCatch(source("56_benchmark_bootstrap.R"), error = identity)
stopifnot(inherits(failure, "error"), identical(seed_before, .Random.seed))
benchmark_table = saved
invisible(capture.output(source("56_benchmark_bootstrap.R")))
stopifnot(file.exists(file.path(output, "benchmark_bootstrap.csv")), identical(seed_before, .Random.seed))
unlink(output, recursive = TRUE)
cat("Reviewer audit and bootstrap checks passed.\n")
