setwd("R")
lines <- readLines("58_waterfall_data.R")
first <- grep("^stage_components\\$additive_val <-", lines)
last  <- grep("^stage_components\\$average_se <-", lines)
stopifnot(length(first) == 1, length(last) == 1, first < last)
stage_components <- data.frame(
  category = rep(c("Car-free", "Flight-free", "Meat-free"), each = 2),
  stage = rep(c("direct", "indirect"), 3), average = 0, average_se = 0
)
lm_additive_co2e_df <- data.frame(
  model_name = c("Direct emissions Car ownership", "Indirect emissions Car ownership",
                 "Direct emissions Air travel", "Indirect emissions Air travel",
                 "Direct emissions Diet", "Indirect emissions Diet"),
  term = rep(c("no_carTRUE", "no_flyingTRUE", "no_meatTRUE"), each = 2),
  estimate = seq_len(6), std.error = seq_len(6) / 10
)
eval(parse(text = lines[first:last]))
stopifnot(isTRUE(all.equal(stage_components$average, -lm_additive_co2e_df$estimate / 1000)),
          isTRUE(all.equal(stage_components$average_se, lm_additive_co2e_df$std.error / 1000)))
cat("Waterfall coefficient-selection checks passed.\n")
