# Verify that residuals keep missing rows aligned and that `.norm_ci`
# returns the expected column names in `R/90_si_residuals.R`.
setwd("R")
lines = readLines("90_si_residuals.R")
residual_line = grep("^  res    = residuals\\(lm\\(", lines, value = TRUE)
stopifnot(length(residual_line) == 1)

lm_data_si = data.frame(y = 1:7, x = c(1, 2, NA, 4, 5, 6, 7))
f = y ~ x
eval(parse(text = residual_line))
stopifnot(length(res) == nrow(lm_data_si), is.na(res[3]))

expressions = parse("90_si_residuals.R")
ci_definition = Filter(function(x) {
  is.call(x) && (identical(x[[1]], as.name("=")) || identical(x[[1]], as.name("<-"))) &&
    identical(x[[2]], as.name(".norm_ci"))
}, as.list(expressions))
stopifnot(length(ci_definition) == 1)
env = new.env(parent = globalenv())
env$boot.ci = function(...) {
  list(normal = matrix(c(0.95, -1, 1), nrow = 1,
                       dimnames = list(NULL, c("conf", "", ""))))
}
eval(ci_definition[[1]], envir = env)
ci = env$.norm_ci(NULL, 1, "ci_pos")
combined = cbind(res = res, lm_data_si, ci_pos = ci)
stopifnot(all(c("ci_pos.V2", "ci_pos.V3") %in% names(combined)))
env$boot.ci = function(...) list(normal = NULL)
error = tryCatch(env$.norm_ci(NULL, 1, "ci_pos"), error = identity)
stopifnot(inherits(error, "error"))
cat("Residual alignment and CI checks passed.\n")
