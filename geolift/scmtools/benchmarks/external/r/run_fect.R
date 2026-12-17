#!/usr/bin/env Rscript
# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# fect wrapper (generalized synthetic control: interactive fixed effects with the
# number of factors chosen by cross-validation, parametric bootstrap inference).
# fect (Liu, Wang and Xu 2024) is MIT licensed. Its bare defaults are a TWFE fit
# with no standard errors, so the gsynth settings are passed explicitly. Single-
# and multi-treated panels go through the same call: the ATT is the equal-weight
# mean of the effect over treated post cells.
#
# CLI:
#   Rscript run_fect.R --panel panel.csv --result result.json \
#     --alpha 0.05 [--seed 1] [--nboots 200]
#
# Input:  long-format CSV with columns: id, time (integer), Y, D (1 on treated
#         post cells, else 0)
# Output: JSON with effect, effect_se, effect_lower, effect_upper, and lift,
#         lift_lower, lift_upper over the fitted counterfactual, and the selected factor count.

suppressPackageStartupMessages({
  library(fect)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
parse_arg <- function(flag, default = NULL) {
  idx <- which(args == flag)
  if (length(idx) > 0 && idx < length(args)) {
    return(args[idx + 1])
  }
  default
}

input_file <- parse_arg("--panel")
output_file <- parse_arg("--result")
alpha <- as.numeric(parse_arg("--alpha", "0.05"))
seed_arg <- parse_arg("--seed")
nboots <- as.integer(parse_arg("--nboots", "200"))

if (is.null(input_file) || is.null(output_file)) {
  cat("Usage: Rscript run_fect.R --panel <csv> --result <json> [--alpha a]\n")
  quit(status = 1)
}

panel <- read.csv(input_file, stringsAsFactors = FALSE)
if (!all(c("id", "time", "Y", "D") %in% colnames(panel))) {
  cat("Error: input CSV must have columns: id, time, Y, D\n")
  quit(status = 1)
}
seed <- if (is.null(seed_arg)) NULL else as.integer(seed_arg)

start_time <- proc.time()
result_json <- tryCatch({
  out <- fect(
    Y ~ D, data = panel, index = c("id", "time"),
    method = "gsynth", force = "unit", CV = TRUE, r = c(0, 5), k = 5,
    se = TRUE, vartype = "parametric", nboots = nboots, alpha = alpha,
    parallel = FALSE, seed = seed
  )
  elapsed <- (proc.time() - start_time)["elapsed"]

  est <- out$est.avg
  att <- unname(est[1, "ATT.avg"])
  se <- unname(est[1, "S.E."])
  ci_lower_level <- unname(est[1, "CI.lower"])
  ci_upper_level <- unname(est[1, "CI.upper"])

  # Counterfactual over the treated post cells, from the observed outcome minus the
  # equal-weight ATT those same cells average to.
  avg_cf <- mean(panel$Y[panel$D == 1]) - att
  ok <- !is.na(avg_cf) && avg_cf != 0
  list(
    outcome = "fitted", effect = att, effect_se = se,
    lift = if (ok) att / avg_cf else NA,
    lift_lower = if (ok) ci_lower_level / avg_cf else NA,
    lift_upper = if (ok) ci_upper_level / avg_cf else NA,
    effect_lower = ci_lower_level, effect_upper = ci_upper_level,
    p_value = unname(est[1, "p.value"]), r_cv = out$r.cv,
    counterfactual_mean = avg_cf, seconds = as.numeric(elapsed)
  )
}, error = function(e) {
  list(
    outcome = "failed", failure = conditionMessage(e),
    seconds = as.numeric((proc.time() - start_time)["elapsed"])
  )
})

write(toJSON(result_json, auto_unbox = TRUE, pretty = TRUE, na = "null", digits = NA), output_file)
cat("fect result written to", output_file, "\n")
