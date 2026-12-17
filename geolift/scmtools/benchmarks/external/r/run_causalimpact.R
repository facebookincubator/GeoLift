#!/usr/bin/env Rscript
# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# Runs CausalImpact (a Bayesian structural time-series model with spike-and-slab
# regression on covariates) on one benchmark panel for
# `external_adapters.causalimpact_fit` and writes the result as JSON.
# CausalImpact models one response series, so the treated geos are summed into
# the response and every other geo is a covariate. The model runs with niter,
# nseasons and alpha from the flags (CausalImpact's defaults are niter 1000 and
# nseasons 1); --seed, when given, seeds R's RNG just before the fit.
#
#   Rscript run_causalimpact.R --panel panel.csv --result result.json \
#     --treated 0,3,7 --first-day 91 --last-day 105 \
#     --alpha 0.05 --seasons 1 --mcmc-draws 1000 [--seed 1]
#
# The panel is long, with columns geo, date (a 1-based integer day) and Y. The
# result is the "Average" row of CausalImpact's summary: the effect and its
# interval in units of the summed response, and percent fields over its mean
# counterfactual prediction.

suppressPackageStartupMessages({
  library(CausalImpact)
  library(zoo)
  library(jsonlite)
})

cli <- commandArgs(trailingOnly = TRUE)
flag <- function(name, otherwise = NULL) {
  at <- match(name, cli)
  if (is.na(at) || at == length(cli)) otherwise else cli[[at + 1]]
}
seconds_since <- function(t0) as.numeric((proc.time() - t0)["elapsed"])

panel_path <- flag("--panel")
result_path <- flag("--result")
treated_arg <- flag("--treated")
if (is.null(panel_path) || is.null(result_path) || is.null(treated_arg)) {
  cat("run_causalimpact.R needs --panel, --result and --treated\n")
  quit(status = 1)
}
first_day <- as.integer(flag("--first-day", "91"))
last_day <- as.integer(flag("--last-day", "105"))
alpha <- as.numeric(flag("--alpha", "0.05"))
nseasons <- as.integer(flag("--seasons", "1"))
niter <- as.integer(flag("--mcmc-draws", "1000"))
seed <- as.integer(flag("--seed", NA))
requested <- trimws(strsplit(treated_arg, ",")[[1]])

panel <- read.csv(panel_path, stringsAsFactors = FALSE)
if (!all(c("geo", "date", "Y") %in% names(panel))) {
  cat("run_causalimpact.R: the panel needs columns geo, date and Y\n")
  quit(status = 1)
}
panel$geo <- as.character(panel$geo)

# One column of Y per geo, rows in day order.
days <- sort(unique(panel$date))
geos <- unique(panel$geo)
outcome <- sapply(geos, function(g) {
  rows <- panel[panel$geo == g, ]
  rows$Y[match(days, rows$date)]
})
treated <- intersect(requested, geos)
donors <- sort(setdiff(geos, treated))
if (length(treated) == 0) {
  cat("run_causalimpact.R: none of --treated is in the panel\n")
  quit(status = 1)
}
response <- rowSums(outcome[, treated, drop = FALSE])
series <- cbind(response, outcome[, donors, drop = FALSE])
colnames(series) <- make.names(c("response", donors))
series <- zoo(series, order.by = seq_len(nrow(series)))

clock <- proc.time()
result <- tryCatch(
  {
    model_args <- list(niter = niter, nseasons = nseasons, season.duration = 1)
    if (!is.na(seed)) set.seed(seed)
    impact <- CausalImpact(
      data = series, pre.period = c(1, first_day - 1),
      post.period = c(first_day, last_day), model.args = model_args, alpha = alpha
    )
    runtime <- seconds_since(clock)
    average <- impact$summary["Average", ]
    effect <- average$AbsEffect
    lower <- average$AbsEffect.lower
    upper <- average$AbsEffect.upper
    cf_mean <- average$Pred
    relative <- !is.na(cf_mean) && cf_mean != 0
    list(
      outcome = "fitted",
      effect = effect,
      lift = if (relative) effect / cf_mean else NA,
      lift_lower = if (relative) lower / cf_mean else NA,
      lift_upper = if (relative) upper / cf_mean else NA,
      effect_lower = lower,
      effect_upper = upper,
      p_value = average$p,
      excludes_zero = (!is.na(lower) && lower > 0) || (!is.na(upper) && upper < 0),
      counterfactual_mean = cf_mean,
      seconds = runtime
    )
  },
  error = function(e) {
    list(
      outcome = "failed", failure = conditionMessage(e),
      effect = NA, lift = NA, lift_lower = NA, lift_upper = NA,
      excludes_zero = FALSE, seconds = seconds_since(clock)
    )
  }
)

writeLines(toJSON(result, auto_unbox = TRUE, pretty = TRUE, na = "null"), result_path)
cat("run_causalimpact.R wrote", result_path, "\n")
