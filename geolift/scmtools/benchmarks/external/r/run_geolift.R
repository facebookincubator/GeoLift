#!/usr/bin/env Rscript
# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# Runs GeoLift-Legacy (the R GeoLift package) on one benchmark panel for
# `external_adapters.geolift_legacy_fit` and writes the result as JSON.
# GeoLift() runs at its defaults except for alpha and ConfidenceIntervals = TRUE,
# and pools the treated locations itself, so multi-treated panels need no change.
# The interval is the one GeoLift reports in `inference` (Lower.Conf.Int,
# Upper.Conf.Int); when GeoLift gives none, neither does the result.
#
#   Rscript run_geolift.R --panel panel.csv --result result.json \
#     --treated 0,3,7 --first-day 91 --last-day 105 --alpha 0.05
#
# The panel is long, with columns location, date (yyyy-mm-dd) and Y; treatment
# times are 1-based day numbers. Level fields are in outcome units; percent fields
# divide them by the mean of GeoLift's counterfactual `y_hat` over the test days.

suppressPackageStartupMessages({
  library(GeoLift)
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
  cat("run_geolift.R needs --panel, --result and --treated\n")
  quit(status = 1)
}
first_day <- as.integer(flag("--first-day", "91"))
last_day <- as.integer(flag("--last-day", "105"))
alpha <- as.numeric(flag("--alpha", "0.05"))
treated <- trimws(strsplit(treated_arg, ",")[[1]])

panel <- read.csv(panel_path, stringsAsFactors = FALSE)
if (!all(c("location", "date", "Y") %in% names(panel))) {
  cat("run_geolift.R: the panel needs columns location, date and Y\n")
  quit(status = 1)
}
panel$location <- as.character(panel$location)

clock <- proc.time()
result <- tryCatch(
  {
    geo_data <- GeoDataRead(
      data = panel, date_id = "date", location_id = "location", Y_id = "Y",
      format = "yyyy-mm-dd"
    )
    fit <- GeoLift(
      Y_id = "Y", data = geo_data, locations = treated,
      treatment_start_time = first_day, treatment_end_time = last_day,
      alpha = alpha, ConfidenceIntervals = TRUE
    )
    runtime <- seconds_since(clock)
    est <- fit$inference
    lower <- est$Lower.Conf.Int
    upper <- est$Upper.Conf.Int
    cf_mean <- mean(fit$y_hat[first_day:last_day])
    relative <- !is.na(lower) && !is.na(upper) && cf_mean != 0
    list(
      outcome = "fitted",
      effect = est$ATT,
      lift = est$ATT / cf_mean,
      lift_lower = if (relative) lower / cf_mean else NA,
      lift_upper = if (relative) upper / cf_mean else NA,
      effect_lower = lower,
      effect_upper = upper,
      p_value = est$pvalue,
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
cat("run_geolift.R wrote", result_path, "\n")
