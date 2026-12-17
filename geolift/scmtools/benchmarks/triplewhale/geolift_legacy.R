# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# GeoLift-Legacy readout of one holdout on every window, for runner.py.
#
#   Rscript geolift_legacy.R MARKETS WINDOWS_CSV OUT_CSV ALPHA
#
# MARKETS: comma-separated holdout states. WINDOWS_CSV: long rows (window, location, date, Y); each
# window is 386 days whose last 21 are the test period, with any planted drop already applied. Per
# window, GeoLift() at ALPHA with ConfidenceIntervals = TRUE, package defaults otherwise (two-sided
# "Total" test). Writes window, incremental (the holdout's total effect over the test period), lower
# and upper (the package's interval on that total), pvalue, error and seconds. The interval comes
# from GeoLift's unseeded permutations, so it varies from run to run; the estimate does not.

suppressPackageStartupMessages(library(GeoLift))
args <- commandArgs(trailingOnly = TRUE)
markets <- strsplit(args[1], ",")[[1]]
alpha <- as.numeric(args[4])
all <- read.csv(args[2], stringsAsFactors = FALSE)
rows <- list()
for (w in unique(all$window)) {
  t0 <- Sys.time()
  r <- tryCatch({
    geo <- GeoDataRead(data = all[all$window == w, c("location", "date", "Y")], date_id = "date",
                       location_id = "location", Y_id = "Y", format = "yyyy-mm-dd", summary = FALSE)
    # A holdout state with no pre-period revenue in this window is not in the panel; fit on the others.
    mk <- markets[markets %in% unique(geo$location)]
    GeoLift(Y_id = "Y", location_id = "location", time_id = "time", data = geo, locations = mk,
            treatment_start_time = max(geo$time) - 20, treatment_end_time = max(geo$time),
            alpha = alpha, ConfidenceIntervals = TRUE)
  }, error = function(e) e)
  ok <- !inherits(r, "error")
  num <- function(x) if (ok && length(x) == 1 && is.numeric(x) && is.finite(x)) x else NA
  rows[[length(rows) + 1]] <- data.frame(window = w, incremental = num(r$incremental),
                                         lower = num(r$lower_bound), upper = num(r$upper_bound),
                                         pvalue = num(r$inference$pvalue),
                                         error = if (ok) NA else substr(conditionMessage(r), 1, 300),
                                         seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}
write.csv(do.call(rbind, rows), args[3], row.names = FALSE)
