# Changelog

## Unreleased

- A `LAUNCH` search with `holdout_share` above 0.5 and neither `max_geo_share`
  nor `max_geo_outcome` set now tries to hold out eligible geos with at least
  a fifth of the exposed share. The same request can give a different holdout.
  Set `max_geo_share=1.0` to disable the default. Saved designs and candidate
  searches distinguish automatic holdouts from geos you explicitly held out.
- The benchmark guide now explains how to interpret coverage relative to the
  confidence level and how the Better than Legacy column counts coverage.

- A day missing for every geo, such as a tracking outage, is now skipped with a
  warning instead of raising, in design, analysis and `geo_study_config`. The
  warning lists the days and is kept in `validity_warnings`; design windows
  count only the days the panel has, and the analysis summary's Study days row
  counts the study days analyzed.
- Worker pools no longer start more processes than the CPUs the process may use,
  such as a container's CPU limit. Without a limit, nothing changes.

## 1.0.1 (2026-12-17)

- First release. `geolift.scmtools`: synthetic control (plain, augmented
  and regularized), synthetic DiD (plain and generalized), DiD and Mean 2.0
  estimators with their inference engines, power and MDE analysis, and
  experiment design; the staggered-adoption models are experimental.
  `geolift`: geo study design, declaration and analysis on top of
  `geolift.scmtools`.
