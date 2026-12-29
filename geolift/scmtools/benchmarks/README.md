# Benchmarks

These suites run the simulation studies on the GeoLift [Benchmarks page](https://facebookincubator.github.io/GeoLift/benchmarks.html), which describes each study and shows the results tables; the [Metrics page](https://facebookincubator.github.io/GeoLift/metrics.html) defines the metrics. `results/` holds the scored results in two folders, split by who chose each test's test markets:

- `results/no_library_designs/`: the suites in the table below, each on test markets that no library chose. Random test markets are not how design-coupled tools such as Google GeoX's TBR and Google's `matched_markets` TBR are meant to be used; `results/library_designs/geox/` covers that case for GeoX.
- `results/library_designs/geox/`: the `geox_designed` suite of the GeoX simulations, on the test markets GeoX chose. It uses Google's walkthrough design settings to pick each replication's test geos, reads every method at 90% intervals and gives every method GeoX's control geos. Every setting is in [the GeoX-designed suite](geox/README.md#the-geox-designed-suite-geox_designed).

Each folder has `cells.csv.gz` (one row per suite, method and cell) and `metric_summaries.csv.gz` (each metric's statistics across that folder's cells). Each suite's README gives the command that reproduces its rows and a smoke test.

| Study on the Benchmarks page | Code | Suite in `results/no_library_designs/` | Cost |
|---|---|---|---|
| GeoLift simulations | [`canonical/`](canonical/README.md) | `canonical`: scenarios S1-S6, no-effect and lift cells | about 6,400 core-hours (11,200 with the drops) |
| Triple Whale simulations | [`triplewhale/`](triplewhale/README.md) | `tw_sim_v3_neutral`: GeoBench version 3 | about 2,400 core-hours |
| GeoX simulations | [`geox/`](geox/README.md) | `geox_neutral`: generators `empirical_selected` and `factor` | about 1,300 core-hours |

| Study on the Benchmarks page | Code | Suite in `results/library_designs/geox/` | Cost |
|---|---|---|---|
| GeoX simulations on GeoX's designs | [`geox/`](geox/README.md#the-geox-designed-suite-geox_designed) | `geox_designed`: generators `empirical_selected` and `factor` | about 1,100 core-hours, plus about 80 for GeoX's design and analysis |

Costs are the summed run times of the default-interval fits that `rescore` scores, which are what the documented commands run.

## Setup

Install from a clone of the repository:

```bash
git clone https://github.com/facebookincubator/GeoLift.git
cd GeoLift
pip install -e ".[benchmarks]"
```

The `benchmarks` extra adds CausalPy, diff-diff, Meridian GeoX (`meridian-geox`), ArviZ, JAX and pyarrow (which reads the Triple Whale data). They cover the GeoLift methods and the CausalPy, DiffDiffSDID and MeridianGeoX rows. The other rows need their own setup:

| Rows | Setup |
|---|---|
| GeoLift-Legacy, CausalImpact, FectGsynth | R with GeoLift-Legacy (the R package `GeoLift`, from `remotes::install_github("facebookincubator/GeoLift-Legacy")`), CausalImpact, fect, jsonlite and zoo. The runners use the first `Rscript` on `PATH` whose R loads them, or `GEOLIFT_RSCRIPT` if set. |
| GoogleMM | Google's `matched_markets` package from [its repository](https://github.com/google/matched_markets); it is not on PyPI. |
| AzcausalSDID_placebo, AzcausalSDID_jackknife | `pip install azcausal` |
| AzcausalASDID_placebo, AzcausalASDID_jackknife | azcausal's unreleased `azcausal/standalone/asdid.py`, from a GitHub snapshot. Set `AZCAUSAL_ASDID_PATH` to that file. |

CausalPy compiles C code through PyTensor, so it also needs a C++ compiler and the Python development headers. When a row's tool is missing, its fits record the error and the rest of the run continues.

## Outside tool settings

Each outside tool runs at its library's defaults except as listed, at the run's alpha.

Recast's GeoLift simulation study (https://research.getrecast.com/geolift-sim-study) compared four of these tools: CausalPy, Google Matched Markets, CausalImpact and GeoLift-Legacy. CausalPy's sampler settings (4 chains, 1,000 warmup and 1,000 draws) follow that study.

| Rows | Settings |
|---|---|
| GeoLift-Legacy | `GeoLift()` at its defaults except `ConfidenceIntervals = TRUE`, so it reports an interval; it pools the test markets itself (`stat_test = "Total"`). Its interval comes from R's unseeded permutations, so it varies from run to run. |
| CausalImpact | Its defaults (`niter` 1000, `nseasons` 1), on the test markets summed into one series with the control markets as covariates, and R's random seed set for each fit. |
| CausalPy | `WeightedSumFitter` with each geo standardized on the days up to and including the first test day, 4 chains of 1,000 tuning and 1,000 kept draws at `target_accept` 0.8, refit up to twice with doubled draws while the largest rhat is 1.01 or more or the bulk or tail ESS is under 400 or 200, with `target_accept` 0.99 once rhat reaches 1.05. The interval is the highest-density interval of the level gap from the `y_hat` posterior, not CausalPy's `calculate_impact`, which uses `mu`. |
| GoogleMM | TBR at its defaults, read two-sided (`summary(level=1 - alpha, tails=2)`); `matched_markets`' default summary is one-sided at 90%. |
| MeridianGeoX | GeoX 1.0.1's TBR defaults (stratified sampling, 100,000 candidates, the top 500, `min_placebo_r2` 0.6) and its default data-quality exclusions. When too few placebos qualify, the point estimate is kept without an interval. |
| FectGsynth | `method = "gsynth"` with unit fixed effects, the number of factors chosen by 5-fold cross-validation over 0 to 5, and parametric-bootstrap standard errors from 200 draws; fect's bare default is a two-way fixed-effects fit with no standard errors. |
| DiffDiffSDID_placebo, DiffDiffSDID_bootstrap | diff-diff's `SyntheticDiD` at its defaults, with its default placebo variance or the paper's pairs-bootstrap variance. |
| AzcausalSDID_placebo, AzcausalSDID_jackknife | The released azcausal's `SDID` at its defaults, with its `Placebo` or `JackKnife` error and normal interval. |
| AzcausalASDID_placebo, AzcausalASDID_jackknife | The snapshot's ASDID, with the interval att ± z·SE from its `se_placebo` (200 placebo draws) or `se_jackknife`. |

`results/` was produced with these versions:

| Software | `no_library_designs/` | `library_designs/geox/` |
|---|---|---|
| Python | 3.14 | 3.14.10 |
| numpy | 2.2.1 | 2.2.1, as `numpy.__version__` reports it; its package metadata says 2.2.3 |
| pandas | 2.3.3 | 2.3.3 |
| Meridian GeoX (`meridian-geox`) | 1.0.1 | 1.0.1 |
| azcausal | 0.2.4.2 | 0.2.4.2 |
| azcausal ASDID snapshot | GitHub `main`, downloaded Nov 13, 2026; `asdid.py` SHA-256 `ac6b9e57af818476d1d03294da4b436376149dedfd8b11fbbffa4243954382f8` | The same `asdid.py` |
| CausalPy | 0.8.1 | 0.8.1 |
| diff-diff | Not recorded | 3.13.0 |
| R | Not recorded | 4.6.2 |
| R packages GeoLift (GeoLift-Legacy), CausalImpact, fect | 2.7.5, 1.4.1, 2.4.5 | 2.7.5, 1.4.1, 2.4.5 |

The versions of `matched_markets` and the other libraries were not recorded.

## Method names

| Benchmarks page | `--methods` and `results/` |
|---|---|
| SC, ASC | `SC`, `ASC` |
| SDID-TW, SDID | `SDID`, `SDID_noTW` |
| GSDID-TW, GSDID | `GSDID`, `GSDID_noTW` |
| CV-Rolling, CV-Fission | `CV_rolling`, `CV_fission` |
| GeoLift-Legacy, CausalPy, CausalImpact | `GeoLift-Legacy`, `CausalPy`, `CausalImpact` |
| Google Matched Markets | `GoogleMM` |
| GeoX (TBR) | `MeridianGeoX` |
| fect (generalized SC) | `FectGsynth` |
| diff-diff SDID, placebo or bootstrap intervals | `DiffDiffSDID_placebo`, `DiffDiffSDID_bootstrap` |
| azcausal SDID, placebo or jackknife intervals | `AzcausalSDID_placebo`, `AzcausalSDID_jackknife` |
| azcausal ASDID, placebo or jackknife intervals | `AzcausalASDID_placebo`, `AzcausalASDID_jackknife` |

Each GeoLift method uses its default interval, which the `inference` column of `cells.csv.gz` records.

## Plug-in estimators

The Triple Whale and canonical runners can also fit an estimator that is not part of the package. Describe it with `benchmarks.plugins.Plugin` (a name, a function that builds the model at a confidence level, the `(engine, ci_method)` of its interval and a function that reads its degrees of freedom) and call the runner's `main(plugins=[...])`. The plug-in is then selectable with `--methods NAME`, or `--category Plugin` in the canonical runner, and is not part of the default set. The runners send plug-ins to worker processes, so their functions must be defined at module level.

## Scoring

`rescore.py` scores every suite and method by one rule, at alpha 0.05, or 0.10 for `geox_designed`, whose design reads its tests at 90% (a 90% coverage and 10% false positive target):

- A fit has an interval when its estimate is present, both bounds are finite and the lower bound is below the upper. A zero-width interval counts as none.
- Every metric uses only the fits with an interval: RMSE, bias, interval score, CI width, SE/SD, coverage, the false positive rate (`size`, the rejection rate at 0% lift) and `power` (the rejection rate at other lifts).
- A rejection has a direction, and the false positive rate splits by it. At 0% lift, `false_lift_rate` is the share of fits whose interval lies above 0 and `false_drop_rate` the share below 0. They add up to `size`, and a two-sided test should keep each near half the target: 2.5%, or 5% for `geox_designed`. A method can meet the target overall with every false positive on one side, which doubles the error rate for anyone reading the test one way, such as asking whether ads raised sales.
- At other lifts, `wrong_sign_rate` is the share of fits whose interval lies on the side of 0 opposite the planted effect, so `power` minus `wrong_sign_rate` is the rate of detecting the effect in its own direction.
- The GeoLift simulations plant lifts and the drops that mirror them, but the GeoX simulations plant only lifts and the Triple Whale simulations only drops. Those two suites' `power` and `wrong_sign_rate` describe detection in that direction only, and so does the `canonical` suite in `results/`, which predates the drops.
- `results/` doesn't have `false_lift_rate`, `false_drop_rate`, `wrong_sign_rate` or their Monte Carlo standard errors yet. They need the per-fit raw files, which aren't published, so they appear when `results/` is next rescored.
- `failure_rate` is the share of fits without an interval. `cell_failed` flags cells above 5%, and `metric_summaries.csv.gz` gives each statistic with flagged cells excluded and included.
- Monte Carlo standard errors cluster by replication, and by shop in the Triple Whale suite.

## Rescore a run and compare it with `results/`

1. Keep each run's per-fit output: the suite READMEs' commands write `runs/<suite>/raw.csv`. The Triple Whale runner writes its raw file already gzipped, in `runs/triplewhale/raw/tw_sim_v3_neutral/`, and scores it into `runs/triplewhale/cells.csv`.
2. Gzip each raw file into a folder named for its suite, as `rescore --help` lists them. A folder may hold several raw files, such as one per scenario or generator, as long as no cell is split across them:

   ```bash
   for s in canonical geox_neutral; do mkdir -p raw/$s && gzip -c runs/$s/raw.csv > raw/$s/$s.csv.gz; done
   mkdir -p raw/tw_sim_v3_neutral && cp runs/triplewhale/raw/tw_sim_v3_neutral/neutral_holdouts.csv.gz raw/tw_sim_v3_neutral/
   mkdir -p raw/geox_designed && gzip -c runs/geox_designed/raw.csv > raw/geox_designed/geox_designed.csv.gz
   ```

3. Score them. `scored/` gets the same folders as `results/`, each with `cells.csv` and `metric_summaries.csv` for the suites found in `raw/`:

   ```bash
   python -m geolift.scmtools.benchmarks.rescore raw scored
   ```

4. Compare the cells you ran with `results/`, here for `no_library_designs` (use `library_designs/geox` for `geox_designed`):

   ```python
   import pandas as pd

   folder = "no_library_designs"
   keys = ["suite", "group", "n_treated", "n_control", "effect", "method"]
   new = pd.read_csv(f"scored/{folder}/cells.csv")
   pub = pd.read_csv(f"geolift/scmtools/benchmarks/results/{folder}/cells.csv.gz")
   for d in (new, pub):  # GeoX and neutral holdouts vary in size, so match their cells without it
       d.loc[d.suite.isin(["geox_neutral", "tw_sim_v3_neutral", "geox_designed"]), ["n_treated", "n_control"]] = -1
   both = new.merge(pub, on=keys, suffixes=("", "_pub"))
   for m in ["rmse", "interval_score", "coverage", "size", "power", "failure_rate"]:
       print(m, (both[m] - both[m + "_pub"]).abs().max())
   ids = ["suite", "method", "grouping", "level", "metric", "failed_cells"]
   s_new = pd.read_csv(f"scored/{folder}/metric_summaries.csv")
   s_pub = pd.read_csv(f"geolift/scmtools/benchmarks/results/{folder}/metric_summaries.csv.gz")
   s = s_new.merge(s_pub, on=ids, suffixes=("", "_pub"))
   print("summaries", (s["mean"] - s["mean_pub"]).abs().max(), (s.worst_cell_id != s.worst_cell_id_pub).sum())
   ```

A folder's `metric_summaries.csv` summarizes every cell in that folder, so it matches `results/` only when all of the folder's suites are rescored in full.

## Rebuild the Benchmarks page's tables

`site_tables.py` rebuilds every value in the Benchmarks page's results tables from a `results/` folder, this one or a `rescore` output:

```bash
python -m geolift.scmtools.benchmarks.site_tables geolift/scmtools/benchmarks/results site_tables.csv
```

It writes one row per tab (each study, and All), statistic (median or mean) and method, with each column's value, the text the table shows, the cells behind each study value, the Better than Legacy count, and whether the value is gray or carries the dagger. Its rules are in its docstring and on the [Metrics page](https://facebookincubator.github.io/GeoLift/metrics.html).

## Reproducibility

- **Same machine, library versions, flags and seeds:** identical output, apart from the `seconds` column, GeoX's `design_id` (a random UUID each run) and GeoLift-Legacy's intervals.
- **GeoLift-Legacy:** its intervals vary run to run because GeoLift draws its permutations from R's unseeded random number generator, so its coverage and size in `results/` come from one draw of those permutations. Its estimates reproduce exactly.
- **Across machines:** in our checks, refits on other machines gave identical output: ASC, SDID, SDID_noTW, GSDID, GSDID_noTW, CV_rolling and CV_fission on one `canonical` cell (S1 at 5% lift with 5 test markets and 3 controls, 7,000 rows) and on 50 `geox_designed` replications (1,750 rows), on a second host with the same CPU type, identical in every column but `seconds` and `design_id`; 12 `geox_designed` replications with SC and the 12 outside tools (780 rows) on hosts other than the ones that first ran them, identical in every column but `seconds` and `design_id` except GeoLift-Legacy's `lo` and `hi` in 24 of its 60 rows, with its point estimates identical; 335 `geox_designed` CausalPy replications (1,675 rows), identical; and 100 `geox_neutral` DiffDiffSDID_bootstrap fits (20 panels at five lifts, at the published seeds), run in the `geox_designed` build, with identical estimates, intervals and SEs. Another build of Python, numpy, BLAS or the solvers can differ at numerical precision.
- **Raw files and rescoring:** the per-fit raw files behind `results/` are not published because of their size. To reproduce `results/`, rerun the commands in each suite's README (their costs are in the table above), then `rescore` the output as described above. Rescoring in the environment that produced `results/`, with the versions above, reproduces the committed files byte for byte; that build of Python 3.14 is not on PyPI, and PyPI's numpy 2.2.1 has no wheel for Python 3.14. With other package versions, rescoring the same raw files gives numbers within about 1e-11 of `results/`, and `worst_cell_id` can change where cells tie. In pip installs on Python 3.12, refits of the eight GeoLift methods on 1,910 `canonical` replications kept every interval's coverage and rejection and moved estimates by less than 1e-5 of the interval width and interval ends by less than 1%, except in 5 of 11,460 CV fits that picked a different method, which moved those intervals by up to 35% of their width. GeoLift-Legacy's intervals differ from run to run, so a rerun's GeoLift-Legacy rows do not match exactly.
- **azcausal ASDID:** the AzcausalASDID rows reproduce only with the same snapshot.
