# GeoX simulations (`geox`)

This suite simulates panels calibrated to the example data that ships with Google's open-source [Meridian GeoX](https://github.com/google/meridian-geox) library (114 geos and a 91-day pretest) and reads each simulated test with every method. The runner has two holdout modes:

- `--holdout geox`, the default: test markets that GeoX chose. Each replication runs Google's walkthrough design settings on its pretest to pick the test geos, and every method then reads the test at 90% intervals on GeoX's treated and control geos, less any geos and dates GeoX's quality check excludes. This mode produces the `geox_designed` suite in `results/library_designs/geox/`.
- `--holdout neutral`: holdouts that no library chose. Each replication draws a target share of pretest conversions from 10% to 45%, then adds geos in random order, skipping any that would take the holdout above the target plus 0.025, until it holds at least the target minus 0.025; every method then fits it with 95% intervals. This mode produces the `geox_neutral` suite in `results/no_library_designs/`.

The [Benchmarks page](https://facebookincubator.github.io/GeoLift/benchmarks.html) describes the study. Setup, method names and scoring are in the [benchmarks README](https://github.com/facebookincubator/GeoLift/blob/main/geolift/scmtools/benchmarks/README.md).

## The GeoX-designed suite (`geox_designed`)

In this suite GeoX designs each simulated test and reads it the way Google's walkthrough notebook does, and every other method reads the same test. Its settings come from three places.

### 1. Set by Google's walkthrough notebook

`walkthrough.py` encodes these settings from the notebook.

| Setting | Value |
|---|---|
| Data | The example panel that ships with Meridian GeoX: 114 geos and a 91-day pretest, January 1 to March 31, 2020. The simulated panels below are calibrated to it. |
| Test length | 30 days |
| Experiment type | Holdback |
| Methodology | TBR (time-based regression) |
| Geo assignment | Stratified sampling |
| Cells | 1 |
| Cost per incremental conversion | 1.0 |
| Treated share | The treated geos hold at most 30% of conversions |
| Excluded geos | Geo "105" |
| Budget | 500,000 |
| Design quality checks | Drop geos with no response and outlier dates |
| Designs | GeoX returns 5 designs, ranked by minimum detectable effect (MDE). The first, the best, is kept. |
| Readout | GeoX's own analysis of that design over April 1 to 30, 2020, at the design's alpha and test direction, with outlier dates excluded. GeoX's answer is the lift this one analysis reports for its cell. |

### 2. Not set by the notebook, so GeoX 1.0.1's defaults

These come from `DesignConfig` and `AnalysisConfig` in GeoX's `meridian_geox/api.py`.

| Stage | Setting | Value |
|---|---|---|
| Design | Alpha | 0.10, so 90% intervals |
| Design | Power | 0.80 |
| Design | Test direction | Two-sided |
| Design | Design search | 100,000 candidate designs scored fast, then the top 100 scored fully, with up to 10 retries of candidate generation |
| Design | Minimum design R-squared | 0.80 |
| Design | Slope check | A symmetric difference of at most 0.2 |
| Design | Strata | 4, from k-means clustering with 10 iterations |
| Design | Search seed | 42. The benchmark passes GeoX no seed, so GeoX searches with seed 42 in every replication. |
| Readout | Alpha and test direction | Taken from the design: 0.10, two-sided |
| Readout | Placebo search | 100,000 placebo candidates, of which the top 500 valid ones give GeoX's interval |
| Readout | Minimum placebo R-squared | 0.6, out of sample |
| Readout | Too few placebos | A warning below 100 valid placebos and an error below 10 |

### 3. Added by the benchmark

| Setting | Value |
|---|---|
| Panels | Two simulated panel generators calibrated to the example panel, `empirical_selected` and `factor`. Each panel has the 114 geos and 121 days. GeoX sees only days 1 to 91 when it designs. |
| Analysis window | The 30 simulated days after the pretest, days 92 to 121. They fall on the notebook's April 1 to 30, 2020. |
| Planted lift | 0, 1, 2, 5 and 10%. Each treated geo's conversions are multiplied by one plus the lift on every day from the first test day. Every treated geo and day gets the same lift, so the true lift on the treated geos and days that survive GeoX's exclusions is the planted lift. |
| Replications | 1,000 per generator. Replication r draws its panel with seed 42 + r. GeoX designs once per replication, and every lift reuses that design. |
| Other methods | The other 19 methods read exactly the panel GeoX analyzes: GeoX's treated and control geos, less the geos and dates GeoX's analysis excludes. Each runs at the settings in [the benchmarks README's tool table](https://github.com/facebookincubator/GeoLift/blob/main/geolift/scmtools/benchmarks/README.md#outside-tool-settings), with 90% intervals. |
| `MeridianGeoX` row | GeoX's own walkthrough readout of its own design. In the other suites the same row name is GeoX's analysis run on a fixed test group through the benchmark's adapter, so it is a different procedure there. |
| Relative lift | Each estimate on the level scale, divided by the untreated mean of the surviving treated geos over the test days. |
| GeoX's designs and readouts | GeoX designed all 1,000 replications of `empirical_selected` and all 1,000 of `factor`, so every cell has 1,000 replications. When the design fails, the runner records one `DESIGN` row per lift and fits no method; `rescore` drops those rows, so the results cover only designed replications, and a failed design does not count in `failure_rate`. When the readout fails on a replication and lift (GeoX's analysis raises, or no treated test day survives its exclusions), every method's fit for it counts as a failure. None of GeoX's readouts failed, in either generator. |
| Scoring | `rescore` at alpha 0.10: an interval-score miss penalty of 2 / 0.10 = 20, with coverage read against 90% and size (the rejection rate at 0% lift) against 10%. |

Two notes:

- These results are not directly comparable with `results/no_library_designs/` on any interval metric, because their intervals are 90%, not 95%: coverage, size, power, interval width, SE/SD and the interval score, whose miss penalty is 20 here and 40 there.
- The setup deliberately favors GeoX: Google's data, Google's design settings and GeoX's own quality checks.

## Run

Each command below runs generators `empirical_selected` and `factor` at 0, 1, 2, 5 and 10% lift, 1,000 replications each. Reproduce the `geox_designed` suite in `results/library_designs/geox/`:

```bash
python -m geolift.scmtools.benchmarks.geox.runner --holdout geox \
    --generators empirical_selected,factor --reps 1000 --workers 32 \
    --methods SC,ASC,SDID,SDID_noTW,GSDID,GSDID_noTW,CV_rolling,CV_fission,GeoLift-Legacy,CausalPy,GoogleMM,CausalImpact,MeridianGeoX,FectGsynth,DiffDiffSDID_placebo,DiffDiffSDID_bootstrap,AzcausalSDID_placebo,AzcausalSDID_jackknife,AzcausalASDID_placebo,AzcausalASDID_jackknife \
    --out-dir runs/geox_designed
```

Reproduce the `geox_neutral` suite in `results/no_library_designs/`:

```bash
python -m geolift.scmtools.benchmarks.geox.runner --holdout neutral \
    --generators empirical_selected,factor --reps 1000 --workers 32 \
    --methods SC,ASC,SDID,SDID_noTW,GSDID,GSDID_noTW,CV_rolling,CV_fission,GeoLift-Legacy,CausalPy,GoogleMM,CausalImpact,MeridianGeoX,FectGsynth,DiffDiffSDID_placebo,DiffDiffSDID_bootstrap,AzcausalSDID_placebo,AzcausalSDID_jackknife,AzcausalASDID_placebo,AzcausalASDID_jackknife \
    --out-dir runs/geox_neutral
```

Score either run with `rescore` as in the [benchmarks README](https://github.com/facebookincubator/GeoLift/blob/main/geolift/scmtools/benchmarks/README.md#rescore-a-run-and-compare-it-with-results), with its `raw.csv` gzipped into `raw/geox_designed/` or `raw/geox_neutral/`.

Smoke tests (SC, SDID and MeridianGeoX on one replication of `empirical_selected`, at 0 and 10% lift), for the GeoX design (about a minute and a half) and for neutral holdouts (about one minute):

```bash
python -m geolift.scmtools.benchmarks.geox.runner --holdout geox --smoke --generators empirical_selected --workers 2 --out-dir runs/geox_designed_smoke
python -m geolift.scmtools.benchmarks.geox.runner --holdout neutral --smoke --generators empirical_selected --workers 2 --out-dir runs/geox_smoke
```

- The runner writes `raw.csv`, `eval.csv`, `manifest.json` and `designs.csv`, which lists each replication's design in GeoX mode and its holdout in neutral mode. Running a command again with the same `--out-dir` resumes from its finished replications.
- If the worker pool fails to pickle its tasks (seen with pandas 2.3.3 on Python 3.14), pass `--workers 1` and set `SCMTOOLS_MAX_WORKERS=1` so each fit runs in one process. Results do not depend on the worker count.

## Cost

The `geox_designed` suite takes about 1,178 core-hours: about 1,097 for the fits, of which CausalPy takes about 746, and about 82 for GeoX's design and analysis.

The `geox_neutral` suite takes about 1,300 core-hours, about 630 per generator. CausalPy takes about 850 of them.

## Notes

- GeoLift-Legacy, CausalImpact, FectGsynth, GoogleMM and the azcausal rows need the outside setup in the [benchmarks README](https://github.com/facebookincubator/GeoLift/blob/main/geolift/scmtools/benchmarks/README.md#setup).
- GeoLift-Legacy's intervals vary run to run because GeoLift draws its permutations from R's unseeded random number generator. Its estimates reproduce exactly.
- The AzcausalASDID rows reproduce only with the same azcausal snapshot.

## Data

The example CSVs, saved design and walkthrough notebook load from the `meridian-geox` package, which the loader requires at version 1.0.1. They are not copied here, so that package stays the single source of the data and its license:

- <https://github.com/google/meridian-geox/tree/main/meridian_geox/data>
- <https://github.com/google/meridian-geox/blob/main/meridian_geox/colab/meridian_geox_single_cell_colab.ipynb>
