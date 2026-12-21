# Triple Whale simulations (`triplewhale`)

This suite reads GeoBench by Triple Whale (version 3), designed independently by Triple Whale: 1,000 synthetic brands modelled on Triple Whale's 1,000 largest US shops, with daily orders and revenue in the 50 states and DC. Each brand gets a holdout that no library chose: a target share is drawn from 10% to 45%, then states are added in random order, skipping any that would take the holdout's share of the brand's revenue (over the 365 days before its planning date) above the target plus 0.025, until that share reaches the target minus 0.025. Every method reads that holdout's revenue on three 21-day test windows, each after a 365-day pre-period, at planted drops of 0, 1, 2, 3, 5, 7.5, 10, 15, 20 and 30%: 3,000 tests per drop. The [Benchmarks page](https://facebookincubator.github.io/GeoLift/benchmarks.html) describes the study. Setup, method names and scoring are in the [benchmarks README](../README.md).

## Data

The runner downloads `shops.parquet` from the GeoLift GitHub release `triplewhale-geobench-v3` into `~/.cache/geolift/triplewhale-geobench-v3/` and checks its SHA-256 (`cd185b986b8e287b5883c2c05f72fb4886b0d315a575188a87351867781ddfac`); a file with another checksum stops the run. To use a copy you already have, pass `--data PATH`; it gets the same check.

GeoBench is Triple Whale's data, released under the MIT License, Copyright (c) 2026 Triple Whale; the full text is in the repository's [NOTICE](../../../../NOTICE).

## Run

Reproduce the `tw_sim_v3_neutral` suite in `results/no_library_designs/` (all 20 methods by default):

```bash
python -m geolift.scmtools.benchmarks.triplewhale.runner --out-dir runs/triplewhale --workers 32
```

Smoke test (SC and ASC on one brand; about three minutes):

```bash
python -m geolift.scmtools.benchmarks.triplewhale.runner --out-dir runs/triplewhale_smoke --limit 1 --methods SC,ASC --workers 2
```

- The runner holds all 1,000 brands in memory (about 7 GB) and writes `holdouts.csv`, one fits file per finished brand in `shops/`, `raw/tw_sim_v3_neutral/neutral_holdouts.csv.gz` and `cells.csv`, scored by `rescore`. Running a command again with the same `--out-dir` fits only the methods each brand's fits file lacks.
- To split a run across machines, give each one `--shard I/N`; a shard run writes only `holdouts.csv` and its fits files. Copy every shard's `shops/` folder into one `--out-dir` and run the command there without `--shard`: it fits nothing new and writes the raw file and `cells.csv`.

## Cost

About 2,400 core-hours, about 2.4 per brand. CausalPy takes about 1,100 of them.

## Notes

- GeoLift-Legacy, CausalImpact, FectGsynth, GoogleMM and the azcausal rows need the outside setup in the [benchmarks README](../README.md#setup).
- GeoLift-Legacy's intervals vary run to run because GeoLift draws its permutations from R's unseeded random number generator. Its estimates reproduce exactly.
- SDID, SDID_noTW, GSDID and GSDID_noTW use placebo intervals on the few single-state holdouts and bootstrap intervals on the rest, so their `inference` in `results/no_library_designs/` is `mixed`.
- The AzcausalASDID rows reproduce only with the same azcausal snapshot.
