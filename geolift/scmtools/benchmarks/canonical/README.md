# GeoLift simulations (`canonical`)

This suite tests each method against the problems real geo studies run into. Each simulated daily panel has 90 pre-period and 30 test days. S1 Baseline is the plain panel, and S2 Dependence, S3 Robustness, S4 Interference, S5 Heterogeneity and S6 Confounding each add one difficulty. Every scenario runs eight shapes (1 test market with 10 or 30 controls, 5 with 3, 10 or 15, and 25 with 13, 50 or 75) at no effect, at 5, 10 and 15% lifts and at 5, 10 and 15% drops, with 1,000 replications per cell, and every method reads the same panels. Each drop reads the same simulated markets as the lift of the same size, with the effect's sign flipped, so a method that detects lifts but misses drops shows it, and the gap between them comes from the direction rather than different draws. The [Benchmarks page](https://facebookincubator.github.io/GeoLift/benchmarks.html) describes each scenario. Setup, method names and scoring are in the [benchmarks README](../README.md).

## Run

Run the full grid, lifts and drops:

```bash
python -m geolift.scmtools.benchmarks.canonical.runner --include-optional --reps 1000 \
    --methods SC,ASC,SDID,SDID_noTW,GSDID,GSDID_noTW,CV_rolling,CV_fission,GeoLift-Legacy,CausalPy,GoogleMM,CausalImpact,MeridianGeoX,FectGsynth,DiffDiffSDID_placebo,DiffDiffSDID_bootstrap,AzcausalSDID_placebo,AzcausalSDID_jackknife,AzcausalASDID_placebo,AzcausalASDID_jackknife \
    --workers 32 --out-dir runs/canonical --raw-out runs/canonical/raw.csv
```

`results/no_library_designs/` has only the no-effect and lift cells, from before the grid had drops. To reproduce them alone, add `--effects=0,0.05,0.1,0.15` to the command; drops are negative effects, so write the flag with `=`.

Smoke test (S1, one shape, no effect, a 10% lift and a 10% drop, two replications):

```bash
python -m geolift.scmtools.benchmarks.canonical.runner --smoke --reps 2 --workers 2 --out-dir runs/canonical_smoke
```

Running a command again with the same `--out-dir` resumes from its finished cells.

## Cost

About 11,200 core-hours for the full grid, estimated as seven-fourths of the 6,400 that the four effects behind `results/` took. CausalPy, at about 2,900 of those 6,400, is the most expensive method.

## Notes

- GeoLift-Legacy, CausalImpact, FectGsynth, GoogleMM and the azcausal rows need the outside setup in the [benchmarks README](../README.md#setup).
- GeoLift-Legacy's intervals vary run to run because GeoLift draws its permutations from R's unseeded random number generator. Its estimates reproduce exactly.
- MeridianGeoX returns no estimate in S3: GeoX needs at least three pre-period days per test day, and S3 has 30 of each.
- The AzcausalASDID rows reproduce only with the same azcausal snapshot.
