# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Canonical benchmark runner: the default SCMTools benchmark entry point.

Enumerates the (scenario x shape x effect) cells, simulates R replications per cell,
fits each SCMTools method on the SAME generated panel per replication (common random
numbers across methods), scores every cell, and writes the scorecard + artifacts.

Parallelism is across replications via ``parallel.parallel_reps`` (the shared runner
pool): one task = one (cell, replication), pinned serial-internal so the only
concurrency is across the many independent cheap-ish fits. The task carries only
picklable data (the generator config + primitives), and the worker is module-level,
so it runs cleanly in the pool.

Run (tiny pilot first):
  python -m geolift.scmtools.benchmarks.canonical.runner --smoke
  python -m geolift.scmtools.benchmarks.canonical.runner --family counts --reps 500 \\
      --workers 16
  python -m geolift.scmtools.benchmarks.canonical.runner --include-optional \\
      --reps 500 --workers 16
"""

from __future__ import annotations

import argparse
import csv
import importlib.metadata
import logging
import os
import sys
import time
from collections.abc import Container, Sequence
from dataclasses import dataclass
from typing import Any

from .. import method_vocab, progress, run_manifest
from ..parallel import parallel_reps
from ..plugins import Plugin
from . import adapters, generator, report
from .contract import Estimate
from .scenarios import Cell, iter_cells, SCENARIOS, Shape, SHAPES
from .scoring import attach_size, CellScore, score_cell

logger: logging.Logger = logging.getLogger("canonical_benchmark")

# Deterministic per-scenario seed offset (scenario order is fixed in ``SCENARIOS``).
_SCEN_OFFSET: dict[str, int] = {
    name: (i + 1) * 10_000_000 for i, name in enumerate(SCENARIOS)
}
_BASE_SEED = 20260721


def _package_version(name: str) -> str:
    try:
        return importlib.metadata.version(name)
    except importlib.metadata.PackageNotFoundError:
        return "unavailable"


def _seed(cell: Cell, rep: int) -> int:
    """The panel seed of a cell's replication. A drop shares the seeds of the lift of
    the same size, so its panels have the same markets, trends and test markets with
    the effect's sign flipped, and a gap between lift and drop results comes from the
    direction rather than the draw."""
    return (
        _BASE_SEED
        + rep
        + 7919 * cell.shape.n_treated
        + 104729 * cell.shape.n_control
        + 1_299_709 * round(abs(cell.effect) * 1000)
        + _SCEN_OFFSET[cell.scenario]
    )


@dataclass(frozen=True)
class CellRepTask:
    """One (cell, replication) unit of work; fully picklable for the pool."""

    scenario: str
    n_treated: int
    n_control: int
    effect: float
    family: str
    seed: int
    method_names: tuple[str, ...]
    alpha: float
    cfg: generator.GeneratorConfig
    inference: str | tuple[str, ...] | None
    plugins: tuple[Plugin, ...] = ()


@dataclass
class TaskResult:
    scenario: str
    n_treated: int
    n_control: int
    effect: float
    family: str
    scale: str
    true_tau: float
    # The level->relative denominator this replication used. Without it a stored
    # relative estimate cannot be put back on the level scale.
    true_cf_mean: float
    results: list[tuple[str, Estimate]]


def _run_task(task: CellRepTask) -> TaskResult:
    """Generate one panel and fit every method on it (module-level for the pool)."""
    panel = generator.generate(
        task.cfg,
        scenario=task.scenario,
        n_treated=task.n_treated,
        n_control=task.n_control,
        effect=task.effect,
        family=task.family,
        seed=task.seed,
    )
    methods = adapters.build_methods(
        task.method_names,
        task.alpha,
        task.inference,
        seed=task.seed,
        plugins=task.plugins,
    )
    results: list[tuple[str, Estimate]] = []
    for m in methods:
        t0 = time.perf_counter()
        est = m.fit(panel)
        est.seconds = time.perf_counter() - t0
        results.append((m.name, est))
    return TaskResult(
        scenario=task.scenario,
        n_treated=task.n_treated,
        n_control=task.n_control,
        effect=task.effect,
        family=task.family,
        scale=panel.scale,
        true_tau=panel.true_tau,
        true_cf_mean=panel.true_cf_mean,
        results=results,
    )


# Opt-in per-rep dump (`--raw-out`): enough per fit to recompute any metric -- or the
# same metrics under a different CI construction -- without re-running the multi-hour
# grid. Errored fits are kept, with their message, so the failure rate is recoverable
# too. `scale` is denormalized (it is `contract.scale_for(family)`) so the file reads
# without SCMTools.
_RAW_COLS: tuple[str, ...] = (
    "scenario",
    "shape_label",
    "n_treated",
    "n_control",
    "effect",
    "family",
    "scale",
    "method",
    "rep",
    "seed",
    "true_tau",
    "true_cf_mean",
    "tau_hat",
    "lo",
    "hi",
    "se",
    # Which estimator a CV row picked on THIS replication (`CV[GSDID]`), blank for the
    # fixed rows: the pick distribution is a per-rep fact that no aggregate recovers.
    "pick",
    # How the interval was built. `engine`/`ci_method` because the SDID family routes
    # per cell; `df` because it sets the cutoff, so `se` + `df` rebuild the bounds
    # without re-fitting.
    "engine",
    "ci_method",
    "df",
    # Jackknife only: whether the leave-one-out dropped every unit or only donors.
    "loo_scope",
    "seconds",
    "point_status",
    "inference_status",
    "inference_error",
    "inference_warning",
    "warning_valid_placebo_count",
    "assignment_applicability",
    "point_equivalence_status",
    "error",
    # Set when the requested construction cannot run on this shape; such a fit is
    # kept here but left out of every score.
    "not_applicable",
)


def _raw_row(
    cell: Cell, rep: int, tr: TaskResult, method: str, est: Estimate
) -> list[object]:
    """One per-(method, rep) row for the ``--raw-out`` dump (cols ``_RAW_COLS``)."""
    return [
        tr.scenario,
        cell.shape.label,
        tr.n_treated,
        tr.n_control,
        tr.effect,
        tr.family,
        tr.scale,
        method,
        rep,
        _seed(cell, rep),
        tr.true_tau,
        tr.true_cf_mean,
        est.tau_hat,
        est.lo,
        est.hi,
        est.se,
        est.label,
        est.engine,
        est.ci_method,
        est.degrees_of_freedom,
        est.loo_scope,
        None if est.seconds is None else round(est.seconds, 4),
        est.point_status,
        est.inference_status,
        est.inference_error,
        est.inference_warning,
        est.warning_valid_placebo_count,
        est.assignment_applicability,
        est.point_equivalence_status,
        est.error,
        est.not_applicable,
    ]


def _fold_cell(
    cell: Cell,
    task_results: list[TaskResult],
    sample_errors: dict[str, str],
    want_raw: bool,
) -> tuple[dict[str, tuple[list[Estimate], list[float]]], str, list[list[object]]]:
    """Fold one cell's replications into per-method (estimates, truths) + the panel
    scale, recording each method's first error message in ``sample_errors`` (updated in
    place) and, when ``want_raw``, one ``_RAW_COLS`` row per (method, rep).

    A not-applicable fit goes to the raw dump only: its construction cannot run on
    this shape, so scoring it as a failure would penalize the method for a cell it
    was never meant to cover. A method that is not applicable on every rep gets no
    score for the cell.

    ``rep`` here IS the submitted rep index: ``parallel_reps`` returns results in
    ``items`` order. Scoring is order-independent, but the raw dump's ``rep``/``seed``
    columns are not; they have to name the panel the fit actually saw.
    """
    by_method: dict[str, tuple[list[Estimate], list[float]]] = {}
    raw_rows: list[list[object]] = []
    scale = "relative"
    for rep, tr in enumerate(task_results):
        scale = tr.scale
        for name, est in tr.results:
            if want_raw:
                raw_rows.append(_raw_row(cell, rep, tr, name, est))
            if est.not_applicable is not None:
                continue
            ests, taus = by_method.setdefault(name, ([], []))
            ests.append(est)
            taus.append(tr.true_tau)
            if est.error is not None:
                sample_errors.setdefault(name, est.error)
    return by_method, scale, raw_rows


def _check_header(path: str, cols: Sequence[str]) -> None:
    """Reject resuming into ``path`` when its header is not ``cols``. A missing or empty
    file has nothing to resume."""
    if not os.path.exists(path) or os.path.getsize(path) == 0:
        return
    with open(path, newline="") as f:
        header = next(csv.reader(f), [])
    if header != list(cols):
        raise SystemExit(
            f"{path} has different columns; use a fresh --out-dir. "
            f"Found {header!r}, expected {list(cols)!r}."
        )


def _keep_done(
    path: str, cols: Sequence[str], done: Container[tuple[str, str, float]]
) -> None:
    """Rewrite ``path`` to the rows of the ``done`` (scenario, shape, effect) cells.
    Any other row is a partial flush that the resumed run redoes, and a short row is
    torn. Written to a temp file and renamed in, so a kill mid-rewrite leaves the old
    file."""
    i, j, k = (list(cols).index(c) for c in ("scenario", "shape_label", "effect"))
    tmp = path + ".tmp"
    with open(path, newline="") as src, open(tmp, "w", newline="") as dst:
        rows = csv.reader(src)
        next(rows, None)
        writer = csv.writer(dst)
        writer.writerow(cols)
        writer.writerows(
            r for r in rows if len(r) == len(cols) and (r[i], r[j], float(r[k])) in done
        )
    os.replace(tmp, path)


def _resume(
    flush_path: str | None, raw_path: str | None
) -> dict[tuple[str, str, float], list[CellScore]]:
    """The cells an earlier launch flushed to ``flush_path``, keyed by (scenario, shape,
    effect), with both files cut back to them; empty when there is nothing to resume.

    A cell is done once its scorecard rows are flushed, and its raw rows are flushed
    before them, so cutting the raw file back to the done cells drops exactly what a
    kill left of an unfinished cell. A torn last scorecard line means the kill landed
    mid-flush: the cell of the last whole row (the torn row's, or the one before it)
    is redone too."""
    if (
        flush_path is None
        or not os.path.exists(flush_path)
        or os.path.getsize(flush_path) == 0
    ):
        return {}
    cols = report.scorecard_cols()
    _check_header(flush_path, cols)
    if raw_path is not None:
        _check_header(raw_path, _RAW_COLS)
    with open(flush_path, newline="") as f:
        torn = not f.read().endswith("\n")
        f.seek(0)
        rows = list(csv.reader(f))[1:]
    scores = [report.parse_scorecard_row(r) for r in (rows[:-1] if torn else rows)]
    done: dict[tuple[str, str, float], list[CellScore]] = {}
    for s in scores:
        done.setdefault((s.scenario, s.shape_label, s.effect), []).append(s)
    if torn and scores:
        last = scores[-1]
        del done[(last.scenario, last.shape_label, last.effect)]
    if done and raw_path is not None and not os.path.exists(raw_path):
        raise SystemExit(
            f"{raw_path} is missing but {len(done)} cells are already done, and their "
            "raw rows cannot be rebuilt; use a fresh --out-dir."
        )
    _keep_done(flush_path, cols, done)
    if raw_path is not None and os.path.exists(raw_path):
        _keep_done(raw_path, _RAW_COLS, done)
    return done


def run(
    cfg: generator.GeneratorConfig,
    cells: list[Cell],
    *,
    family: str,
    method_names: tuple[str, ...],
    reps: int,
    alpha: float,
    workers: int,
    inference: str | tuple[str, ...] | None = None,
    flush_path: str | None = None,
    raw_path: str | None = None,
    plugins: Sequence[Plugin] = (),
) -> list[CellScore]:
    """Run each cell (its ``reps`` in parallel) and score each (cell x method).

    Cells are the outer loop so results are flushed and timed per cell: this gives
    crash-safety and live progress on multi-hour runs, at the cost of a per-cell
    barrier. Methods share common random numbers and a deterministic per-(cell, rep)
    seed. When ``flush_path`` is set, each cell's scorecard rows are appended (header
    once) and flushed as it completes, with ``size`` from an effect-0 cell already
    scored (``report.write_all`` re-attaches it over every cell). ``raw_path`` additionally dumps every
    per-(method, rep) fit on the same cadence, ahead of the cell's scorecard rows.
    Both use `flush()`, not `os.fsync()`: the buffers survive a dying process, the
    crash a long run actually hits. A launch onto a non-empty ``flush_path`` resumes
    (``_resume``): the cells already there are skipped, their scores rebuilt from it,
    and both files are appended. ``plugins`` add methods that ``method_names`` can
    name.
    """
    per_cell = len(
        adapters.build_methods(method_names, alpha, inference, plugins=plugins)
    )
    logger.info(
        "running %d cells x %d reps x %d method-rows = %d fits on %d workers",
        len(cells),
        reps,
        per_cell,
        len(cells) * reps * per_cell,
        workers,
    )
    done = _resume(flush_path, raw_path)
    if done:
        logger.info("resuming: %d of %d cells already flushed", len(done), len(cells))
    fh = None
    writer = None
    raw_fh = None
    raw_writer = None
    scores: list[CellScore] = []
    sample_errors: dict[str, str] = {}
    prog = progress.Progress(float(len(cells) - len(done)) or 1.0)
    # Every open sits inside the try so a failure on a later one does not leak an
    # earlier one.
    try:
        if flush_path is not None:
            os.makedirs(os.path.dirname(flush_path) or ".", exist_ok=True)
            fh = open(flush_path, "a" if done else "w", newline="")
            writer = csv.writer(fh)
            if not done:
                writer.writerow(report.scorecard_cols())

        if raw_path is not None:
            os.makedirs(os.path.dirname(raw_path) or ".", exist_ok=True)
            raw_append = bool(done) and os.path.exists(raw_path)
            raw_fh = open(raw_path, "a" if raw_append else "w", newline="")
            raw_writer = csv.writer(raw_fh)
            if not raw_append:
                raw_writer.writerow(_RAW_COLS)

        for i, cell in enumerate(cells, start=1):
            prior = done.get((cell.scenario, cell.shape.label, cell.effect))
            if prior is not None:
                scores.extend(prior)
                continue
            t0 = time.time()
            tasks = [
                CellRepTask(
                    scenario=cell.scenario,
                    n_treated=cell.shape.n_treated,
                    n_control=cell.shape.n_control,
                    effect=cell.effect,
                    family=family,
                    seed=_seed(cell, rep),
                    method_names=method_names,
                    alpha=alpha,
                    cfg=cfg,
                    inference=inference,
                    plugins=tuple(plugins),
                )
                for rep in range(reps)
            ]
            task_results = parallel_reps(tasks, _run_task, workers)

            by_method, scale, raw_rows = _fold_cell(
                cell, task_results, sample_errors, raw_writer is not None
            )
            if raw_writer is not None:
                raw_writer.writerows(raw_rows)
                assert raw_fh is not None  # set whenever raw_writer is
                raw_fh.flush()

            cell_scores = [
                score_cell(
                    ests,
                    taus,
                    alpha,
                    method=name,
                    scenario=cell.scenario,
                    shape_label=cell.shape.label,
                    n_treated=cell.shape.n_treated,
                    n_control=cell.shape.n_control,
                    effect=cell.effect,
                    family=family,
                    scale=scale,
                )
                for name, (ests, taus) in by_method.items()
            ]
            cell_scores = attach_size(cell_scores, scores)
            scores.extend(cell_scores)
            if writer is not None:
                writer.writerows(report.scorecard_row(cs) for cs in cell_scores)
                assert fh is not None  # set whenever writer is
                fh.flush()
            prog.advance()
            logger.info(
                "cell %d/%d %s/%s effect=%g done in %.1fs (%d fits) | %s",
                i,
                len(cells),
                cell.scenario,
                cell.shape.label,
                cell.effect,
                time.time() - t0,
                reps * per_cell,
                prog.line(),
            )
    finally:
        if fh is not None:
            fh.close()
        if raw_fh is not None:
            raw_fh.close()

    for name, msg in sorted(sample_errors.items()):
        logger.warning("sample error for %s: %s", name, msg)
    return scores


def _merge_manifests(dirs: list[str]) -> list[dict[str, Any]]:
    """The finished canonical runs' manifests, rejecting runs whose code (the identity
    fields bar the config) or protocol (family, reps, alpha) differ. A dirty tree is
    accepted when every run has the same diff, as resume accepts it."""
    manifests = []
    for d in dirs:
        manifest = run_manifest.read(os.path.join(d, run_manifest.MANIFEST_NAME))
        if manifest is None or not os.path.exists(os.path.join(d, "summary.csv")):
            raise SystemExit(
                f"{d} is not a finished run (no readable manifest or no summary.csv); "
                "resume it before merging."
            )
        manifests.append(manifest)
    first = manifests[0]
    if first.get("runner") != "canonical" or None in (
        first.get("commit"),
        first.get("working_copy_diff_sha256"),
    ):
        raise SystemExit(
            f"{dirs[0]} is not a canonical run with a known commit and diff, so the "
            "runs cannot be shown to share code."
        )
    for d, m in zip(dirs, manifests):
        differ = [
            k
            for k in run_manifest.IDENTITY
            if k != "config" and m.get(k) != first.get(k)
        ] + [
            k
            for k in ("family", "reps", "alpha")
            if m["config"].get(k) != first["config"].get(k)
        ]
        if differ:
            raise SystemExit(
                f"{d} differs from {dirs[0]} in {', '.join(differ)}; merge only runs "
                "of one code version and protocol."
            )
    if first.get("working_copy_dirty"):
        logger.warning("merging runs from a dirty tree: the results match no commit")
    return manifests


def _merge_scores(dirs: list[str]) -> list[CellScore]:
    """Every run's scorecard rows, rejecting a (cell, method) found in two runs. Cells
    keep their order of first appearance, so passes split by method or by scenario
    reproduce a single run's row order."""
    cols = report.scorecard_cols()
    scores: list[CellScore] = []
    owner: dict[tuple[str, str, float, str], str] = {}
    for d in dirs:
        path = os.path.join(d, "scorecard.csv")
        _check_header(path, cols)
        with open(path, newline="") as f:
            rows = list(csv.reader(f))[1:]
        for s in map(report.parse_scorecard_row, rows):
            key = (s.scenario, s.shape_label, s.effect, s.method)
            if key in owner:
                raise SystemExit(
                    f"{key} is in both {owner[key]} and {d}; merge runs whose "
                    "(cell, method) rows are disjoint."
                )
            owner[key] = d
            scores.append(s)
    order: dict[tuple[str, str, float], int] = {}
    for s in scores:
        order.setdefault((s.scenario, s.shape_label, s.effect), len(order))
    scores.sort(key=lambda s: order[(s.scenario, s.shape_label, s.effect)])
    return scores


def _merge_raw(paths: list[str], out: str) -> None:
    """Concatenate the runs' raw dumps into ``out``, rejecting a (cell, method, rep)
    found twice. Written to a temp file and renamed in once complete."""
    at = [
        _RAW_COLS.index(c)
        for c in ("scenario", "shape_label", "effect", "method", "rep")
    ]
    # ponytail: holds every key (~0.5 GB at 1.4M rows); key rep sets per (cell,
    # method) if a merge outgrows that.
    seen: set[tuple[str, ...]] = set()
    tmp = out + ".tmp"
    with open(tmp, "w", newline="") as dst:
        writer = csv.writer(dst)
        writer.writerow(_RAW_COLS)
        for path in paths:
            _check_header(path, _RAW_COLS)
            with open(path, newline="") as src:
                rows = csv.reader(src)
                next(rows, None)
                for r in rows:
                    key = tuple(r[i] for i in at)
                    if key in seen:
                        raise SystemExit(f"raw row {key} is in {path} twice or more.")
                    seen.add(key)
                    writer.writerow(r)
    os.replace(tmp, out)


def merge(dirs: list[str], out_dir: str) -> None:
    """Combine finished runs' out-dirs (one per pass or shard) into one artifact set in
    ``out_dir``, with no fitting. The raw dumps are concatenated into ``raw.csv`` when
    every run's ``--raw-out`` file sits in its out-dir."""
    manifests = _merge_manifests(dirs)
    scores = _merge_scores(dirs)
    config = manifests[0]["config"]
    # As in `main`: one size test per (scenario, shape) that has a tau=0 cell.
    n_tests = len(
        {
            (scenario, shape)
            for m in manifests
            if 0.0 in m["config"]["effects"]
            for scenario in m["config"]["scenarios"]
            for shape in m["config"]["shapes"]
        }
    )
    raws = [
        os.path.join(d, os.path.basename(m["config"]["raw_out"]))
        for d, m in zip(dirs, manifests)
        if m["config"]["raw_out"]
    ]
    raw_out = None
    if len(raws) == len(dirs) and all(map(os.path.exists, raws)):
        raw_out = os.path.join(out_dir, "raw.csv")
    elif raws:
        logger.warning("raw not merged: not every run has its raw file in its out-dir")
    run_manifest.write(
        out_dir,
        "canonical_merge",
        {"sources": dict(zip(dirs, manifests)), "n_tests": n_tests, "raw_out": raw_out},
    )
    if raw_out is not None:
        _merge_raw(raws, raw_out)
    paths = report.write_all(
        out_dir, scores, alpha=config["alpha"], n_reps=config["reps"], n_tests=n_tests
    )
    print(f"\nmerged {len(scores)} cell scores from {len(dirs)} runs:", file=sys.stderr)
    for name, path in paths.items():
        print(f"  {name}: {path}", file=sys.stderr)
    if raw_out is not None:
        print(f"  raw (per-rep): {raw_out}", file=sys.stderr)


def _parse_shape(label: str) -> Shape:
    """Parse a ``ntN_ncM`` shape label (the ``Shape.label`` form used in every
    output CSV) so a caller can name shapes exactly as the scorecard reports
    them. Restricting shapes changes which cells feed `scoring.py`'s size gate
    and the Pareto / MDE80 aggregates, so a subset run's SUMMARY rows are not
    comparable to a full-grid run's; the per-cell rows are."""
    text = label.strip()
    try:
        treated, control = text.split("_")
        shape = Shape(int(treated.removeprefix("nt")), int(control.removeprefix("nc")))
    except ValueError:
        raise ValueError(
            f"bad --shapes entry {label!r}; expected a `ntN_ncM` label such as "
            f"`nt1_nc10`. Available: {', '.join(s.label for s in SHAPES)}."
        ) from None
    if shape not in SHAPES:
        raise ValueError(
            f"--shapes entry {label!r} is not in the canonical grid. "
            f"Available: {', '.join(s.label for s in SHAPES)}."
        )
    return shape


def _select_cells(args: argparse.Namespace) -> list[Cell]:
    if args.smoke:
        # A genuinely small grid for a quick pilot of the full path.
        return iter_cells(
            scenarios=("S1",), shapes=(Shape(5, 10),), effects=(0.0, 0.10, -0.10)
        )
    # `... or None` so a whitespace/comma-only argument falls back to the default
    # rather than silently selecting zero cells (which would zero the size-gate C).
    scenarios = (
        tuple(s.strip() for s in args.scenarios.split(",") if s.strip()) or None
        if args.scenarios
        else None
    )
    effects = (
        tuple(float(x) for x in args.effects.split(",") if x.strip()) or None
        if args.effects
        else None
    )
    shapes = (
        tuple(_parse_shape(s) for s in args.shapes.split(",") if s.strip()) or None
        if args.shapes
        else None
    )
    return iter_cells(
        include_optional=args.include_optional,
        scenarios=scenarios,
        shapes=shapes,
        effects=effects,
    )


def main(argv: Sequence[str] | None = None, plugins: Sequence[Plugin] = ()) -> None:
    """Run the suite from the command line. `plugins` adds estimators that
    `--methods` or `--category Plugin` can select; they are not in the default set."""
    logging.basicConfig(level=logging.INFO, format="%(message)s", stream=sys.stderr)
    p = argparse.ArgumentParser(description="Canonical panel-data benchmark suite.")
    p.add_argument(
        "--family", default="counts", choices=["counts", "revenue", "gaussian"]
    )
    p.add_argument(
        "--category",
        default=None,
        help="comma-separated method categories to run (SCMTools,External,Plugin); default: "
        "the --methods default set. Combine with --methods to select within a category.",
    )
    p.add_argument(
        "--methods",
        default=None,
        help=(
            "comma-separated methods (default: "
            + ",".join(adapters.DEFAULT_METHODS)
            + "; also available: "
            + ",".join(
                m for m in adapters.ALL_METHODS if m not in adapters.DEFAULT_METHODS
            )
            + "). Names are the shared vocabulary (SC/SC_noInt/ASC/ASC_noInt/"
            "SDID/SDID_noTW/GSDID/GSDID_noTW, the two CV rows, plus the external tool "
            "names)."
        ),
    )
    p.add_argument(
        "--inference",
        default=None,
        help="inference selection: unset = each method's default routing; 'all' = "
        "every engine a method supports; 'strict' = every SC-family label plus only "
        "the strict SDID-family labels; or a comma list of engine labels "
        "(SC-family: placebo_clt,placebo_quantile,placebo_inversion,permutation_clt,"
        "permutation_quantile,permutation_inversion,jackknife,conformal; SDID-family: "
        "placebo,jackknife,bootstrap_clt,bootstrap_quantile, plus the strict labels "
        "placebo_clt,placebo_quantile,placebo_inversion,jackknife_all_units,"
        "jackknife_controls_only,bootstrap_frozen_clt,bootstrap_frozen_quantile,"
        "bootstrap_perdraw_clt,bootstrap_perdraw_quantile, which report a shape that "
        "cannot run them as not applicable instead of falling back, and fail a fit "
        "that ran a different construction). permutation_inversion is not applicable "
        "when it cannot reject at --alpha (N_co + 1 <= 1/alpha: under 20 donors at "
        "0.05) or its refit grid exceeds the library cap (50+ donors). DID/Mean2 have "
        "only their default.",
    )
    p.add_argument(
        "--scenarios", default=None, help="comma-separated subset (default: core)"
    )
    p.add_argument(
        "--effects",
        default=None,
        help="comma-separated effect grid override; negative effects are drops, so "
        "pass it as `--effects=-0.1,0,0.1`",
    )
    p.add_argument(
        "--shapes",
        default=None,
        help="comma-separated `ntN_ncM` shape labels (default: all 8). Subsetting "
        "makes the SUMMARY / size-gate / MDE80 rows non-comparable to a full-grid "
        "run; per-cell rows are unaffected.",
    )
    p.add_argument("--include-optional", action="store_true", help="add S5, S6")
    p.add_argument("--reps", type=int, default=500)
    p.add_argument("--workers", type=int, default=8)
    p.add_argument("--alpha", type=float, default=0.05)
    p.add_argument("--out-dir", default="/tmp/canonical_benchmark")
    p.add_argument(
        "--raw-out",
        default=None,
        help="off by default. Dump every per-rep fit (estimate, interval, SE, that "
        "rep's truth; errored fits included) so any metric -- or the same metrics "
        "under a different CI construction -- is recomputable without re-running.",
    )
    p.add_argument(
        "--smoke",
        action="store_true",
        help="tiny pilot: S1, shape nt5_nc10, effects {0, 0.10, -0.10}",
    )
    p.add_argument(
        "--merge",
        nargs="+",
        metavar="DIR",
        default=None,
        help="instead of running, combine finished runs' --out-dirs (one per pass or "
        "shard) into one artifact set in --out-dir; the other flags are ignored. "
        "Rejects runs of different code or protocol (family, reps, alpha) and any "
        "(cell, method) found in two runs.",
    )
    args = p.parse_args(argv)
    if args.merge:
        merge(args.merge, args.out_dir)
        return

    cfg = generator.GeneratorConfig()
    cells = _select_cells(args)
    available = [
        (
            m,
            method_vocab.EXTERNAL
            if m in method_vocab.EXTERNAL_METHODS
            else method_vocab.SCMTOOLS,
        )
        for m in adapters.ALL_METHODS
    ] + [(plugin.name, method_vocab.PLUGIN) for plugin in plugins]
    method_names = tuple(
        method_vocab.resolve_methods(
            args.category, args.methods, available, default=adapters.DEFAULT_METHODS
        )
    )
    inference = adapters.parse_inference(args.inference)

    run_manifest.write(
        args.out_dir,
        "canonical",
        {
            "family": args.family,
            "estimand": "level_att" if args.family == "gaussian" else "pooled_lift",
            "methods": list(method_names),
            "reps": args.reps,
            "alpha": args.alpha,
            "workers": args.workers,
            "inference": inference,
            "scenarios": sorted({c.scenario for c in cells}),
            "shapes": sorted({c.shape.label for c in cells}),
            "effects": sorted({c.effect for c in cells}),
            "n_cells": len(cells),
            "include_optional": args.include_optional,
            "raw_out": args.raw_out,
            "smoke": args.smoke,
            "seed_formula": (
                "20260721 + rep + 7919*n_treated + 104729*n_control "
                "+ 1299709*round(abs(effect)*1000) + (scenario_index+1)*10000000"
            ),
            **(
                {
                    "meridian_geox_version": _package_version("meridian-geox"),
                    "meridian_geox_inference_seed": "canonical_panel_seed",
                    "meridian_geox_quality_exclusions": True,
                }
                if "MeridianGeoX" in method_names
                else {}
            ),
        },
    )

    scores = run(
        cfg,
        cells,
        family=args.family,
        method_names=method_names,
        reps=args.reps,
        alpha=args.alpha,
        workers=args.workers,
        inference=inference,
        flush_path=os.path.join(args.out_dir, "scorecard.csv"),
        raw_path=args.raw_out,
        plugins=plugins,
    )

    # C = number of size tests actually run = distinct (scenario, shape) pairs that
    # have a tau=0 cell. Only tau=0 cells exercise the size gate, so a run with
    # --effects excluding 0 has C=0 (write_all then skips the gate rather than error).
    n_tests = len({(c.scenario, c.shape.label) for c in cells if c.effect == 0.0})
    paths = report.write_all(
        args.out_dir, scores, alpha=args.alpha, n_reps=args.reps, n_tests=n_tests
    )
    print(
        f"\nwrote {len(scores)} cell scores; artifacts in {args.out_dir}:",
        file=sys.stderr,
    )
    for name, path in paths.items():
        print(f"  {name}: {path}", file=sys.stderr)
    if args.raw_out:
        print(f"  raw (per-rep): {args.raw_out}", file=sys.stderr)


if __name__ == "__main__":
    main()
