# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Golden-snapshot scenarios for SCMTools.

Pins the current fit outputs of each model on the bundled academic datasets.
Each scenario builder returns a `{name: DataFrame}` map; `collect_snapshots()`
merges them all (used by `gen_snapshots.py`), while `test_snapshots.py` runs one
builder per test for timeout isolation.

Inference runs through each engine's `compute_bounds`:
- SC headline default = placebo **clt** (studentized, rescaled by the treated
  pre-period RMSPE; calibrated by the RMSPE-denominator floor).
- SDID headline = Algorithms 3 (jackknife, raw LOO, τ̂-centered) / 4 (placebo,
  raw, ddof0) of Arkhangelsky et al. (2021), Student-t.
- The per-method CIs live in the tidy `inference_comparison` frame, pinned here.
  Placebo keeps a sensitivity `KEY_SUMMARY` (on by default for single-treated;
  forced on here for the multi-treated scenarios, where it is otherwise off by
  default).

All scenarios use fast CI constructions (placebo clt is closed-form; permutation
clt/quantile are static-pool; SDID is clt): the expensive permutation `inversion`
and `conformal` grids are exercised in the engine unit tests, not here.
"""

from pathlib import Path

import numpy as np
import pandas as pd

from ..inference.config import Bootstrap, InferenceSpec, Jackknife, Permutation, Placebo
from ..methods.gsdid_model import GSDIDModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..utils.constants import KEY_ESTIMATED_EFFECTS, KEY_SUMMARY

_DATA_DIR: Path = Path(__file__).resolve().parent.parent / "datasets" / "data"
# Datasets without verified redistribution terms are not released; their tests skip.
_INTERNAL_DATA_DIR: Path = (
    Path(__file__).resolve().parent.parent / "internal" / "datasets" / "data"
)

# Reduced from the default 100 to keep the multi-treated SDID placebo refits
# inside the test timeout. Determinism holds for any fixed count.
_PLACEBO_ITERATIONS: int = 10


def _placebo_summary(
    snaps: dict[str, pd.DataFrame], prefix: str, placebo_results: dict
) -> None:
    """Pin the placebo sensitivity summary when present (single- or multi-treated)."""
    if placebo_results and KEY_SUMMARY in placebo_results:
        snaps[f"{prefix}__placebo_summary"] = placebo_results[KEY_SUMMARY]


def _load_abadie_et_al_2010() -> tuple[pd.DataFrame, pd.DataFrame, pd.Timestamp]:
    """Abadie, Diamond and Hainmueller (2010): single treated unit (California)
    vs 38 donor states. Mirrors `test_academic_datasets.AbadieEtAl2010Test.setUp`."""
    df = pd.read_csv(_DATA_DIR / "abadie_et_al_2010.csv")
    df["statename"] = df["statename"].astype(str)
    df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
    treated_mask = df["california"].astype(bool)
    return (
        df.loc[treated_mask, :],
        df.loc[~treated_mask, :],
        pd.to_datetime("1989", format="%Y"),
    )


def _load_cheng_hoekstra_2013(
    cohort_year: int,
) -> tuple[pd.DataFrame, pd.DataFrame, pd.Timestamp]:
    """Cheng and Hoekstra (2013): the `cohort_year` adoption cohort is treated, the
    never-treated states are donors. Cohort sizes: 11 in 2006, 4 in 2007."""
    df = pd.read_csv(_INTERNAL_DATA_DIR / "cheng_hoekstra_2013.csv")
    df = df[(df["treatment_date"] == cohort_year) | (df["treatment_date"].isna())]
    df = df.assign(
        treatment=lambda x: np.where(
            x["treatment_date"] == cohort_year, "treated", "donor"
        )
    )
    df["state"] = df["state"].astype(str)
    df["year"] = pd.to_datetime(df["year"].astype(str), format="%Y")
    return (
        df.loc[df["treatment"] == "treated", :],
        df.loc[df["treatment"] == "donor", :],
        pd.to_datetime(str(cohort_year), format="%Y"),
    )


def sc_abadie_et_al_2010() -> dict[str, pd.DataFrame]:
    """SCModel on Abadie et al. (2010). Headline = placebo clt (the SC default);
    `inference_comparison` also pins permutation clt + quantile, so the
    multi-variant-same-engine path (two `Permutation` specs) is covered."""
    df_treated, df_donor, treatment_ds = _load_abadie_et_al_2010()
    model = SCModel(
        decimals=6,
        verbose=False,
        remove_outliers=False,
        do_backdating=False,
        do_placebo_analysis=True,
        confidence_level=0.9,
        inference=[
            Placebo(),
            Permutation(ci_method="clt"),
            Permutation(ci_method="quantile"),
        ],
    )
    model.fit(
        df_treated=df_treated,
        df_donor=df_donor,
        outcome_var="cigsale",
        covariates=[],
        date_var="year",
        unit_id_var="statename",
        treatment_ds=treatment_ds,
    )
    snaps: dict[str, pd.DataFrame] = {
        "sc_abadie_et_al_2010__estimated_effects": model.main_results[
            KEY_ESTIMATED_EFFECTS
        ],
        "sc_abadie_et_al_2010__cis_main": model.cis_for_main_effects,
        "sc_abadie_et_al_2010__inference_comparison": model.inference_comparison,
    }
    _placebo_summary(snaps, "sc_abadie_et_al_2010", model.placebo_results)
    return snaps


def _sdid_frames(
    prefix: str,
    df_treated: pd.DataFrame,
    df_donor: pd.DataFrame,
    treatment_ds: pd.Timestamp,
    outcome_var: str,
    unit_id_var: str,
    inference: "list[InferenceSpec] | None" = None,
    model_class: type[SDIDModel] = SDIDModel,
) -> dict[str, pd.DataFrame]:
    """Fit SDIDModel and pin the main effects, headline CI,
    `inference_comparison`, and the placebo sensitivity summary. Sensitivity is
    forced on (`do_placebo_analysis=True`) so the multi-treated scenarios pin
    `__placebo_summary` too; it is off by default for multi-treated. `inference`
    selects the engine explicitly so each scenario pins a specific closed-form
    engine (placebo / jackknife); `None` uses the shape default (placebo at
    n_treated == 1, the freeze-λ bootstrap for n_treated > 1)."""
    model = model_class(
        decimals=6,
        verbose=False,
        do_backdating=False,
        do_placebo_analysis=True,
        placebo_iterations=_PLACEBO_ITERATIONS,
        confidence_level=0.9,
        inference=inference,
    )
    model.fit(
        df_treated=df_treated,
        df_donor=df_donor,
        outcome_var=outcome_var,
        covariates=[],
        date_var="year",
        unit_id_var=unit_id_var,
        treatment_ds=treatment_ds,
    )
    snaps: dict[str, pd.DataFrame] = {
        f"{prefix}__estimated_effects": model.main_results[KEY_ESTIMATED_EFFECTS],
        f"{prefix}__cis_main": model.cis_for_main_effects,
        f"{prefix}__inference_comparison": model.inference_comparison,
    }
    _placebo_summary(snaps, prefix, model.placebo_results)
    return snaps


def sdid_abadie_et_al_2010() -> dict[str, pd.DataFrame]:
    """SDID, n_treated = 1 (placebo Algorithm 4 headline + sensitivity)."""
    df_treated, df_donor, treatment_ds = _load_abadie_et_al_2010()
    return _sdid_frames(
        "sdid_abadie_et_al_2010",
        df_treated,
        df_donor,
        treatment_ds,
        "cigsale",
        "statename",
    )


def sdid_cheng_hoekstra_2013_cohort2007() -> dict[str, pd.DataFrame]:
    """SDID, n_treated = 4, placebo Algorithm 4 headline (selected explicitly:
    the shape default for n_treated > 1 is the freeze-λ bootstrap, but this
    scenario guards the placebo closed form on real multi-treated data)."""
    df_treated, df_donor, treatment_ds = _load_cheng_hoekstra_2013(2007)
    return _sdid_frames(
        "sdid_cheng_hoekstra_2013_cohort2007",
        df_treated,
        df_donor,
        treatment_ds,
        "l_homicide",
        "state",
        inference=[Placebo()],
    )


def sdid_cheng_hoekstra_2013_cohort2006() -> dict[str, pd.DataFrame]:
    """SDID, n_treated = 11, jackknife Algorithm 3 headline (selected explicitly:
    the shape default for n_treated > 1 is the freeze-λ bootstrap, but this
    scenario guards the jackknife closed form on real multi-treated data)."""
    df_treated, df_donor, treatment_ds = _load_cheng_hoekstra_2013(2006)
    return _sdid_frames(
        "sdid_cheng_hoekstra_2013_cohort2006",
        df_treated,
        df_donor,
        treatment_ds,
        "l_homicide",
        "state",
        inference=[Jackknife()],
    )


def sdid_cheng_hoekstra_2013_cohort2006_bootstrap() -> dict[str, pd.DataFrame]:
    """Seeded frozen bootstrap regression on the Cheng and Hoekstra (2013) 2006 cohort."""
    df_treated, df_donor, treatment_ds = _load_cheng_hoekstra_2013(2006)
    return _sdid_frames(
        "sdid_cheng_hoekstra_2013_cohort2006_bootstrap",
        df_treated,
        df_donor,
        treatment_ds,
        "l_homicide",
        "state",
        inference=[Bootstrap(iterations=10, seed=17, freeze_regularization=True)],
    )


def asdid_cheng_hoekstra_2013_cohort2006_bootstrap() -> dict[str, pd.DataFrame]:
    """Seeded GSDID bootstrap regression through the shared refit seam."""
    df_treated, df_donor, treatment_ds = _load_cheng_hoekstra_2013(2006)
    return _sdid_frames(
        "asdid_cheng_hoekstra_2013_cohort2006_bootstrap",
        df_treated,
        df_donor,
        treatment_ds,
        "l_homicide",
        "state",
        inference=[Bootstrap(iterations=10, seed=17, freeze_regularization=True)],
        model_class=GSDIDModel,
    )


def collect_snapshots() -> dict[str, pd.DataFrame]:
    """Build every golden-snapshot frame across all scenarios, keyed by name."""
    snaps: dict[str, pd.DataFrame] = {}
    snaps.update(sc_abadie_et_al_2010())
    snaps.update(sdid_abadie_et_al_2010())
    snaps.update(sdid_cheng_hoekstra_2013_cohort2007())
    snaps.update(sdid_cheng_hoekstra_2013_cohort2006())
    snaps.update(sdid_cheng_hoekstra_2013_cohort2006_bootstrap())
    snaps.update(asdid_cheng_hoekstra_2013_cohort2006_bootstrap())
    return snaps
