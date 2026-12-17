# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import dataclasses
import re
import warnings
from typing import List, Optional, Tuple, TYPE_CHECKING, Union

import numpy as np
import pandas as pd
from scipy.stats.mstats import winsorize

from ..exceptions import SCMToolsWarning
from .constants import (
    COL_TREATED,
    DONOR_COL_PREFIX,
    EPSILON,
    NORM_MEAN,
    NORM_STD,
    TREATED_COL,
)
from .main import vprint, warn_caller

if TYPE_CHECKING:
    from ..configs import StudyConfig


def get_top_donors(
    df_treated: Optional[pd.DataFrame] = None,
    df_donor: Optional[pd.DataFrame] = None,
    outcome_var: Optional[str] = None,
    date_var: Optional[str] = None,
    treatment_ds: Optional[pd.Timestamp] = None,
    key_id_features: Optional[List[str]] = None,
    other_matching_features: Optional[List[str]] = None,
    n_top_donors: Optional[int] = None,
    restrict_to_positively_correlated_donors: bool = False,
    *,
    study: Optional["StudyConfig"] = None,
    return_study: bool = False,
) -> Union[pd.DataFrame, "StudyConfig"]:
    """
    Identifies the top donors based on their correlation with the treated unit in the pre-treatment period.

    Args:
        df_treated (pd.DataFrame): A pandas DataFrame containing the treated data.
        df_donor (pd.DataFrame): A pandas DataFrame containing the donor data.
        outcome_var (str): The name of the outcome variable column in the dataframes.
        date_var (str): The name of the date variable column in the dataframes.
        treatment_ds (pd.Timestamp): A pandas Timestamp representing the treatment date.
        key_id_features (List[str]): A list of key ID feature column names in the dataframes.
        other_matching_features (List[str]): A list of additional matching feature column names in the dataframes, excluding the outcome variable.
        n_top_donors (int): The number of top donors to return.
        restrict_to_positively_correlated_donors (bool, optional): Boolean flag indicating whether to restrict to positively correlated donor only. Defaults to False.
        study (StudyConfig, optional): Alternative to passing the (df_treated, df_donor, outcome_var, date_var, treatment_ds) arguments; supply a single ``StudyConfig`` and those five are read from it via ``to_legacy_split()``. Mutually exclusive with passing them directly. The donor-selection params (key_id_features / other_matching_features / n_top_donors) are still passed directly since they are not part of a ``StudyConfig``. Defaults to None.
        return_study (bool, optional): Only valid together with ``study=``. When
            True, return a new ``StudyConfig`` whose panel is filtered to the
            treated unit(s) plus the top-N donors, instead of the donor-ranking
            DataFrame. Requires ``study.unit_id_var`` to appear in
            ``key_id_features``. Defaults to False.

    Returns:
        pd.DataFrame: A DataFrame containing the top donors, along with their absolute correlation values. If ``return_study=True``, instead returns a ``StudyConfig`` filtered to the treated unit(s) + top-N donors.

    Notes:
        Units whose outcome is zero in every pre-treatment period are dropped
        before ranking. Donors are ranked by the absolute correlation of their
        pre-treatment matching features with the treated units' mean.
    """
    if study is not None:
        if any(
            arg is not None
            for arg in (df_treated, df_donor, outcome_var, date_var, treatment_ds)
        ):
            raise ValueError(
                "Pass either `study=` or the (df_treated, df_donor, outcome_var, "
                "date_var, treatment_ds) arguments, not both."
            )
        df_treated, df_donor = study.to_legacy_split()
        outcome_var = study.outcome_var
        date_var = study.date_var
        treatment_ds = study.treatment_ds
    elif return_study:
        raise ValueError("`return_study=True` requires the `study=` argument.")
    elif (
        df_treated is None
        or df_donor is None
        or outcome_var is None
        or date_var is None
        or treatment_ds is None
    ):
        raise ValueError(
            "get_top_donors requires df_treated, df_donor, outcome_var, date_var, "
            "and treatment_ds (or pass `study=`)."
        )
    if (
        key_id_features is None
        or other_matching_features is None
        or n_top_donors is None
    ):
        raise ValueError(
            "get_top_donors requires key_id_features, other_matching_features, "
            "and n_top_donors."
        )
    # Post-validation: all data + selection inputs are resolved and non-None.
    assert (
        df_treated is not None
        and df_donor is not None
        and outcome_var is not None
        and date_var is not None
        and treatment_ds is not None
    )

    all_matching_features = [outcome_var] + other_matching_features
    # Create copies of the DataFrames for the pre-treatment period
    df_treated_pre_period_copy = df_treated.loc[
        df_treated[date_var] < treatment_ds
    ].copy()
    df_donor_pre_period_copy = df_donor.loc[df_donor[date_var] < treatment_ds].copy()

    # Change date_var to string (helps when renaming columns later)
    df_treated_pre_period_copy[date_var] = df_treated_pre_period_copy[date_var].astype(
        str
    )
    df_donor_pre_period_copy[date_var] = df_donor_pre_period_copy[date_var].astype(str)

    # Create "wide" version of the dataframes
    df_treated_pre_period_wide = df_treated_pre_period_copy.pivot_table(
        index=key_id_features,
        columns=date_var,
        values=all_matching_features,
        sort=False,
    )
    df_donor_pre_period_wide = df_donor_pre_period_copy.pivot_table(
        index=key_id_features,
        columns=date_var,
        values=all_matching_features,
        sort=False,
    )
    df_treated_pre_period_wide.columns = [
        df_treated_pre_period_wide.columns.get_level_values(0)
        + "_"
        + df_treated_pre_period_wide.columns.get_level_values(1)
    ]
    df_treated_pre_period_wide.columns = (
        # pyrefly: ignore [missing-attribute]
        df_treated_pre_period_wide.columns.get_level_values(0)
    )
    df_donor_pre_period_wide.columns = [
        df_donor_pre_period_wide.columns.get_level_values(0)
        + "_"
        + df_donor_pre_period_wide.columns.get_level_values(1)
    ]
    df_donor_pre_period_wide.columns = (
        # pyrefly: ignore [missing-attribute]
        df_donor_pre_period_wide.columns.get_level_values(0)
    )
    df_treated_pre_period_wide = df_treated_pre_period_wide.reset_index()
    df_donor_pre_period_wide = df_donor_pre_period_wide.reset_index()

    # Create list of time varying columns only
    all_matching_features_wide = [
        j for j in df_treated_pre_period_wide.columns if j not in key_id_features
    ]

    # Create sub list with time varying version of outcome variable
    outcome_var_wide = [
        f for f in df_treated_pre_period_wide.columns if outcome_var in f
    ]

    # Drop rows where outcome variable = 0 all through
    df_treated_pre_period_wide_reduced = df_treated_pre_period_wide.loc[
        (df_treated_pre_period_wide[outcome_var_wide].T != 0).any(),
        all_matching_features_wide,
    ]
    df_donor_pre_period_wide_reduced = df_donor_pre_period_wide.loc[
        (df_donor_pre_period_wide[outcome_var_wide].T != 0).any(),
        all_matching_features_wide,
    ]

    # Get top donors
    donors_corr = df_donor_pre_period_wide_reduced.sample(frac=1).corrwith(
        df_treated_pre_period_wide_reduced.mean(axis=0), axis=1
    )
    donors_corr = (
        donors_corr[donors_corr >= 0]
        if restrict_to_positively_correlated_donors
        else donors_corr
    )
    donors_ranked = np.abs(donors_corr).sort_values(ascending=False)
    top_donors_index = donors_ranked[:n_top_donors].index
    top_donors = (
        df_donor_pre_period_wide.loc[top_donors_index, key_id_features]
        .merge(
            pd.DataFrame(donors_ranked), how="left", left_index=True, right_index=True
        )
        .reset_index(drop=True)
    )
    top_donors.columns = key_id_features + ["Abs. Correlation"]

    if return_study:
        # `study` is guaranteed non-None here (return_study requires it).
        assert study is not None
        if study.unit_id_var not in key_id_features:
            raise ValueError(
                "`return_study=True` requires `study.unit_id_var` "
                f"({study.unit_id_var!r}) to be in `key_id_features` so the "
                "selected donor ids can be read from the ranking."
            )
        keep_ids = set(top_donors[study.unit_id_var])
        keep = (study.panel[study.treatment_var] == 1) | study.panel[
            study.unit_id_var
        ].isin(keep_ids)
        return dataclasses.replace(
            study, panel=study.panel[keep].reset_index(drop=True)
        )

    return top_donors


def _power_of_ten_scale(reference_df: pd.DataFrame) -> float:
    """The factor `10 ** (floor(log10(level)) - 1)` that brings a wide panel's
    level into [10, 100). `level` is the larger of the treated and the donor
    columns' median, over the rows of `reference_df`, of the mean absolute value
    across units; rows with no observed value are skipped. A zero, NaN or
    infinite level gives 1."""
    treated_cols = [c for c in reference_df.columns if c.startswith(TREATED_COL)]
    donor_cols = [c for c in reference_df.columns if not c.startswith(TREATED_COL)]
    medians = []
    for cols in (treated_cols, donor_cols):
        row_levels = reference_df[cols].abs().mean(axis=1).to_numpy(dtype=float)
        row_levels = row_levels[~np.isnan(row_levels)]
        medians.append(np.median(row_levels) if row_levels.size else np.nan)
    level = np.fmax(medians[0], medians[1])
    if level == 0 or not np.isfinite(level):
        return 1.0
    return float(10.0 ** (np.floor(np.log10(level)) - 1))


def _normalize_panel(
    df: pd.DataFrame,
    normalize_data: bool,
    reference_df: Optional[pd.DataFrame] = None,
    scale: Optional[float] = None,
) -> Tuple[pd.DataFrame, pd.DataFrame]:
    """Compute normalization parameters and apply them to a wide panel matrix.

    When ``normalize_data`` is True, z-scores each column using the mean and
    std of ``reference_df`` (or ``df`` itself when ``reference_df`` is None).
    Otherwise, divides every column by ``scale``, or when it is None by
    `_power_of_ten_scale` of ``reference_df``.

    Parameters:
        df (pd.DataFrame): The panel to normalize (columns = units, rows = dates).
        normalize_data (bool): Whether to z-score or use the scaling-factor approach.
        reference_df (Optional[pd.DataFrame]): Rows used to compute normalization
            statistics. Defaults to ``df`` (use all rows). For the main outcome
            panel this should be the pre-treatment slice; for covariate panels
            that are already pre-treatment only, omit or pass ``None``.
        scale (Optional[float]): A fixed power-of-ten factor to use at
            ``normalize_data=False``; ignored when z-scoring.

    Returns the normalized DataFrame and the normalization parameters (mean, std).
    """
    if reference_df is None:
        reference_df = df
    if normalize_data:
        norm_params = reference_df.describe()
        norm_params.loc[NORM_STD] = norm_params.loc[NORM_STD] + EPSILON
        norm_params = norm_params.loc[[NORM_MEAN, NORM_STD]]
    else:
        if scale is None:
            scale = _power_of_ten_scale(reference_df)
        columns = df.columns
        norm_params = pd.DataFrame(
            [[0.0] * len(columns), [scale] * len(columns)],
            index=pd.Index([NORM_MEAN, NORM_STD]),
            columns=columns,
        )
    df_normalized = (df - norm_params.loc[NORM_MEAN]) / norm_params.loc[NORM_STD]
    return df_normalized, norm_params


def complete_zero_grid(
    df: pd.DataFrame,
    *,
    dates: pd.Index,
    outcome_var: str,
    date_var: str,
    unit_id_var: str,
    covariates: List[str],
    unit_constant_cols: Optional[List[str]] = None,
    zero_fill: bool = True,
    warn: bool = True,
) -> Tuple[pd.DataFrame, int]:
    """Complete ``df`` to the full unit x ``dates`` grid, filling absent outcomes
    with 0 and copying each unit's ``unit_constant_cols`` values (e.g. the
    treatment indicator, which `StudyConfig` has already checked is constant).
    With ``zero_fill=False`` an absent row raises instead; ``warn`` controls the
    notice that counts the filled cells.

    An absent ``(unit, date)`` row is ASSUMED to mean a zero outcome. Ordering is
    load-bearing twice over: before `_normalize_panel`, since a normalized zero is
    a raw zero only when ``NORM_MEAN == 0``; and before treated aggregation, which
    would otherwise average over the present units alone.

    Raises on duplicate ``(unit, date)`` rows, which `pivot_table` averages in the
    wide panel while the long panel keeps both; and on covariates, whose values
    cannot be assumed the way an outcome's can. Other columns are left NaN on the
    padded rows."""
    keys = df[[unit_id_var, date_var]]
    duplicated = keys.duplicated()
    if duplicated.any():
        sample = keys[duplicated].drop_duplicates().head(3).to_dict("records")
        raise ValueError(
            f"df has {int(duplicated.sum())} duplicate (unit, date) row(s), e.g. "
            f"{sample}. Aggregate them before fitting: the wide panel averages "
            "duplicates while the long panel keeps each one, so they would give "
            "the weights and the effect different data."
        )

    # Callers pass a superset of `df`'s own dates, so a duplicate-free frame of
    # the full size is already rectangular. Checked before building the grid
    # because simulation loops construct a `StudyConfig` per draw.
    units = pd.Index(df[unit_id_var].unique())
    if len(df) == len(units) * len(dates):
        return df, 0

    grid = pd.MultiIndex.from_product([units, dates], names=[unit_id_var, date_var])
    missing = grid.difference(pd.MultiIndex.from_frame(keys))
    if missing.empty:
        return df, 0
    if covariates:
        raise ValueError(
            f"df is missing {len(missing)} (unit, date) row(s) and carries "
            f"covariates {covariates}. A covariate value cannot be assumed, so add "
            f"the rows with their {outcome_var} and covariate values."
        )
    if not zero_fill:
        sample = missing[:3].tolist()
        raise ValueError(
            f"panel is missing {len(missing)} (unit, date) cell(s), e.g. {sample}. "
            "Add the rows, or pass zero_fill=True if an absent row means a zero "
            f"{outcome_var}."
        )

    if warn:
        warnings.warn(
            f"Imputed {len(missing)} missing (unit, date) cell(s) as a zero "
            f"{outcome_var}, treating an absent row as a zero outcome; "
            "pass explicit rows if a gap means 'unobserved' instead.",
            SCMToolsWarning,
            stacklevel=2,
        )
    pad = pd.DataFrame(index=missing).reset_index()
    pad[outcome_var] = 0.0
    for column in unit_constant_cols or []:
        pad[column] = pad[unit_id_var].map(df.groupby(unit_id_var)[column].first())
    return pd.concat([df, pad], ignore_index=True), len(missing)


def _pivot_panel(
    df_treated: pd.DataFrame,
    df_donor: pd.DataFrame,
    outcome_var: str,
    date_var: str,
    unit_id_var: str,
) -> Tuple[pd.DataFrame, dict]:
    """Pivot treated and donor long-format DataFrames into a single wide matrix.

    Returns a tuple of:
        - DataFrame with datetime index, treated columns prefixed ``y``/``y_``,
          and donor columns prefixed ``x_``.
        - dict mapping original unit IDs to their prefixed column names.
    """
    df_treated_pivot = (
        df_treated.pivot_table(
            index=date_var, columns=unit_id_var, values=outcome_var, sort=False
        )
        .sort_index()
        .rename_axis(None, axis=1)
        .rename_axis(None, axis=0)
    )
    # Build treated ID mapping before renaming columns.
    if df_treated_pivot.shape[1] == 1:
        id_map = {df_treated_pivot.columns[0]: TREATED_COL}
        df_treated_pivot.columns = [TREATED_COL]
    else:
        id_map = {col: f"{TREATED_COL}_{col}" for col in df_treated_pivot.columns}
        df_treated_pivot = df_treated_pivot.add_prefix(f"{TREATED_COL}_")

    df_donor_pivot = (
        df_donor.pivot_table(
            index=date_var, columns=unit_id_var, values=outcome_var, sort=False
        )
        .sort_index()
        .rename_axis(None, axis=1)
        .rename_axis(None, axis=0)
    )
    # Build donor ID mapping before renaming columns.
    id_map.update({col: f"{DONOR_COL_PREFIX}{col}" for col in df_donor_pivot.columns})
    df_donor_pivot = df_donor_pivot.add_prefix(DONOR_COL_PREFIX)

    if not df_treated_pivot.index.equals(df_donor_pivot.index):
        raise ValueError(
            f"The {date_var} values in df_treated and df_donor are not the same."
        )
    return pd.concat([df_treated_pivot, df_donor_pivot], axis=1), id_map


def prep_data_for_modeling(
    df_treated: pd.DataFrame,
    df_donor: pd.DataFrame,
    outcome_var: str,
    covariates: List[str],
    date_var: str,
    treatment_ds: pd.Timestamp,
    unit_id_var: str,
    normalize_data: bool = True,
    scale_factors: Optional[dict[str, float]] = None,
) -> Tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame, pd.DataFrame]:
    """
    Prepares data for synthetic control (SC/SDID) modeling by formatting and normalizing the input data.

    Args:
        df_treated (pd.DataFrame): A pandas DataFrame containing the treated data.
        df_donor (pd.DataFrame): A pandas DataFrame containing the donor data.
        outcome_var (str): The name of the outcome variable column in the dataframes.
        covariates (List[str]): A list of covariate column names in the dataframes.
            Covariates are incorporated via stacking (Abadie et al. 2010): each
            covariate is pivoted and normalized separately, then appended as extra
            rows to ``df_pre_period`` so that covariates influence unit weight
            estimation. At ``normalize_data=False`` each covariate is divided by
            its own power-of-ten factor, so a power-of-ten change of its units
            (persons vs thousands) does not change the weights.
        date_var (str): The name of the date variable column in the dataframes.
        treatment_ds (pd.Timestamp): A pandas Timestamp representing the treatment date.
        unit_id_var (str): The name of the unit ID variable column in the dataframes.
        normalize_data (bool, optional): Boolean flag indicating whether to normalize the data. Defaults to True.
        scale_factors (dict[str, float], optional): At ``normalize_data=False``,
            the power-of-ten factor per outcome and covariate name. Names
            missing from it are computed from the pre-period and added, so a
            later prep given the same dict (backdating) keeps these units.

    Returns:
        Tuple of four elements:
            - df_all_periods: Formatted wide matrix for all units across all periods.
            - df_pre_period: Pre-treatment slice of ``df_all_periods``, with
              covariate blocks appended when covariates are provided.
            - normalization_parameters: Mean and std used for normalization.
            - df_all_periods_long: Long-format panel with raw-scale outcome,
              prefixed unit IDs (``y``/``y_``/``x_``), and a ``treated``
              indicator. Used for the TWFE regression in SDIDModel.
    """

    if df_treated.shape[1] == 0:
        raise ValueError("df_treated must have at least one column.")
    if df_donor.shape[1] == 0:
        raise ValueError("df_donor must have at least one column.")
    if (
        df_treated[[outcome_var, date_var, unit_id_var] + covariates].isna().any().any()
        or df_donor[[outcome_var, date_var, unit_id_var] + covariates]
        .isna()
        .any()
        .any()
    ):
        raise ValueError("df_treated and df_donor cannot contain any NA values.")

    df_treated_copy = df_treated.copy()
    df_donor_copy = df_donor.copy()

    # Absent rows are assumed to be zero outcomes; complete before pivoting or
    # normalizing.
    all_dates = pd.Index(
        pd.unique(pd.concat([df_treated_copy[date_var], df_donor_copy[date_var]]))
    ).sort_values()
    df_treated_copy, _ = complete_zero_grid(
        df_treated_copy,
        dates=all_dates,
        outcome_var=outcome_var,
        date_var=date_var,
        unit_id_var=unit_id_var,
        covariates=covariates,
    )
    df_donor_copy, _ = complete_zero_grid(
        df_donor_copy,
        dates=all_dates,
        outcome_var=outcome_var,
        date_var=date_var,
        unit_id_var=unit_id_var,
        covariates=covariates,
    )

    # Pivot and normalize the outcome data. Normalization stats are computed
    # from the pre-treatment slice only.
    df_all_periods, id_map = _pivot_panel(
        df_treated_copy, df_donor_copy, outcome_var, date_var, unit_id_var
    )
    if scale_factors is None:
        scale_factors = {}
    df_all_periods, normalization_parameters = _normalize_panel(
        df_all_periods,
        normalize_data,
        reference_df=df_all_periods.loc[df_all_periods.index < treatment_ds],
        scale=scale_factors.get(outcome_var),
    )
    if not normalize_data:
        scale_factors[outcome_var] = float(
            normalization_parameters.loc[NORM_STD].iloc[0]
        )

    # Covariate stacking (Abadie et al. 2010): append covariate blocks as extra
    # rows to ``df_pre_period`` so that covariates influence unit weight estimation.
    df_pre_period = df_all_periods.loc[df_all_periods.index < treatment_ds]
    if covariates:
        df_treated_pre = df_treated_copy.loc[df_treated_copy[date_var] < treatment_ds]
        df_donor_pre = df_donor_copy.loc[df_donor_copy[date_var] < treatment_ds]
        for cov in covariates:
            df_pre_period_cov, _ = _pivot_panel(
                df_treated_pre, df_donor_pre, cov, date_var, unit_id_var
            )
            # Covariate panel is pre-treatment only, so reference_df is
            # omitted (defaults to the full panel, which is all pre-treatment).
            df_pre_period_cov, cov_params = _normalize_panel(
                df_pre_period_cov, normalize_data, scale=scale_factors.get(cov)
            )
            if not normalize_data:
                scale_factors[cov] = float(cov_params.loc[NORM_STD].iloc[0])
            df_pre_period = pd.concat([df_pre_period, df_pre_period_cov])

    df_pre_period = df_pre_period.reset_index(drop=True)

    # Build long-format panel with prefixed unit IDs for the downstream TWFE
    # regression. Only outcome, date, unit ID, and treated indicator are kept;
    # covariates are not included (they enter via stacking on df_pre_period
    # for unit weight estimation only).
    keep_cols = [date_var, unit_id_var, outcome_var]
    df_all_periods_long = pd.concat(
        [
            df_treated_copy[keep_cols].assign(**{COL_TREATED: 1}),
            df_donor_copy[keep_cols].assign(**{COL_TREATED: 0}),
        ],
        axis=0,
    )
    df_all_periods_long[unit_id_var] = df_all_periods_long[unit_id_var].map(id_map)

    return df_all_periods, df_pre_period, normalization_parameters, df_all_periods_long


# Matches the start of each warning `check_donor_quality` emits, so callers that
# fit many models can collect them instead of repeating one per fit.
DONOR_QUALITY_MESSAGE: re.Pattern[str] = re.compile(
    r"The treated pre-period average of |[\d,]+ of [\d,]+ donors average more than "
)


def check_donor_quality(
    df_treated: pd.DataFrame,
    df_donor: pd.DataFrame,
    outcome_var: str,
    date_var: str,
    unit_id_var: str,
    treatment_ds: pd.Timestamp,
    method: str = "SC",
    n_treated: int = 1,
    delta_threshold: float = 20,
    verbose: bool = True,
) -> None:
    """Diagnostic for positive-level outcomes, run by every SC and SDID fit.

    Warns `Warning` when the treated and donor pre-period averages
    differ by more than 2x, or when donors average over `delta_threshold` times
    (or under its inverse) the treated level, since such donors widen intervals
    without improving the fit. When `verbose`, it also prints each warning as a
    padded block. Silent when either pre-period average is not positive, where
    these ratios have no meaning. Donors are never dropped.
    """

    unit_text = "units" if n_treated > 1 else "unit"

    ### Check averages of treated and donor units are similar during pretreatment
    avg_donor_pre = df_donor.loc[df_donor[date_var] < treatment_ds, outcome_var].mean()
    avg_treatment_pre = df_treated.loc[
        df_treated[date_var] < treatment_ds, outcome_var
    ].mean()
    if not (avg_donor_pre > 0 and avg_treatment_pre > 0):
        return
    if not (0.5 <= avg_treatment_pre / avg_donor_pre <= 2):
        warn_caller(
            f"The treated pre-period average of {outcome_var} "
            f"({avg_treatment_pre:,.3f}) differs from the donor average "
            f"({avg_donor_pre:,.3f}) by more than 2x; {method.upper()} is more "
            "reliable when donors are on the treated scale."
        )
        vprint(
            "*" * 75
            + f"\nWARNING: Average of treated {unit_text} is ({avg_treatment_pre:,.3f}), while average of donor units is ({avg_donor_pre:,.3f})."
            + f"\n{method.upper()} is much more reliable when donors units are similar magnitude to treated {unit_text} to ensure a more apples-to-apples synthetic control can be constructed."
            + "\n"
            + "*" * 75
            + "\n",
            verbose=verbose,
        )

    ## Check share of donors that are widely different than treated unit, as these inflate placebo CIs
    ddonor_avgs = (
        df_donor[df_donor[date_var] < treatment_ds]
        .groupby(unit_id_var)[outcome_var]
        .mean()
    )

    ct_much_higher = (ddonor_avgs > delta_threshold * avg_treatment_pre).sum()
    ct_much_lower = (ddonor_avgs < 1.0 / delta_threshold * avg_treatment_pre).sum()
    if (ct_much_lower > 0) or (ct_much_higher > 0):
        numdonors = ddonor_avgs.shape[0]
        warn_caller(
            f"{ct_much_higher + ct_much_lower:,} of {numdonors:,} donors average "
            f"more than {delta_threshold:g}x or less than 1/{delta_threshold:g} "
            f"of the treated level of {outcome_var}; such donors widen intervals "
            "without improving the fit."
        )
        vprint(
            "*" * 75
            + "\nWARNING: "
            + f"Out of {numdonors:,} donors, you have {ct_much_higher:,} donor unit(s) with average {outcome_var} that are more than {delta_threshold}x than the treated {unit_text}. "
            + f"You have {ct_much_lower:,} donor unit(s) with average {outcome_var} that are less than 1/{delta_threshold}x than the treated {unit_text}."
            + "\nIncluding these unit(s) inflates the CIs without generating better fit for your synthetic control."
            + "\n"
            + "*" * 75
            + "\n",
            verbose=verbose,
        )


def aggregate_df_by_time_period(
    df: pd.DataFrame,
    agg_period: str,
    unit_id_var: str,
    date_var: str,
    outcome_var: str,
    treatment_ds: Optional[pd.Timestamp] = None,
    other_group_cols: Optional[List[str]] = None,
    aggregate_entire_post_period: bool = False,
    fill_value: float = 0.0,
) -> pd.DataFrame:
    """
    Aggregate a panel DataFrame to a coarser time period (day, week, or month).

    Sums the outcome variable within each ``(unit, period)`` group and ensures
    a balanced panel by filling any gaps with ``fill_value``.  Optionally,
    the entire post-treatment window can be collapsed into a single period.

    Parameters:
        df (pd.DataFrame): Input panel data. Must contain at least
            ``unit_id_var``, ``date_var``, and ``outcome_var``.
        agg_period (str): Target aggregation cadence, one of
            ``'day'``, ``'week'``, or ``'month'``.
        unit_id_var (str): Column identifying individual units.
        date_var (str): Column containing date values. Will be coerced
            to ``datetime64`` if not already.
        outcome_var (str): Column whose values are **summed** within each
            aggregation period. Other numeric columns are dropped.
        treatment_ds (Optional[pd.Timestamp]): Treatment date. Required
            when ``aggregate_entire_post_period=True``.
        other_group_cols (Optional[List[str]]): Additional columns to
            include in the groupby (e.g., a treatment indicator).
        aggregate_entire_post_period (bool): If ``True``, all
            post-treatment rows are collapsed into a single period per
            unit; pre-treatment rows are still aggregated at
            ``agg_period`` cadence.  Defaults to ``False``.
        fill_value (float): Value used to fill gaps for units that have
            no observations in a given period. Defaults to ``0.0``.

    Returns:
        pd.DataFrame: Aggregated panel with columns
            ``[unit_id_var, date_var, outcome_var]``
            (plus ``other_group_cols`` when provided).

    Raises:
        ValueError: If required columns are missing, ``agg_period`` is
            invalid, or ``treatment_ds`` is ``None`` when
            ``aggregate_entire_post_period=True``.

    Notes:
        * Only the ``outcome_var`` column is aggregated (via sum). Other
          columns, apart from ``other_group_cols``, are not carried through.
        * The ``date_var`` column in the output holds each period's end date
          as a ``datetime64`` value, not the original timestamp.
    """
    df = df.copy()

    required_cols = [unit_id_var, date_var, outcome_var]
    for col in required_cols:
        if col not in df.columns:
            raise ValueError(f"Column '{col}' not found in DataFrame.")

    other_group_cols = other_group_cols or []
    for col in other_group_cols:
        if col not in df.columns:
            raise ValueError(
                f"Column '{col}' (in other_group_cols) not found in DataFrame."
            )

    if not pd.api.types.is_datetime64_any_dtype(df[date_var]):
        df[date_var] = pd.to_datetime(df[date_var])

    # Validate aggregation period
    period_map = {"day": "D", "week": "W", "month": "M"}
    if agg_period not in period_map:
        raise ValueError("agg_period must be one of 'day', 'week', or 'month'")
    agg_code = period_map[agg_period]

    # Period end date, normalized to midnight so the column stays datetime64.
    if aggregate_entire_post_period:
        if treatment_ds is None:
            raise ValueError(
                "treatment_ds must be provided if aggregate_entire_post_period is True"
            )
        df["ds_agg"] = df[date_var].max()
        mask = df[date_var] < treatment_ds
        df.loc[mask, "ds_agg"] = (
            df.loc[mask, date_var].dt.to_period(agg_code).dt.end_time.dt.normalize()
        )
    else:
        df["ds_agg"] = df[date_var].dt.to_period(agg_code).dt.end_time.dt.normalize()

    # The output date is the period-end `ds_agg`, shared by every unit in the
    # period; a per-unit `max(date_var)` would give units different dates.
    group_cols = [unit_id_var] + other_group_cols + ["ds_agg"]
    agg_df = (
        df.groupby(group_cols, as_index=False)
        .agg(**{outcome_var: (outcome_var, "sum")})
        .rename(columns={"ds_agg": date_var})
    )

    # Build balanced panel using MultiIndex
    all_dates = sorted(agg_df[date_var].unique())
    all_units = agg_df[unit_id_var].unique()
    full_index = pd.DataFrame(
        pd.MultiIndex.from_product(
            [all_units, all_dates], names=[unit_id_var, date_var]
        ).to_list(),
        columns=[unit_id_var, date_var],
    )

    # For each unit, restrict to its observed date range
    unit_ranges = agg_df.groupby(unit_id_var, as_index=False).agg(
        min_date=(date_var, "min"),
        max_date=(date_var, "max"),
    )
    full_index = full_index.merge(unit_ranges, on=unit_id_var)
    full_index = (
        full_index[
            (full_index[date_var] >= full_index["min_date"])
            & (full_index[date_var] <= full_index["max_date"])
        ]
        .drop(columns=["min_date", "max_date"])
        .reset_index(drop=True)
    )

    # Merge with aggregated data
    result = pd.merge(
        full_index[[unit_id_var, date_var]],
        agg_df,
        on=[unit_id_var, date_var],
        how="left",
    )

    # Fill missing outcome values
    result[outcome_var] = result[outcome_var].fillna(fill_value)

    return result


def winsorize_data(
    df: pd.DataFrame,
    outcome_var: str,
    date_var: str,
    wins_threshold: float = 0.998,
    one_sided: bool = True,
    group_var: Optional[str] = None,
) -> pd.DataFrame:
    """
    Winsorize the outcome variable within each time period.

    Clips extreme values of ``outcome_var`` **per period** (grouped by
    ``date_var``) using ``scipy.stats.mstats.winsorize``. Pass ``group_var``
    to winsorize each group **separately within each period** (e.g. clip the
    treated and donor units against their own per-period distributions rather
    than pooling them).

    Parameters:
        df (pd.DataFrame): Input panel data.
        outcome_var (str): Column to winsorize.
        date_var (str): Column used to group observations before
            winsorizing (each period is winsorized independently).
        wins_threshold (float): Fraction of data to **keep** unchanged.
            For example, ``0.998`` clips the most extreme 0.2 % of
            observations.  Must be in the range ``(0, 1]``.
            When ``one_sided=True`` the clipping is applied only to the
            upper tail; when ``False`` it is split equally between both
            tails.
        one_sided (bool): If ``True`` (default), only the upper tail is
            clipped.  If ``False``, both tails are clipped symmetrically.
        group_var (str, optional): If provided, winsorize within each
            ``(date_var, group_var)`` cell instead of each ``date_var`` cell,
            so groups (e.g. treated vs. donor) are clipped against their own
            per-period distributions rather than jointly. Default ``None``
            (winsorize all units together per period).

    Returns:
        pd.DataFrame: A copy of ``df`` with the winsorized
            ``outcome_var`` column.

    Raises:
        ValueError: If ``wins_threshold`` is not in ``(0, 1]``, or if
            ``outcome_var`` / ``date_var`` / ``group_var`` (when provided)
            is missing from the DataFrame.
    """
    if not (0.0 < wins_threshold <= 1.0):
        raise ValueError(f"wins_threshold must be in (0, 1], got {wins_threshold}")
    check_cols = [outcome_var, date_var]
    if group_var is not None:
        check_cols.append(group_var)
    for col in check_cols:
        if col not in df.columns:
            raise ValueError(f"Column '{col}' not found in DataFrame.")

    df_w = df.copy()
    tail = (1.0 - wins_threshold) if one_sided else (1.0 - wins_threshold) / 2.0
    wins_limits = (0.0, tail) if one_sided else (tail, tail)

    group_keys = date_var if group_var is None else [date_var, group_var]
    df_w[outcome_var] = df_w.groupby(group_keys, sort=False)[outcome_var].transform(
        lambda x: np.asarray(
            winsorize(x.to_numpy(), limits=wins_limits, nan_policy="omit")
        )
    )

    return df_w
