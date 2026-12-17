# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Academic panels bundled with the package, for examples and tests.

A loader returns its CSV exactly as `pandas.read_csv` reads it: no column is
renamed, typed or filtered. `description/<name>.rst` beside the data records
where each file came from.
"""

from __future__ import annotations

import importlib.resources

import pandas as pd


def _load_csv(package: str, name: str) -> pd.DataFrame:
    with importlib.resources.files(package).joinpath("data", name).open("rb") as f:
        return pd.read_csv(f)


def load_abadie_et_al_2010() -> pd.DataFrame:
    """State cigarette sales, 1970 to 2000, from Abadie, Diamond and Hainmueller (2010).

    California is the treated unit from 1989, the first year after Proposition 99
    passed in November 1988 (the `after_treatment` column),
    and the other 38 states are donors. `cigsale` (per-capita packs sold) is the
    outcome; `lnincome`, `beer`, `age15to24` and `retprice` are the paper's
    predictors and have missing years. `california` and `after_treatment` are
    boolean flags.

    Returns:
        One row per state and year, 1,209 rows: `state`, `year`, `cigsale`,
        `lnincome`, `beer`, `age15to24`, `retprice`, `statename`, `california`,
        `after_treatment`.

    References:
        Abadie, A., Diamond, A. and Hainmueller, J. (2010). Synthetic Control
        Methods for Comparative Case Studies: Estimating the Effect of
        California's Tobacco Control Program. Journal of the American
        Statistical Association, 105(490), 493-505.
        Data: https://github.com/tom-beer/Synthetic-Control-Examples

    Examples:
        >>> df = load_abadie_et_al_2010()
        >>> df.shape
        (1209, 10)
        >>> df.loc[df["california"], "statename"].unique().tolist()
        ['California']
    """
    return _load_csv(__name__, "abadie_et_al_2010.csv")


__all__ = ["load_abadie_et_al_2010"]
