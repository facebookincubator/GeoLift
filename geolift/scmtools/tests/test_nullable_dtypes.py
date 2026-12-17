# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from collections.abc import Callable
from unittest import TestCase

import pandas as pd

from ..configs import StudyConfig
from ..datasets import load_abadie_et_al_2010
from ..methods.did_model import DIDModel
from ..methods.fit_result import FitResult
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel


_Model = SCModel | SDIDModel | DIDModel
_TREATMENT_DS: pd.Timestamp = pd.to_datetime("1989", format="%Y")


def _panel(outcome: str = "float64", covariate: str = "float64") -> pd.DataFrame:
    """Prop 99 rounded to integers, so every dtype holds the same values."""
    df = load_abadie_et_al_2010()
    return pd.DataFrame(
        {
            "state": df["statename"].astype(str),
            "year": pd.to_datetime(df["year"].astype(str), format="%Y"),
            "cigsale": df["cigsale"].round().astype(outcome),
            "retprice": df["retprice"].round().astype(covariate),
            "treated": (df["statename"] == "California").astype(int),
        }
    )


def _sc() -> _Model:
    return SCModel(
        do_backdating=False, do_placebo_analysis=False, inference=[], verbose=False
    )


def _sdid() -> _Model:
    return SDIDModel(
        do_backdating=False, do_placebo_analysis=False, inference=[], verbose=False
    )


def _fit(
    make_model: Callable[[], _Model],
    panel: pd.DataFrame,
    covariates: tuple[str, ...] = (),
) -> FitResult:
    model = make_model()
    model.fit(
        study=StudyConfig(
            panel=panel,
            outcome_var="cigsale",
            unit_id_var="state",
            date_var="year",
            treatment_var="treated",
            treatment_ds=_TREATMENT_DS,
            covariates=covariates,
        )
    )
    return model.result()


class NullableDtypeTest(TestCase):
    """Nullable pandas dtypes fit exactly like float64."""

    def test_nullable_outcome_matches_float64(self) -> None:
        for make_model in (_sc, _sdid):
            expected = _fit(make_model, _panel())
            for dtype in ("Float64", "Int64"):
                with self.subTest(model=make_model.__name__, dtype=dtype):
                    result = _fit(make_model, _panel(outcome=dtype))
                    self.assertEqual(result.att, expected.att)
                    self.assertEqual(result.relative_att, expected.relative_att)

    def test_nullable_covariate_matches_float64(self) -> None:
        for make_model in (_sc, _sdid):
            with self.subTest(model=make_model.__name__):
                expected = _fit(make_model, _panel(), ("retprice",))
                result = _fit(make_model, _panel(covariate="Float64"), ("retprice",))
                self.assertEqual(result.att, expected.att)

    def test_did_relative_att_with_nullable_outcome(self) -> None:
        def did() -> _Model:
            return DIDModel(do_backdating=False, verbose=False)

        expected = _fit(did, _panel())
        result = _fit(did, _panel(outcome="Float64"))
        self.assertEqual(result.relative_att, expected.relative_att)
