# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

import inspect
from unittest import TestCase
from unittest.mock import patch

import numpy as np
import pandas as pd

from ..configs import (
    _Default,
    _MODEL_BASE_DEFAULTS,
    _PLOT_BASE_DEFAULTS,
    default,
    ModelConfig,
    PlotConfig,
    resolve_model_config,
    resolve_plot_config,
)
from ..inference.config import Jackknife
from ..methods.asc_model import ASCModel
from ..methods.did_model import DIDModel
from ..methods.mean2_model import Mean2Model
from ..methods.regularized import RegularizedSCModel
from ..methods.sc_model import SCModel
from ..methods.sdid_model import SDIDModel
from ..methods.staggered_did_model import StaggeredDIDModel
from ..methods.staggered_sdid_model import StaggeredSDIDModel
from ..utils import plots


class ModelConfigTest(TestCase):
    """`ModelConfig` is a PARTIAL bundle of the base constructor args: it carries
    only the args explicitly set on it."""

    def test_as_kwargs_carries_only_set_args(self) -> None:
        cfg = ModelConfig(decimals=2, confidence_level=0.8, backdating_test_split=0.35)
        self.assertEqual(
            cfg.as_kwargs(),
            {
                "confidence_level": 0.8,
                "backdating_test_split": 0.35,
                "decimals": 2,
            },
        )

    def test_unset_args_are_not_emitted(self) -> None:
        self.assertEqual(ModelConfig().as_kwargs(), {})


class ConfigReprTest(TestCase):
    """`repr()` of a config lists only its set args in `key=value` form,
    prefixed by the class name."""

    def test_model_config_repr(self) -> None:
        cfg = ModelConfig(confidence_level=0.8, decimals=2)
        self.assertEqual(repr(cfg), "ModelConfig(confidence_level=0.8, decimals=2)")

    def test_model_config_empty_repr(self) -> None:
        self.assertEqual(repr(ModelConfig()), "ModelConfig()")

    def test_plot_config_repr(self) -> None:
        cfg = PlotConfig(treated_label="California", width=1200)
        self.assertEqual(
            repr(cfg), "PlotConfig(treated_label='California', width=1200)"
        )

    def test_plot_config_empty_repr(self) -> None:
        self.assertEqual(repr(PlotConfig()), "PlotConfig()")


class ResolveModelConfigTest(TestCase):
    """Precedence for the base constructor args: explicit kwarg > config > default."""

    def test_none_config_yields_canonical_defaults(self) -> None:
        self.assertEqual(
            resolve_model_config(None),
            {
                "confidence_level": 0.95,
                "ci_tails": "two",
                "do_backdating": True,
                "backdating_test_split": 0.3,
                "decimals": 4,
                "verbose": True,
            },
        )

    def test_config_overrides_defaults(self) -> None:
        resolved = resolve_model_config(ModelConfig(decimals=2, confidence_level=0.8))
        self.assertEqual(resolved["decimals"], 2)
        self.assertEqual(resolved["confidence_level"], 0.8)
        self.assertEqual(resolved["verbose"], True)  # unset -> default

    def test_explicit_wins_over_config(self) -> None:
        resolved = resolve_model_config(ModelConfig(decimals=2), decimals=6)
        self.assertEqual(resolved["decimals"], 6)

    def test_signature_default_falls_through_to_config(self) -> None:
        # A `default(...)` marker (a model arg the caller did not pass) does not
        # override the config.
        resolved = resolve_model_config(ModelConfig(decimals=2), decimals=default(4))
        self.assertEqual(resolved["decimals"], 2)

    def test_signature_default_applies_without_config(self) -> None:
        resolved = resolve_model_config(None, do_backdating=default(False))
        self.assertIs(resolved["do_backdating"], False)


class ModelConfigIntegrationTest(TestCase):
    """`config=` on a model constructor applies the bundle, with explicit kwargs
    winning and unset args falling through to the model's own default."""

    def test_config_applies_to_model(self) -> None:
        cfg = ModelConfig(decimals=2, confidence_level=0.8, backdating_test_split=0.35)
        model = SDIDModel(config=cfg, inference=[Jackknife()])
        self.assertEqual(model.decimals, 2)
        self.assertEqual(model.confidence_level, 0.8)
        self.assertEqual(model.backdating_test_split, 0.35)
        self.assertEqual(len(model.inference or []), 1)  # model-specific arg

    def test_explicit_kwarg_wins_over_config(self) -> None:
        model = SDIDModel(config=ModelConfig(decimals=2), decimals=6)
        self.assertEqual(model.decimals, 6)

    def test_explicit_default_value_wins_over_config(self) -> None:
        model = SDIDModel(config=ModelConfig(decimals=2), decimals=4)
        self.assertEqual(model.decimals, 4)

    def test_unset_config_arg_uses_model_default(self) -> None:
        model = SDIDModel(config=ModelConfig(decimals=2))
        self.assertEqual(model.decimals, 2)
        self.assertEqual(model.confidence_level, 0.95)  # not set -> default

    def test_no_config_uses_model_defaults(self) -> None:
        model = SDIDModel()
        self.assertEqual(model.decimals, 4)
        self.assertEqual(model.confidence_level, 0.95)

    def test_same_config_reused_across_models(self) -> None:
        cfg = ModelConfig(confidence_level=0.9, decimals=2)
        sdid = SDIDModel(config=cfg)
        did = DIDModel(config=cfg)
        self.assertEqual(sdid.confidence_level, 0.9)
        self.assertEqual(sdid.decimals, 2)
        self.assertEqual(did.confidence_level, 0.9)
        self.assertEqual(did.decimals, 2)


class PlotConfigTest(TestCase):
    """`PlotConfig` is a PARTIAL bundle of the shared `plot()` args."""

    def test_as_kwargs_carries_only_set_args(self) -> None:
        kw = PlotConfig(treated_label="California", date_cadence="Year").as_kwargs()
        self.assertEqual(kw, {"treated_label": "California", "date_cadence": "Year"})
        self.assertNotIn("decimals", kw)  # a PlotConfig field, but unset here
        self.assertNotIn("rolling_window", kw)  # a per-plot extra, not common

    def test_decimals_is_a_plot_config_field(self) -> None:
        self.assertEqual(PlotConfig(decimals=3).as_kwargs(), {"decimals": 3})

    def test_unset_args_are_not_emitted(self) -> None:
        self.assertEqual(PlotConfig().as_kwargs(), {})


class ResolvePlotConfigTest(TestCase):
    """Precedence for the shared plot args:
    explicit kwarg > config > per-method default > canonical default."""

    def test_none_config_yields_canonical_defaults(self) -> None:
        resolved = resolve_plot_config(None)
        self.assertEqual(resolved["date_cadence"], "Day")
        self.assertEqual(resolved["width"], 1000)
        self.assertEqual(resolved["universal_font_size"], 13)
        self.assertIsNone(resolved["date_label"])
        self.assertEqual(resolved["decimals"], 2)  # plots default to 2 dp

    def test_config_decimals_overrides_canonical_default(self) -> None:
        self.assertEqual(resolve_plot_config(PlotConfig(decimals=4))["decimals"], 4)
        # explicit kwarg still wins over the config.
        self.assertEqual(
            resolve_plot_config(PlotConfig(decimals=4), decimals=1)["decimals"], 1
        )

    def test_config_overrides_canonical_defaults(self) -> None:
        resolved = resolve_plot_config(
            PlotConfig(treated_label="California", width=1200)
        )
        self.assertEqual(resolved["treated_label"], "California")
        self.assertEqual(resolved["width"], 1200)

    def test_explicit_wins_over_config(self) -> None:
        resolved = resolve_plot_config(PlotConfig(width=1200), width=800)
        self.assertEqual(resolved["width"], 800)

    def test_method_default_applies_when_unset(self) -> None:
        # Staggered's `date_label` default applies when neither an explicit kwarg
        # nor the config sets it.
        resolved = resolve_plot_config(
            None, date_label=default("Time Relative to Treatment")
        )
        self.assertEqual(resolved["date_label"], "Time Relative to Treatment")

    def test_config_overrides_method_default(self) -> None:
        resolved = resolve_plot_config(
            PlotConfig(date_label="X"),
            date_label=default("Time Relative to Treatment"),
        )
        self.assertEqual(resolved["date_label"], "X")

    def test_config_and_call_labels_merge_key_by_key(self) -> None:
        config = PlotConfig(labels={"donors": "Markets", "counterfactual": "Synthetic"})
        resolved = resolve_plot_config(config, labels={"counterfactual": "SC"})
        self.assertEqual(
            resolved["labels"], {"donors": "Markets", "counterfactual": "SC"}
        )
        self.assertEqual(
            resolve_plot_config(config, labels=default(None))["labels"],
            {"donors": "Markets", "counterfactual": "Synthetic"},
        )


class SignatureDefaultsTest(TestCase):
    """Signatures show the real defaults, and every model agrees with the
    canonical tables except where it deliberately differs."""

    _ABSENT: object = object()
    _MODEL_OVERRIDES: dict[tuple[type, str], object] = {
        (StaggeredSDIDModel, "do_backdating"): False,
        (StaggeredDIDModel, "do_backdating"): _ABSENT,
        (StaggeredDIDModel, "backdating_test_split"): _ABSENT,
    }

    def _check(
        self,
        method: str,
        classes: tuple[type, ...],
        table: dict[str, object],
        overrides: dict[tuple[type, str], object],
    ) -> None:
        for cls in classes:
            params = inspect.signature(getattr(cls, method)).parameters
            for name, canonical in table.items():
                with self.subTest(cls=cls.__name__, arg=name):
                    expected = overrides.get((cls, name), canonical)
                    if expected is self._ABSENT:
                        self.assertNotIn(name, params)
                        continue
                    # A plain default would print the same but beat `config=`.
                    self.assertIsInstance(params[name].default, _Default)
                    self.assertEqual(repr(params[name].default), repr(expected))

    def test_model_signatures_show_canonical_defaults(self) -> None:
        self._check(
            "__init__",
            (
                SCModel,
                ASCModel,
                RegularizedSCModel,
                SDIDModel,
                DIDModel,
                Mean2Model,
                StaggeredDIDModel,
                StaggeredSDIDModel,
            ),
            _MODEL_BASE_DEFAULTS,
            self._MODEL_OVERRIDES,
        )

    def test_plot_signatures_show_canonical_defaults(self) -> None:
        self._check(
            "plot",
            (SCModel, SDIDModel, DIDModel, StaggeredDIDModel, StaggeredSDIDModel),
            _PLOT_BASE_DEFAULTS,
            {},
        )

    def test_config_signatures_point_to_the_model_default(self) -> None:
        # An unset config field falls through to each model's own default.
        for cls in (ModelConfig, PlotConfig):
            for name, param in inspect.signature(cls).parameters.items():
                with self.subTest(cls=cls.__name__, arg=name):
                    self.assertEqual(repr(param.default), "<model default>")

    def test_a_marker_refuses_to_act_as_a_value(self) -> None:
        # A marker that escaped resolution must fail loudly, not read as truthy.
        with self.assertRaises(TypeError):
            marker: object = default(False)
            bool(marker)


def _make_sc_panel(
    n_donors: int, n_periods: int, treatment_period: int, seed: int = 0
) -> tuple[pd.DataFrame, pd.DataFrame]:
    """One treated unit (a pre-period blend of two donors) + *n_donors* donors."""
    rng = np.random.RandomState(seed)
    dates = [
        pd.Timestamp("2024-01-01") + pd.Timedelta(days=t) for t in range(n_periods)
    ]
    donor_rows, donor_series = [], {}
    for i in range(n_donors):
        unit_fe = rng.normal(0, 2)
        vals = [unit_fe + 0.5 * t + rng.normal(0, 0.05) for t in range(n_periods)]
        donor_series[i] = vals
        for t, d in enumerate(dates):
            donor_rows.append({"unit_id": f"D_{i}", "ds": d, "y": vals[t]})
    treated_rows = []
    for t, d in enumerate(dates):
        y = 0.6 * donor_series[0][t] + 0.4 * donor_series[1][t]
        if t >= treatment_period:
            y += 3.0
        treated_rows.append({"unit_id": "T_0", "ds": d, "y": y})
    return pd.DataFrame(treated_rows), pd.DataFrame(donor_rows)


def _make_multi_panel(
    n_units: int, n_periods: int, treatment_period: int, treated: bool, seed: int = 0
) -> pd.DataFrame:
    """Balanced multi-unit panel (unit FE + time trend; +1.0 post-treatment)."""
    rng = np.random.RandomState(seed)
    rows = []
    for i in range(n_units):
        unit_fe = rng.normal(0, 1)
        for t in range(n_periods):
            y = unit_fe + 0.5 * t + rng.normal(0, 0.1)
            if treated and t >= treatment_period:
                y += 1.0
            rows.append(
                {
                    "unit_id": f"{'T' if treated else 'C'}_{i}",
                    "ds": pd.Timestamp("2024-01-01") + pd.Timedelta(days=t),
                    "y": y,
                }
            )
    return pd.DataFrame(rows)


class ConstructAllModelsWithConfigTest(TestCase):
    """`config=` resolves on EVERY model constructor (the shared base resolution
    site), not just SDID/DID. Construction alone exercises each model's `config`
    forwarding: no fit needed."""

    _MODELS = (
        SCModel,
        ASCModel,
        RegularizedSCModel,
        Mean2Model,
        StaggeredDIDModel,
        SDIDModel,
        DIDModel,
    )

    def test_config_resolves_on_every_model(self) -> None:
        cfg = ModelConfig(decimals=2, confidence_level=0.9)
        for cls in self._MODELS:
            with self.subTest(model=cls.__name__):
                model = cls(config=cfg)
                self.assertEqual(model.decimals, 2)
                self.assertEqual(model.confidence_level, 0.9)

    def test_explicit_kwarg_beats_config_on_every_model(self) -> None:
        cfg = ModelConfig(decimals=2)
        for cls in self._MODELS:
            with self.subTest(model=cls.__name__):
                self.assertEqual(cls(config=cfg, decimals=6).decimals, 6)


class PlotWithConfigSmokeTest(TestCase):
    """`plot(config=PlotConfig(...))` resolves the shared plot args and drives the
    plot pipeline on a fitted model. The leaf plotting utils are mocked, so this
    exercises `plot()`'s arg-resolution body (and the per-call `decimals`
    override) without rendering. `show_figures=False, save_figures=False`: no
    I/O regardless."""

    def test_sc_plot_with_config_and_decimals_override(self) -> None:
        df_treated, df_donor = _make_sc_panel(
            n_donors=6, n_periods=20, treatment_period=10, seed=42
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
            print_weights=False,
            inference=[],
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        with patch.object(plots, "plot_observed_v_counterfactual") as mock_plot:
            # `decimals=2` is the per-call override; it must reach the renderer.
            model.plot(
                config=PlotConfig(width=900, treated_label="T"),
                show_figures=False,
                save_figures=False,
                decimals=2,
            )
        mock_plot.assert_called()
        self.assertEqual(mock_plot.call_args.kwargs["decimals"], 2)

    def test_sc_plot_decimals_defaults_to_two(self) -> None:
        df_treated, df_donor = _make_sc_panel(
            n_donors=6, n_periods=20, treatment_period=10, seed=1
        )
        model = SCModel(
            method="mspe",
            verbose=False,
            do_backdating=False,
            do_placebo_analysis=False,
            do_permutation_test=False,
            remove_outliers=False,
            print_weights=False,
            decimals=3,  # the model's table precision, deliberately != the plot default
            inference=[],
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        with patch.object(plots, "plot_observed_v_counterfactual") as mock_plot:
            model.plot(show_figures=False, save_figures=False)  # no decimals
        # Plots default to 2 dp regardless of the model's table precision (3 here).
        self.assertEqual(mock_plot.call_args.kwargs["decimals"], 2)

    def test_sdid_plot_with_config(self) -> None:
        df_treated = _make_multi_panel(
            n_units=2, n_periods=20, treatment_period=10, treated=True, seed=42
        )
        df_donor = _make_multi_panel(
            n_units=6, n_periods=20, treatment_period=10, treated=False, seed=7
        )
        model = SDIDModel(
            verbose=False, do_backdating=False, do_placebo_analysis=False, inference=[]
        )
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-11"),
        )
        with patch.object(plots, "plot_observed_v_counterfactual") as mock_plot:
            model.plot(
                config=PlotConfig(date_cadence="Day", width=900, decimals=5),
                show_figures=False,
                save_figures=False,
            )
        mock_plot.assert_called()
        # `decimals` from the PlotConfig reaches the SDID main-plot renderer.
        self.assertEqual(mock_plot.call_args.kwargs["decimals"], 5)

    def test_did_plot_with_config(self) -> None:
        df_treated = _make_multi_panel(
            n_units=3, n_periods=10, treatment_period=5, treated=True, seed=42
        )
        df_donor = _make_multi_panel(
            n_units=5, n_periods=10, treatment_period=5, treated=False, seed=7
        )
        model = DIDModel(verbose=False, do_backdating=False)
        model.fit(
            df_treated=df_treated,
            df_donor=df_donor,
            outcome_var="y",
            covariates=[],
            date_var="ds",
            unit_id_var="unit_id",
            # pyrefly: ignore [bad-argument-type]
            treatment_ds=pd.Timestamp("2024-01-06"),
        )
        with patch.object(plots, "plot_event_study_results") as mock_plot:
            model.plot(
                config=PlotConfig(width=900, treated_label="T", decimals=5),
                show_figures=False,
                save_figures=False,
            )
        mock_plot.assert_called()
        # `decimals` reaches the event-study renderer too (DID/Staggered honor
        # the shared PlotConfig precision, like SC/SDID).
        self.assertEqual(mock_plot.call_args.kwargs["decimals"], 5)
