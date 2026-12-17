# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import contextlib
import inspect
import io
import json
import unittest
import urllib.error
import urllib.parse
import warnings
from collections.abc import Callable
from dataclasses import replace
from datetime import datetime, timedelta, timezone
from typing import Any
from unittest import mock

# The public names come from the package root, as users import them, so every
# test also covers the package's lazy exports.
from .. import (
    Connection,
    GeoStudy,
    read_geo_study,
    reconcile_settings,
    stop_geo_study,
    StudyDeclarationAPIError,
    submission,
    submit_geo_study,
    SubmitArgs,
    update_geo_study,
)
from ..declaration import SavedSettings
from ..design import Intervention
from ..geo import COMSCORE_MARKET
from ..scmtools import SCMToolsWarning

_TOKEN = "EAAB-test-token-1234"
# Far enough ahead that `to_payload` keeps accepting the start.
_START = datetime(2099, 3, 1, 8, tzinfo=timezone.utc)
_END = _START + timedelta(days=28)
_STUDY: dict[str, Any] = {
    "name": "Spring go-dark",
    "cell_name": "holdout",
    "adaccounts": ["123"],
}
_URL = "https://graph.facebook.com/v26.0/987/ad_studies"


def _settings() -> SavedSettings:
    return SavedSettings.from_holdout(
        holdout_geos=["com-2001", "r-3847"],
        start_time=_START,
        end_time=_END,
        intervention=Intervention.GO_DARK,
    )


def _submit(settings: SavedSettings, **options: Any) -> SavedSettings:
    return submit_geo_study(
        settings, business_id="987", access_token=_TOKEN, **_STUDY, **options
    )


def _send(status: int, body: dict[str, Any]) -> mock.Mock:
    """Stands in for `submission._send`, answering every call with `body`."""
    return mock.Mock(return_value=(status, json.dumps(body).encode()))


def _reported(stdout: str) -> tuple[str, dict[str, Any]]:
    """The reported call, as its first line and its parameters."""
    line, _, rest = stdout.partition("\n")
    return line, json.JSONDecoder().raw_decode(rest)[0]


def _confirmed(stdout: str) -> str:
    """What follows the reported call: the text confirming its outcome."""
    rest = stdout.partition("\n")[2]
    return rest[json.JSONDecoder().raw_decode(rest)[1] :].strip()


class SubmitGeoStudyTest(unittest.TestCase):
    def test_verbose_false_reports_nothing(self) -> None:
        with (
            mock.patch.object(submission, "_send", _send(200, {"success": True})),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            _submit(_settings(), validate=True, verbose=False)
        with (
            mock.patch.object(submission, "_send", _send(200, {"id": "555"})),
            contextlib.redirect_stdout(stdout),
        ):
            _submit(_settings(), verbose=False)
        self.assertEqual(stdout.getvalue(), "")

    def test_validate_asks_meta_only_to_check(self) -> None:
        settings = _settings()
        send = _send(200, {"success": True})
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            result = _submit(settings, validate=True)
        self.assertIs(result, settings)
        payload = {
            **settings.to_declaration(**_STUDY).to_payload(),
            "execution_options": ["validate_only"],
        }
        self.assertEqual(
            _reported(stdout.getvalue()),
            (f"POST {_URL}", {**payload, "access_token": "<redacted>"}),
        )
        self.assertEqual(
            _confirmed(stdout.getvalue()),
            "VALIDATED: Meta checked the study and saved nothing.",
        )
        post = send.call_args.args[0]
        self.assertEqual((post.get_method(), post.full_url), ("POST", _URL))
        assert isinstance(post.data, bytes)
        sent = dict(urllib.parse.parse_qsl(post.data.decode()))
        self.assertEqual(sent["execution_options"], '["validate_only"]')

    def test_a_validation_without_success_raises(self) -> None:
        with (
            mock.patch.object(submission, "_send", _send(200, {"id": "555"})),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaisesRegex(
                StudyDeclarationAPIError, "^Validation failed: .*not success"
            ),
        ):
            _submit(_settings(), validate=True)

    def test_submits_and_attaches_the_study_id(self) -> None:
        settings = _settings()
        send = _send(200, {"id": "555"})
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            result = _submit(settings)
        self.assertEqual(result.study_id, "555")
        self.assertEqual(replace(result, study_id=None), settings)

        payload = settings.to_declaration(**_STUDY).to_payload()
        [(request, timeout)] = [call.args for call in send.call_args_list]
        self.assertEqual(
            (request.get_method(), request.full_url, timeout), ("POST", _URL, 30.0)
        )
        assert isinstance(request.data, bytes)
        sent = dict(urllib.parse.parse_qsl(request.data.decode()))
        form = {
            k: v if isinstance(v, str) else json.dumps(v) for k, v in payload.items()
        }
        self.assertEqual(sent, {**form, "access_token": _TOKEN})
        self.assertEqual(
            _reported(stdout.getvalue()),
            (f"POST {_URL}", {**payload, "access_token": "<redacted>"}),
        )
        submitted, setup, callout = _confirmed(stdout.getvalue()).splitlines()
        self.assertEqual(
            (submitted, setup),
            (
                "STUDY SUBMITTED: study 555, 2 holdout geos, 2099-03-01 08:00 to "
                "2099-03-29 08:00 UTC (end exclusive).",
                "Study setup: https://business.facebook.com/latest/ads-experiments/"
                "lift-test-setup/?study_id=555",
            ),
        )
        self.assertIn("reconcile_settings(settings, read_geo_study(", callout)
        for text in (stdout.getvalue(), result.to_json(), repr(result)):
            self.assertNotIn(_TOKEN, text)

    def test_an_error_body_raises_submission_error(self) -> None:
        error_body = {
            "error": {
                "message": "Invalid parameter",
                "type": "OAuthException",
                "code": 100,
                "error_subcode": 1885183,
                "fbtrace_id": "AbC123",
            }
        }
        with (
            mock.patch.object(submission, "_send", _send(400, error_body)),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
            self.assertRaises(StudyDeclarationAPIError) as caught,
        ):
            _submit(_settings())
        error = caught.exception
        self.assertEqual(
            (error.message, error.code, error.error_subcode, error.fbtrace_id),
            ("Invalid parameter", 100, 1885183, "AbC123"),
        )
        self.assertTrue(str(error).startswith("Submit failed: Invalid parameter"))
        self.assertEqual(_confirmed(stdout.getvalue()), "")
        self.assertNotIn(_TOKEN, str(error))

    def test_an_error_keeps_error_data(self) -> None:
        error_data = {"invalid_geos": ["com-9999"]}
        error_body = {
            "error": {"message": "Invalid geo", "code": 100, "error_data": error_data}
        }
        with (
            mock.patch.object(submission, "_send", _send(400, error_body)),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaisesRegex(
                StudyDeclarationAPIError, r"error_data: .*com-9999"
            ) as caught,
        ):
            _submit(_settings())
        self.assertEqual(caught.exception.error_data, error_data)

    def test_mixed_levels_warn_before_submitting(self) -> None:
        settings = _settings()
        with (
            mock.patch.object(submission, "_send", _send(200, {"success": True})),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertWarnsRegex(SCMToolsWarning, "allow_mixed_levels=True"),
        ):
            _submit(settings, validate=True)

    def test_zip_codes_are_accepted_by_default_and_levels_narrow_the_check(
        self,
    ) -> None:
        settings = replace(_settings(), holdout_geos=["z-1_94101", "z-1_94102"])
        with (
            mock.patch.object(submission, "_send", _send(200, {"success": True})),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            result = _submit(settings, validate=True)
            with self.assertRaisesRegex(ValueError, "malformed"):
                _submit(settings, validate=True, levels=(COMSCORE_MARKET,))
        self.assertIs(result, settings)
        exclusion = _reported(stdout.getvalue())[1]["cells"][0]["exclusion_geo"]
        self.assertEqual(exclusion, ["z-1_94101", "z-1_94102"])

    def test_none_values_are_left_out_of_the_form(self) -> None:
        send = _send(200, {"id": "555"})
        with mock.patch.object(submission, "_send", send):
            submission._post(_URL, {"name": "s", "description": None}, _TOKEN, 1.0)
        [(request, _)] = [call.args for call in send.call_args_list]
        assert isinstance(request.data, bytes)
        self.assertEqual(
            dict(urllib.parse.parse_qsl(request.data.decode())),
            {"name": "s", "access_token": _TOKEN},
        )

    def test_known_subcodes_end_with_a_plain_hint(self) -> None:
        for subcode, phrase in (
            (1840007, "declared with a cooldown start"),
            (1840009, "declared with an observation end"),
            (1840255, "does not accept some holdout codes"),
            (1840267, "per-ad limit"),
        ):
            error_body = {
                "error": {
                    "message": "Invalid parameter",
                    "code": 100,
                    "error_subcode": subcode,
                    "error_data": {"detail": "placeholder"},
                }
            }
            with (
                self.subTest(subcode),
                mock.patch.object(submission, "_send", _send(400, error_body)),
                contextlib.redirect_stdout(io.StringIO()),
                self.assertRaises(StudyDeclarationAPIError) as caught,
            ):
                _submit(_settings())
            error = caught.exception
            assert error.hint is not None
            self.assertIn(phrase, error.hint)
            self.assertEqual(str(error).splitlines()[-1], error.hint)
            self.assertEqual(
                (error.message, error.code, error.error_subcode, error.error_data),
                ("Invalid parameter", 100, subcode, {"detail": "placeholder"}),
            )

    def test_a_holdout_too_large_for_meta_says_so_in_plain_words(self) -> None:
        zips = ["z-1_94025", "z-1_10001", "z-1_60601"]
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", SCMToolsWarning)
            launch = SavedSettings.from_holdout(
                holdout_geos=zips,
                start_time=_START,
                end_time=_END,
                intervention=Intervention.LAUNCH,
            )
        rejected = {
            "message": "(#105) param cells[0][exclusion_geo] has too many elements.",
            "code": 105,
            "fbtrace_id": "Atrace",
        }
        too_large = "the holdout is too large for one study. It has "
        cases = {
            "launch submit": (
                launch,
                {},
                False,
                f"Submit failed: {too_large}3 ZIP codes, more than Meta lets one "
                "study hold out (5,000 as of December 2026). Under LAUNCH the holdout "
                "is every geo that won't "
                "see the ads, usually most of the panel. To fix it, hold out fewer "
                "ZIP codes, for example by running the study in a smaller region, "
                "or use Comscore markets or states. (code 105, fbtrace_id Atrace)",
            ),
            "launch validation with Meta's limit": (
                launch,
                {"limit": 5000},
                True,
                f"Validation failed: {too_large}3 ZIP codes; Meta allows at most "
                "5,000 per study. Under LAUNCH",
            ),
            "go-dark submit": (
                _settings(),
                {},
                False,
                f"Submit failed: {too_large}2 geos, more than Meta lets one study "
                "hold out (5,000 as of December 2026). To fix it, hold out fewer geos.",
            ),
        }
        for name, (settings, data, validate, start) in cases.items():
            body = {"error": {**rejected, **({"error_data": data} if data else {})}}
            with (
                self.subTest(name),
                mock.patch.object(submission, "_send", _send(400, body)),
                contextlib.redirect_stdout(io.StringIO()),
                self.assertRaises(StudyDeclarationAPIError) as caught,
            ):
                _submit(settings, validate=validate)
            error = caught.exception
            self.assertTrue(str(error).startswith(start), str(error))
            self.assertEqual((error.code, error.fbtrace_id), (105, "Atrace"))
            cause = error.__cause__
            assert isinstance(cause, StudyDeclarationAPIError)
            self.assertIn("has too many elements", cause.message)

    def test_other_rejections_of_too_many_values_keep_meta_s_text(self) -> None:
        body = {
            "error": {
                "message": "(#105) param adaccounts has too many elements.",
                "code": 105,
            }
        }
        with (
            mock.patch.object(submission, "_send", _send(400, body)),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaises(StudyDeclarationAPIError) as caught,
        ):
            _submit(_settings())
        self.assertEqual(
            str(caught.exception),
            "Submit failed: (#105) param adaccounts has too many elements. (code 105)",
        )

    def test_overlapping_holdouts_name_the_studies_and_meta_s_limit(self) -> None:
        error = StudyDeclarationAPIError(
            "Invalid parameter",
            code=100,
            error_subcode=1840267,
            error_data={
                "limit": 5000,
                "conflicting_study_ids": ["111", "222"],
                "hidden_conflicting_study_count": 1,
            },
        )
        self.assertEqual(
            error.hint,
            "Some of these ads are also in other studies (111, 222 and 1 you can't "
            "see) that overlap in time, and together their holdouts exceed Meta's "
            "limit of 5,000 geos per ad. Hold out fewer geos, or move this study's "
            "dates so the studies don't overlap.",
        )

    def test_an_unknown_subcode_gets_no_hint(self) -> None:
        error = StudyDeclarationAPIError(
            "Invalid parameter", code=100, error_subcode=1885183
        )
        self.assertIsNone(error.hint)
        self.assertEqual(
            str(error), "Invalid parameter (code 100, error_subcode 1885183)"
        )

    def test_a_network_error_warns_that_the_study_may_exist(self) -> None:
        cause = urllib.error.URLError("timed out")
        with (
            mock.patch.object(submission, "_send", mock.Mock(side_effect=cause)),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaisesRegex(
                StudyDeclarationAPIError,
                "'Spring go-dark' got no response .* may already have been created",
            ) as caught,
        ):
            _submit(_settings())
        self.assertIs(caught.exception.__cause__, cause)
        self.assertTrue(str(caught.exception).startswith("the call creating"))
        self.assertNotIn(_TOKEN, str(caught.exception))

    def test_refuses_settings_already_submitted(self) -> None:
        submitted = replace(_settings(), study_id="555")
        with (
            mock.patch.object(submission, "_send", mock.Mock()) as send,
            self.assertRaisesRegex(ValueError, "already submitted as study 555"),
        ):
            _submit(submitted)
        send.assert_not_called()


def _keyword_only(function: Callable[..., object]) -> dict[str, bool]:
    """Each keyword-only parameter of `function`, and whether it is required."""
    return {
        p.name: p.default is inspect.Parameter.empty
        for p in inspect.signature(function).parameters.values()
        if p.kind is inspect.Parameter.KEYWORD_ONLY
    }


class WorkerProcessTest(unittest.TestCase):
    """A spawned worker re-runs an unguarded script; it must not repeat a call."""

    def test_real_calls_refuse_and_a_validation_still_works(self) -> None:
        worker = mock.patch.object(
            submission.multiprocessing, "parent_process", return_value=mock.Mock()
        )
        with worker, mock.patch.object(submission, "_send") as send:
            with self.assertRaisesRegex(RuntimeError, "worker process"):
                _submit(_settings())
            with self.assertRaisesRegex(RuntimeError, "worker process"):
                update_geo_study(_submitted(), access_token=_TOKEN, end_time=_END)
            with self.assertRaisesRegex(RuntimeError, "worker process"):
                stop_geo_study(_submitted(), access_token=_TOKEN)
            send.assert_not_called()
            settings = _settings()
            send.return_value = (200, json.dumps({"success": True}).encode())
            self.assertIs(_submit(settings, validate=True, verbose=False), settings)
            send.assert_called_once()


class ArgumentTypesTest(unittest.TestCase):
    def test_types_match_the_signatures(self) -> None:
        read = _keyword_only(read_geo_study)
        submit = _keyword_only(submit_geo_study)
        connection = Connection.__required_keys__ | Connection.__optional_keys__
        submit_args = SubmitArgs.__required_keys__ | SubmitArgs.__optional_keys__
        self.assertEqual(connection, set(read))
        self.assertLessEqual(connection, set(_keyword_only(update_geo_study)))
        self.assertLessEqual(connection, set(_keyword_only(stop_geo_study)))
        self.assertEqual(submit_args, set(submit))
        self.assertEqual(
            Connection.__required_keys__, {k for k, r in read.items() if r}
        )
        self.assertEqual(
            SubmitArgs.__required_keys__, {k for k, r in submit.items() if r}
        )

    def test_unpack_into_a_validation(self) -> None:
        connection = Connection(access_token=_TOKEN)
        args = SubmitArgs(
            **connection,
            business_id="987",
            name="Spring go-dark",
            cell_name="holdout",
            adaccounts=["123"],
            validate=True,
            verbose=False,
        )
        settings = _settings()
        send = _send(200, {"success": True})
        with mock.patch.object(submission, "_send", send):
            self.assertIs(submit_geo_study(settings, **args), settings)
        send.assert_called_once()


_STUDY_URL = "https://graph.facebook.com/v26.0/555"
_LATER = _END + timedelta(days=14)


def _iso(value: datetime) -> str:
    return value.strftime("%Y-%m-%dT%H:%M:%S%z")


def _record(**fields: Any) -> dict[str, Any]:
    """The study as `GET /<STUDY_ID>` returns it."""
    return {
        "id": "555",
        "name": "Spring go-dark",
        "type": "GEO_LIFT",
        "start_time": _iso(_START),
        "end_time": _iso(_END),
        "updated_time": _iso(_START - timedelta(days=7)),
        **fields,
    }


def _cells(holdout: tuple[str, ...] = ("com-2001", "r-3847")) -> dict[str, Any]:
    """The cells as `GET /<STUDY_ID>/cells` returns them."""
    cell = {"id": "777", "name": "holdout", "exclusion_geo": list(holdout)}
    return {"data": [{**cell, "ad_entities_count": 1}]}


def _replies(*bodies: object) -> mock.Mock:
    """Stands in for `submission._send`, answering each call with the next body."""
    return mock.Mock(side_effect=[(200, json.dumps(b).encode()) for b in bodies])


def _submitted() -> SavedSettings:
    """Submitted settings whose design saved the exposed arm."""
    settings = SavedSettings.from_holdout(
        holdout_geos=["com-2001", "r-3847"],
        start_time=_START,
        end_time=_END,
        intervention=Intervention.GO_DARK,
        exposed_geos=["com-2002", "com-2003"],
    )
    return replace(settings, study_id="555")


def _study(**fields: Any) -> GeoStudy:
    with mock.patch.object(submission, "_send", _replies(_record(**fields), _cells())):
        return read_geo_study("555", access_token=_TOKEN)


class ReadGeoStudyTest(unittest.TestCase):
    def test_reads_the_study_and_its_cell_with_the_token_in_a_header(self) -> None:
        send = _replies(_record(), _cells())
        with mock.patch.object(submission, "_send", send):
            study = read_geo_study("555", access_token=_TOKEN)
        self.assertEqual(
            (study.holdout_geos, study.start_time, study.end_time, study.cell_id),
            (("com-2001", "r-3847"), _START, _END, "777"),
        )
        self.assertIsNone(study.canceled_time)
        urls = []
        for call in send.call_args_list:
            request = call.args[0]
            self.assertEqual(request.get_method(), "GET")
            self.assertEqual(request.get_header("Authorization"), f"Bearer {_TOKEN}")
            self.assertNotIn(_TOKEN, request.full_url)
            urls.append(request.full_url.partition("?")[0])
        self.assertEqual(urls, [_STUDY_URL, f"{_STUDY_URL}/cells"])

    def test_refuses_what_is_not_one_geo_lift_cell(self) -> None:
        two_cells = {"data": _cells()["data"] * 2}
        no_holdout = {"data": [{"id": "777", "name": "holdout"}]}
        empty = {"data": [{"id": "777", "name": "holdout", "exclusion_geo": []}]}
        no_id = {"data": [{"name": "holdout", "exclusion_geo": ["com-2001"]}]}
        cases: dict[str, tuple[type[Exception], dict[str, Any], dict[str, Any]]] = {
            "conversion lift": (ValueError, _record(type="LIFT"), _cells()),
            "two cells": (StudyDeclarationAPIError, _record(), two_cells),
            "no holdout": (StudyDeclarationAPIError, _record(), no_holdout),
            "empty holdout": (StudyDeclarationAPIError, _record(), empty),
            "no cell id": (StudyDeclarationAPIError, _record(), no_id),
        }
        for name, (error, record, cells) in cases.items():
            with (
                self.subTest(name),
                mock.patch.object(submission, "_send", _replies(record, cells)),
                self.assertRaises(error),
            ):
                read_geo_study("555", access_token=_TOKEN)

    def test_a_missing_study_hints_that_meta_hides_stopped_studies(self) -> None:
        missing = {
            "error": {
                "message": "Unsupported get request. Object with ID '555' does "
                "not exist, cannot be loaded due to missing permissions, or does "
                "not support this operation",
                "type": "GraphMethodException",
                "code": 100,
                "error_subcode": 33,
                "fbtrace_id": "AbC123",
            }
        }
        with (
            mock.patch.object(submission, "_send", _send(400, missing)),
            self.assertRaisesRegex(
                StudyDeclarationAPIError, "\nMeta hides a study that was stopped"
            ) as caught,
        ):
            read_geo_study("555", access_token=_TOKEN)
        error = caught.exception
        self.assertEqual(
            (error.code, error.error_subcode, error.fbtrace_id), (100, 33, "AbC123")
        )
        self.assertTrue(error.message.startswith("Unsupported get request"))
        expired = {"error": {"message": "Token expired", "code": 190}}
        with (
            mock.patch.object(submission, "_send", _send(400, expired)),
            self.assertRaises(StudyDeclarationAPIError) as caught,
        ):
            read_geo_study("555", access_token=_TOKEN)
        self.assertIsNone(caught.exception.hint)

    def test_state_follows_the_dates_and_cancellation(self) -> None:
        study = _study()
        day = timedelta(days=1)
        self.assertEqual(
            [study.state(t) for t in (_START - day, _START + day, _END + day)],
            ["scheduled", "running", "ended"],
        )
        canceled = _study(canceled_time=_iso(_START + day))
        self.assertEqual(canceled.state(_START - day), "canceled")
        with self.assertRaisesRegex(ValueError, "timezone-aware"):
            study.state(datetime(2099, 3, 1))


class GeoStudySummaryTest(unittest.TestCase):
    def test_a_scheduled_study(self) -> None:
        study = _study()
        self.assertEqual(
            study.summary(),
            "Study ID       555\n"
            "Name           Spring go-dark\n"
            "State          scheduled\n"
            "Start / end    2099-03-01 08:00 to 2099-03-29 08:00 UTC (end exclusive)\n"
            "Last updated   2099-02-22 08:00 UTC\n"
            "Cell           777 (holdout)\n"
            "Holdout geos   2: com-2001, r-3847\n"
            "Ad entities    1",
        )
        self.assertEqual(repr(study), study.summary())

    def test_a_canceled_study_without_a_cell_name_or_entity_count(self) -> None:
        canceled = _iso(_START + timedelta(days=3))
        study = replace(
            _study(canceled_time=canceled), cell_name=None, ad_entities_count=None
        )
        self.assertEqual(
            study.summary(now=_LATER).splitlines()[2:7],
            [
                "State          canceled",
                "Start / end    2099-03-01 08:00 to 2099-03-29 08:00 UTC (end exclusive)",
                "Canceled       2099-03-04 08:00 UTC",
                "Last updated   2099-02-22 08:00 UTC",
                "Cell           777",
            ],
        )
        self.assertNotIn("Ad entities", study.summary())


class ReconcileSettingsTest(unittest.TestCase):
    def test_matching_settings_come_back_unchanged_and_silent(self) -> None:
        settings = _submitted()
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            self.assertIs(reconcile_settings(settings, _study()), settings)

    def test_follows_meta_and_moves_the_exposed_arm(self) -> None:
        later = _study(end_time=_iso(_LATER))
        study = replace(later, holdout_geos=("com-2001", "com-2002"))
        with self.assertWarnsRegex(
            SCMToolsWarning, r"added \['com-2002'\], removed \['r-3847'\]; end_time"
        ) as caught:
            settings = reconcile_settings(_submitted(), study)
        self.assertNotIn("mid-study", str(caught.warning))
        self.assertEqual(settings.switched_geos, ())
        self.assertEqual(
            (settings.holdout_geos, settings.exposed_geos, settings.end_time),
            (("com-2001", "com-2002"), ("com-2003", "r-3847"), _LATER),
        )

    def test_a_holdout_changed_after_the_start_may_have_switched_mid_study(
        self,
    ) -> None:
        updated = _study(updated_time=_iso(_START + timedelta(days=3)))
        study = replace(updated, holdout_geos=("com-2001",))
        with self.assertWarnsRegex(SCMToolsWarning, "switched arms mid-study"):
            settings = reconcile_settings(_submitted(), study)
        self.assertEqual(settings.switched_geos, ("r-3847",))

    def test_a_canceled_study_ends_at_its_cancellation(self) -> None:
        canceled = _START + timedelta(days=5)
        study = _study(canceled_time=_iso(canceled))
        with self.assertWarnsRegex(SCMToolsWarning, "end_time"):
            settings = reconcile_settings(_submitted(), study)
        self.assertEqual(settings.end_time, canceled)

    def test_refuses_settings_for_another_study(self) -> None:
        with self.assertRaisesRegex(ValueError, "for study 999, not 555"):
            reconcile_settings(replace(_submitted(), study_id="999"), _study())


class UpdateGeoStudyTest(unittest.TestCase):
    def test_before_the_start_posts_the_cell_and_end_and_reads_back(self) -> None:
        holdout = ("com-2001", "com-2002")
        send = _replies(
            _record(),
            _cells(),
            {"success": True},
            _record(end_time=_iso(_LATER)),
            _cells(holdout),
        )
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
            self.assertWarnsRegex(SCMToolsWarning, "before the start; if a design"),
        ):
            settings = update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                holdout_geos=list(holdout),
                end_time=_LATER,
                now=_START - timedelta(days=10),
            )
        self.assertEqual(
            (settings.holdout_geos, settings.exposed_geos, settings.end_time),
            (holdout, ("com-2003", "r-3847"), _LATER),
        )
        self.assertEqual(settings.switched_geos, ())
        post = send.call_args_list[2].args[0]
        self.assertEqual((post.get_method(), post.full_url), ("POST", _STUDY_URL))
        assert isinstance(post.data, bytes)
        sent = dict(urllib.parse.parse_qsl(post.data.decode()))
        end = str(int(_LATER.timestamp()))
        cells = json.dumps([{"id": "777", "exclusion_geo": list(holdout)}])
        self.assertEqual(
            sent,
            {"cells": cells, "end_time": end, "access_token": _TOKEN},
        )
        self.assertEqual(_reported(stdout.getvalue())[0], f"POST {_STUDY_URL}")
        self.assertEqual(
            _confirmed(stdout.getvalue()),
            "STUDY UPDATED: study 555, 2 holdout geos, 2099-03-01 08:00 to "
            "2099-04-12 08:00 UTC (end exclusive).",
        )
        self.assertNotIn(_TOKEN, stdout.getvalue())

    def test_new_dates_go_without_the_optional_cooldown_or_observation_end(
        self,
    ) -> None:
        week = timedelta(days=7)
        start, end = _START + week, _END + week
        # A study declared with the optional times may still return them.
        stored = {
            "cooldown_start_time": _iso(_START),
            "observation_end_time": _iso(_END),
        }
        moved = _record(**stored, start_time=_iso(start), end_time=_iso(end))
        send = _replies(_record(**stored), _cells(), {"success": True}, moved, _cells())
        settings = _submitted()
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()),
            warnings.catch_warnings(),
        ):
            warnings.simplefilter("error")
            settings = update_geo_study(
                settings,
                access_token=_TOKEN,
                start_time=start,
                end_time=end,
                now=_START - week,
            )
        self.assertEqual((settings.start_time, settings.end_time), (start, end))
        post = send.call_args_list[2].args[0]
        assert isinstance(post.data, bytes)
        sent = dict(urllib.parse.parse_qsl(post.data.decode()))
        new_start, new_end = str(int(start.timestamp())), str(int(end.timestamp()))
        self.assertEqual(
            sent,
            {"start_time": new_start, "end_time": new_end, "access_token": _TOKEN},
        )

    def test_a_later_start_alone_shortens_the_study(self) -> None:
        with (
            mock.patch.object(
                submission, "_send", _replies(_record(), _cells(), {"success": True})
            ),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertWarnsRegex(
                SCMToolsWarning, "shorter than its planned .* less power"
            ),
        ):
            update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                start_time=_START + timedelta(days=7),
                validate=True,
                now=_START - timedelta(days=1),
            )

    def test_refuses_to_move_the_start_once_the_study_started(self) -> None:
        send = _replies(_record(), _cells())
        with (
            mock.patch.object(submission, "_send", send),
            self.assertRaisesRegex(ValueError, "is running, and Meta moves a start"),
        ):
            update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                start_time=_START + timedelta(days=7),
                now=_START + timedelta(days=1),
            )
        self.assertEqual(send.call_count, 2)

    def test_after_the_start_warns_that_geos_switch_arms(self) -> None:
        moved = _record(updated_time=_iso(_START + timedelta(days=3)))
        send = _replies(
            _record(), _cells(), {"success": True}, moved, _cells(("com-2001",))
        )
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
            self.assertWarnsRegex(SCMToolsWarning, "no longer matches") as caught,
        ):
            settings = update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                holdout_geos=["com-2001"],
                now=_START + timedelta(days=3),
            )
        self.assertIn("STUDY UPDATED: study 555, 1 holdout geo,", stdout.getvalue())
        self.assertIn("['r-3847'] leave the holdout", str(caught.warning))
        self.assertEqual(settings.exposed_geos, ("com-2002", "com-2003", "r-3847"))
        self.assertEqual(settings.switched_geos, ("r-3847",))

    def test_a_holdout_changed_after_the_end_leaves_its_geos_out(self) -> None:
        holdout = ("com-2001", "com-2002")
        moved = _record(updated_time=_iso(_END + timedelta(days=1)))
        send = _replies(_record(), _cells(), {"success": True}, moved, _cells(holdout))
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertWarnsRegex(SCMToolsWarning, "no longer matches") as caught,
        ):
            settings = update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                holdout_geos=list(holdout),
                now=_END + timedelta(days=1),
            )
        self.assertNotIn("design_geo_study", str(caught.warning))
        post = send.call_args_list[2].args[0]
        self.assertEqual((post.get_method(), post.full_url), ("POST", _STUDY_URL))
        self.assertEqual(settings.holdout_geos, holdout)
        self.assertCountEqual(settings.switched_geos, ("com-2002", "r-3847"))

    def test_validate_reads_then_asks_meta_only_to_check(self) -> None:
        send = _replies(_record(), _cells(), {"success": True})
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
            self.assertWarnsRegex(SCMToolsWarning, "less power than planned"),
        ):
            settings = update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                end_time=_END - timedelta(days=7),
                validate=True,
                now=_START - timedelta(days=1),
            )
        self.assertEqual(send.call_count, 3)
        post = send.call_args.args[0]
        self.assertEqual((post.get_method(), post.full_url), ("POST", _STUDY_URL))
        assert isinstance(post.data, bytes)
        sent = dict(urllib.parse.parse_qsl(post.data.decode()))
        self.assertEqual(sent["execution_options"], '["validate_only"]')
        self.assertEqual(settings, _submitted())
        self.assertEqual(_reported(stdout.getvalue())[0], f"POST {_STUDY_URL}")
        self.assertEqual(
            _confirmed(stdout.getvalue()),
            "VALIDATED: Meta checked the update and changed nothing.",
        )

    def test_a_rejected_read_update_or_validation_says_what_failed(self) -> None:
        rejected = (400, json.dumps({"error": {"message": "Invalid parameter"}}))
        ok = [(200, json.dumps(b)) for b in (_record(), _cells())]
        cases = {
            "read": ([rejected], False, "Update failed: Invalid parameter"),
            "update": ([*ok, rejected], False, "Update failed: Invalid parameter"),
            "validation": ([*ok, rejected], True, "Validation failed: Invalid"),
        }
        for name, (replies, validate, start) in cases.items():
            send = mock.Mock(side_effect=[(s, b.encode()) for s, b in replies])
            with (
                self.subTest(name),
                mock.patch.object(submission, "_send", send),
                contextlib.redirect_stdout(io.StringIO()) as stdout,
                self.assertRaises(StudyDeclarationAPIError) as caught,
            ):
                update_geo_study(
                    _submitted(),
                    access_token=_TOKEN,
                    end_time=_LATER,
                    validate=validate,
                    now=_START - timedelta(days=1),
                )
            self.assertTrue(str(caught.exception).startswith(start))
            self.assertEqual(caught.exception.message, "Invalid parameter")
            self.assertNotIn("STUDY UPDATED", stdout.getvalue())

    def test_a_new_holdout_too_large_for_meta_says_so_in_plain_words(self) -> None:
        rejected = {
            "error": {
                "message": "(#105) param cells[0][exclusion_geo] has too many elements.",
                "code": 105,
            }
        }
        send = mock.Mock(
            side_effect=[
                *((200, json.dumps(b).encode()) for b in (_record(), _cells())),
                (400, json.dumps(rejected).encode()),
            ]
        )
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()),
            warnings.catch_warnings(),
        ):
            warnings.simplefilter("ignore", SCMToolsWarning)
            with self.assertRaises(StudyDeclarationAPIError) as caught:
                update_geo_study(
                    _submitted(),
                    access_token=_TOKEN,
                    holdout_geos=["com-2001", "com-2004", "com-2005"],
                    now=_START - timedelta(days=1),
                )
        self.assertTrue(
            str(caught.exception).startswith(
                "Update failed: the holdout is too large for one study. It has 3 "
                "geos, more than Meta lets one study hold out (5,000 as of December "
                "2026)."
            ),
            str(caught.exception),
        )

    def test_refuses_to_move_the_end_of_an_ended_or_canceled_study(self) -> None:
        canceled = _record(canceled_time=_iso(_START + timedelta(days=3)))
        cases = {
            "ended": (_record(), _END + timedelta(days=1), "ended on 2099-03-29"),
            "canceled": (
                canceled,
                _START + timedelta(days=5),
                "was canceled on 2099-03-04",
            ),
        }
        for name, (record, now, message) in cases.items():
            send = _replies(record, _cells())
            with (
                self.subTest(name),
                mock.patch.object(submission, "_send", send),
                warnings.catch_warnings(),
            ):
                warnings.simplefilter("ignore", SCMToolsWarning)
                with self.assertRaisesRegex(ValueError, f"{message}.*new study"):
                    update_geo_study(
                        _submitted(), access_token=_TOKEN, end_time=_LATER, now=now
                    )
            self.assertEqual(send.call_count, 2)

    def test_a_failed_read_back_says_the_update_was_applied(self) -> None:
        replies = [
            (200, json.dumps(b).encode())
            for b in (_record(), _cells(), {"success": True})
        ]
        failed = (500, json.dumps({"error": {"message": "Service down"}}).encode())
        send = mock.Mock(side_effect=[*replies, failed])
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaisesRegex(
                StudyDeclarationAPIError,
                r"was applied, but reading it back failed \(Service down\).*"
                r"reconcile_settings",
            ) as caught,
        ):
            update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                end_time=_LATER,
                now=_START - timedelta(days=1),
            )
        self.assertIsInstance(caught.exception.__cause__, StudyDeclarationAPIError)
        self.assertTrue(str(caught.exception).startswith("the update to study 555"))

    def test_refuses_what_cannot_change(self) -> None:
        early = _START - timedelta(days=1)
        cases: dict[str, tuple[SavedSettings, dict[str, Any], str]] = {
            "no study ID": (_settings(), {"end_time": _LATER}, "no study ID"),
            "no change asked": (_submitted(), {}, "pass `holdout_geos`"),
            "same holdout": (
                _submitted(),
                {"holdout_geos": ["r-3847", "com-2001"]},
                "already has",
            ),
            "malformed code": (_submitted(), {"holdout_geos": ["2001"]}, "malformed"),
            "same start": (_submitted(), {"start_time": _START}, "already has"),
            "start at the end": (
                _submitted(),
                {"start_time": _END},
                "must be after `start_time`",
            ),
            "start in the past": (
                _submitted(),
                {"start_time": early - timedelta(days=1)},
                "`start_time` .* must be in the future",
            ),
        }
        for name, (settings, options, message) in cases.items():
            send = _replies(_record(), _cells())
            kwargs: dict[str, Any] = {"now": early, **options}
            with (
                self.subTest(name),
                mock.patch.object(submission, "_send", send),
                self.assertRaisesRegex(ValueError, message),
            ):
                update_geo_study(settings, access_token=_TOKEN, **kwargs)
        with (
            mock.patch.object(submission, "_send", _replies(_record(), _cells())),
            self.assertRaisesRegex(TypeError, "must be a list of strings"),
        ):
            update_geo_study(
                _submitted(), access_token=_TOKEN, holdout_geos="com-2001", now=early
            )

    def test_no_response_may_have_applied_the_change(self) -> None:
        replies = [(200, json.dumps(b).encode()) for b in (_record(), _cells())]
        send = mock.Mock(side_effect=[*replies, urllib.error.URLError("timed out")])
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaisesRegex(
                StudyDeclarationAPIError, "^the call updating .* may already have been"
            ),
        ):
            update_geo_study(
                _submitted(),
                access_token=_TOKEN,
                end_time=_LATER,
                now=_START - timedelta(days=1),
            )


class StopGeoStudyTest(unittest.TestCase):
    _MIDWAY = _START + timedelta(days=10)

    def test_reports_the_call_with_the_token_redacted(self) -> None:
        with (
            mock.patch.object(submission, "_send", _send(200, {"success": True})),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            stop_geo_study(_submitted(), access_token=_TOKEN, now=self._MIDWAY)
        self.assertEqual(
            _reported(stdout.getvalue()),
            (f"DELETE {_STUDY_URL}", {"access_token": "<redacted>"}),
        )
        self.assertNotIn(_TOKEN, stdout.getvalue())

    def test_stops_with_delete_and_returns_settings_ending_at_the_stop(
        self,
    ) -> None:
        send = _send(200, {"success": True})
        with (
            mock.patch.object(submission, "_send", send),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            result = stop_geo_study(
                _submitted(),
                access_token=_TOKEN,
                now=self._MIDWAY.replace(microsecond=250),
            )
        self.assertEqual(
            result,
            replace(_submitted(), end_time=self._MIDWAY, canceled_time=self._MIDWAY),
        )
        self.assertEqual(
            _confirmed(stdout.getvalue()).splitlines()[0],
            "STUDY STOPPED: study 555, 2 holdout geos, 2099-03-01 08:00 to "
            "2099-03-11 08:00 UTC (end exclusive).",
        )
        [(request, timeout)] = [call.args for call in send.call_args_list]
        self.assertEqual(
            (request.get_method(), request.full_url, timeout),
            ("DELETE", _STUDY_URL, 30.0),
        )
        self.assertEqual(request.get_header("Authorization"), f"Bearer {_TOKEN}")
        self.assertIsNone(request.data)

    def test_a_stop_before_the_start_or_after_the_end_keeps_the_end(self) -> None:
        cases = {
            "before the start": (_START - timedelta(days=1), "BEFORE IT STARTED"),
            "after the end": (_END + timedelta(days=1), "had already ended"),
        }
        settings = _submitted()
        for name, (now, phrase) in cases.items():
            with self.subTest(name):
                with (
                    mock.patch.object(
                        submission, "_send", _send(200, {"success": True})
                    ),
                    contextlib.redirect_stdout(io.StringIO()) as stdout,
                    warnings.catch_warnings(),
                ):
                    warnings.simplefilter("error")
                    result = stop_geo_study(settings, access_token=_TOKEN, now=now)
                self.assertEqual(result, replace(settings, canceled_time=now))
                self.assertIn(phrase, _confirmed(stdout.getvalue()))

    def test_verbose_false_reports_nothing(self) -> None:
        with (
            mock.patch.object(submission, "_send", _send(200, {"success": True})),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
        ):
            stop_geo_study(
                _submitted(), access_token=_TOKEN, now=self._MIDWAY, verbose=False
            )
        self.assertEqual(stdout.getvalue(), "")

    def test_a_rejected_stop_says_it_failed(self) -> None:
        rejected = {"error": {"message": "Invalid parameter", "code": 100}}
        for name, reply, start in (
            ("error", _send(400, rejected), "Stop failed: Invalid parameter"),
            ("not success", _send(200, {"success": False}), "Stop failed: stopping"),
        ):
            with (
                self.subTest(name),
                mock.patch.object(submission, "_send", reply),
                contextlib.redirect_stdout(io.StringIO()) as stdout,
                self.assertRaises(StudyDeclarationAPIError) as caught,
            ):
                stop_geo_study(_submitted(), access_token=_TOKEN, now=self._MIDWAY)
            self.assertTrue(str(caught.exception).startswith(start))
            self.assertNotIn("STUDY STOPPED", stdout.getvalue())

    def test_no_response_may_have_stopped_the_study(self) -> None:
        cause = urllib.error.URLError("timed out")
        with (
            mock.patch.object(submission, "_send", mock.Mock(side_effect=cause)),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaisesRegex(
                StudyDeclarationAPIError,
                "may already have happened, and apps outside Meta cannot read",
            ) as caught,
        ):
            stop_geo_study(_submitted(), access_token=_TOKEN, now=self._MIDWAY)
        self.assertIs(caught.exception.__cause__, cause)
        self.assertTrue(str(caught.exception).startswith("the call stopping"))

    def test_needs_a_study_id(self) -> None:
        with (
            mock.patch.object(submission, "_send") as send,
            self.assertRaisesRegex(ValueError, "no study ID"),
        ):
            stop_geo_study(_settings(), access_token=_TOKEN)
        send.assert_not_called()
