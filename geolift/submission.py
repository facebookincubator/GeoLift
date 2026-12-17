# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Submitting, reading and updating a GEO_LIFT study through the Study
Declaration API.

`submit_geo_study` declares the study built from saved settings with
`POST /<BUSINESS_ID>/ad_studies` and returns the settings with the study ID
attached. `read_geo_study` reads Meta's record of a study, `reconcile_settings`
brings saved settings in line with it, `update_geo_study` changes a
study's holdout geos, start or end, and `stop_geo_study` stops it early with
`DELETE /<STUDY_ID>`. They use only the standard library, and report each
write on stdout with the access token redacted; a submit, update or stop then
confirms the outcome. `Connection` and `SubmitArgs`
type their keyword arguments, to unpack with `**`. A real submit, update or
stop refuses to run in a worker process, which re-runs a script that lacks
`if __name__ == "__main__":`.

Meta's rules for a study (which ad entities, geo levels, code counts and
dates it accepts) change on Meta's schedule, so they are left to the API:
locally GeoLift checks only what the API cannot know or would misread, and
`StudyDeclarationAPIError` explains the API's GeoLift errors in plain words.

What the API does, as this code relies on it:

- A study may cover ad accounts, campaigns or ad sets.
- US ZIP code holdouts (`z-1_` codes) are accepted while Meta has them
  enabled and the ZIP is recognized; the API's error lists any code it
  refuses.
- The create call publishes the study; there is no separate publish call.
- A create or update with `execution_options=["validate_only"]` runs every
  check a real one would and saves nothing, returning `{"success": true}`.
  `validate=True` sends one; a stop (`DELETE`) has no such option.
- `exclusion_geo` edits after the start are allowed; `update_geo_study`
  warns, since the changed geos switch arms mid-study.
- A stop turns the study off and records the request time as its
  `canceled_time`. Apps outside Meta cannot read a study that was stopped or
  turned off: it reads as missing, so `stop_geo_study` does not read it back
  and records the stop in the settings, so the analysis does not read it
  either.
- A study's start can change only before it starts.
- `cooldown_start_time` and `observation_end_time` are optional, and GeoLift
  never sends them. A study declared with them keeps them, and Meta then
  refuses a start before the stored cooldown or an end after the stored
  observation end; the error's hint says so.

Open question: which cell fields are readable beyond `id`, `name`,
`exclusion_geo` and `ad_entities_count`; the ad entities themselves are not
read.
"""

import contextlib
import json
import logging
import multiprocessing
import re
import sys
import threading
import urllib.error
import urllib.parse
import urllib.request
import warnings
from collections.abc import Generator, Mapping, Sequence
from dataclasses import dataclass, replace
from datetime import datetime, timezone
from typing import Any, Literal, Required, TypedDict

from .declaration import (
    _check_text,
    _check_window,
    _holdout,
    _SUMMARY_LABEL_WIDTH,
    _unix,
    _utc,
    SavedSettings,
    STUDY_TYPE,
)
from .design import _aligned, _boundary, _geo_list, Intervention
from .geo import (
    _HOLDOUT_LIMIT_DEC_2026,
    _warn_mixed_for_analysis,
    check_holdout_codes,
    GeoLevel,
    KNOWN_GEO_LEVELS,
    US_ZIP_CODE,
)
from .scmtools import SCMToolsWarning

DEFAULT_API_VERSION = "v26.0"


class Connection(TypedDict, total=False):
    """The token and API settings that `submit_geo_study`, `read_geo_study`,
    `update_geo_study` and `stop_geo_study` all take, unpacked into them with
    `**`. The defaults stay on the functions."""

    access_token: Required[str]
    api_version: str
    timeout: float


class SubmitArgs(Connection, total=False):
    """Every keyword argument of `submit_geo_study`, unpacked into it with `**`.
    The defaults stay on the function."""

    business_id: Required[str]
    name: Required[str]
    cell_name: Required[str]
    adaccounts: Sequence[str]
    campaigns: Sequence[str]
    adsets: Sequence[str]
    description: str | None
    levels: Sequence[GeoLevel]
    validate: bool
    verbose: bool


_GRAPH_URL = "https://graph.facebook.com"
_SETUP_URL = "https://business.facebook.com/latest/ads-experiments/lift-test-setup/"
_VALIDATE_ONLY: dict[str, list[str]] = {"execution_options": ["validate_only"]}
_REDACTED = "<redacted>"
_STUDY_FIELDS = (
    "id,name,description,type,start_time,end_time,canceled_time,updated_time"
)
_CELL_FIELDS = "id,name,exclusion_geo,ad_entities_count"
# The package's report channel, as SCMTools has its own.
REPORT_LOGGER_NAME = f"{__package__}.report"

_report_lock = threading.Lock()


class _StdoutHandler(logging.StreamHandler):
    """Writes to the `sys.stdout` current at emit time, so `redirect_stdout` and
    notebook capture see the report."""

    # Checked by attribute rather than `isinstance`, so a reloaded module adds
    # no second handler.
    is_geolift_report: bool = True

    def emit(self, record: logging.LogRecord) -> None:
        self.stream = sys.stdout
        super().emit(record)


def _report_logger() -> logging.Logger:
    """The `REPORT_LOGGER_NAME` logger, given its stdout handler on first use.

    It does not propagate, so a caller who also configures the root logger does
    not see each line twice. A level the caller set before first use is kept."""
    logger = logging.getLogger(REPORT_LOGGER_NAME)
    with _report_lock:
        if not any(getattr(h, "is_geolift_report", False) for h in logger.handlers):
            handler = _StdoutHandler()
            handler.setFormatter(logging.Formatter("%(message)s"))
            logger.addHandler(handler)
            logger.propagate = False
            if logger.level == logging.NOTSET:
                logger.setLevel(logging.INFO)
    return logger


# Plain-language help for the API's GeoLift error subcodes.
_SUBCODE_HINTS: dict[int, str] = {
    1840001: (
        "Some of these ads are already in another study over these dates; "
        "leave them out or move the dates."
    ),
    1840007: (
        "This study was declared with a cooldown start, and Meta refuses a start "
        "before it; keep the start at or after it, or declare a new study."
    ),
    1840009: (
        "This study was declared with an observation end, and Meta refuses an end "
        "after it; keep the end at or before it, or declare a new study."
    ),
    1840010: "The start is not before the end; move the end later.",
    1840012: "A time is in the past; move it into the future.",
    1840014: "The cell has no ad account, campaign or ad set; add at least one.",
    1840118: "The study runs longer than Meta allows; shorten it.",
    1840251: "The cell has no holdout geos (`exclusion_geo`); add at least one.",
    1840252: (
        "A GeoLift cell takes no treatment or control percentages, since the "
        "holdout geos define the split; remove them."
    ),
    1840253: "A GeoLift study has exactly one cell; declare one.",
    1840254: (
        "Meta accepts only ad accounts for this study for now; declare it on ad "
        "accounts rather than campaigns or ad sets."
    ),
    1840255: (
        "Meta does not accept some holdout codes, listed in `error_data`: the "
        "geo is not recognized or its level is not enabled; remove or replace "
        "them."
    ),
    1840257: (
        "Some ads are in a special ad category, such as housing, employment or "
        "credit, which a GeoLift study cannot cover; leave them out."
    ),
    1840267: (
        "These ads are in overlapping studies, named in `error_data`, whose "
        "holdouts together exceed Meta's per-ad limit on geo codes; shrink the "
        "holdout or move the dates."
    ),
}
# Graph API code for a list parameter, such as a cell's `exclusion_geo`, with
# more elements than Meta allows; its message names neither the limit nor why.
_PARAM_TOO_MANY = 105


def _subcode_hint(subcode: int, error_data: object) -> str | None:
    """The hint for `subcode`, naming the overlapping studies and Meta's per-ad
    limit for a combined holdout that is too large when `error_data` has them."""
    if subcode != 1840267 or not isinstance(error_data, Mapping):
        return _SUBCODE_HINTS.get(subcode)
    studies = [str(study) for study in error_data.get("conflicting_study_ids") or ()]
    parts = [", ".join(studies)] if studies else []
    hidden = error_data.get("hidden_conflicting_study_count")
    if isinstance(hidden, int) and hidden:
        parts.append(f"{hidden} you can't see")
    named = f" ({' and '.join(parts)})" if parts else ""
    limit = error_data.get("limit")
    cap = (
        f"Meta's limit of {limit:,} geos per ad"
        if isinstance(limit, int)
        else f"Meta's per-ad limit on geos ({_HOLDOUT_LIMIT_DEC_2026:,} as of December 2026)"
    )
    return (
        f"Some of these ads are also in other studies{named} that overlap in time, "
        f"and together their holdouts exceed {cap}. Hold out fewer geos, or move "
        "this study's dates so the studies don't overlap."
    )


@contextlib.contextmanager
def _holdout_size_explained(
    holdout: Sequence[str], intervention: Intervention
) -> Generator[None, None, None]:
    """Rewords Meta's rejection of a holdout with too many geos, whose own text
    names neither the limit nor the cause; the error's attributes are kept."""
    try:
        yield
    except StudyDeclarationAPIError as exc:
        if exc.code != _PARAM_TOO_MANY or "exclusion_geo" not in exc.message:
            raise
        zips = all(US_ZIP_CODE.matches(code) for code in holdout)
        noun = "ZIP codes" if zips else "geos"
        data = exc.error_data
        limit = data.get("limit") if isinstance(data, Mapping) else None
        size = (
            f"It has {len(holdout):,} {noun}; Meta allows at most {limit:,} per study."
            if isinstance(limit, int)
            else f"It has {len(holdout):,} {noun}, more than Meta lets one study hold "
            f"out ({_HOLDOUT_LIMIT_DEC_2026:,} as of December 2026)."
        )
        launch = (
            " Under LAUNCH the holdout is every geo that won't see the ads, usually "
            "most of the panel."
            if intervention is Intervention.LAUNCH
            else ""
        )
        fix = (
            "hold out fewer ZIP codes, for example by running the study in a smaller "
            "region, or use Comscore markets or states"
            if zips
            else "hold out fewer geos"
        )
        raise StudyDeclarationAPIError(
            f"the holdout is too large for one study. {size}{launch} To fix it, {fix}.",
            code=exc.code,
            error_subcode=exc.error_subcode,
            fbtrace_id=exc.fbtrace_id,
            error_data=exc.error_data,
        ) from exc


_HIDDEN_STUDY_HINT = (
    "Meta hides a study that was stopped or turned off from apps outside Meta, "
    "so it reads as missing; otherwise check the study ID and that the token "
    "can read the study."
)


class StudyDeclarationAPIError(RuntimeError):
    """A Study Declaration API call failed or returned an unexpected body.

    Attributes:
        message: The Graph API error message, or what was wrong.
        code: The Graph API error code, when given.
        error_subcode: The Graph API error subcode, when given.
        fbtrace_id: The call's trace ID for Meta support, when given.
        error_data: The Graph API `error_data`, as sent, when given; for
            example the rejected geo codes or the ads already in another
            study. The message shows its first 500 characters.
        hint: What went wrong and what to do, in plain words, for a known
            GeoLift error subcode or a study that reads as missing; None
            otherwise. The message ends with it, on its own line.
    """

    def __init__(
        self,
        message: str,
        *,
        code: int | None = None,
        error_subcode: int | None = None,
        fbtrace_id: str | None = None,
        error_data: object = None,
        hint: str | None = None,
    ) -> None:
        details = [
            f"{name} {value}"
            for name, value in (
                ("code", code),
                ("error_subcode", error_subcode),
                ("fbtrace_id", fbtrace_id),
            )
            if value is not None
        ]
        text = f"{message} ({', '.join(details)})" if details else message
        if error_data is not None:
            data = (
                error_data
                if isinstance(error_data, str)
                else json.dumps(error_data, default=str)
            )
            text += f"; error_data: {data[:500]}"
        if hint is None and error_subcode is not None:
            hint = _subcode_hint(error_subcode, error_data)
        if hint is not None:
            text += f"\n{hint}"
        super().__init__(text)
        self.message = message
        self.code = code
        self.error_subcode = error_subcode
        self.fbtrace_id = fbtrace_id
        self.error_data = error_data
        self.hint = hint


def _send(request: urllib.request.Request, timeout: float) -> tuple[int, bytes]:
    """The one network call: the HTTP status and body of `request`."""
    try:
        with urllib.request.urlopen(request, timeout=timeout) as response:
            return response.status, response.read()
    except urllib.error.HTTPError as exc:
        return exc.code, exc.read()


def _error(status: int, body: bytes) -> StudyDeclarationAPIError:
    try:
        error = json.loads(body)["error"]
    except (ValueError, KeyError, TypeError):
        error = None
    if not isinstance(error, Mapping):
        return StudyDeclarationAPIError(
            f"HTTP {status}: {body[:500].decode(errors='replace')}"
        )
    return StudyDeclarationAPIError(
        str(error.get("message", f"HTTP {status}")),
        code=error.get("code"),
        error_subcode=error.get("error_subcode"),
        fbtrace_id=error.get("fbtrace_id"),
        error_data=error.get("error_data"),
    )


def _request(
    method: Literal["GET", "POST", "DELETE"],
    url: str,
    params: Mapping[str, Any],
    access_token: str,
    timeout: float,
) -> dict[str, Any]:
    """Sends one call and returns its JSON object.

    `params` go form-encoded, each non-string value as JSON and None values
    left out: in the body with the token for a POST, in the query for a GET or
    DELETE, whose token goes in the `Authorization` header so no URL holds
    it."""
    form = {
        k: v if isinstance(v, str) else json.dumps(v)
        for k, v in params.items()
        if v is not None
    }
    if method == "POST":
        data = urllib.parse.urlencode({**form, "access_token": access_token}).encode()
        request = urllib.request.Request(url, data=data, method="POST")
    else:
        query = urllib.parse.urlencode(form)
        request = urllib.request.Request(
            f"{url}?{query}" if query else url,
            headers={"Authorization": f"Bearer {access_token}"},
            method=method,
        )
    status, body = _send(request, timeout)
    if status >= 400:
        raise _error(status, body)
    try:
        result = json.loads(body)
    except ValueError:
        result = None
    if not isinstance(result, dict):
        raise StudyDeclarationAPIError(
            f"HTTP {status}: the response is not a JSON object: {body[:500]!r}."
        )
    return result


def _post(
    url: str, params: Mapping[str, Any], access_token: str, timeout: float
) -> str:
    """POSTs `params` and returns the created study's ID."""
    response = _request("POST", url, params, access_token, timeout)
    study_id = response.get("id")
    if isinstance(study_id, bool) or not isinstance(study_id, (str, int)):
        raise StudyDeclarationAPIError(
            f"the response holds no study `id`: {json.dumps(response)[:500]}."
        )
    return str(study_id)


def _post_validation(
    url: str, params: Mapping[str, Any], access_token: str, timeout: float
) -> None:
    """POSTs `params`, which ask Meta only to validate, and checks that it
    reported success."""
    try:
        response = _request("POST", url, params, access_token, timeout)
    except OSError as exc:  # URLError, timeouts and dropped connections.
        raise StudyDeclarationAPIError(
            f"the validation of {url} got no response ({exc}); a validation saves "
            "nothing, so retry it."
        ) from exc
    if response.get("success") is not True:
        raise StudyDeclarationAPIError(
            f"the validation of {url} returned {json.dumps(response)[:500]}, not "
            "success."
        )


def _check_api_version(api_version: str) -> None:
    if not re.fullmatch(r"v[0-9]+\.[0-9]+", api_version):
        raise ValueError(f"`api_version` must look like 'v26.0'; got {api_version!r}.")


def _report(method: str, url: str, params: Mapping[str, Any]) -> None:
    shown = {**params, "access_token": _REDACTED}
    _report_logger().info(
        "%s %s\n%s", method, url, json.dumps(shown, indent=2, sort_keys=True)
    )


def _confirm(verbose: bool, message: str, *args: object) -> None:
    """Reports a write's outcome after its call, unless `verbose` is False."""
    if verbose:
        _report_logger().info(message, *args)


def _status(settings: SavedSettings) -> str:
    """The study's ID, holdout size and dates, for the line confirming a write."""
    count = len(settings.holdout_geos)
    return (
        f"study {settings.study_id}, {count} holdout geo{'' if count == 1 else 's'}, "
        f"{_utc(settings.start_time)} to {_utc(settings.end_time)} UTC (end exclusive)"
    )


@contextlib.contextmanager
def _labeled_failure(action: str) -> Generator[None, None, None]:
    """Starts the text of a `StudyDeclarationAPIError` raised in the block with
    "<action> failed: ". A call that got no response keeps its own text, which
    says what it may have done; the error's attributes are unchanged."""
    try:
        yield
    except StudyDeclarationAPIError as exc:
        if not isinstance(exc.__cause__, OSError):
            exc.args = (f"{action} failed: {exc}",)
        raise


def _check_main_process(function: str, validate: bool = False) -> None:
    """SCMTools' spawned workers re-import the main script, so an unguarded
    script would repeat a real call once per worker. A validation writes
    nothing, so it may run there."""
    if not validate and multiprocessing.parent_process() is not None:
        raise RuntimeError(
            f"`{function}` is running in a worker process, which re-ran this "
            "script; nothing was sent. Put script code under `if __name__ == "
            '"__main__":`, since the worker processes re-import the script.'
        )


@_boundary
def submit_geo_study(
    settings: SavedSettings,
    *,
    business_id: str,
    access_token: str,
    name: str,
    cell_name: str,
    adaccounts: Sequence[str] = (),
    campaigns: Sequence[str] = (),
    adsets: Sequence[str] = (),
    description: str | None = None,
    api_version: str = DEFAULT_API_VERSION,
    levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS,
    validate: bool = False,
    verbose: bool = True,
    timeout: float = 30.0,
) -> SavedSettings:
    """Declares the study on Meta and returns the settings with its ID.

    Builds the declaration with `settings.to_declaration` and checks it with
    `StudyDeclaration.to_payload`. Reports the call, its URL and parameters on
    stdout with the access token redacted, then sends it with each parameter
    as a form field and `cells` as JSON. Once Meta accepts it, it reports
    "STUDY SUBMITTED" with the study's ID, holdout size and dates and the link
    to its setup page ("VALIDATED" on a validation). The report goes through
    the `REPORT_LOGGER_NAME` logger at INFO, so a caller can also silence or
    capture it there. The token is never reported, stored or returned. The
    module docstring lists the API behavior this relies on.

    Args:
        settings: The saved settings, not yet submitted.
        business_id: The business that owns the study.
        access_token: A token with access to the business and its ad
            entities.
        name: Study name.
        cell_name: Cell name.
        adaccounts: Ad account IDs.
        campaigns: Campaign IDs.
        adsets: Ad set IDs.
        description: Study description.
        api_version: Graph API version, such as "v26.0".
        levels: Geo levels whose code syntax is checked; every holdout code
            must be well-formed for one of them. Defaults to Comscore markets,
            US states and US ZIP codes; Meta decides which levels it accepts.
        validate: Send the call with `execution_options=["validate_only"]`,
            so Meta runs every check it would and saves nothing, and return
            `settings` unchanged.
        verbose: Report the call and its outcome; False reports nothing.
        timeout: Seconds to wait for the call.

    Returns:
        `settings` with `study_id` set; unchanged on a validation.

    Raises:
        ValueError: The settings already hold a study ID, an argument is
            empty or malformed, or the declaration fails a `to_payload` check.
        StudyDeclarationAPIError: The call failed or returned no study ID (no
            success on a validation), and its text starts "Submit failed:"
            ("Validation failed:"), saying in plain words when the holdout has
            more geos than Meta allows; or it got no response, in which case a
            created study may already exist, so check before retrying, and
            the network error is its `__cause__`.
        RuntimeError: A call that is not a validation runs in a worker
            process, which re-ran the script; nothing was sent.

    Warns:
        Warning: The holdout and saved exposed geos mix known levels;
            the API accepts them, but analysis will need `allow_mixed_levels`.
    """
    _check_main_process("submit_geo_study", validate)
    if settings.study_id is not None:
        raise ValueError(
            f"the settings were already submitted as study {settings.study_id}."
        )
    _check_text("`business_id`", business_id)
    _check_text("`access_token`", access_token)
    _check_api_version(api_version)
    payload = settings.to_declaration(
        name=name,
        cell_name=cell_name,
        adaccounts=adaccounts,
        campaigns=campaigns,
        adsets=adsets,
        description=description,
    ).to_payload(levels=levels)
    business = urllib.parse.quote(business_id, safe="")
    url = f"{_GRAPH_URL}/{api_version}/{business}/ad_studies"
    _warn_mixed_for_analysis([*settings.holdout_geos, *(settings.exposed_geos or ())])
    if validate:
        payload |= _VALIDATE_ONLY
    if verbose:
        _report("POST", url, payload)
    explained = _holdout_size_explained(settings.holdout_geos, settings.intervention)
    if validate:
        with _labeled_failure("Validation"), explained:
            _post_validation(url, payload, access_token, timeout)
        _confirm(verbose, "VALIDATED: Meta checked the study and saved nothing.")
        return settings
    try:
        with _labeled_failure("Submit"), explained:
            study_id = _post(url, payload, access_token, timeout)
    except OSError as exc:  # URLError, timeouts and dropped connections.
        raise StudyDeclarationAPIError(
            f"the call creating study {name!r} got no response ({exc}); the "
            "study may already have been created, so check the business's ad "
            "studies before retrying."
        ) from exc
    submitted = replace(settings, study_id=study_id)
    _confirm(
        verbose,
        "STUDY SUBMITTED: %s.\nStudy setup: %s?%s\nIf you change the study there, "
        "run `reconcile_settings(settings, read_geo_study(...))` and save the "
        "settings again.",
        _status(submitted),
        _SETUP_URL,
        urllib.parse.urlencode({"study_id": study_id}),
    )
    return submitted


StudyState = Literal["scheduled", "running", "ended", "canceled"]


@_boundary
@dataclass(frozen=True, kw_only=True)
class GeoStudy:
    """Meta's record of a GEO_LIFT study, as `read_geo_study` reads it.

    `summary()`, which is also the repr, shows it as plain text.

    Attributes:
        study_id: The study's ID.
        name: Study name.
        description: Study description, if any.
        start_time: Study start, in UTC.
        end_time: Study end, in UTC.
        canceled_time: When the study was canceled, if it was.
        updated_time: When the study was last changed.
        cell_id: The ID of the study's one cell.
        cell_name: The cell's name.
        holdout_geos: The cell's `exclusion_geo`, sorted.
        ad_entities_count: How many ad entities the cell covers, if given;
            the entities themselves are not read.
    """

    study_id: str
    name: str
    description: str | None
    start_time: datetime
    end_time: datetime
    canceled_time: datetime | None
    updated_time: datetime
    cell_id: str
    cell_name: str | None
    holdout_geos: tuple[str, ...]
    ad_entities_count: int | None = None

    def state(self, now: datetime | None = None) -> StudyState:
        """ "canceled" once canceled, else "scheduled", "running" or "ended"
        by `now` (default: the clock), from the dates alone."""
        current = datetime.now(timezone.utc) if now is None else now
        if current.utcoffset() is None:
            raise ValueError(f"`now` must be timezone-aware; got {now!r}.")
        if self.canceled_time is not None:
            return "canceled"
        if current < self.start_time:
            return "scheduled"
        return "running" if current < self.end_time else "ended"

    def analysis_end(self) -> datetime:
        """The end the analysis reads: `end_time`, or `canceled_time` when the
        study was canceled before it.

        Raises:
            ValueError: The study was canceled before it started.
        """
        if self.canceled_time is None:
            return self.end_time
        end = min(self.end_time, self.canceled_time)
        if end <= self.start_time:
            raise ValueError(f"study {self.study_id} was canceled before it started.")
        return end

    def summary(self, now: datetime | None = None) -> str:
        """The study, its state by `now` (default: the clock) and its cell, as
        aligned plain-text lines for `print`.

        Times are in UTC. The cancellation shows only when set, and the ad
        entity count only when given. The holdout list gives the count and at
        most 30 geos, wrapped at 88 characters.
        """
        rows: list[tuple[str, str | tuple[str, ...]]] = [
            ("Study ID", self.study_id),
            ("Name", self.name),
            ("State", self.state(now)),
            (
                "Start / end",
                f"{_utc(self.start_time)} to {_utc(self.end_time)} UTC (end exclusive)",
            ),
        ]
        if self.canceled_time is not None:
            rows.append(("Canceled", f"{_utc(self.canceled_time)} UTC"))
        cell = (
            self.cell_id
            if self.cell_name is None
            else f"{self.cell_id} ({self.cell_name})"
        )
        rows += [
            ("Last updated", f"{_utc(self.updated_time)} UTC"),
            ("Cell", cell),
            ("Holdout geos", _geo_list(self.holdout_geos)),
        ]
        if self.ad_entities_count is not None:
            rows.append(("Ad entities", str(self.ad_entities_count)))
        return _aligned(rows, min_width=_SUMMARY_LABEL_WIDTH)

    def __repr__(self) -> str:
        """`summary()`, so a bare study as a cell's last expression shows it."""
        return self.summary()


def _graph_time(name: str, value: object) -> datetime:
    """A Graph API time: ISO 8601 such as "2026-12-16T08:00:00+0000", or Unix
    seconds."""
    if isinstance(value, int) and not isinstance(value, bool):
        return datetime.fromtimestamp(value, timezone.utc)
    if isinstance(value, str):
        try:
            return datetime.strptime(value, "%Y-%m-%dT%H:%M:%S%z")
        except ValueError:
            pass
    raise StudyDeclarationAPIError(f"the study's `{name}` is not a time: {value!r}.")


def _study_url(study_id: str, api_version: str) -> str:
    return f"{_GRAPH_URL}/{api_version}/{urllib.parse.quote(study_id, safe='')}"


@_boundary
def read_geo_study(
    study_id: str,
    *,
    access_token: str,
    api_version: str = DEFAULT_API_VERSION,
    timeout: float = 30.0,
) -> GeoStudy:
    """Reads Meta's record of a GEO_LIFT study: its dates and its cell.

    Sends `GET /<STUDY_ID>` and `GET /<STUDY_ID>/cells`, with the token in the
    `Authorization` header. Writes nothing and reports nothing.

    Args:
        study_id: The study's ID, such as `SavedSettings.study_id`.
        access_token: A token that can read the study.
        api_version: Graph API version, such as "v26.0".
        timeout: Seconds to wait for each call.

    Returns:
        The study.

    Raises:
        ValueError: An argument is empty or malformed, or the study is not a
            GEO_LIFT study.
        StudyDeclarationAPIError: A call failed or got no response, or the
            study does not have exactly one cell with an `exclusion_geo`. A
            study that reads as missing may have been stopped or turned off,
            which Meta hides from apps outside Meta; the error's hint says so.
    """
    _check_text("`study_id`", study_id)
    _check_text("`access_token`", access_token)
    _check_api_version(api_version)
    url = _study_url(study_id, api_version)
    try:
        study = _request("GET", url, {"fields": _STUDY_FIELDS}, access_token, timeout)
        cells = _request(
            "GET", f"{url}/cells", {"fields": _CELL_FIELDS}, access_token, timeout
        )
    except OSError as exc:  # URLError, timeouts and dropped connections.
        raise StudyDeclarationAPIError(
            f"reading study {study_id} got no response ({exc})."
        ) from exc
    except StudyDeclarationAPIError as exc:
        # Graph's "does not exist or cannot be loaded" error, which is also
        # what a hidden study returns.
        if (exc.code, exc.error_subcode) != (100, 33):
            raise
        raise StudyDeclarationAPIError(
            exc.message,
            code=exc.code,
            error_subcode=exc.error_subcode,
            fbtrace_id=exc.fbtrace_id,
            error_data=exc.error_data,
            hint=_HIDDEN_STUDY_HINT,
        ) from None
    if study.get("type") != STUDY_TYPE:
        raise ValueError(
            f"study {study_id} is a {study.get('type')!r} study, not {STUDY_TYPE}."
        )
    data = cells.get("data")
    if not isinstance(data, list) or len(data) != 1:
        raise StudyDeclarationAPIError(
            f"study {study_id} returned {data!r} as its cells; a GEO_LIFT study "
            "has exactly one."
        )
    cell = data[0]
    holdout = cell.get("exclusion_geo")
    if (
        not isinstance(holdout, list)
        or not holdout
        or not all(isinstance(g, str) for g in holdout)
        or not isinstance(cell.get("id"), (str, int))
    ):
        raise StudyDeclarationAPIError(
            f"study {study_id}'s cell returned no `id` or no `exclusion_geo` "
            f"codes: {cell!r}."
        )
    canceled = study.get("canceled_time")
    return GeoStudy(
        study_id=str(study.get("id", study_id)),
        name=str(study.get("name", "")),
        description=study.get("description"),
        start_time=_graph_time("start_time", study.get("start_time")),
        end_time=_graph_time("end_time", study.get("end_time")),
        canceled_time=None
        if canceled is None
        else _graph_time("canceled_time", canceled),
        updated_time=_graph_time("updated_time", study.get("updated_time")),
        cell_id=str(cell["id"]),
        cell_name=cell.get("name"),
        holdout_geos=tuple(sorted(holdout)),
        ad_entities_count=cell.get("ad_entities_count"),
    )


def _with_holdout(settings: SavedSettings, holdout: Sequence[str]) -> SavedSettings:
    """`settings` with `holdout` as the holdout. A saved exposed arm keeps
    covering the same geos: geos added to the holdout leave it, and geos
    removed from the holdout join it."""
    exposed = settings.exposed_geos
    if exposed is not None:
        new, old = set(holdout), set(settings.holdout_geos)
        exposed = sorted((set(exposed) | old) - new)
    return replace(settings, holdout_geos=holdout, exposed_geos=exposed)


@_boundary
def reconcile_settings(settings: SavedSettings, study: GeoStudy) -> SavedSettings:
    """`settings` corrected to Meta's record of the study.

    The holdout geos and dates follow `study`, with a canceled study ending
    at its `canceled_time`; a saved exposed arm moves with the holdout as in
    `update_geo_study`; the specification is kept. Each difference warns, and
    a holdout that differs on a study last updated after its start records
    the changed geos in `switched_geos`, since they may have switched arms
    mid-study, so the analysis leaves them out.

    Args:
        settings: Saved settings with a `study_id`.
        study: The study, from `read_geo_study`.

    Returns:
        The corrected settings; `settings` itself when nothing differs.

    Raises:
        ValueError: The settings are for another study, or the study was
            canceled before it started.

    Warns:
        Warning: The settings differ from Meta's record.
    """
    if settings.study_id != study.study_id:
        raise ValueError(
            f"the settings are for study {settings.study_id}, not {study.study_id}."
        )
    end = study.analysis_end()
    changes: list[str] = []
    switched = settings.switched_geos
    if tuple(sorted(settings.holdout_geos)) != study.holdout_geos:
        added = sorted(set(study.holdout_geos) - set(settings.holdout_geos))
        removed = sorted(set(settings.holdout_geos) - set(study.holdout_geos))
        change = f"holdout geos added {added}, removed {removed}"
        if study.updated_time > study.start_time:
            switched = (*switched, *added, *removed)
            change += (
                f" (the study was last updated {study.updated_time}, after its "
                f"start {study.start_time}, so these geos may have switched arms "
                "mid-study: they are recorded in `switched_geos` and left out of "
                "the analysis; remove any that changed before the start)"
            )
        changes.append(change)
    for name, old, new in (
        ("start_time", settings.start_time, study.start_time),
        ("end_time", settings.end_time, end),
    ):
        if old != new:
            changes.append(f"{name} {old} -> {new}")
    if not changes:
        return settings
    warnings.warn(
        f"the settings now follow Meta's record of study {study.study_id}: "
        + "; ".join(changes)
        + ".",
        SCMToolsWarning,
        stacklevel=2,
    )
    return replace(
        _with_holdout(settings, study.holdout_geos),
        start_time=study.start_time,
        end_time=end,
        switched_geos=switched,
    )


def _holdout_warning(
    study: GeoStudy, holdout: tuple[str, ...], state: StudyState, now: datetime
) -> str:
    added = sorted(set(holdout) - set(study.holdout_geos))
    removed = sorted(set(study.holdout_geos) - set(holdout))
    if state != "scheduled":
        return (
            f"geos {added} join and {removed} leave the holdout on "
            f"{now.date().isoformat()}, after the study started on "
            f"{study.start_time.date().isoformat()}, so the holdout record no "
            "longer matches one arm for them over the whole study: the settings "
            "record them in `switched_geos` and the analysis leaves them out."
        )
    return (
        f"geos {added} join and {removed} leave the holdout before the start; if "
        "a design chose or evaluated the old holdout, its MDE and power no "
        "longer apply: re-run design_geo_study(GeoDesignConfig(holdout_geos=...))."
    )


def _dates_update(
    study: GeoStudy,
    start_time: datetime | None,
    end_time: datetime | None,
    now: datetime,
) -> tuple[dict[str, int], str | None]:
    """The parameters that move the study's start, end or both, none for a
    date it already has, and a warning when the study gets shorter. Only a
    study that has not started can move its start, and a study that has
    ended or was canceled keeps its end."""
    state = study.state(now)
    if start_time is not None and state != "scheduled":
        raise ValueError(
            f"study {study.study_id} is {state}, and Meta moves a start only "
            "before the study starts."
        )
    if end_time is not None and state in ("ended", "canceled"):
        stopped = study.canceled_time or study.end_time
        verb = "was canceled" if state == "canceled" else "ended"
        raise ValueError(
            f"study {study.study_id} {verb} on {stopped.date().isoformat()}, so "
            "the days after it had no holdout, and an extended study would "
            "analyze them as if they did; declare a new study instead."
        )
    start, end = _check_window(
        study.start_time if start_time is None else start_time,
        study.end_time if end_time is None else end_time,
    )
    params: dict[str, int] = {}
    for name, new, old in (
        ("start_time", start_time, study.start_time),
        ("end_time", end_time, study.end_time),
    ):
        if new is None:
            continue
        if new <= now:
            raise ValueError(f"`{name}` {new} must be in the future.")
        if new != old:
            params[name] = _unix(new)
    note = None
    if params and end - start < study.end_time - study.start_time:
        note = (
            f"the study now runs {start} to {end}, shorter than its planned "
            f"{study.start_time} to {study.end_time}, so it has less power "
            "than planned."
        )
    return params, note


def _plan_update(
    settings: SavedSettings,
    study: GeoStudy,
    holdout_geos: Sequence[str] | None,
    start_time: datetime | None,
    end_time: datetime | None,
    levels: Sequence[GeoLevel],
    now: datetime,
) -> tuple[SavedSettings, dict[str, Any], list[str]]:
    """The settings an update should leave, the parameters that make it, and
    the warnings it earns; no parameters when nothing would change."""
    expected = settings
    params: dict[str, Any] = {}
    notes: list[str] = []
    if holdout_geos is not None:
        codes = _holdout("`holdout_geos`", holdout_geos)
        holdout = tuple(sorted(check_holdout_codes(codes, levels)))
        if holdout != study.holdout_geos:
            params["cells"] = [{"id": study.cell_id, "exclusion_geo": list(holdout)}]
            expected = _with_holdout(expected, holdout)
            _warn_mixed_for_analysis(
                [*holdout, *(expected.exposed_geos or ())], stacklevel=4
            )
            state = study.state(now)
            if state != "scheduled":
                changed = set(holdout) ^ set(study.holdout_geos)
                switched = (*expected.switched_geos, *changed)
                expected = replace(expected, switched_geos=switched)
            notes.append(_holdout_warning(study, holdout, state, now))
    if start_time is not None or end_time is not None:
        date_params, note = _dates_update(study, start_time, end_time, now)
        params.update(date_params)
        expected = replace(
            expected,
            start_time=expected.start_time if start_time is None else start_time,
            end_time=expected.end_time if end_time is None else end_time,
        )
        notes += [note] if note else []
    return expected, params, notes


def _post_update(
    url: str, params: Mapping[str, Any], access_token: str, timeout: float
) -> None:
    """POSTs a study update; one that gets no response may still have been
    applied, which the error says."""
    try:
        _request("POST", url, params, access_token, timeout)
    except OSError as exc:  # URLError, timeouts and dropped connections.
        raise StudyDeclarationAPIError(
            f"the call updating {url} got no response ({exc}); the change may "
            "already have been applied, so read the study before retrying."
        ) from exc


@_boundary
def update_geo_study(
    settings: SavedSettings,
    *,
    access_token: str,
    holdout_geos: Sequence[str] | None = None,
    start_time: datetime | None = None,
    end_time: datetime | None = None,
    levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS,
    api_version: str = DEFAULT_API_VERSION,
    validate: bool = False,
    verbose: bool = True,
    timeout: float = 30.0,
    now: datetime | None = None,
) -> SavedSettings:
    """Changes a submitted study's holdout geos, start, end or any of them,
    and returns the settings that match the result.

    Reads the study, reconciles the settings with it, then sends
    `POST /<STUDY_ID>` with the cell's new `exclusion_geo`, the new
    `start_time` and the new `end_time`, reporting the call with the token
    redacted. A saved exposed arm moves with the holdout: geos added to the
    holdout leave it, and geos removed from it join it. After the call it
    reads the study back and reconciles again, so the returned settings hold
    what Meta stored, and reports "STUDY UPDATED" with the study's holdout size
    and dates ("VALIDATED" on a validation). Only the start of a study that is
    no longer scheduled and the end of a study that has ended or was canceled
    are refused; any other late change that undermines the analysis warns
    instead, and holdout geos changed after the start, while the study runs or
    after it ended, are recorded in `switched_geos`, which the analysis leaves
    out.

    Args:
        settings: Saved settings with a `study_id`.
        access_token: A token with access to the study.
        holdout_geos: The new holdout, checked as `submit_geo_study` checks it.
        start_time: The new start, timezone-aware, in whole seconds, in the
            future and before the end, for a study that has not started.
        end_time: The new end, timezone-aware, in whole seconds, in the future
            and after the start, for a study that has not ended or been
            canceled.
        levels: Geo levels whose code syntax is checked, as in
            `submit_geo_study`.
        api_version: Graph API version, such as "v26.0".
        validate: Read the study, send the update with
            `execution_options=["validate_only"]`, so Meta checks it and changes
            nothing, and return the reconciled settings.
        verbose: Report the update and its outcome; False reports nothing.
        timeout: Seconds to wait for each call.
        now: The current time, timezone-aware, for tests and validations; a
            real update happens at the clock time, so leave it unset.

    Returns:
        The settings after the update.

    Raises:
        ValueError: The settings hold no study ID, nothing would change, an
            argument is malformed, the start of a study that has started or
            was canceled would move, the end of a study that has ended or was
            canceled would move, or the study was canceled before it started.
        StudyDeclarationAPIError: The first read or the update failed, or a
            validation returned no success, and its text starts "Update
            failed:" ("Validation failed:"), saying in plain words when the new
            holdout has more geos than Meta allows; or a call got no response, and if
            that was the update it may have been applied, so read the study
            before retrying. If the update was applied but reading it back
            failed, the error says so.
        RuntimeError: A call that is not a validation runs in a worker
            process, which re-ran the script; nothing was read or sent.

    Warns:
        Warning: The holdout changes after the start, while the study
            runs or after it ended, so the holdout record no longer matches
            one arm over the whole study for its changed geos, which are
            recorded in `switched_geos` and left out of the analysis; it
            changes before the start, so a design's MDE no longer applies; the
            study gets shorter, so it loses power; the new holdout mixes
            known levels, so analysis will need `allow_mixed_levels`; or the
            settings differed from Meta's record.
    """
    _check_main_process("update_geo_study", validate)
    if settings.study_id is None:
        raise ValueError("the settings hold no study ID; submit the study first.")
    if holdout_geos is None and start_time is None and end_time is None:
        raise ValueError("pass `holdout_geos`, `start_time`, `end_time` or several.")
    current = datetime.now(timezone.utc) if now is None else now
    if current.utcoffset() is None:
        raise ValueError(f"`now` must be timezone-aware; got {now!r}.")
    action = "Validation" if validate else "Update"
    with _labeled_failure(action):
        study = read_geo_study(
            settings.study_id,
            access_token=access_token,
            api_version=api_version,
            timeout=timeout,
        )
    settings = reconcile_settings(settings, study)
    expected, params, notes = _plan_update(
        settings, study, holdout_geos, start_time, end_time, levels, current
    )
    if not params:
        raise ValueError(
            f"study {study.study_id} already has that holdout, start and end."
        )
    for note in notes:
        warnings.warn(note, SCMToolsWarning, stacklevel=2)
    url = _study_url(study.study_id, api_version)
    if validate:
        params |= _VALIDATE_ONLY
    if verbose:
        _report("POST", url, params)
    explained = _holdout_size_explained(expected.holdout_geos, expected.intervention)
    if validate:
        with _labeled_failure(action), explained:
            _post_validation(url, params, access_token, timeout)
        _confirm(verbose, "VALIDATED: Meta checked the update and changed nothing.")
        return settings
    with _labeled_failure(action), explained:
        _post_update(url, params, access_token, timeout)
    try:
        back = read_geo_study(
            study.study_id,
            access_token=access_token,
            api_version=api_version,
            timeout=timeout,
        )
    except StudyDeclarationAPIError as exc:
        raise StudyDeclarationAPIError(
            f"the update to study {study.study_id} was applied, but reading it "
            f"back failed ({exc.message}); once the study reads again, run "
            "`reconcile_settings(settings, read_geo_study(...))` for settings "
            "that match Meta's record."
        ) from exc
    updated = reconcile_settings(expected, back)
    _confirm(verbose, "STUDY UPDATED: %s.", _status(updated))
    return updated


@_boundary
def stop_geo_study(
    settings: SavedSettings,
    *,
    access_token: str,
    api_version: str = DEFAULT_API_VERSION,
    verbose: bool = True,
    timeout: float = 30.0,
    now: datetime | None = None,
) -> SavedSettings:
    """Stops a submitted study early and returns the settings recording the
    stop.

    Sends `DELETE /<STUDY_ID>` with the token in the `Authorization` header,
    reporting the call with the token redacted. Meta turns the study off and
    records the request time as its `canceled_time`. Apps outside Meta can no
    longer read a stopped study, so it is not read back: the returned settings
    record the stop as their `canceled_time`, so the analysis does not try to
    read the study, and end at it when it falls between their start and saved
    end. It reports "STUDY STOPPED" with the outcome. Save the settings, since they
    are what the analysis reads.

    Args:
        settings: Saved settings with a `study_id`.
        access_token: A token with access to the study.
        api_version: Graph API version, such as "v26.0".
        verbose: Report the call and its outcome; False reports nothing.
        timeout: Seconds to wait for the call.
        now: The time of the stop, timezone-aware, for tests; a
            real stop happens at the clock time, so leave it unset. Fractions
            of a second are dropped.

    Returns:
        `settings` with `canceled_time` set to the stop, ending at it when it
        falls between the start and the saved end. A stop at or before the
        start means the study never ran, which the analysis refuses.

    Raises:
        ValueError: The settings hold no study ID, or an argument is empty or
            malformed.
        StudyDeclarationAPIError: The call failed or returned something other
            than success, and its text starts "Stop failed:"; or it got no
            response, in which case the study may already be stopped, and apps
            outside Meta cannot read it to check.
        RuntimeError: The call runs in a worker process, which re-ran the
            script; nothing was sent.
    """
    _check_main_process("stop_geo_study")
    if settings.study_id is None:
        raise ValueError("the settings hold no study ID; submit the study first.")
    _check_text("`access_token`", access_token)
    _check_api_version(api_version)
    current = datetime.now(timezone.utc) if now is None else now
    if current.utcoffset() is None:
        raise ValueError(f"`now` must be timezone-aware; got {now!r}.")
    stop = current.replace(microsecond=0).astimezone(settings.end_time.tzinfo)
    url = _study_url(settings.study_id, api_version)
    if verbose:
        _report("DELETE", url, {})
    try:
        with _labeled_failure("Stop"):
            response = _request("DELETE", url, {}, access_token, timeout)
    except OSError as exc:  # URLError, timeouts and dropped connections.
        raise StudyDeclarationAPIError(
            f"the call stopping study {settings.study_id} got no response ({exc}); "
            "the stop may already have happened, and apps outside Meta cannot "
            "read a stopped study to check."
        ) from exc
    if response.get("success") is not True:
        raise StudyDeclarationAPIError(
            f"Stop failed: stopping study {settings.study_id} returned "
            f"{json.dumps(response)[:500]}, not success."
        )
    stopped = replace(settings, canceled_time=stop)
    if stop <= settings.start_time:
        _confirm(
            verbose,
            "STUDY STOPPED BEFORE IT STARTED: study %s was stopped at %s UTC, "
            "before its start, so it never ran and there is nothing to analyze.",
            settings.study_id,
            _utc(stop),
        )
        return stopped
    if stop >= settings.end_time:
        _confirm(
            verbose,
            "STUDY STOPPED: study %s had already ended at %s UTC, so the analysis "
            "is unchanged. Meta now hides the study from apps outside Meta; save "
            "the returned settings.",
            settings.study_id,
            _utc(settings.end_time),
        )
        return stopped
    stopped = replace(stopped, end_time=stop)
    _confirm(
        verbose,
        "STUDY STOPPED: %s.\nMeta now hides the study from apps outside Meta; save "
        "the returned settings, since they are what the analysis reads.",
        _status(stopped),
    )
    return stopped
