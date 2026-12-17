# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""GEO_LIFT ad study declaration and the saved-settings record.

`StudyDeclaration` mirrors the body of a Study Declaration API
`POST /<BUSINESS_ID>/ad_studies` call with `type=GEO_LIFT` and checks the
documented rules locally: exactly one cell, a non-empty `exclusion_geo`, no
treatment or control percentages and no objectives. Only `to_payload` requires a
future start and an `exclusion_geo` of well-formed codes without repeats, so a
finished study, or one over geo IDs of any form, can still be described for
analysis. `SavedSettings` holds what analysis reads, and its
`to_declaration` builds the declaration from it.

Meta takes the study's times as timestamps, while the analysis reads whole days.
`SavedSettings` therefore keeps the timezone the times were given in beside the
timestamps, so `analysis.analyze_geo_study` turns them back into the same days.
"""

from __future__ import annotations

import json
import os
import stat
import tempfile
import warnings
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field, replace
from datetime import datetime, timezone
from typing import Any, TYPE_CHECKING
from zoneinfo import ZoneInfo

from .design import (
    _aligned,
    _boundary,
    _check_estimator_name,
    _geo_list,
    GeoDesignResult,
    Intervention,
    InterventionName,
)
from .geo import (
    _reject_repeats,
    _warn_large_holdout,
    _warn_mixed_for_analysis,
    check_holdout_codes,
    GeoLevel,
    KNOWN_GEO_LEVELS,
)
from .scmtools import __version__ as scmtools_version, ModelConfig, SCMToolsWarning

if TYPE_CHECKING:
    from .submission import GeoStudy

STUDY_TYPE = "GEO_LIFT"
# Version of `SavedSettings.to_dict()`. Formats stay at version 1 until the
# first public release; bump it only for changes after it: a renamed, removed,
# newly optional or redefined key.
SCHEMA_VERSION = 1

_AD_ENTITY_FIELDS: tuple[str, ...] = ("adaccounts", "campaigns", "adsets")
_PERCENTAGE_FIELDS: tuple[str, ...] = ("treatment_percentage", "control_percentage")
_STUDY_KEYS: frozenset[str] = frozenset(
    {
        "type",
        "name",
        "description",
        "start_time",
        "end_time",
        "cells",
    }
)
_CELL_KEYS: frozenset[str] = frozenset(
    {"name", "description", "exclusion_geo", *_AD_ENTITY_FIELDS, *_PERCENTAGE_FIELDS}
)
_RECORD_KEYS: frozenset[str] = frozenset(
    {
        "schema_version",
        "package_versions",
        "holdout_geos",
        "start_time",
        "end_time",
        "intervention",
        "specification",
        "exposed_geos",
        "switched_geos",
        "study_id",
        "canceled_time",
        "timezone",
    }
)
_OPTIONAL_RECORD_KEYS: frozenset[str] = frozenset(
    {"exposed_geos", "switched_geos", "study_id", "canceled_time", "timezone"}
)
# The timezone database's names for UTC.
_UTC_NAMES: frozenset[str] = frozenset(
    {
        "UTC",
        "Etc/UTC",
        "UCT",
        "Etc/UCT",
        "Universal",
        "Etc/Universal",
        "Zulu",
        "Etc/Zulu",
    }
)
# `SavedSettings.summary` keeps its values in this column, switched geos or not.
_SUMMARY_LABEL_WIDTH = len("Switched geos")
_CI_METHODS: dict[str, str] = {
    "clt": "CLT interval",
    "quantile": "quantile interval",
    "inversion": "test-inversion interval",
}


def _check_text(name: str, value: object, *, optional: bool = False) -> None:
    if optional and value is None:
        return
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be a non-empty string; got {value!r}.")


def _strings(name: str, values: object) -> tuple[str, ...]:
    """`values` as a tuple of non-empty strings; a bare string is refused, since
    it would read as its characters."""
    if isinstance(values, str) or not isinstance(values, Sequence):
        raise TypeError(f"{name} must be a list of strings; got {values!r}.")
    for value in values:
        _check_text(f"each {name} entry", value)
    return tuple(values)


def _holdout(name: str, values: object) -> tuple[str, ...]:
    codes = _strings(name, values)
    if not codes:
        raise ValueError("the holdout must name at least one geo.")
    return codes


def _check_time(name: str, value: object) -> datetime:
    if not isinstance(value, datetime):
        raise TypeError(f"`{name}` must be a datetime; got {value!r}.")
    if value.utcoffset() is None:
        raise ValueError(f"`{name}` must carry a timezone; got {value}.")
    if value.microsecond:
        raise ValueError(f"`{name}` must be whole seconds; got {value}.")
    return value


def _check_window(start_time: object, end_time: object) -> tuple[datetime, datetime]:
    start = _check_time("start_time", start_time)
    end = _check_time("end_time", end_time)
    if end <= start:
        raise ValueError(f"`end_time` {end} must be after `start_time` {start}.")
    return start, end


def _timezone_name(value: datetime) -> str | None:
    """The IANA name of the timezone `value` carries, from `zoneinfo` or `pytz`.
    A fixed offset has none, and neither does UTC under any name: Meta's
    times are UTC, so UTC says nothing about the panel's days."""
    name = getattr(value.tzinfo, "key", None) or getattr(value.tzinfo, "zone", None)
    return name if isinstance(name, str) and name not in _UTC_NAMES else None


def _check_timezone(value: object) -> None:
    _check_text("`timezone`", value)
    try:
        ZoneInfo(str(value))
    # `ZoneInfoNotFoundError` is a KeyError; a directory of the timezone
    # database, such as "America", raises an OSError.
    except (KeyError, ValueError, OSError) as exc:
        raise ValueError(
            f"`timezone` must be an IANA timezone name; got {value!r}."
        ) from exc


def _unix(value: datetime) -> int:
    return int(value.timestamp())


def _from_unix(name: str, value: object) -> datetime:
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError(f"`{name}` must be an integer Unix timestamp; got {value!r}.")
    return datetime.fromtimestamp(value, timezone.utc)


def _utc(value: datetime) -> str:
    return value.astimezone(timezone.utc).strftime("%Y-%m-%d %H:%M")


def _engine_text(engine: Mapping[str, Any]) -> str:
    """A saved inference engine as its name, interval, draws and seed."""
    parts = [str(engine.get("name"))]
    method = engine.get("ci_method")
    if method is not None:
        parts.append(_CI_METHODS.get(method, f"{method} interval"))
    if "iterations" in engine:
        parts.append(f"{engine['iterations']} draws")
    if "seed" in engine:
        parts.append(f"seed {engine['seed']}")
    return ", ".join(parts)


def _inference_text(specification: Mapping[str, Any]) -> str:
    """The interval's level and sides, then the saved engines."""
    parts = []
    level = specification.get("confidence_level")
    if level is not None:
        tails = specification.get("ci_tails", "two")
        sides = "two-sided" if tails == "two" else f"one-sided (ci_tails={tails})"
        parts.append(f"{level * 100:.4g}% {sides}")
    engines = specification.get("inference")
    if engines is None:
        parts.append("the estimator's default")
    elif not engines:
        parts.append("disabled")
    else:
        parts.extend(_engine_text(engine) for engine in engines)
    return "; ".join(parts)


def _check_keys(
    where: str, params: object, allowed: frozenset[str], required: Sequence[str]
) -> Mapping[str, Any]:
    if not isinstance(params, Mapping):
        raise TypeError(f"{where} must be a mapping; got {params!r}.")
    unknown = sorted(set(params) - allowed)
    if unknown:
        raise ValueError(f"{where} has unknown fields {unknown}.")
    missing = [key for key in required if key not in params]
    if missing:
        raise ValueError(f"{where} lacks required fields {missing}.")
    return params


@_boundary
@dataclass(frozen=True, kw_only=True)
class StudyCell:
    """The study's one cell: the ad entities it covers and its holdout geos.

    Attributes:
        name: Cell name.
        exclusion_geo: Holdout geo IDs, at least one; stored as a tuple.
            `StudyDeclaration.to_payload` checks the code format and repeats.
        adaccounts: Ad account IDs, as strings.
        campaigns: Campaign IDs, as strings.
        adsets: Ad set IDs, as strings. The cell needs at least one ad entity.
        description: Cell description.
    """

    name: str
    exclusion_geo: Sequence[str]
    adaccounts: Sequence[str] = ()
    campaigns: Sequence[str] = ()
    adsets: Sequence[str] = ()
    description: str | None = None

    def __post_init__(self) -> None:
        _check_text("the cell `name`", self.name)
        _check_text("the cell `description`", self.description, optional=True)
        object.__setattr__(
            self, "exclusion_geo", _holdout("`exclusion_geo`", self.exclusion_geo)
        )
        for name in _AD_ENTITY_FIELDS:
            object.__setattr__(self, name, _strings(f"`{name}`", getattr(self, name)))
        if not any(getattr(self, name) for name in _AD_ENTITY_FIELDS):
            raise ValueError(
                "the cell needs at least one ad account, campaign or ad set."
            )

    def to_dict(self) -> dict[str, Any]:
        """The cell as the API takes it; empty ad entity lists are left out."""
        cell: dict[str, Any] = {"name": self.name}
        if self.description is not None:
            cell["description"] = self.description
        for name in _AD_ENTITY_FIELDS:
            if getattr(self, name):
                cell[name] = list(getattr(self, name))
        cell["exclusion_geo"] = list(self.exclusion_geo)
        return cell


@_boundary
@dataclass(frozen=True, kw_only=True)
class StudyDeclaration:
    """A GEO_LIFT ad study.

    Attributes:
        name: Study name.
        start_time: Study start, timezone-aware, in whole seconds.
        end_time: Study end, after `start_time`, in the same form.
        cell: The study's one cell.
        description: Study description.
    """

    name: str
    start_time: datetime
    end_time: datetime
    cell: StudyCell
    description: str | None = None

    def __post_init__(self) -> None:
        _check_text("`name`", self.name)
        _check_text("`description`", self.description, optional=True)
        _check_window(self.start_time, self.end_time)
        if not isinstance(self.cell, StudyCell):
            raise TypeError(f"`cell` must be a StudyCell; got {self.cell!r}.")

    def to_dict(self) -> dict[str, Any]:
        """The API parameters, with no check on the start time."""
        params: dict[str, Any] = {"type": STUDY_TYPE, "name": self.name}
        if self.description is not None:
            params["description"] = self.description
        params.update(
            start_time=_unix(self.start_time),
            end_time=_unix(self.end_time),
            cells=[self.cell.to_dict()],
        )
        return params

    def to_json(self) -> str:
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)

    def to_payload(
        self,
        *,
        now: datetime | None = None,
        levels: Sequence[GeoLevel] = KNOWN_GEO_LEVELS,
    ) -> dict[str, Any]:
        """Parameters for `POST /<BUSINESS_ID>/ad_studies`.

        Pass the dict as `params` to the Facebook Business SDK's
        `Business.create_ad_study`. For curl, send each key as a form field and
        `cells` as `json.dumps(payload["cells"])`.

        Args:
            now: The current time, timezone-aware; defaults to the clock.
            levels: Geo levels whose code syntax is checked; every
                `exclusion_geo` code must be well-formed for one of them.
                Meta decides which levels it accepts.

        Returns:
            The `to_dict` parameters.

        Raises:
            ValueError: `start_time` is not after `now`, or `exclusion_geo`
                holds a malformed or repeated code.
        """
        current = datetime.now(timezone.utc) if now is None else now
        if not isinstance(current, datetime) or current.utcoffset() is None:
            raise ValueError(f"`now` must be a timezone-aware datetime; got {now!r}.")
        if self.start_time <= current:
            raise ValueError(
                f"`start_time` {self.start_time} must be in the future to declare "
                f"the study; now is {current}."
            )
        check_holdout_codes(self.cell.exclusion_geo, levels)
        return self.to_dict()

    @classmethod
    def from_dict(cls, params: Mapping[str, Any]) -> StudyDeclaration:
        """Reads `to_dict` output or a hand-written payload.

        Args:
            params: Study parameters with integer Unix timestamps.

        Returns:
            The declaration.

        Raises:
            ValueError: A field GEO_LIFT forbids or this class does not know,
                such as the optional `cooldown_start_time`, more or fewer than
                one cell, a set percentage, or objectives.
            TypeError: A field has the wrong type.
        """
        if isinstance(params, Mapping) and "objectives" in params:
            raise ValueError("a GEO_LIFT study takes no objectives.")
        params = _check_keys(
            "the study",
            params,
            _STUDY_KEYS,
            ("name", "start_time", "end_time", "cells"),
        )
        if params.get("type", STUDY_TYPE) != STUDY_TYPE:
            raise ValueError(f"`type` must be {STUDY_TYPE!r}; got {params['type']!r}.")
        cells = params["cells"]
        if isinstance(cells, str) or not isinstance(cells, Sequence) or len(cells) != 1:
            raise ValueError(f"a GEO_LIFT study takes exactly one cell; got {cells!r}.")
        cell = _check_keys("the cell", cells[0], _CELL_KEYS, ("name", "exclusion_geo"))
        for key in _PERCENTAGE_FIELDS:
            if cell.get(key) is not None:
                raise ValueError(
                    f"`{key}` must be null for GEO_LIFT, whose holdout is geographic."
                )
        return cls(
            name=params["name"],
            description=params.get("description"),
            start_time=_from_unix("start_time", params["start_time"]),
            end_time=_from_unix("end_time", params["end_time"]),
            cell=StudyCell(
                **{k: v for k, v in cell.items() if k not in _PERCENTAGE_FIELDS}
            ),
        )


def _default_versions() -> dict[str, str]:
    return {"geolift": scmtools_version}


@_boundary
@dataclass(frozen=True, kw_only=True)
class SavedSettings:
    """What a study's analysis reads, each value once, saved before the study
    starts with `save(path)` and read back with `load(path)`. Its JSON never
    holds NaN or infinity. `summary()`, which is also the repr, shows these
    settings as plain text; `to_json()` and `from_json()` are the whole
    record, versions included, as a string.

    Build it with `from_design`, from a searched design or from a holdout you
    chose and evaluated with `GeoDesignConfig(holdout_geos=...)`, or with
    `from_holdout` for a study that started without a GeoLift design,
    including one run outside Meta, or with `from_study` for a study already
    declared on Meta; `to_declaration` then builds the study to
    declare on Meta, and `submit_geo_study` declares it and attaches the study
    ID Meta returns. The holdout geos and dates are facts and may be corrected
    with `dataclasses.replace` to match Meta's record, for example after
    changing the study through the API. The specification holds the analysis
    choices and is frozen before the study starts. The settings keep no
    declaration: to keep a record of what was submitted, save
    `declaration.to_json()` beside them.

    Attributes:
        holdout_geos: Holdout (unexposed) geo IDs, at least one, as strings;
            stored as a tuple. The declaration's `exclusion_geo`.
        start_time: Study start, timezone-aware, in whole seconds.
        end_time: Study end, after `start_time`, in the same form.
        intervention: `Intervention` or its string value. Under LAUNCH the
            exposed geos are treated and the holdout geos are donors; under
            GO_DARK the holdout geos are treated. Effect signs stay raw, so an
            effective campaign gives a negative GO_DARK effect.
        specification: The frozen analysis specification, such as
            `GeoDesignResult.specification`; stored as a JSON copy. Its estimator
            is an estimator name or unset, never a cross-validation objective;
            `analyze_geo_study` can override it, or select one. A saved
            `confidence_level` or `ci_tails` must pass the models' checks.
        exposed_geos: The exposed arm, sorted, once known. `from_design` saves
            the design's arm and `analyze_geo_study` records the arm it
            analyzed. When it is set, `ALL_OTHER_GEOS` analyzes this arm.
        switched_geos: Geos that changed arms after the study started, sorted;
            `update_geo_study` and `reconcile_settings` record them. They stay
            in their arms, matching Meta's record, and `analyze_geo_study`
            leaves them out of the analysis.
        study_id: The study's ID on Meta, once submitted. With a `connection`,
            `analyze_geo_study` reads the study's record by it first.
        canceled_time: When `stop_geo_study` stopped the study, timezone-aware,
            in whole seconds; it needs a `study_id`. Meta hides a stopped study
            from apps outside Meta, so the analysis does not read it, and it
            refuses a study stopped before its start.
        timezone: IANA name of the timezone whose calendar days the study runs
            on, which `analyze_geo_study` uses to turn the times into days. By
            default the one `start_time` carries, such as
            `ZoneInfo("America/New_York")`; None when that is UTC or has no
            IANA name, as for a fixed offset or times from Meta's record. Set
            it with `dataclasses.replace(settings, timezone=...)`.
        package_versions: Package versions that wrote the record; defaults to
            the running GeoLift version.
        schema_version: Record format; only the current one is accepted.
            Formats stay at version 1 until the first public release; bump it
            only for changes after it: a renamed, removed, newly optional or
            redefined key.
    """

    holdout_geos: Sequence[str]
    start_time: datetime
    end_time: datetime
    intervention: Intervention
    specification: Mapping[str, Any]
    exposed_geos: Sequence[str] | None = None
    switched_geos: Sequence[str] = ()
    study_id: str | None = None
    canceled_time: datetime | None = None
    timezone: str | None = None
    package_versions: Mapping[str, str] = field(default_factory=_default_versions)
    schema_version: int = SCHEMA_VERSION

    def __post_init__(self) -> None:
        holdout = _holdout("`holdout_geos`", self.holdout_geos)
        _reject_repeats("`holdout_geos`", holdout)
        object.__setattr__(self, "holdout_geos", holdout)
        _check_window(self.start_time, self.end_time)
        if self.timezone is None:
            object.__setattr__(self, "timezone", _timezone_name(self.start_time))
        if self.timezone is not None:
            _check_timezone(self.timezone)
        _check_text("`study_id`", self.study_id, optional=True)
        if self.canceled_time is not None:
            _check_time("canceled_time", self.canceled_time)
            if self.study_id is None:
                raise ValueError(
                    "`canceled_time` needs the stopped study's `study_id`."
                )
        object.__setattr__(self, "intervention", Intervention(self.intervention))
        if not isinstance(self.specification, Mapping):
            raise TypeError(
                f"`specification` must be a mapping; got {self.specification!r}."
            )
        # Raises on NaN, infinity and values JSON cannot hold.
        object.__setattr__(
            self,
            "specification",
            json.loads(json.dumps(self.specification, allow_nan=False)),
        )
        _check_estimator_name(
            "the specification's `estimator`", self.specification.get("estimator")
        )
        # The models' own checks, so a bad saved value fails before the analysis.
        ModelConfig(
            **{
                key: self.specification[key]
                for key in ("confidence_level", "ci_tails")
                if key in self.specification
            }
        )
        if not isinstance(self.package_versions, Mapping) or not all(
            isinstance(k, str) and isinstance(v, str)
            for k, v in self.package_versions.items()
        ):
            raise TypeError(
                "`package_versions` must map package names to version strings."
            )
        object.__setattr__(self, "package_versions", dict(self.package_versions))
        if self.exposed_geos is not None:
            self._set_exposed_geos(self.exposed_geos)
        switched = _strings("`switched_geos`", self.switched_geos)
        object.__setattr__(self, "switched_geos", tuple(sorted(set(switched))))
        if self.schema_version != SCHEMA_VERSION:
            raise ValueError(
                f"`schema_version` {self.schema_version!r} is not supported; this "
                f"release reads {SCHEMA_VERSION}."
            )

    def _set_exposed_geos(self, values: object) -> None:
        exposed = tuple(sorted(_strings("`exposed_geos`", values)))
        if not exposed:
            raise ValueError("`exposed_geos` must name at least one geo.")
        _reject_repeats("`exposed_geos`", exposed)
        shared = sorted(set(exposed) & set(self.holdout_geos))
        if shared:
            raise ValueError(f"geos both exposed and held out: {shared[:5]}.")
        object.__setattr__(self, "exposed_geos", exposed)

    def to_declaration(
        self,
        *,
        name: str,
        cell_name: str,
        adaccounts: Sequence[str] = (),
        campaigns: Sequence[str] = (),
        adsets: Sequence[str] = (),
        description: str | None = None,
    ) -> StudyDeclaration:
        """The study to declare: `exclusion_geo` is the holdout arm.

        That holds under both interventions, because the API's holdout is
        always the unexposed arm. The start and end are the settings' own.

        Args:
            name: Study name.
            cell_name: Cell name.
            adaccounts: Ad account IDs.
            campaigns: Campaign IDs.
            adsets: Ad set IDs.
            description: Study description.

        Returns:
            The declaration.

        Raises:
            ValueError: A name or ad entity ID is empty, or no ad entity is
                given.
            TypeError: An ad entity list is a bare string.
        """
        return StudyDeclaration(
            name=name,
            description=description,
            start_time=self.start_time,
            end_time=self.end_time,
            cell=StudyCell(
                name=cell_name,
                exclusion_geo=self.holdout_geos,
                adaccounts=adaccounts,
                campaigns=campaigns,
                adsets=adsets,
            ),
        )

    def to_dict(self) -> dict[str, Any]:
        """The record, with the times as integer Unix timestamps and, when the
        settings hold one, the name of their timezone; a record without it is
        the one earlier GeoLift versions write and read."""
        record: dict[str, Any] = {
            "schema_version": self.schema_version,
            "package_versions": dict(self.package_versions),
            "holdout_geos": list(self.holdout_geos),
            "start_time": _unix(self.start_time),
            "end_time": _unix(self.end_time),
            "intervention": self.intervention.value,
            "specification": self.specification,
            "exposed_geos": (
                None if self.exposed_geos is None else list(self.exposed_geos)
            ),
            "switched_geos": list(self.switched_geos),
            "study_id": self.study_id,
            "canceled_time": (
                None if self.canceled_time is None else _unix(self.canceled_time)
            ),
        }
        if self.timezone is not None:
            record["timezone"] = self.timezone
        return record

    def to_json(self) -> str:
        return json.dumps(self.to_dict(), allow_nan=False, sort_keys=True)

    def save(self, path: str | os.PathLike[str]) -> None:
        """Writes `to_json()` to `path` as UTF-8, replacing any file there.

        The text goes to a temporary file beside `path` that then replaces it,
        so a failed write leaves no partial file and keeps the old one. The
        file keeps the mode of the one it replaces; a new file gets the mode
        `open(path, "w")` would give it.
        """
        target = os.fspath(path)
        try:
            mode = stat.S_IMODE(os.stat(target).st_mode)
        except FileNotFoundError:
            umask = os.umask(0)
            os.umask(umask)
            mode = 0o666 & ~umask
        fd, temp = tempfile.mkstemp(
            dir=os.path.dirname(target) or ".",
            prefix=f".{os.path.basename(target)}.",
            suffix=".tmp",
        )
        try:
            with os.fdopen(fd, "w", encoding="utf-8") as file:
                file.write(self.to_json())
            os.chmod(temp, mode)
            os.replace(temp, target)
        except BaseException:
            os.unlink(temp)
            raise

    @classmethod
    def load(cls, path: str | os.PathLike[str]) -> SavedSettings:
        """Reads settings that `save` wrote.

        Raises:
            FileNotFoundError: No file is at `path`.
            ValueError: The file is not a settings record, or its
                `schema_version` is unsupported.
        """
        with open(path, encoding="utf-8") as file:
            return cls.from_json(file.read())

    def summary(self) -> str:
        """What analysis will read, as aligned plain-text lines for `print`.

        Each geo list gives the count and at most 30 geos, wrapped at 88
        characters, and the times are in UTC. The aggregation shows only when
        saved, and the switched geos only when there are any. The inference
        line gives the level and sides, then the saved engines, headline
        first. The record's versions stay in `to_json()`.
        """
        spec = self.specification
        estimator = spec.get("estimator")
        objective = spec.get("selection_objective")
        if estimator is None:
            chosen = "not saved; analysis chooses by rolling-origin cross-validation"
        elif objective is not None:
            chosen = f"{estimator}, chosen by {objective}"
        elif spec.get("estimator_default") is True:
            chosen = (
                f"{estimator}, the default; analysis chooses by rolling-origin "
                "cross-validation"
            )
        else:
            chosen = str(estimator)
        rows: list[tuple[str, str | tuple[str, ...]]] = [
            ("Intervention", self.intervention.value),
            ("Holdout geos", _geo_list(self.holdout_geos)),
            (
                "Exposed geos",
                "not saved; ALL_OTHER_GEOS uses every panel geo outside the holdout"
                if self.exposed_geos is None
                else _geo_list(self.exposed_geos),
            ),
            (
                "Start / end",
                f"{_utc(self.start_time)} to {_utc(self.end_time)} UTC (end exclusive)",
            ),
            ("Estimator", chosen),
        ]
        aggregation = spec.get("aggregation_method")
        if aggregation is not None:
            rows.append(("Aggregation", str(aggregation)))
        rows.append(("Inference", _inference_text(spec)))
        if self.switched_geos:
            switched = (*_geo_list(self.switched_geos), "(left out of the analysis)")
            rows.append(("Switched geos", switched))
        rows.append(("Study ID", self.study_id or "not submitted"))
        if self.canceled_time is not None:
            rows.append(("Stopped", f"{_utc(self.canceled_time)} UTC"))
        return _aligned(rows, min_width=_SUMMARY_LABEL_WIDTH)

    def __repr__(self) -> str:
        """`summary()`, so bare settings as a cell's last expression show it."""
        return self.summary()

    @classmethod
    def from_dict(cls, record: Mapping[str, Any]) -> SavedSettings:
        """Reads `to_dict` output; `exposed_geos`, `switched_geos`, `study_id`,
        `canceled_time` and `timezone` may be absent.

        Raises:
            ValueError: An unknown or missing field, or an unsupported
                `schema_version`.
        """
        record = _check_keys(
            "the record",
            record,
            _RECORD_KEYS,
            sorted(_RECORD_KEYS - _OPTIONAL_RECORD_KEYS),
        )
        return cls(
            schema_version=record["schema_version"],
            package_versions=record["package_versions"],
            holdout_geos=record["holdout_geos"],
            start_time=_from_unix("start_time", record["start_time"]),
            end_time=_from_unix("end_time", record["end_time"]),
            intervention=record["intervention"],
            specification=record["specification"],
            exposed_geos=record.get("exposed_geos"),
            switched_geos=record.get("switched_geos", ()),
            study_id=record.get("study_id"),
            canceled_time=(
                None
                if record.get("canceled_time") is None
                else _from_unix("canceled_time", record["canceled_time"])
            ),
            timezone=record.get("timezone"),
        )

    @classmethod
    def from_json(cls, text: str) -> SavedSettings:
        return cls.from_dict(json.loads(text))

    @classmethod
    def from_design(
        cls, design: GeoDesignResult, *, start_time: datetime, end_time: datetime
    ) -> SavedSettings:
        """Settings for a designed study: its holdout and exposed geos,
        intervention and specification, with the study's start and end.

        Saving the exposed arm keeps the geos the design left out, whether
        excluded or without training volume, out of the analysis too. Geos
        that mix known levels warn: analysis will need `allow_mixed_levels`.
        A holdout of more than 5,000 geos, Meta's limit on one study as of
        December 2026, warns; `validate=True` checks the current limit.

        Args:
            design: A `design_geo_study` result with status "assigned" whose geo IDs
                are strings.
            start_time: Study start, timezone-aware, in whole seconds.
            end_time: Study end, after `start_time`, in the same form.

        Returns:
            The settings.

        Raises:
            ValueError: The design did not produce an assignment, or a time
                fails a `SavedSettings` check.
            TypeError: The design's geo IDs are not strings, or a time is not
                a datetime.
        """
        if design.assignment_status != "assigned":
            raise ValueError(
                f"the design has no assignment ({design.assignment_status}: "
                f"{design.assignment_reason})."
            )
        holdout = [geo for geo in design.holdout_geos if isinstance(geo, str)]
        exposed = [geo for geo in design.exposed_geos if isinstance(geo, str)]
        if len(holdout) + len(exposed) != len(design.holdout_geos) + len(
            design.exposed_geos
        ):
            raise TypeError("the design's geo IDs must be strings to save settings.")
        _warn_mixed_for_analysis([*holdout, *exposed])
        _warn_large_holdout(design.intervention, holdout)
        return cls(
            holdout_geos=holdout,
            start_time=start_time,
            end_time=end_time,
            intervention=design.intervention,
            specification=design.specification,
            exposed_geos=exposed,
        )

    @classmethod
    def from_holdout(
        cls,
        *,
        holdout_geos: Sequence[str],
        start_time: datetime,
        end_time: datetime,
        intervention: InterventionName,
        exposed_geos: Sequence[str] | None = None,
    ) -> SavedSettings:
        """Settings for a study that started without a GeoLift design,
        including one run outside Meta.

        To evaluate a holdout you chose before declaring it, design it with
        `GeoDesignConfig(holdout_geos=...)` and use `from_design` instead.
        Geos that mix known levels warn: analysis will need
        `allow_mixed_levels`. A holdout of more than 5,000 geos, Meta's limit
        on one study as of December 2026, warns; `validate=True` checks the
        current limit. The specification here takes the design
        defaults, a 95% two-sided interval, and saves no estimator, so `analyze_geo_study` chooses one by
        rolling-origin cross-validation.

        Args:
            holdout_geos: The holdout geo IDs.
            start_time: Study start, timezone-aware, in whole seconds.
            end_time: Study end, after `start_time`, in the same form.
            intervention: As in `SavedSettings`.
            exposed_geos: The exposed arm, if known.

        Returns:
            The settings.

        Raises:
            ValueError: A value fails a `SavedSettings` check.
            TypeError: The holdout is not a list of strings, or a time is not
                a datetime.

        Examples:
            >>> from dataclasses import replace
            >>> from datetime import datetime
            >>> from zoneinfo import ZoneInfo
            >>> from geolift import Intervention, SavedSettings
            >>> pacific = ZoneInfo("America/Los_Angeles")
            >>> settings = SavedSettings.from_holdout(
            ...     holdout_geos=["geo_03", "geo_07"],
            ...     start_time=datetime(2026, 2, 20, tzinfo=pacific),  # midnight
            ...     end_time=datetime(2026, 3, 5, 12, tzinfo=pacific),  # noon
            ...     intervention=Intervention.GO_DARK,
            ... )
            >>> settings.holdout_geos, settings.specification["estimator"]
            (('geo_03', 'geo_07'), None)

            The study ran a week longer than planned:

            >>> extended = datetime(2026, 3, 12, 12, tzinfo=pacific)  # noon
            >>> settings = replace(settings, end_time=extended)
            >>> SavedSettings.from_json(settings.to_json()) == settings
            True
        """
        _warn_mixed_for_analysis([*holdout_geos, *(exposed_geos or ())])
        _warn_large_holdout(intervention, holdout_geos)
        return cls(
            holdout_geos=holdout_geos,
            start_time=start_time,
            end_time=end_time,
            intervention=Intervention(intervention),
            specification={
                "estimator": None,
                "confidence_level": 0.95,
                "ci_tails": "two",
            },
            exposed_geos=exposed_geos,
        )

    @classmethod
    def from_study(
        cls,
        study: GeoStudy,
        *,
        intervention: InterventionName,
        exposed_geos: Sequence[str] | None = None,
    ) -> SavedSettings:
        """Settings for a study already declared on Meta, such as one declared
        outside GeoLift: its holdout geos, start, end and ID, with the
        `from_holdout` defaults. Keeping the ID lets `read_geo_study` and
        `update_geo_study` work on it.

        A canceled study ends at its `canceled_time`, as in
        `reconcile_settings`. Meta's record holds only the current holdout, so
        geos that switched arms after the start cannot be read from it. Nor does
        it hold the timezone of the study's days: set it with
        `dataclasses.replace(settings, timezone=...)`, or the analysis assumes US
        Pacific.

        Args:
            study: The study, from `read_geo_study`.
            intervention: As in `SavedSettings`.
            exposed_geos: The exposed arm, if known.

        Returns:
            The settings.

        Raises:
            ValueError: The study was canceled before it started, or a value
                fails a `SavedSettings` check.

        Warns:
            Warning: The study was last updated after its start, so
                if its holdout changed then, the geos that switched arms must
                be added with `dataclasses.replace(settings,
                switched_geos=...)`.
        """
        if study.updated_time > study.start_time:
            warnings.warn(
                f"study {study.study_id} was last updated {study.updated_time}, "
                f"after its start {study.start_time}; if its holdout changed "
                "then, the geos that switched arms cannot be read from Meta, so "
                "add them with `dataclasses.replace(settings, switched_geos=...)`.",
                SCMToolsWarning,
                stacklevel=2,
            )
        settings = cls.from_holdout(
            holdout_geos=study.holdout_geos,
            start_time=study.start_time,
            end_time=study.analysis_end(),
            intervention=intervention,
            exposed_geos=exposed_geos,
        )
        return replace(settings, study_id=study.study_id)
