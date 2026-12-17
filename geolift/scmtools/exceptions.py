# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

"""Exception and warning classes the library raises and emits.

`Warning` and `Error` are named plainly so output reads "Warning: ...". They are
reached qualified (`geolift.Warning`) and kept out of `__all__`, so a star import
never shadows Python's built-in `Warning`. `SCMToolsWarning` and `SCMToolsError`
are aliases kept for existing code; library modules use them so that none
shadows the built-in either.

What a direct call warns, and the errors it raises with a message the package wrote,
start with the package's tag, "SCMTools: " or "GeoLift: ", so a warning reads
"Warning: SCMTools: ...". Errors Python or a library raises pass through untagged, and
text the library stores, such as notes and summaries, stays untagged.
"""

from __future__ import annotations

import contextlib
import dis
import functools
import inspect
import os
import sys
import sysconfig
import warnings
from collections.abc import Callable
from types import FrameType
from typing import Any, TypeVar

_T = TypeVar("_T")

# The tag of this package's warnings and errors: "GeoLift" in the copy the GeoLift
# package vendors (`geolift.scmtools`), so nothing in it says SCMTools.
_PACKAGE_TAG: str = "GeoLift" if __name__.startswith("geolift.") else "SCMTools"
_TAGS: tuple[str, ...] = ("SCMTools: ", "GeoLift: ")
_ROOT: str = os.path.dirname(os.path.abspath(__file__))
# Code in these directories, at any depth below a package root, calls the package
# like a user.
_CALLER_DIRS_SET: frozenset[str] = frozenset({"tests", "benchmarks", "examples"})
# Frames to look through for the real caller: the standard library (e.g.
# `dataclasses.replace`) and generated code such as dataclass `__init__`.
_PASS_THROUGH: tuple[str, ...] = (
    os.path.abspath(sysconfig.get_paths()["stdlib"]) + os.sep,
    "<",
)


def _untagged(text: str) -> str:
    """`text` without the package tag a direct call added."""
    for tag in _TAGS:
        if text.startswith(tag):
            return text[len(tag) :]
    return text


class Error(Exception):
    """Base class for errors the library raises on purpose."""


class NumericalError(Error, RuntimeError, ValueError):
    """A solver or linear system failed numerically, e.g. did not converge.

    An inference refit that raises it is redrawn or left out rather than failing
    the fit. It is also a `RuntimeError` and a `ValueError`, so code catching
    either still catches it.
    """


class Warning(RuntimeWarning):  # noqa: A001
    """Base class for the library's warnings.

    A `RuntimeWarning`, not a `UserWarning`, because some notebook environments
    ignore every `UserWarning`. Its message starts with "SCMTools: " unless it
    already carries a tag.
    """

    def __init__(self, *args: object) -> None:
        if args and isinstance(args[0], str) and not args[0].startswith(_TAGS):
            args = (f"{_PACKAGE_TAG}: {args[0]}", *args[1:])
        super().__init__(*args)


class InferenceWarning(Warning):
    """An inference engine was dropped, fell back, or failed during a fit."""


SCMToolsError = Error
SCMToolsWarning = Warning

_TAGGED_ERRORS: tuple[type[BaseException], ...] = (ValueError, TypeError, Error)


def _inside(filename: str, roots: tuple[str, ...]) -> bool:
    path = os.path.abspath(filename)
    return any(
        path.startswith(root + os.sep)
        and _CALLER_DIRS_SET.isdisjoint(path[len(root) + 1 :].split(os.sep)[:-1])
        for root in roots
    )


def _direct(frame: FrameType | None, roots: tuple[str, ...]) -> bool:
    """Whether the first caller outside the standard library is outside `roots`."""
    while frame is not None and frame.f_code.co_filename.startswith(_PASS_THROUGH):
        frame = frame.f_back
    return frame is None or not _inside(frame.f_code.co_filename, roots)


def _raised_inside(exc: BaseException, roots: tuple[str, ...]) -> bool:
    """Whether a `raise` statement in the package raised `exc`, so its message is the
    package's: an error Python or a library raised on a package line is not. An
    error raised outside Python, such as by scmrust's Rust core, says which in
    `_own`."""
    own = getattr(exc, "_own", None)
    if isinstance(own, bool):
        return own
    tb = exc.__traceback__
    while tb is not None and tb.tb_next is not None:
        tb = tb.tb_next
    if tb is None or not _inside(tb.tb_frame.f_code.co_filename, roots):
        return False
    return any(
        instruction.offset == tb.tb_lasti and instruction.opname == "RAISE_VARARGS"
        for instruction in dis.get_instructions(tb.tb_frame.f_code)
    )


def _wrap(
    func: Callable[..., Any], tag: str, roots: tuple[str, ...], capture: bool
) -> Callable[..., Any]:
    @functools.wraps(func)
    def call(*args: Any, **kwargs: Any) -> Any:
        if not _direct(sys._getframe(1), roots):
            return func(*args, **kwargs)
        caught: list[warnings.WarningMessage] | None = None
        try:
            with (
                warnings.catch_warnings(record=True)
                if capture
                else contextlib.nullcontext()
            ) as caught:
                if capture:
                    warnings.simplefilter("always")
                return func(*args, **kwargs)
        except _TAGGED_ERRORS as exc:
            text = exc.args[0] if exc.args else None
            if isinstance(text, str) and (
                text.startswith(_TAGS) or _raised_inside(exc, roots)
            ):
                exc.args = (f"{tag}: {_untagged(text)}", *exc.args[1:])
            raise
        finally:
            for warning in caught or ():
                if issubclass(warning.category, Warning):
                    text = f"{tag}: {_untagged(str(warning.message))}"
                    warnings.warn(text, warning.category, stacklevel=2)
                else:
                    warnings.warn(warning.message, stacklevel=2)

    call._call_boundary = tag  # pyrefly: ignore[missing-attribute]
    return call


def _wrap_class(cls: type, tag: str, roots: tuple[str, ...], capture: bool) -> None:
    seen: set[str] = set()
    for klass in cls.__mro__[:-1]:
        module = sys.modules.get(klass.__module__)
        ours = _inside(getattr(module, "__file__", None) or "<", roots)
        for name, attr in vars(klass).items():
            if name in seen or (name.startswith("_") and name != "__init__"):
                continue
            seen.add(name)
            func = getattr(attr, "__func__", attr)
            if not ours or not inspect.isfunction(func):
                continue
            if getattr(func, "_call_boundary", None) == tag:
                continue
            wrapped = _wrap(func, tag, roots, capture)
            setattr(cls, name, type(attr)(wrapped) if func is not attr else wrapped)


def _call_boundary(
    tag: str, *roots: str, capture_warnings: bool = False
) -> Callable[[Any], Any]:
    """A decorator for the functions and classes users call directly.

    When the caller is outside the package roots (this package's and `roots`), a
    `ValueError`, `TypeError` or `Error` a `raise` statement inside them raised leaves
    with `tag` at the start of its message, replacing another package's tag. With
    `capture_warnings`, the package's warnings are re-emitted at the caller with
    `tag`, and every other warning unchanged. A class gets its `__init__` and
    every public method, inherited ones included, wrapped."""
    all_roots = (_ROOT, *(os.path.abspath(root) for root in roots))

    def decorate(obj: Any) -> Any:
        if isinstance(obj, type):
            _wrap_class(obj, tag, all_roots, capture_warnings)
            return obj
        return _wrap(obj, tag, all_roots, capture_warnings)

    return decorate


_SCMTOOLS_CALLS: Callable[[Any], Any] = _call_boundary(
    _PACKAGE_TAG, capture_warnings=True
)


def _boundary(obj: _T) -> _T:
    """`obj` with what a direct call warns or raises starting "SCMTools: "."""
    return _SCMTOOLS_CALLS(obj)


__all__ = ["InferenceWarning", "NumericalError"]
