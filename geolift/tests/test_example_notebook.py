# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

from __future__ import annotations

import contextlib
import io
import json
import re
import unittest
from importlib import resources
from pathlib import Path
from typing import Any
from unittest import mock

import plotly.graph_objects as go

# The notebook imports the released `geolift`; here that is this package.
_GEOLIFT_IMPORT = re.compile(r"^(\s*(?:from|import) )geolift\b", re.MULTILINE)
_GEOLIFT = __name__.rsplit(".", 2)[0]
_PACKAGE = __name__.rpartition(".")[0]  # this module's package (`__package__`)
_NOTEBOOK = "geolift_walkthrough.ipynb"


def _notebook() -> str:
    packaged = resources.files(_PACKAGE).joinpath(_NOTEBOOK)
    if packaged.is_file():
        return packaged.read_text()
    # The release ships the notebook in the package's `examples/`.
    return (Path(__file__).parents[1] / "examples" / _NOTEBOOK).read_text()


class WalkthroughNotebookTest(unittest.TestCase):
    def test_every_cell_runs_without_a_token(self) -> None:
        cells = json.loads(_notebook())["cells"]
        code = [c for c in cells if c["cell_type"] == "code"]
        # The notebook ships code only: secret scanning flags embedded image data.
        for c in code:
            self.assertEqual(c["outputs"], [])
            self.assertIsNone(c["execution_count"])
            # No ";" hides a cell's output; a call that only draws returns
            # nothing to print.
            self.assertIsNone(re.search(r";[ \t]*$", "".join(c["source"]), re.M))
        namespace: dict[str, Any] = {}
        with (
            mock.patch.object(go.Figure, "show"),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            for c in code:
                source = "".join(c["source"])
                exec(_GEOLIFT_IMPORT.sub(rf"\1{_GEOLIFT}", source), namespace)
        self.assertEqual(namespace["analysis"].status, "succeeded")
        self.assertIsNone(namespace["settings"].study_id)
