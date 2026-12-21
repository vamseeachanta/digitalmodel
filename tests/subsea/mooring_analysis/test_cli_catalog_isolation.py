# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The design command must not write its line length into the material catalog.

Before the fix, ``design`` assigned ``length`` on the shared library object, so
a later in-process caller of ``CHAIN_R3_84MM`` saw the previous run's length
(#3319). All inputs are synthetic.
"""

import json
import math

import pytest
from click.testing import CliRunner

from digitalmodel.subsea.mooring_analysis import (
    CHAIN_R3_84MM,
    MOORING_MATERIALS,
    CatenaryAnalyzer,
    get_material,
)
from digitalmodel.subsea.mooring_analysis.cli import cli


def test_design_run_leaves_catalog_length_unspecified(tmp_path):
    output = tmp_path / "design.json"
    run = CliRunner().invoke(cli, [
        "design", "--system-type", "spread", "--water-depth", "100",
        "--wave-hs", "0", "--current-speed", "0", "--wind-speed", "0",
        "--output", str(output),
    ])
    assert run.exit_code == 0, run.output

    # Hand value of the default length: reach 400 - 20 = 380 m, rise
    # 100 - 10 = 90 m, (hypot(380, 90) + 380 + 90) / 2 = 430.256... m.
    expected_length = (math.sqrt(380.0**2 + 90.0**2) + 380.0 + 90.0) / 2
    reported = json.loads(output.read_text())["system"]["line_length"]
    assert reported == pytest.approx(expected_length, rel=1e-12)
    assert reported == pytest.approx(430.2562419, rel=1e-9)

    # The library record still marks its length as unspecified (0 m).
    assert get_material("chain_r3_84") is CHAIN_R3_84MM
    assert MOORING_MATERIALS["chain_r3_84"].length == 0.0

    # Consequence checked by value: with length unspecified there is no
    # lift-off test and the grounded length is max(0, 0 - s) = 0 m. A leaked
    # 430 m length would instead give 430.256 - 458.258 < 0, i.e. lift-off.
    # Synthetic span z = 100 m; H = w * 1000 m so a = 1000 m and
    # s = sqrt(100 * (100 + 2000)) = 458.258 m.
    w = CHAIN_R3_84MM.weight_water * 9.81 / 1000.0
    result = CatenaryAnalyzer(100.0).solve_catenary(CHAIN_R3_84MM, w * 1000.0, 100.0)
    assert result.arc_length == pytest.approx(math.sqrt(210000.0), rel=1e-12)
    assert result.grounded_length == 0.0
