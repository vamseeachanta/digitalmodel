# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Straight-section supports need a first curved roller at the curve start (#7300).

The vessel builder writes the firing-line supports at ``rollers[0].z_offset``.
``slay_stinger`` rewrites each curved roller's z offset so that the generator's
vertical offset lands on the source path-normal position. For a first roller at
the curve start (theta = 0) the rewrite leaves the offset unchanged; for a
first roller after the curve start it does not, and the straight-section
supports would move with it. Review thread r5060832364 on #8526.
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems import pipelay_cases

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pipelay_installation"


def _catalogue_without_curve_start_support(tmp_path):
    copy = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    (row,) = [r for r in data["records"] if r["id"] == "e01-simple-stinger"]
    supports = row["support_path"]["supports"]
    straight = row["stinger"]["straight_length_m"]
    row["support_path"]["supports"] = [s for s in supports if s["arc_length_m"] != straight]
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return copy


def test_straight_supports_with_first_roller_after_curve_start_are_refused(tmp_path):
    copy = _catalogue_without_curve_start_support(tmp_path)
    with pytest.raises(ValueError, match="first curved roller is not at the curve start"):
        pipelay_cases.slay_stinger("e01-simple-stinger", copy)


def test_e01_first_roller_at_curve_start_keeps_its_offset():
    block = pipelay_cases.slay_stinger("e01-simple-stinger")
    first = block["stinger"]["rollers"][0]
    assert first["arc_length"] == pytest.approx(0.0, abs=1e-12)
    assert first["z_offset"] == pytest.approx(1.0, abs=1e-12)
