#!/usr/bin/env python3
# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Check the Holtrop-Mennen code against its published example (issue 2020).

Run from the checkout: PYTHONPATH=src uv run python
scripts/validation/reproduce_holtrop_discrepancy.py
The report also breaks down the two hulls of the issue. Their dimensions come
from the issue and have no published resistance, so none is given.
"""

import hashlib
import json
import math
from pathlib import Path

import yaml

from digitalmodel.naval_architecture import holtrop_mennen as hm
from digitalmodel.naval_architecture import holtrop_coefficients as hc
from digitalmodel.naval_architecture import holtrop_diagnostics as hd


ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / "tests/fixtures/test_vectors/naval_architecture/holtrop_mennen.yaml"

_BARE = {"cstern": 0, "speed_ms": 7.72, "abt": 0.0, "hb": 0.0, "at": 0.0}
ISSUE_HULLS = {
    "series60_cb060": {
        "lwl": 121.92, "beam": 16.26, "draft": 6.50, "tf": 6.50, "cb": 0.60,
        "cm": 0.977, "cwp": 0.70, "cp": 0.614, "lcb_pct": -2.02, **_BARE,
    },
    "tanker_cb080": {
        "lwl": 205.0, "beam": 32.0, "draft": 12.0, "tf": 12.0, "cb": 0.80,
        "cm": 0.995, "cwp": 0.88, "cp": 0.804, "lcb_pct": -0.5, **_BARE,
    },
}


def compare_hulls(speed=None, froude=None):
    """Break down both issue hulls at one speed or at one Froude number."""
    rows = {}
    for name, inputs in ISSUE_HULLS.items():
        v = speed if froude is None else froude * math.sqrt(hc.G * inputs["lwl"])
        rows[name] = hd.diagnose({"id": name, "inputs": inputs}, v)
    fine, full = rows["series60_cb060"], rows["tanker_cb080"]
    return {
        "speed_ms": speed,
        "froude_number": froude,
        "rows": [fine, full],
        "tanker_relative_to_series60_pct": 100 * (full["ct"] / fine["ct"] - 1),
    }


def build_report():
    """Return the published comparison and the breakdown of the issue hulls."""
    fixture = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
    paths = [
        FIXTURE,
        Path(hm.__file__),
        Path(hc.__file__),
        Path(hd.__file__),
        Path(__file__),
    ]
    return {
        "purpose": "issue-2020 check against the published worked example",
        "references": fixture["references"],
        "published_example": {
            case["id"]: hd.compare_published(case) for case in fixture["test_cases"]
        },
        "source_sha256_basis": "UTF-8 text with newlines normalized to LF",
        "source_sha256": {
            path.relative_to(ROOT).as_posix(): hashlib.sha256(
                path.read_text(encoding="utf-8").encode("utf-8")
            ).hexdigest()
            for path in paths
        },
        "constants": {"rho_kg_m3": hc.RHO_SW, "nu_m2_s": hc.NU_SW, "g_m_s2": hc.G},
        "ct_normalization": "RT / (0.5 * rho * V^2 * S); S is Holtrop-regression wetted surface, not mesh S",
        "fixed_speed": [compare_hulls(speed=v) for v in (5.0, 6.0, 7.0, 7.72, 8.0, 9.0)],
        "common_froude": [compare_hulls(froude=fn) for fn in (0.15, 0.20, 0.25, 0.30)],
    }


if __name__ == "__main__":
    print(json.dumps(build_report(), indent=2, allow_nan=False))
