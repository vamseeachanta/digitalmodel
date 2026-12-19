"""OrcaFlex rope fragment exports forces in kN, the SI model's force unit (#4354).

OrcaFlex's SI units system is m, te, s, kN (the convention of the #4339 export).
Before the fix the 220 mm polyester fragment wrote the half-breaking-load curve
point as 4,114,000 with no unit, which a kN model reads 1,000 times high.

Literals are hand-derived from the client's published fibre table, not from
the code under test:
  MBL  = 0.17 kN/mm^2 x 220^2 mm^2       = 8,228.0 kN
  EA   = 0.5 x 8,228.0 kN / 0.065         = 63,292.3 kN, stored rounded: 63,292
  curve = 0 to 100 % MBL in 10 % steps     = 0, 822.8, ..., 8,228.0 kN
"""

from __future__ import annotations

import pytest
import yaml

from digitalmodel.data_systems.data_procurement.mooring.database_clients.synthetic_rope_db_client import (
    SyntheticRopeDatabaseClient,
)


def _line(include_nonlinear: bool = True) -> dict:
    client = SyntheticRopeDatabaseClient()
    rope = client.get_synthetic_rope("polyester", 220)
    text = client.to_orcaflex_line_type(rope, include_nonlinear=include_nonlinear)
    return yaml.safe_load(text)["LineType"]


def test_220mm_polyester_breaking_load_in_kn():
    assert _line()["Minimum breaking load"] == pytest.approx(8228.0, abs=1e-9)


def test_220mm_polyester_ea_in_kn():
    assert _line()["EA"] == pytest.approx(63292.0, abs=1e-9)


def test_220mm_polyester_curve_in_kn():
    curve = _line()["NonlinearStiffness"]
    expected = [0.0, 822.8, 1645.6, 2468.4, 3291.2, 4114.0,
                4936.8, 5759.6, 6582.4, 7405.2, 8228.0]
    assert curve["Tension"] == pytest.approx(expected, rel=1e-12, abs=1e-9)
    # The half-breaking-load point named in the review: 4,114 kN, not 4,114,000.
    assert curve["Tension"][5] == pytest.approx(4114.0, abs=1e-9)
    assert curve["Extension"][5] == pytest.approx(6.5, rel=1e-12)


def test_linear_fragment_uses_the_same_force_unit():
    line = _line(include_nonlinear=False)
    assert line["EA"] == pytest.approx(63292.0, abs=1e-9)
    assert line["Minimum breaking load"] == pytest.approx(8228.0, abs=1e-9)
