"""The worked example of docs/domains/mooring/berth-stiffness.md reproduces its table."""

import importlib.util
import sys
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[3] / "examples" / "mooring" / "berth_stiffness_ropes.py"


@pytest.fixture(scope="module")
def example():
    spec = importlib.util.spec_from_file_location("berth_stiffness_ropes_example", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module.compute()


def test_pretension_balances_at_the_target_for_every_pair(example):
    balance, pull, _ = example
    assert list(balance.percent_mbl.values()) == pytest.approx([7.0] * 6, abs=1e-6)
    assert balance.load.along_kn == pytest.approx(0.0, abs=1e-6)
    assert pull == pytest.approx(592.34, abs=0.01)


def test_table_values(example):
    rows = {r.name: r for r in example[2]}
    # name: surge, sway, yaw (kN/m, kN/m, kNm/rad), periods surge, sway, yaw (s), sway with fenders, T sway, T yaw.
    # Line stiffness is the tangent EA / L0 at the 7 % pretension, about 2.2 % above EA / L for PP/PET.
    expected = {
        "PP/PET 65 t": (209.32, 292.76, 1890800, 120.51, 130.35, 70.33, 4292.8, 34.04, 41.24),
        "PP/PET 80 t": (245.71, 343.15, 2216856, 111.23, 120.40, 64.95, 4343.1, 33.84, 40.07),
        "HMPE 80 t with tail": (943.75, 1219.30, 7768558, 56.75, 63.87, 34.70, 5219.3, 30.87, 28.67),
        "HMPE 80 t, no tail": (1855.86, 2630.76, 16945524, 40.47, 43.48, 23.49, 6630.8, 27.39, 21.33),
    }
    for name, want in expected.items():
        r = rows[name]
        got = (
            r.surge, r.sway, r.yaw, r.period_surge, r.period_sway, r.period_yaw,
            r.sway_with_fenders, r.period_sway_with_fenders, r.period_yaw_with_fenders,
        )
        assert got == pytest.approx(want, rel=1e-3), name


def test_hmpe_lines_are_flagged_as_estimates(example):
    # Hyper XII takes the AmSteel-Blue stretch; Survitec gives no PP/PET stretch at 10 % MBL, so all four are flagged.
    flags = {r.name: r.ea_estimate for r in example[2]}
    assert flags == {
        "PP/PET 65 t": True,
        "PP/PET 80 t": True,
        "HMPE 80 t with tail": True,
        "HMPE 80 t, no tail": True,
    }
