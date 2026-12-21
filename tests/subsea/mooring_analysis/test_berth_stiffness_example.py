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
    # name: surge, sway, yaw (kN/m, kN/m, kNm/rad), periods surge, sway, yaw (s), sway with fenders, T sway, T yaw
    expected = {
        "PP/PET 65 t": (204.86, 286.42, 1849953, 121.81, 131.79, 71.10, 4286.4, 34.07, 41.43),
        "PP/PET 80 t": (239.98, 335.01, 2164441, 112.55, 121.85, 65.74, 4335.0, 33.87, 40.28),
        "HMPE 80 t with tail": (1176.41, 1470.57, 9325890, 50.83, 58.16, 31.67, 5470.6, 30.15, 26.90),
        "HMPE 80 t, no tail": (3896.64, 5530.47, 35614768, 27.93, 29.99, 16.21, 9530.5, 22.85, 15.44),
    }
    for name, want in expected.items():
        r = rows[name]
        got = (
            r.surge, r.sway, r.yaw, r.period_surge, r.period_sway, r.period_yaw,
            r.sway_with_fenders, r.period_sway_with_fenders, r.period_yaw_with_fenders,
        )
        assert got == pytest.approx(want, rel=1e-3), name


def test_hmpe_lines_are_flagged_as_estimates(example):
    flags = {r.name: r.ea_estimate for r in example[2]}
    assert flags == {
        "PP/PET 65 t": False,
        "PP/PET 80 t": False,
        "HMPE 80 t with tail": True,
        "HMPE 80 t, no tail": True,
    }
