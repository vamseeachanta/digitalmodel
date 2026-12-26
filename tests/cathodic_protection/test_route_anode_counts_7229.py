"""Route-local anode counts go through the kernel (#7229 after-merge read).

``pipeline_cp.anode_spacing``, ``api_rp_1632.number_of_anodes`` and the mass
count of ``pipeline_anode_bank`` took ``math.ceil`` of a float quotient, so an
exact multiple could add an anode: 2.1 / 0.7 = 3.0000000000000004 gave 4.
They now count with ``kernel.anodes_for_current`` / ``kernel.anode_count``,
and refuse inputs outside their stated domain via ``common.validate``.
"""

from __future__ import annotations

import datetime
import math
import sys
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.cathodic_protection import api_rp_1632, pipeline_anode_bank, pipeline_cp

sys.path.insert(0, str(Path(__file__).resolve().parent))
from test_pipeline_anode_bank import _input as _bank_input  # noqa: E402

# Values outside every scalar domain: bool, NumPy bool, masked, NaN, None,
# timedelta, datetime, complex and text (TypeError or ValueError).
NON_REAL = [
    True, np.bool_(True), np.ma.masked, float("nan"), None,
    np.timedelta64(3, "s"), datetime.timedelta(seconds=3),
    np.datetime64("2026-01-01"), datetime.datetime(2026, 1, 1),
    1 + 0j, "10", "", float("inf"),
]
NON_REAL_IDS = ["bool", "np_bool", "masked", "nan", "none", "np_timedelta", "timedelta",
                "np_datetime", "datetime", "complex", "text", "empty_text", "inf"]


# ---------------------------------------------------------------------------
# pipeline_cp.anode_spacing
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    ("demand", "output", "expected"),
    [(2.1, 0.7, 3), (4.2, 0.6, 7)],
    ids=["2.1_over_0.7", "4.2_over_0.6"],
)
def test_anode_spacing_exact_multiple_adds_no_anode(demand, output, expected):
    # 2.1 / 0.7 = 3 and 4.2 / 0.6 = 7 exactly; 1000 / 3 = 333.3 m and
    # 1000 / 7 = 142.9 m lie inside the default 100-2000 m pitch band.
    result = pipeline_cp.anode_spacing(1000.0, demand, output)
    assert result.number_of_anodes == expected
    assert result.anode_spacing_m == pytest.approx(1000.0 / expected)
    assert result.current_per_anode_A == pytest.approx(output)


def test_anode_spacing_pitch_recount_adds_no_anode():
    # 13.5 A / 0.5 A = 27 anodes; pitch 7000 / 27 = 259.26 m; in floats
    # 7000 / (7000 / 27) = 27.000000000000004, which a plain ceil makes 28.
    result = pipeline_cp.anode_spacing(7000.0, 13.5, 0.5)
    assert result.number_of_anodes == 27
    assert result.anode_spacing_m == pytest.approx(7000.0 / 27)


def test_anode_spacing_real_excess_still_adds_an_anode():
    # One part in a million above 3 outputs needs a fourth anode.
    assert pipeline_cp.anode_spacing(1000.0, 2.1 * (1 + 1e-6), 0.7).number_of_anodes == 4


def test_anode_spacing_infeasible_message_uses_the_kernel_count():
    # 2.1 / 0.7 needs 3 anodes; a 500 m minimum pitch on 1000 m allows 2.
    with pytest.raises(ValueError, match=r"\(3 anodes needed\)"):
        pipeline_cp.anode_spacing(1000.0, 2.1, 0.7, min_spacing_m=500.0)


def test_anode_spacing_zero_demand_keeps_one_anode():
    result = pipeline_cp.anode_spacing(1000.0, 0.0, 0.7)
    assert (result.number_of_anodes, result.current_per_anode_A) == (1, 0.0)


def test_anode_spacing_accepts_numpy_and_decimal_reals():
    # float32 holds 0.5 exactly: 1.5 / 0.5 = 3 anodes, pitch 1000 / 3 = 333.3 m.
    # (np.float32(0.7) is 0.69999999, so 2.1 A would need a real fourth anode.)
    result = pipeline_cp.anode_spacing(
        np.int64(1000), np.float64(1.5), np.float32(0.5), np.int32(100), Decimal("2000")
    )
    assert result.number_of_anodes == 3


@pytest.mark.parametrize("position", range(5), ids=[
    "pipeline_length_m", "current_demand_A", "anode_current_output_A",
    "min_spacing_m", "max_spacing_m"])
@pytest.mark.parametrize("bad", NON_REAL, ids=NON_REAL_IDS)
def test_anode_spacing_refuses_non_real_inputs(position, bad):
    args = [1000.0, 2.0, 0.5, 100.0, 2000.0]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        pipeline_cp.anode_spacing(*args)


@pytest.mark.parametrize(("position", "bad"), [
    (0, 0.0), (0, -1.0), (1, -1.0), (1, -1e-300), (2, 0.0), (3, 0.0), (4, -5.0),
], ids=["zero_length", "negative_length", "negative_demand", "tiny_negative_demand",
        "zero_output", "zero_min_spacing", "negative_max_spacing"])
def test_anode_spacing_refuses_out_of_domain(position, bad):
    args = [1000.0, 2.0, 0.5, 100.0, 2000.0]
    args[position] = bad
    with pytest.raises(ValueError):
        pipeline_cp.anode_spacing(*args)


def test_anode_spacing_refuses_min_above_max_spacing():
    with pytest.raises(ValueError, match="max_spacing_m"):
        pipeline_cp.anode_spacing(1000.0, 2.0, 0.5, min_spacing_m=500.0, max_spacing_m=400.0)


# ---------------------------------------------------------------------------
# api_rp_1632.number_of_anodes
# ---------------------------------------------------------------------------

RHO, L, D = 10.0, 1.5, 0.05


def test_api_1632_exact_multiple_adds_no_anode():
    # Zinc: dE = |-1.10 - (-0.85)| = 0.25 V; R = 10/(2 pi 1.5)(ln(8*1.5/0.05) - 1)
    # = 1.061033 * 4.480639 = 4.754106 ohm; I_a = 0.25 / (2 * 4.754106) = 0.0262931 A.
    i_anode = api_rp_1632.current_per_anode("zinc", RHO, L, D)
    assert i_anode == pytest.approx(0.0262931, rel=1e-5)
    # Area for exactly 7 anodes at 10 mA/m2: 7 * I_a * 1000 / 10 = 18.405 m2;
    # in floats the quotient is 7.000000000000001, which a plain ceil makes 8.
    area = 7 * i_anode * 1000.0 / 10.0
    assert area == pytest.approx(18.405145, rel=1e-6)
    assert api_rp_1632.number_of_anodes(area, 10.0, "zinc", RHO, L, D) == 7


def test_api_1632_benchmark_unchanged_and_zero_demand():
    # 10 m2 at 21.5 mA/m2 = 0.215 A; 0.215 / 0.0262931 = 8.18 -> 9.
    assert api_rp_1632.number_of_anodes(10.0, 21.5, "zinc", RHO, L, D) == 9
    assert api_rp_1632.number_of_anodes(0.0, 21.5, "zinc", RHO, L, D) == 0


def test_api_1632_accepts_numpy_reals():
    args = (np.float64(10.0), np.int64(21), "zinc", np.int32(10), np.float32(1.5), np.float64(0.05))
    # 10 * 21 / 1000 = 0.21 A; 0.21 / 0.0262931 = 7.99 -> 8.
    assert api_rp_1632.number_of_anodes(*args) == 8


@pytest.mark.parametrize("position", [0, 1, 3, 4, 5], ids=[
    "surface_area_m2", "current_density_mA_m2", "rho", "L", "d"])
@pytest.mark.parametrize("bad", NON_REAL, ids=NON_REAL_IDS)
def test_api_1632_refuses_non_real_inputs(position, bad):
    args = [10.0, 21.5, "zinc", RHO, L, D]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        api_rp_1632.number_of_anodes(*args)


@pytest.mark.parametrize("bad", ["", "Zinc", " zinc", "copper", True, None, 1.0, b"zinc"],
                         ids=["empty", "case", "space", "unknown", "bool", "none", "float", "bytes"])
def test_api_1632_refuses_malformed_anode_type(bad):
    with pytest.raises((TypeError, ValueError), match="anode_type"):
        api_rp_1632.number_of_anodes(10.0, 21.5, bad, RHO, L, D)


@pytest.mark.parametrize(("L_m", "d_m"), [(0.0, D), (-1.5, D), (L, 0.0), (L, -0.05)],
                         ids=["zero_L", "negative_L", "zero_d", "negative_d"])
def test_api_1632_refuses_non_positive_dimensions(L_m, d_m):
    with pytest.raises(ValueError):
        api_rp_1632.number_of_anodes(10.0, 21.5, "zinc", RHO, L_m, d_m)


def test_api_1632_refuses_a_non_positive_dwight_resistance():
    # L = 0.01 m, d = 0.05 m: ln(8 * 0.01 / 0.05) - 1 = ln(1.6) - 1 = -0.53 < 0,
    # a negative resistance; main returned -1349 anodes.
    with pytest.raises(ValueError, match="8 L / d"):
        api_rp_1632.number_of_anodes(100.0, 20.0, "zinc", RHO, 0.01, 0.05)


# ---------------------------------------------------------------------------
# pipeline_anode_bank mass count
# ---------------------------------------------------------------------------


def test_bank_mass_count_exact_multiple_adds_no_anode(monkeypatch):
    # Required net mass 2.1 kg at 0.7 kg per anode is exactly 3 anodes.
    monkeypatch.setattr(pipeline_anode_bank.kernel, "anode_mass", lambda *args: 2.1)
    data = _bank_input()
    data.banks[0].anode.net_mass_kg = 0.7
    req = pipeline_anode_bank.design_anode_bank_cp(data).banks[0].anode_requirements
    assert req["required_mass_kg"] == 2.1
    assert req["count_by_mass"] == 3


def test_bank_mass_count_unchanged_for_the_fixture():
    # Fixture: 49.739 kg required at 100 kg per anode -> 1 anode.
    req = pipeline_anode_bank.design_anode_bank_cp(_bank_input()).banks[0].anode_requirements
    assert req["required_mass_kg"] == pytest.approx(49.739053, rel=1e-6)
    assert req["count_by_mass"] == 1


def _search_args():
    data = _bank_input()
    bank = data.banks[0]
    bases = [pipeline_anode_bank._side_basis(side, 20.0, "2019") for side in bank.sides]
    structure = pipeline_anode_bank._structure(bank.structure)
    total = structure
    return [bank, bases, structure, total, 49.7, 2, -1.05, -0.80]


@pytest.mark.parametrize("position", [4, 5, 6, 7],
                         ids=["required_mass", "max_count", "ea", "ep"])
@pytest.mark.parametrize("bad", NON_REAL, ids=NON_REAL_IDS)
def test_bank_search_refuses_non_real_scalars(position, bad):
    args = _search_args()
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        pipeline_anode_bank._search_requirements(*args)


@pytest.mark.parametrize(("position", "bad"), [(4, 0.0), (4, -1.0), (5, 0), (5, 2.5)],
                         ids=["zero_mass", "negative_mass", "zero_max_count", "fractional_max_count"])
def test_bank_search_refuses_out_of_domain(position, bad):
    args = _search_args()
    args[position] = bad
    with pytest.raises(ValueError):
        pipeline_anode_bank._search_requirements(*args)


def test_bank_search_accepts_numpy_integer_max_count():
    args = _search_args()
    args[5] = np.int64(2)
    assert pipeline_anode_bank._search_requirements(*args)["count_by_mass"] == math.ceil(49.7 / 100.0)
