"""Hand checks for the damaged-state pile FOS summary (#3840 item 4).

FOS = axial compression capacity / axial compression load, per pile. The
capacity comes from geotechnical.pile_capacity; the required FOS is a caller
value with its source, never a module default.
"""

import datetime
import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity
from digitalmodel.geotechnical.pile_axial_cases import TENSION_SOURCE
from digitalmodel.technical_safety.pile_fos_summary import (
    summarise_pile_fos,
    summarise_pile_tension_fos,
)

SOURCE = "synthetic required FOS for the test, not a code value"


def _capacity():
    # D 1.0 m, L 20 m, Su 50 kPa, sigma_v' 100 kPa, closed tip, Nc 9:
    # psi = 0.5, alpha = 0.5 x 0.5^-0.5 = 0.70711; f = 35.355 kPa;
    # shaft = pi x 1.0 x 20 x 35.355 = 2221.44 kN; tip = 9 x 50 x pi / 4 = 353.43 kN; total 2574.87 kN.
    return alpha_method_capacity(1.0, 20.0, 50.0, 100.0, tip_condition="closed")


def _hand_capacity_kn():
    alpha = 0.5 * 0.5 ** -0.5
    return math.pi * 20.0 * alpha * 50.0 + 9.0 * 50.0 * math.pi / 4.0


def test_capacity_hand_value():
    assert _capacity().total_capacity_kn == pytest.approx(_hand_capacity_kn(), rel=1e-12)
    assert round(_hand_capacity_kn(), 1) == 2574.9


def test_governing_pile_and_piles_below_required():
    cap = _capacity()
    s = summarise_pile_fos({"A1": 1000.0, "A2": 1500.0, "B1": 1287.4},
                           {"A1": cap, "A2": cap, "B1": cap},
                           required_fos=2.0, required_fos_source=SOURCE)
    q = _hand_capacity_kn()
    assert [r.pile_id for r in s.rows] == ["A1", "A2", "B1"]
    assert s.rows[0].fos == pytest.approx(q / 1000.0, rel=1e-12)
    assert s.governing_id == "A2"
    assert s.governing_fos == pytest.approx(q / 1500.0, rel=1e-12)  # 1.717
    # B1 at 2574.87 / 1287.4 = 2.0001 is just above the required 2.0 and passes.
    assert s.below_required_ids == ("A2",)
    assert s.status == "below_required"
    assert s.margin == pytest.approx(q / 1500.0 - 2.0, rel=1e-12)
    assert s.required_fos_source == SOURCE
    assert "A2" in s.note and "1.717" in s.note


def test_fos_equal_to_required_passes_and_plain_capacity_in_kn():
    s = summarise_pile_fos([("P1", 500.0), ("P2", 250.0)], {"P1": 1000.0, "P2": 1000.0},
                           required_fos=2.0, required_fos_source=SOURCE)
    assert s.governing_id == "P1" and s.governing_fos == 2.0
    assert s.status == "meets_required" and s.below_required_ids == ()
    assert s.margin == 0.0


def test_ties_are_reported_in_input_order():
    s = summarise_pile_fos({"P1": 500.0, "P2": 500.0}, {"P1": 1000.0, "P2": 1000.0},
                           required_fos=1.5, required_fos_source=SOURCE)
    assert s.governing_ids == ("P1", "P2") and "tied with P2" in s.note


NAN, INF = float("nan"), float("inf")


@pytest.mark.parametrize("loads, caps, kw", [
    ({}, {}, {}),                                                 # nothing to summarise
    ({"P1": -100.0}, {"P1": 1000.0}, {}),                         # tension: not established
    ({"P1": 0.0}, {"P1": 1000.0}, {}),                            # unloaded pile
    ({"P1": NAN}, {"P1": 1000.0}, {}),
    ({"P1": True}, {"P1": 1000.0}, {}),
    ({"P1": 100.0}, {"P1": INF}, {}),
    ({"P1": 100.0}, {"P1": 0.0}, {}),
    ({"P1": 100.0}, {}, {}),                                      # capacity missing
    ({"P1": 100.0}, {"P1": 1000.0, "P9": 1000.0}, {}),            # capacity for no load
    ({"P1": 100.0}, {"P1": "1000"}, {}),
    ({"P1": 100.0}, {"P1": 1000.0}, {"required_fos": 0.0}),
    ({"P1": 100.0}, {"P1": 1000.0}, {"required_fos": NAN}),
    ({"P1": 100.0}, {"P1": 1000.0}, {"required_fos_source": " "}),
    ([("P1", 100.0), ("P1", 200.0)], {"P1": 1000.0}, {}),         # repeated id
])
def test_bad_inputs_are_refused(loads, caps, kw):
    args = {"required_fos": 2.0, "required_fos_source": SOURCE, **kw}
    with pytest.raises(ValueError):
        summarise_pile_fos(loads, caps, **args)


def test_required_fos_has_no_default():
    with pytest.raises(TypeError):
        summarise_pile_fos({"P1": 100.0}, {"P1": 1000.0})


# Tension piles (#3840 item 4): FOS = caller tension capacity / tension load [kN].


def test_tension_fos_by_hand_and_governing_pile():
    s = summarise_pile_tension_fos({"B1": 400.0, "B2": 900.0}, {"B1": 1200.0, "B2": 1350.0},
                                   required_fos=2.0, required_fos_source=SOURCE)
    # 1200 / 400 = 3.0 and 1350 / 900 = 1.5 < 2.0.
    assert [r.fos for r in s.rows] == [pytest.approx(3.0), pytest.approx(1.5)]
    assert s.governing_id == "B2" and s.below_required_ids == ("B2",)
    assert s.status == "below_required" and s.margin == pytest.approx(-0.5)
    assert s.loading == "tension"
    assert "in tension" in s.note
    assert s.rows[0].capacity_basis == "caller tension capacity [kN]"


def test_compression_summary_keeps_its_loading_label():
    s = summarise_pile_fos({"A1": 100.0}, {"A1": 300.0}, required_fos=2.0,
                           required_fos_source=SOURCE)
    assert s.loading == "compression"


def _hand_shaft_kn():
    # Shaft friction only: pi x 1.0 x 20 x 0.70711 x 50 = 2221.44 kN (no 353.43 kN tip).
    return math.pi * 20.0 * (0.5 * 0.5 ** -0.5) * 50.0


def test_pile_capacity_result_gives_shaft_friction_only_in_tension():
    # API RP 2A-WSD 21st ed., pullout clause (locator assumed): pullout capacity not
    # above Qf (#3840, #7316, #7427 after-merge read).
    cap = alpha_method_capacity(1.0, 20.0, 50.0, 100.0, tip_condition="closed")
    assert round(_hand_shaft_kn(), 2) == 2221.44
    s = summarise_pile_tension_fos({"B1": 1000.0, "B2": 1200.0}, {"B1": cap, "B2": cap},
                                   required_fos=2.0, required_fos_source=SOURCE)
    row = s.rows[0]
    assert row.capacity_kn == pytest.approx(_hand_shaft_kn(), rel=1e-12)
    assert row.capacity_kn < cap.total_capacity_kn  # the end bearing is dropped
    assert row.fos == pytest.approx(2.22144, abs=1e-5)
    # B2: 2221.44 / 1200 = 1.851 < 2.0; with the 2574.87 kN total it would read 2.146.
    assert s.governing_id == "B2" and s.status == "below_required"
    assert s.governing_fos == pytest.approx(_hand_shaft_kn() / 1200.0, rel=1e-12)
    assert "no end bearing" in row.capacity_basis and TENSION_SOURCE in row.capacity_basis
    assert "6.4.1" not in row.capacity_basis
    assert any("pullout clause locator" in g and "assumed" in g for g in row.not_established)
    assert any("pile weight" in g for g in row.not_established)
    assert any("not established" in g for g in row.not_established)


def test_axial_capacity_result_gives_shaft_friction_only_in_tension():
    from digitalmodel.geotechnical.piles import axial_capacity

    layers = [{"type": "clay", "thickness_m": 20.0, "sigma_v_kpa": 100.0, "su_kpa": 50.0}]
    res = axial_capacity(1.0, 20.0, layers, tip_condition="closed")
    s = summarise_pile_tension_fos({"B1": 1000.0}, {"B1": res}, required_fos=2.0,
                                   required_fos_source=SOURCE)
    assert s.rows[0].capacity_kn == pytest.approx(res.skin_friction_kn, rel=1e-12)
    assert s.rows[0].capacity_kn == pytest.approx(_hand_shaft_kn(), rel=1e-9)


def _tension_case(direction="tension"):
    from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases

    profile = {"name": "clay-uniform", "status": "synthetic", "basis": "test, not a site",
               "type": "clay", "su_mudline_kpa": 50.0, "su_gradient_kpa_per_m": 0.0,
               "submerged_unit_weight_kn_m3": 5.0}
    case = expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                        soil_profiles=[profile], load_direction=direction,
                        tip_condition="closed")[0]
    return evaluate_case(case)


def test_pile_axial_cases_tension_result_is_accepted():
    res = _tension_case()
    s = summarise_pile_tension_fos({"B1": 500.0}, {"B1": res}, required_fos=2.0,
                                   required_fos_source=SOURCE)
    assert s.rows[0].capacity_kn == pytest.approx(res["skin_friction_kn"], rel=1e-12)
    assert s.rows[0].fos == pytest.approx(res["skin_friction_kn"] / 500.0, rel=1e-12)
    assert s.rows[0].not_established == tuple(res["not_established"])
    assert TENSION_SOURCE in s.rows[0].capacity_basis
    assert "6.4.1" not in s.rows[0].capacity_basis


def test_tension_mapping_rejects_compression_total():
    case = _tension_case()
    summary = summarise_pile_tension_fos({"B": 900.0}, {"B": case}, required_fos=2.0,
                                         required_fos_source=SOURCE)
    # 20 clay slices give 1587.899 kN on the shaft. The tip adds 353.429 kN.
    assert summary.governing_fos == pytest.approx(1.764332, abs=1e-6)
    assert summary.status == "below_required"
    case["total_capacity_kn"] = _tension_case("compression")["total_capacity_kn"]
    assert case["total_capacity_kn"] / 900 == pytest.approx(2.157031, abs=1e-6)
    with pytest.raises(ValueError, match="shaft"):
        summarise_pile_tension_fos({"B": 900.0}, {"B": case}, required_fos=2.0,
                                   required_fos_source=SOURCE)


@pytest.mark.parametrize("key", ["skin_friction_kn", "end_bearing_kn"])
@pytest.mark.parametrize("bad", ["missing", None, math.nan, False, -1.0])
def test_tension_mapping_requires_valid_shaft_and_bearing(key, bad):
    case = _tension_case()
    if bad == "missing":
        del case[key]
    else:
        case[key] = bad
    with pytest.raises(ValueError, match="shaft|end bearing"):
        summarise_pile_tension_fos({"B": 500.0}, {"B": case}, required_fos=2.0,
                                   required_fos_source=SOURCE)


def test_pile_axial_cases_compression_result_is_refused_for_tension():
    with pytest.raises(ValueError, match="compression"):
        summarise_pile_tension_fos({"B1": 500.0}, {"B1": _tension_case("compression")},
                                   required_fos=2.0, required_fos_source=SOURCE)


def test_caller_tension_value_has_no_gaps_listed():
    s = summarise_pile_tension_fos({"B1": 500.0}, {"B1": 1500.0}, required_fos=2.0,
                                   required_fos_source=SOURCE)
    assert s.rows[0].not_established == ()


@pytest.mark.parametrize("load", [-400.0, 0.0, float("nan"), True])
def test_tension_load_must_be_a_positive_magnitude(load):
    with pytest.raises(ValueError):
        summarise_pile_tension_fos({"B1": load}, {"B1": 1200.0}, required_fos=2.0,
                                   required_fos_source=SOURCE)


@pytest.mark.parametrize("tip", [200, math.nan])
def test_refuse_inconsistent_compression_total(tip):
    from digitalmodel.geotechnical.pile_capacity import PileCapacityResult

    # Shaft plus tip gives 1200 kN (FOS 1.2), or is unknown.
    capacity = PileCapacityResult(1800, 1000, tip, 0.5, 25)
    with pytest.raises(ValueError):
        summarise_pile_fos({"A": 1000}, {"A": capacity},
                           required_fos=1.5, required_fos_source=SOURCE)


# #7511 after-merge read, NOTE 2: the note must not state a false inequality.
# 1499.96 / 1000 = 1.49996 rounds to "1.5" at 4 significant digits, so the old
# note read "FOS 1.5 < 1.5".


@pytest.mark.parametrize(
    "cap, fn, expected",
    [
        (1499.96, summarise_pile_fos, "governs at FOS 1.49996 < 1.5."),
        (1500.04, summarise_pile_fos, "governs at FOS 1.50004 >= 1.5."),
        (1500.0, summarise_pile_fos, "governs at FOS 1.5 >= 1.5."),  # equal passes
        (1499.96, summarise_pile_tension_fos, "governs at FOS 1.49996 < 1.5."),
        (1717.0, summarise_pile_fos, "governs at FOS 1.717 >= 1.5."),  # 4 digits kept
    ],
)
def test_note_inequality_is_true(cap, fn, expected):
    s = fn({"P1": 1000.0}, {"P1": cap}, required_fos=1.5, required_fos_source=SOURCE)
    assert expected in s.note
    assert "FOS 1.5 < 1.5" not in s.note
    assert (s.status == "below_required") == (cap / 1000.0 < 1.5) == (" < " in s.note)


def test_required_fos_text_reads_back_as_the_value():
    # ":g" would print 1.4999999 as "1.5"; 1500 / 1000 = 1.5 >= 1.4999999.
    s = summarise_pile_fos({"P1": 1000.0}, {"P1": 1500.0},
                           required_fos=1.4999999, required_fos_source=SOURCE)
    assert "meet FOS 1.4999999;" in s.note and "FOS 1.5 >= 1.4999999." in s.note


@pytest.mark.parametrize(
    "bad",
    [
        None, np.True_, np.ma.masked, np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
        datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1), 1 + 0j,
        np.complex128(1.0), "1000", np.nan,
    ],
)
def test_other_bad_load_capacity_and_required_are_value_error(bad):
    for loads, caps, req in (({"P1": bad}, {"P1": 1000.0}, 2.0),
                             ({"P1": 100.0}, {"P1": bad}, 2.0),
                             ({"P1": 100.0}, {"P1": 1000.0}, bad)):
        with pytest.raises(ValueError):
            summarise_pile_fos(loads, caps, required_fos=req, required_fos_source=SOURCE)
        with pytest.raises(ValueError):
            summarise_pile_tension_fos(loads, caps, required_fos=req, required_fos_source=SOURCE)


@pytest.mark.parametrize("loads", [None, 100.0, "P1"])
def test_loads_not_pairs_is_value_error(loads):
    with pytest.raises(ValueError):
        summarise_pile_fos(loads, {"P1": 1000.0}, required_fos=2.0, required_fos_source=SOURCE)


def test_numpy_integer_and_decimal_inputs_are_read():
    s = summarise_pile_fos({"P1": np.int64(500)}, {"P1": Decimal("1000")},
                           required_fos=np.int32(2), required_fos_source=SOURCE)
    assert s.governing_fos == 2.0 and s.status == "meets_required"
