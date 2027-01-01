# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Welch and Reese (1972) stiff clay above the water table, static p-y (#7317).

Comparator: the equations of FHWA-SA-91-048 (COM624P manual, August 1993,
via ROSA P, reproduction subject to approval per p. 2)
pp. 324-326 (Eqs. 3.8-3.10) and pp. 336-338 (Eq. 3.27, step 5),
evaluated by hand here with ``math`` only. The soil and pile values are
assumed examples, not site data.
"""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.geotechnical.lateral_pile_cases import (
    DEFAULT_NUMERICS,
    _curves,
    load_py_methods,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.welch_reese_stiff_clay_py import (
    WelchReeseStiffClay,
    welch_reese_1972_stiff_clay_static_py,
)

# Assumed example: uniform c = 100 kPa, gamma = 18 kN/m3 (above the water
# table), eps50 = 0.005, b = 1 m, x = 3 m.
CLAY = WelchReeseStiffClay(su_kpa=100.0, unit_weight_kn_m3=18.0, eps50=0.005)
B = 1.0
X = 3.0
PU = min((3 + 18 * X / 100 + 0.5 * X / B) * 100 * B,  # Eq. 3.8, J = 0.5: 504 kN/m
         9 * 100 * B)                                # Eq. 3.9: 900 kN/m
Y50 = 2.5 * 0.005 * B                                # Eq. 3.10: 0.0125 m


def _hand(y):
    """Eq. 3.27 up to 16 y50, then p = pu (step 5)."""
    return PU if y >= 16 * Y50 else 0.5 * PU * (y / Y50) ** 0.25


GRID = (0.0, 1e-4, Y50, 4 * Y50, 16 * Y50, 0.5)


def test_ultimate_resistance_is_the_smaller_of_eqs_3_8_and_3_9():
    out = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=GRID)
    assert out.ultimate_kn_m == pytest.approx(504.0, rel=1e-12)
    assert out.y50_m == pytest.approx(0.0125, rel=1e-12)
    deep = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=10.0, diameter_m=B,
                                                 displacements_m=GRID)
    assert deep.ultimate_kn_m == pytest.approx(900.0, rel=1e-12)  # Eq. 3.9 governs


def test_curve_matches_hand_evaluation_of_fhwa_equations():
    out = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=GRID)
    expected = tuple(_hand(y) for y in GRID)
    assert out.curve.resistances == pytest.approx(expected, rel=1e-12, abs=1e-12)
    # Half the ultimate at y50, and the quarter-power curve reaches pu at 16 y50.
    assert out.curve.resistances[2] == pytest.approx(0.5 * PU, rel=1e-12)
    assert out.curve.resistances[4] == pytest.approx(PU, rel=1e-12)


def test_average_strength_and_stress_enter_eq_3_8():
    out = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=GRID,
                                                average_su_kpa=80.0,
                                                vertical_stress_kpa=50.0)
    # [3 + gamma x / c + J x / b] c b = 3 c b + (gamma x) b + J c x, c = 80 kPa.
    assert out.ultimate_kn_m == pytest.approx(3 * 80 + 50 + 0.5 * 80 * 3, rel=1e-12)


@pytest.mark.parametrize("bad", [{"depth_m": -1.0}, {"diameter_m": 0.0},
                                 {"depth_m": float("nan")}])
def test_invalid_inputs_are_refused(bad):
    kwargs = {"depth_m": X, "diameter_m": B, "displacements_m": GRID, **bad}
    with pytest.raises(ValueError):
        welch_reese_1972_stiff_clay_static_py(CLAY, **kwargs)


@pytest.mark.parametrize("field", ["su_kpa", "eps50"])
def test_non_positive_soil_inputs_are_refused(field):
    values = {"su_kpa": 100.0, "unit_weight_kn_m3": 18.0, "eps50": 0.005, field: 0.0}
    with pytest.raises(ValueError):
        welch_reese_1972_stiff_clay_static_py(WelchReeseStiffClay(**values), depth_m=X,
                                              diameter_m=B, displacements_m=GRID)


def _layer(**extra):
    return {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 100.0,
            "effective_unit_weight_kn_m3": 18.0, "eps50": 0.005, **extra}


def test_catalogue_row_and_case_generator():
    row = load_py_methods()["welch_reese_1972_stiff_clay"]
    assert row["status"] == "implemented"
    assert row["function"] == ("digitalmodel.geotechnical.welch_reese_stiff_clay_py."
                               "welch_reese_1972_stiff_clay_static_py")
    assert "fhwa-sa-91-048" in row["source_ids"]
    layer = _layer()
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [layer]},
            "load_case": {"cyclic": False}}
    curves = _curves(spec, (X,), DEFAULT_NUMERICS)
    assert curves[0].resistance_at(0.5) == pytest.approx(PU, rel=1e-9)
    spec["load_case"]["cyclic"] = True
    with pytest.raises(ValueError, match="cycles"):  # N has no default
        _curves(spec, (X,), DEFAULT_NUMERICS)
    spec["load_case"]["cyclic"] = False
    del layer["eps50"]
    with pytest.raises(ValueError, match="eps50"):
        _curves(spec, (X,), DEFAULT_NUMERICS)


def test_layered_average_strength_in_case_generator():
    layers = [{"top_m": 0.0, "bottom_m": 2.0, "su_kpa": 60.0,
               "effective_unit_weight_kn_m3": 18.0, "eps50": 0.007},
              {"top_m": 2.0, "bottom_m": 30.0, "su_kpa": 120.0,
               "effective_unit_weight_kn_m3": 19.0, "eps50": 0.005}]
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": layers},
            "load_case": {"cyclic": False}}
    curves = _curves(spec, (4.0,), DEFAULT_NUMERICS)
    ca = (60 * 2 + 120 * 2) / 4.0         # 90 kPa average over 0-4 m (step 2)
    sigma = 18 * 2 + 19 * 2               # 74 kPa at 4 m
    pu = min(3 * ca * B + sigma * B + 0.5 * ca * 4.0, 9 * 120 * B)
    assert curves[0].resistance_at(0.5) == pytest.approx(pu, rel=1e-9)


def test_solved_case_is_in_equilibrium():
    spec = {"geometry": {"diameter_m": B, "embedded_length_m": 20.0, "ei_kn_m2": 1.0e6},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [_layer()]},
            "load_case": {"head_shear_kn": 200.0, "cyclic": False}}
    out = run_lateral_pile_case(spec)
    assert out["method"] == "welch_reese_1972_stiff_clay"
    assert abs(out["force_balance_kn"]) < 1e-3
    assert abs(out["moment_balance_kn_m"]) < 1e-2
    assert out["head_displacement_m"] > 0


# --- Cyclic loading (Welch and Reese 1972, CHR Research Report 89-10) -------
# Comparator: Eq. 9.6 (C = 9.6 R**4, report p. 89) and Eq. 10.8
# (y_c = y_s + y50 C log N, report p. 103), evaluated by hand with base-10
# logarithms. The base is inferred from the report's Fig. 7.15d (p. 67) read by
# eye against Fig. 9.2a (p. 87): at p/pu = 0.487 the fitted line rises from
# y/y50 about 1.06 at N = 1 to about 1.73 at N = 20, a slope of 0.67 per
# log10(20) = 0.52 (Eq. 9.6 gives 0.54; Fig. 9.2a plots C1 near 0.5), whereas a
# natural logarithm would give 0.22.

from digitalmodel.geotechnical.welch_reese_stiff_clay_py import (  # noqa: E402
    welch_reese_1972_stiff_clay_cyclic_py,
)


def _hand_cyclic(y, n):
    """Static point y_s = 16 y50 R**4 shifted by y50 9.6 R**4 log10 N."""
    reach = Y50 * (16.0 + 9.6 * math.log10(n))
    if y >= reach:
        return PU
    return PU * (y / reach) ** 0.25


@pytest.mark.parametrize("n", [1, 20, 100])
def test_cyclic_curve_matches_hand_evaluation_of_eq_10_8(n):
    grid = tuple(sorted(set(GRID + (Y50 * (16.0 + 9.6 * math.log10(n)),))))
    out = welch_reese_1972_stiff_clay_cyclic_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=grid, cycles=n)
    assert out.ultimate_kn_m == pytest.approx(504.0, rel=1e-12)
    assert out.curve.resistances == pytest.approx(
        tuple(_hand_cyclic(y, n) for y in grid), rel=1e-12, abs=1e-12)


def test_cyclic_point_is_static_point_shifted_by_eq_10_8():
    # Static point at p/pu = 0.487: y_s = 16 y50 R**4 (Eq. 3.27).
    r = 0.487
    ys = 16 * Y50 * r ** 4
    yc = ys + Y50 * 9.6 * r ** 4 * math.log10(20)    # Eq. 10.8 with Eq. 9.6
    assert yc == pytest.approx(ys * (1 + 0.6 * math.log10(20)), rel=1e-12)  # Eq. 9.8
    out = welch_reese_1972_stiff_clay_cyclic_py(CLAY, depth_m=X, diameter_m=B,
                                                displacements_m=(0.0, yc), cycles=20)
    assert out.curve.resistances[1] == pytest.approx(r * PU, rel=1e-12)


def test_one_cycle_is_the_static_curve():
    static = welch_reese_1972_stiff_clay_static_py(CLAY, depth_m=X, diameter_m=B,
                                                   displacements_m=GRID)
    cyclic = welch_reese_1972_stiff_clay_cyclic_py(CLAY, depth_m=X, diameter_m=B,
                                                   displacements_m=GRID, cycles=1)
    assert cyclic.curve.resistances == pytest.approx(static.curve.resistances,
                                                     rel=1e-12, abs=1e-12)


@pytest.mark.parametrize("n", [0, 0.5, -3, float("nan")])
def test_cycles_below_one_are_refused(n):
    with pytest.raises(ValueError):
        welch_reese_1972_stiff_clay_cyclic_py(CLAY, depth_m=X, diameter_m=B,
                                              displacements_m=GRID, cycles=n)


# --- Cyclic curve in the case generator (#7317) ----------------------------


def test_catalogue_row_records_the_cyclic_curve():
    row = load_py_methods()["welch_reese_1972_stiff_clay"]
    assert row["constants"]["cyclic_factor"] == 9.6      # Eq. 9.6, report p. 89
    assert "cycles" in row["required_inputs"]
    assert "Eq. 10.8" in row["locator"]


@pytest.mark.parametrize("n", [1, 20, 100])
def test_cyclic_case_curve_matches_hand_evaluation(n):
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [_layer()]},
            "load_case": {"cyclic": True, "cycles": n}}
    curve = _curves(spec, (X,), DEFAULT_NUMERICS)[0]
    # Compared at the case grid nodes, where the curve is sampled exactly.
    assert len(curve.displacements_m) > 10
    assert curve.resistances == pytest.approx(
        tuple(_hand_cyclic(y, n) for y in curve.displacements_m), rel=1e-12, abs=1e-12)
    assert curve.resistances[-1] == pytest.approx(PU, rel=1e-12)   # plateau reached


def test_cycles_without_cyclic_flag_are_refused():
    spec = {"geometry": {"diameter_m": B},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [_layer()]},
            "load_case": {"cyclic": False, "cycles": 20}}
    with pytest.raises(ValueError, match="cycles"):
        _curves(spec, (X,), DEFAULT_NUMERICS)


@pytest.mark.parametrize("bad", [True, "20", float("nan"), float("inf"), 0.0, -5.0])
def test_case_runner_refuses_bad_cycles(bad):
    spec = {"geometry": {"diameter_m": B, "embedded_length_m": 20.0, "ei_kn_m2": 1.0e6},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [_layer()]},
            "load_case": {"head_shear_kn": 200.0, "cyclic": True, "cycles": bad}}
    with pytest.raises((TypeError, ValueError)):
        run_lateral_pile_case(spec)


def test_cyclic_case_is_softer_and_in_equilibrium():
    def run(load):
        spec = {"geometry": {"diameter_m": B, "embedded_length_m": 20.0, "ei_kn_m2": 1.0e6},
                "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [_layer()]},
                "load_case": {"head_shear_kn": 200.0, **load}}
        return run_lateral_pile_case(spec)
    static = run({"cyclic": False})
    one = run({"cyclic": True, "cycles": 1})
    many = run({"cyclic": True, "cycles": 100})
    assert one["head_displacement_m"] == pytest.approx(static["head_displacement_m"],
                                                       rel=1e-6)
    assert many["head_displacement_m"] > static["head_displacement_m"]
    assert abs(many["force_balance_kn"]) < 1e-3
    assert abs(many["moment_balance_kn_m"]) < 1e-2


@pytest.mark.parametrize("field,value", [
    ("su_kpa", -999), ("eps50", 0), ("effective_unit_weight_kn_m3", -1),
])
def test_invalid_soil_between_nodes_is_refused(field, value):
    layers = [_layer(bottom_m=1), _layer(top_m=1, bottom_m=1.1, **{field: value}),
              _layer(top_m=1.1)]
    spec = {"geometry": {"diameter_m": B, "embedded_length_m": 20.0, "ei_kn_m2": 1e6},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": layers},
            "load_case": {"head_shear_kn": 200.0, "cyclic": False}}
    with pytest.raises(ValueError, match=field):
        run_lateral_pile_case(spec)


def test_welch_reese_original_report():
    path = Path(__file__).resolve().parents[2] / "data/lateral_pile/sources.yml"
    source = yaml.safe_load(path.read_text(encoding="utf-8"))["sources"]["welch-reese-1972"]
    assert "Research Report No. 89-10" in source["title"]
    assert "3-5-65-89" in source["locator"]
    assert source["url"].endswith("/89-10-chr.pdf")


def test_small_cyclic_load_resolves_quarter_power_near_zero():
    spec = {"geometry": {"diameter_m": B, "embedded_length_m": 20.0, "ei_kn_m2": 1e6},
            "soil": {"method": "welch_reese_1972_stiff_clay", "layers": [_layer()]},
            "load_case": {"head_shear_kn": 30.0, "cyclic": True, "cycles": 100}}
    result = run_lateral_pile_case(spec)
    # Same 121 nodes with Eq. 10.8 evaluated directly at each displacement.
    assert result["max_moment_kn_m"] == pytest.approx(16.532289, rel=1e-3)
    assert result["head_displacement_m"] == pytest.approx(0.000032094, rel=1e-3)
    curve = _curves(spec, (X,), DEFAULT_NUMERICS)[0]
    assert curve.resistance_at(5e-6) == pytest.approx(_hand_cyclic(5e-6, 100), rel=1e-3)
