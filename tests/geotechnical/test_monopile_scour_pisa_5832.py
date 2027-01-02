"""PISA spread on the Shen et al. (2023) monopile after scour (#5832, step 4).

openpile 1.0.3 ``Dunkirk_sand`` (Burd et al. 2020, General Dunkirk Sand
Model, all four spring components) on the D = 3 m pile of Shen et al. (2023)
with 4.5 m general scour, against the API sand chain of
``monopile_scour_lateral`` and the published local-scour FE values.

Shen Table 2 supplies the effective unit weight and K0. The runs assume
the Dunkirk sand values of Burd et al. (2020), Geotechnique 70(11) 1048-1066,
Table 2 (e0 0.741, 0.629, 0.573 at DR 45, 75, 90 %) and eq. (7) G0 with
B = 875.0 and p'ref = 101.3 kPa, as in
``test_pisa_dunkirk_burd2020_table7_5773``.

The openpile runs are skipped unless ``DIGITALMODEL_GPL_PYTHON`` names an
interpreter with openpile; the input checks and the G0 hand value run always.
"""

from dataclasses import replace
import math
import os
import runpy
import sys
from types import SimpleNamespace
from unittest.mock import Mock

import numpy as np
import pytest

from digitalmodel.geotechnical import crosscheck
from digitalmodel.geotechnical.crosscheck import (
    GplWorkerUnavailable,
    dunkirk_g0_kpa,
    openpile_dunkirk_scour_head,
)
from digitalmodel.geotechnical.monopile_scour_lateral import SHEN_D3, response_at_head_displacements

GENERAL = replace(SHEN_D3, scour_depth_m=4.5)
WALL = 0.04  # Shen Table 3
TRAVEL = 0.538  # Fig. 6 head travel at the last step
DUNKIRK = {0.45: 0.741, 0.75: 0.629, 0.90: 0.573}  # Burd et al. (2020) Table 2


@pytest.fixture
def gpl():
    if not os.environ.get("DIGITALMODEL_GPL_PYTHON"):
        pytest.skip("DIGITALMODEL_GPL_PYTHON not set; openpile runs only in a separate process")
    try:
        found = crosscheck.run_gpl_worker("probe", {"packages": ["openpile"]})
    except GplWorkerUnavailable as exc:
        pytest.skip(f"openpile worker unavailable: {exc}")
    if found.get("openpile") != "1.0.3":
        pytest.skip(f"pinned to openpile 1.0.3, found {found.get('openpile')}")


def test_dunkirk_g0_hand_value():
    # p' = 10.4 * 10 * (1 + 2 * 0.4) / 3 = 62.4 kPa; 0.3 + 0.7 * 0.629**2 = 0.5769487
    # G0 = 875.0 * 101.3 / 0.5769487 * sqrt(62.4 / 101.3) = 153631.5 * 0.7848516 = 120577.9 kPa
    g0 = dunkirk_g0_kpa(10.0, effective_unit_weight_kn_m3=GENERAL.effective_unit_weight_kn_m3,
                        k0=GENERAL.k0, void_ratio=DUNKIRK[0.75])
    # Change only gamma' to Burd p. 1052. The mean stress becomes 60.54 kPa.
    burd = dunkirk_g0_kpa(10.0, effective_unit_weight_kn_m3=10.09, k0=GENERAL.k0, void_ratio=DUNKIRK[0.75])
    assert burd == pytest.approx(118767.27, abs=0.005)
    assert 100 * (g0 / burd - 1) == pytest.approx(1.52, abs=0.005)
    assert g0 == pytest.approx(120577.94, rel=1e-6)
    assert dunkirk_g0_kpa(np.int32(0), effective_unit_weight_kn_m3=10.4, k0=0.4, void_ratio=0.629) == 0.0


@pytest.mark.parametrize("bad", [True, np.bool_(True), math.nan, None, 1 + 0j, "10", -1.0, math.inf])
def test_dunkirk_g0_refuses_bad_depth(bad):
    with pytest.raises((TypeError, ValueError)):
        dunkirk_g0_kpa(bad, effective_unit_weight_kn_m3=10.4, k0=0.4, void_ratio=0.629)


@pytest.mark.parametrize("field", ["head_displacement_m", "wall_m", "relative_density", "void_ratio", "layers"])
@pytest.mark.parametrize("bad", [True, np.bool_(False), math.nan, None, 1j, "0.5", -0.1, 0.0])
def test_scour_head_refuses_bad_inputs_before_the_worker(monkeypatch, field, bad):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *a, **k: pytest.fail("worker started"))
    kwargs = {"head_displacement_m": TRAVEL, "wall_m": WALL, "relative_density": 0.75,
              "void_ratio": 0.629, "layers": 20} | {field: bad}
    with pytest.raises((TypeError, ValueError)):
        openpile_dunkirk_scour_head(GENERAL, **kwargs)


@pytest.mark.parametrize("dr, ok", [(0.45, True), (0.15 * 3, True), (0.9, True), (0.3 * 3, True),
                                    (0.449, False), (0.901, False), (75.0, False)])
def test_relative_density_edges_count_as_inside(monkeypatch, dr, ok):
    seen = {}
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda op, args: seen.update(args) or {
        "head_force_kn": 1.0, "min_shear_kn": -1.0, "soil_top_rotation_rad": 0.01})
    if not ok:
        with pytest.raises(ValueError):
            openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=dr, void_ratio=0.629)
        return
    openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=dr, void_ratio=0.629)
    assert seen["dr_percent"] in (45.0, 90.0)


def test_scour_head_refuses_a_local_hole_and_sends_the_profile(monkeypatch):
    with pytest.raises(ValueError, match="general scour"):
        openpile_dunkirk_scour_head(replace(GENERAL, scour_top_width_m=6.0), TRAVEL, wall_m=WALL,
                                    relative_density=0.75, void_ratio=0.629)
    seen = {}
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda op, args: seen.update(args, op=op) or {
        "head_force_kn": 2.0, "min_shear_kn": -3.0, "soil_top_rotation_rad": 0.02})
    out = openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=0.75,
                                      void_ratio=0.629, layers=np.int32(4))
    assert seen["op"] == "openpile_dunkirk_scour_head"
    # Soil from 4.5 m below the original seabed to the toe, 19.5 m in four layers.
    assert (seen["soil_top_m"], seen["bottom_m"], seen["top_m"]) == (-4.5, -24.0, 3.0)
    assert [layer["bottom_m"] for layer in seen["layers"]] == pytest.approx([-9.375, -14.25, -19.125, -24.0])
    g0_mid = dunkirk_g0_kpa(19.5 / 8, effective_unit_weight_kn_m3=10.4, k0=0.4, void_ratio=0.629)
    assert seen["layers"][0]["g0_kpa"] == pytest.approx(g0_mid)
    assert out == {"head_force_kn": 2.0, "min_shear_kn": -3.0, "soil_top_rotation_rad": 0.02,
                   "embedded_l_over_d": 6.5}


def test_scour_head_refuses_a_nonfinite_worker_result(monkeypatch):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda op, args: {
        "head_force_kn": math.nan, "min_shear_kn": -3.0, "soil_top_rotation_rad": 0.02})
    with pytest.raises(RuntimeError, match="not established"):
        openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=0.75, void_ratio=0.629)


@pytest.fixture
def scour_worker(monkeypatch):
    """Exercise the worker with synthetic solver columns and no GPL imports."""
    result = SimpleNamespace(forces={"V [kN]": np.array([120, -30], dtype=np.int32)},
                             displacements={"Elevation [m]": [0, -1, -24],
                                            "Deflection [m]": [0.1, 0.08, 0.0]})
    construct = Mock()
    construct.Model.return_value.solve.return_value = result
    monkeypatch.setitem(sys.modules, "openpile.construct", construct)
    monkeypatch.setitem(sys.modules, "openpile.materials", Mock())
    monkeypatch.setitem(sys.modules, "openpile.soilmodels", Mock())
    worker = runpy.run_path(str(crosscheck.GPL_WORKER))["openpile_dunkirk_scour_head"]
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda op, args: worker(args))
    result.worker = worker
    return result


def test_worker_refuses_invalid_request_fields(scour_worker, monkeypatch):
    request = {}
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda op, args: request.update(args) or {
        "head_force_kn": 120, "min_shear_kn": -30, "soil_top_rotation_rad": 0.02})
    openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=0.75,
                                void_ratio=0.629, layers=np.int32(1))
    for bad in (True, np.bool_(False), np.ma.masked, math.nan, None, np.timedelta64(1, "D"),
                np.datetime64("2023-01-01"), 1j, "bad", "1"):
        for key in request.keys() - {"layers"}:
            with pytest.raises((TypeError, ValueError), match=key):
                scour_worker.worker(request | {key: bad})
        layer = request["layers"][0]
        for key in layer:
            with pytest.raises((TypeError, ValueError), match=key):
                scour_worker.worker(request | {"layers": [layer | {key: bad}]})


def test_worker_rotation_at_surface_and_below_head(scour_worker):
    case = replace(SHEN_D3, diameter_m=np.int32(6), embedded_length_m=24,
                   head_above_mudline_m=np.int32(0), ei_kn_m2=1.04e9)
    inputs = dict(head_displacement_m=0.1, wall_m=0.06, relative_density=0.75, void_ratio=0.629)
    # Surface head: (0.10 - 0.08) / (0 - (-1)) = +0.02.
    assert openpile_dunkirk_scour_head(case, **inputs) == pytest.approx({
        "head_force_kn": 120, "min_shear_kn": -30, "soil_top_rotation_rad": 0.02, "embedded_l_over_d": 4})
    # Interior node: (0.10 - 0.04) / (3 - (-1)) = +0.015.
    scour_worker.displacements = {"Elevation [m]": [3, 0, -1, -24],
                                  "Deflection [m]": [0.1, 0.06, 0.04, 0.0]}
    exposed = openpile_dunkirk_scour_head(replace(case, head_above_mudline_m=3), **inputs)
    assert exposed["soil_top_rotation_rad"] == pytest.approx(0.015)


@pytest.mark.parametrize("bad", [math.nan, None, True, np.bool_(False), np.ma.masked, 1j,
                                 np.timedelta64(1, "D"), np.datetime64("2023-01-01"), "bad", "1"])
def test_worker_refuses_invalid_shear_entries(scour_worker, bad):
    # min() can silently ignore a trailing NaN or an invalid value coerced to float.
    scour_worker.forces["V [kN]"] = [120, -30, bad]
    with pytest.raises(ValueError, match="V"):
        openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=0.75, void_ratio=0.629)


def test_worker_refuses_missing_deflection_column(scour_worker):
    scour_worker.displacements = {"Elevation [m]": [0, -1, -24]}
    with pytest.raises(ValueError, match="Deflection"):
        openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=0.75, void_ratio=0.629)


def test_pisa_spread_after_general_scour(gpl):
    runs = {dr: openpile_dunkirk_scour_head(GENERAL, TRAVEL, wall_m=WALL, relative_density=dr, void_ratio=e0)
            for dr, e0 in DUNKIRK.items()}
    force = {dr: r["head_force_kn"] / 1000 for dr, r in runs.items()}
    # openpile 1.0.3 values at 0.538 m head travel (docs Table 5).
    assert force == pytest.approx({0.45: 8.31, 0.75: 12.51, 0.90: 14.62}, abs=0.02)
    api = response_at_head_displacements(GENERAL, (TRAVEL,))[0]
    assert api.head_force_kn / 1000 == pytest.approx(15.57, abs=0.02)
    # PISA at DR 90 % stays below API sand, and both below the published local-scour 19.41 MN.
    assert max(force.values()) < api.head_force_kn / 1000 < 19.41
    # The PISA base springs carry the toe: its negative shear peak is near the FE -16.1 MN,
    # where API sand with a free toe gives -27.5 MN (docs Table 2).
    assert runs[0.75]["min_shear_kn"] / 1000 == pytest.approx(-16.64, abs=0.05)
    assert runs[0.75]["soil_top_rotation_rad"] == pytest.approx(0.0310, abs=0.0005)
    assert runs[0.75]["embedded_l_over_d"] == 6.5


# docs Table 5, PISA columns (MN): openpile 1.0.3 at the five Fig. 6 head travels.
TABLE5_TRAVELS = (0.107, 0.217, 0.324, 0.436, 0.538)
TABLE5_PISA_MN = {
    0.45: (3.75, 5.63, 6.83, 7.71, 8.31),
    0.75: (4.64, 7.58, 9.67, 11.32, 12.51),
    0.90: (5.07, 8.53, 11.07, 13.13, 14.62),
}


@pytest.mark.parametrize("dr", sorted(TABLE5_PISA_MN))
def test_pisa_table5_forces_at_every_travel(gpl, dr):
    forces = [openpile_dunkirk_scour_head(GENERAL, t, wall_m=WALL, relative_density=dr,
                                          void_ratio=DUNKIRK[dr])["head_force_kn"] / 1000
              for t in TABLE5_TRAVELS]
    # Each printed value is the openpile force rounded to 0.01 MN.
    assert forces == pytest.approx(TABLE5_PISA_MN[dr], abs=0.005)


def test_pisa_without_scour_is_outside_its_calibration(gpl):
    # Embedded L/D = 8 > 6: at DR 75 % the openpile base springs go negative and the solve fails.
    with pytest.raises(RuntimeError):
        openpile_dunkirk_scour_head(SHEN_D3, TRAVEL, wall_m=WALL, relative_density=0.75, void_ratio=0.629)


def test_pisa_without_scour_converges_at_dr45(gpl):
    # Same L/D = 8, but at DR 45 % openpile converges (docs, PISA spread section).
    forces = [openpile_dunkirk_scour_head(SHEN_D3, t, wall_m=WALL, relative_density=0.45,
                                          void_ratio=0.741)["head_force_kn"] / 1000 for t in TABLE5_TRAVELS]
    assert forces == pytest.approx((7.15, 10.62, 12.85, 14.51, 15.66), abs=0.005)


def _own_pisa_head_travel(head_force_kn, n=80):
    """In-process GDSM runner, same soil, mudline-referenced: head travel 7.5 m above the scour base."""
    from digitalmodel.geotechnical.lateral_pile_cases import run_lateral_pile_case

    length, free = 19.5, 7.5
    layers = [{"top_m": length * i / n, "bottom_m": length * (i + 1) / n, "effective_unit_weight_kn_m3": 10.4,
               "relative_density": 0.75,
               "g0_kpa": dunkirk_g0_kpa(length * (i + 0.5) / n, effective_unit_weight_kn_m3=10.4, k0=0.4,
                                        void_ratio=0.629)} for i in range(n)]
    out = run_lateral_pile_case({
        "geometry": {"diameter_m": 3.0, "embedded_length_m": length, "ei_kn_m2": SHEN_D3.ei_kn_m2},
        "soil": {"method": "pisa_dunkirk_sand_py", "pisa_components": "all", "layers": layers},
        "load_case": {"head_shear_kn": head_force_kn, "head_moment_kn_m": -head_force_kn * free},
        "numerics": {"nodes": n + 1, "force_tolerance_kn": 1e-2}})
    rotation = abs(out["head_rotation_rad"])
    return out["head_displacement_m"] + rotation * free + head_force_kn * free**3 / (3 * SHEN_D3.ei_kn_m2), rotation


def test_in_process_pisa_runner_against_openpile_forces():
    # openpile DR 75 %: 4.639 MN at 0.107 m (rotation 0.00692), 12.507 MN at 0.538 m (0.03099).
    small, small_rot = _own_pisa_head_travel(4639.0)
    large, large_rot = _own_pisa_head_travel(12507.0)
    assert (small, large) == pytest.approx((0.1063, 0.5109), abs=0.0005)
    assert (small_rot, large_rot) == pytest.approx((0.00690, 0.02973), abs=0.00005)
    # Within 1 % of openpile at small travel; 5 % stiffer at 0.538 m.
    assert abs(small / 0.107 - 1) < 0.01 and 0.04 < 1 - large / 0.538 < 0.06
