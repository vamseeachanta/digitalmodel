"""Upheaval buckling: restrained effective force, cover check and friction angle (#5172)."""

import math

import pandas as pd
import pytest

from digitalmodel.subsea.pipeline.buckling_common import CommonBucklingCaculations
from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling

# 323.9 mm x 15.9 mm steel pipe: A_s = 0.015385 m2, A_i = 0.067012 m2 (SI units).
PIPE = {
    "section": {"A": 0.015385, "Ai": 0.067012},
    "material": {"E": 207e9, "ThermalExpansionCoefficient": 1.17e-5, "Poissonsratio": 0.3},
}


def restrained(pressure, temperature, tension=None):
    cfg = {"pipeline": {"pipe_properties": [PIPE]}}
    if tension is not None:
        cfg["pipeline"]["tension"] = tension
    df = pd.DataFrame(
        {"pressure_internal": [pressure], "pressure_external": [0.0],
         "differential_temperature": [temperature]}
    )
    common = CommonBucklingCaculations()
    for step in (common.get_circumferential_stress, common.get_longitudinal_stress_fully_restrained,
                 common.get_longitudinal_force_fully_restrained):
        df = step(cfg, df)
    return df.iloc[0]


@pytest.mark.parametrize(
    "temperature, pressure, effective_kn, true_wall_kn",
    [
        # S0 = -dp A_i (1 - 2 nu) - A_s E alpha dT (DNV-RP-F110 Eq. 7). At 15 MPa and 60 K:
        # -15e6 x 0.067012 x 0.4 = -402.1 kN; -0.015385 x 207e9 x 1.17e-5 x 60 = -2235.7 kN.
        (20, 15e6, -1147, -142),
        (60, 0.0, -2236, -2236),
        (60, 15e6, -2638, -1633),
        (100, 15e6, -4128, -3123),
    ],
)
def test_effective_force_is_dnv_rp_f110_eq_7(temperature, pressure, effective_kn, true_wall_kn):
    row = restrained(pressure, temperature)
    assert row["longitudinal_force_fully_restrained"] / 1000 == pytest.approx(effective_kn, abs=1)
    assert row["true_wall_force_fully_restrained"] / 1000 == pytest.approx(true_wall_kn, abs=1)


def test_effective_force_follows_from_true_wall_force():
    # Eq. 6: S = N - p_i A_i + p_e A_e, with p_e = 0.
    row = restrained(15e6, 60)
    assert row["longitudinal_force_fully_restrained"] == pytest.approx(
        row["true_wall_force_fully_restrained"] - 15e6 * 0.067012
    )


def test_lay_tension_and_pressure_at_lay_reduce_compression():
    base = restrained(15e6, 60)["longitudinal_force_fully_restrained"]
    kip = restrained(15e6, 60, {"unit": "kip", "lay_tension": 50})
    assert kip["longitudinal_force_fully_restrained"] - base == pytest.approx(50_000)
    laid = restrained(15e6, 60, {"internal_pressure_at_lay": 5e6})
    assert laid["longitudinal_force_fully_restrained"] - base == pytest.approx(5e6 * 0.067012 * 0.4)
    with pytest.raises(ValueError, match="unit"):
        restrained(15e6, 60, {"unit": "kN", "lay_tension": 50})


def test_cover_check_needs_a_demand():
    check = UpheavalBuckling().get_cover_check
    required, margin, status = check(33.0, None)
    assert (required, margin) == (None, None)
    assert status.startswith("Not evaluated")
    assert check(33.0, 30.0) == (30.0, 3.0, "Pass")
    assert check(33.0, 34.0) == (34.0, -1.0, "Fail")


@pytest.mark.parametrize("value", [0, 0.0, -1.0, float("nan"), float("inf"), "30", True])
def test_unusable_demand_is_refused(value):
    with pytest.raises(ValueError, match="required_download.value"):
        UpheavalBuckling().get_required_download(
            {"required_download": {"value": value, "unit": "N/m"}}
        )


def burial_cfg(trench_depth):
    return {
        "pipeline": {
            "soil": {
                "submerged_load_basis": "weight_per_length",  # PRO-139, #5467
                "displacement_at_full_friction_mobilization": 1.0,
                "trench": {
                    "burial_depth_to_pipe_center_line": 1.0,
                    "trench_depth_below_seabed": trench_depth,
                    "trench_angle": 30.0,
                    "friction_angle_of_burial_material": 30.0,
                    "density_of_burial_material": 10.0,
                },
            },
            "pipe_properties": [{"coating": [{"OD": 0.4}]}],
            "system_properties": {"mass": {"water": {"with_internal_fluid": 0.0}}},
        }
    }


@pytest.mark.parametrize(
    "trench_depth, h_squared_term",
    [(2.0, 10 * math.tan(math.radians(30))),  # 5.7735; the double tangent gave 6.5121
     (1.0, 10 * math.sin(math.radians(30)))],  # pipe near the trench bottom: tan x cos
)
def test_friction_angle_is_used_once_in_the_uplift_resistance(trench_depth, h_squared_term):
    model = UpheavalBuckling().get_trench_and_rock_burial_model(burial_cfg(trench_depth), None)
    expected = 10 * 1.0 * 0.4 - math.pi / 8 * 10 * 0.4**2 + h_squared_term
    assert model["burial_rock_weight"]["burial_pipe"] == pytest.approx(expected)


def test_soil_friction_coefficient_is_tan_phi():
    model = UpheavalBuckling().get_soil_pipe_friction_model(burial_cfg(2.0))
    last = model["friction_df"].iloc[-1]  # u = u_m = 1: fully mobilised, 1 - e^-25
    assert last["friction_coefficient"] == pytest.approx(-math.tan(math.radians(30)), rel=1e-6)
