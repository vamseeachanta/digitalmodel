"""Audit regressions for the legacy B401 routes, digitalmodel issue 4276."""

import math

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics import (
    CathodicProtection,
    anode_count,
    anode_resistance_flush,
    gross_anode_mass,
    net_anode_mass,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.cp_DNV_RP_B401_2021 import (
    _b401_anode_requirements,
    _b401_anode_resistance,
    _b401_verify_current_output,
)


def resistance(mount, **geometry):
    return _b401_anode_resistance({
        "anode": {"type": mount, **geometry},
        "environment": {"seawater_resistivity_ohm_m": 0.30},
    })


@pytest.mark.parametrize(("mount", "geometry", "expected"), [
    ("stand_off", {"length_m": 0.10, "radius_m": 0.05}, 0.627358),
    ("flush_mounted", {"length_m": 1.0, "width_m": 0.10, "thickness_m": 0.05}, 0.272727),
    ("bracelet", {"length_m": 0.30, "radius_m": 0.20}, 0.153910),
    ("bracelet", {"exposed_area_m2": 2 * math.pi * 0.20 * 0.30}, 0.153910),
])
def test_table_10_7_mounted_resistance(mount, geometry, expected):
    assert resistance(mount, **geometry) == pytest.approx(expected, abs=0.0000005)


def test_standalone_long_flush_uses_width():
    result = anode_resistance_flush(rho=0.30, L=1.0, width_m=0.10, thickness_m=0.05)
    assert result == pytest.approx(0.272727, abs=0.0000005)


@pytest.mark.parametrize(("width", "thickness", "expected"), [
    (0.25, 0.25, 0.30 / 1.25),
    (0.26, 0.25, 0.315 * 0.30 / math.sqrt(0.2)),
    (0.25, 0.26, 0.315 * 0.30 / math.sqrt(0.2)),
])
def test_flush_table_boundary_uses_both_ratios(width, thickness, expected):
    assert resistance("flush_mounted", length_m=1.0, width_m=width, thickness_m=thickness,
                      exposed_area_m2=0.2) == pytest.approx(expected)


def test_standoff_at_four_r_uses_long_form():
    assert resistance("stand_off", length_m=0.20, radius_m=0.05) == pytest.approx(
        0.30 / (2 * math.pi * 0.20) * (math.log(16) - 1)
    )


@pytest.mark.parametrize(("mount", "geometry"), [
    ("flush_mounted", {"length_m": 1, "radius_m": 0.05, "thickness_m": 0.05}),
    ("flush_mounted", {"length_m": 1, "width_m": 0.10}),
    ("flush_mounted", {"length_m": 0.3, "width_m": 0.2, "thickness_m": 0.05}),
    ("flush_mounted", {"length_m": 1, "width_m": 0.1, "thickness_m": math.nan}),
    ("bracelet", {"radius_m": 0.20}),
    ("bracelet", {"exposed_area_m2": 0}),
    ("bracelet", {"exposed_area_m2": math.inf}),
])
def test_missing_or_invalid_mount_geometry(mount, geometry):
    with pytest.raises(ValueError):
        resistance(mount, **geometry)


@pytest.mark.parametrize(("mount", "geometry", "factor"), [
    ("stand_off", {"length_m": 0.1, "radius_m": 0.05}, 0.85),
    ("flush_mounted", {"length_m": 0.3, "width_m": 0.2, "thickness_m": 0.05}, 0.80),
])
def test_short_shape_utilisation_agrees_with_dispatch(mount, geometry, factor):
    inputs = {"anode": {"type": mount, **geometry}}
    assert _b401_anode_requirements(inputs, {"total_mean_A": 15})["utilization_factor"] == factor


def verify(anode, initial_demand=2.0):
    return _b401_verify_current_output(
        {"anode": anode}, {"anode_count": 1}, 0.119,
        {"total_initial_A": initial_demand, "total_mean_A": 1, "total_final_A": 2},
    )


def test_depleted_output_sets_final_count():
    # calc-004 SO-90 reports the resistances, not the depleted dimensions.
    # These test areas reproduce the same pair on the Table 10-7 area branch.
    anode = {"type": "bracelet", "exposed_area_m2": (0.315 * 0.30 / 0.119) ** 2,
             "final_exposed_area_m2": (0.315 * 0.30 / 0.175) ** 2}
    check = verify(anode)
    assert check["driving_voltage_V"] == pytest.approx(0.25)
    assert check["anode_resistance_final_ohm"] == pytest.approx(0.175)
    assert check["anode_current_output_per_anode_A"] == pytest.approx(2.101, abs=0.0005)
    assert check["anode_current_output_final_A"] == pytest.approx(1.429, abs=0.0005)
    assert check["total_anode_current_output_final_A"] == pytest.approx(1.429)
    assert (check["count_by_initial_current"], check["count_by_final_current"]) == (1, 2)
    assert check["final_meets_demand"] is False
    assert check["adequate"] is False
    assert (check["governing_case"], check["recommended_anode_count"]) == ("final", 2)


@pytest.mark.parametrize("initial_demand,adequate", [(2.0, None), (3.0, False)])
def test_missing_depleted_basis_preserves_initial_verdict(initial_demand, adequate):
    check = verify({"type": "stand_off"}, initial_demand)
    assert check["initial_meets_demand"] is (initial_demand == 2.0)
    assert check["adequate"] is adequate
    for key in ("final_meets_demand", "count_by_final_current", "anode_resistance_final_ohm",
                "anode_current_output_final_A", "total_anode_current_output_final_A",
                "recommended_anode_count", "governing_case"):
        assert check[key] is None


@pytest.mark.parametrize("anode", [
    {"type": "stand_off", "final_length_m": 0.1},
    {"type": "stand_off", "final_radius_m": 0.05},
    {"type": "flush_mounted", "final_length_m": 0.1, "final_width_m": 0.2},
    {"type": "bracelet", "final_exposed_area_m2": math.nan},
    {"type": "bracelet", "exposed_area_m2": 0.3, "final_exposed_area_m2": 0.4},
])
def test_malformed_depleted_basis_raises(anode):
    with pytest.raises(ValueError):
        verify(anode)


def test_legacy_router_reclassifies_depleted_standoff():
    cfg = {"inputs": {
        "calculation_type": "DNV_RP_B401_offshore",
        "structure": {"zones": [{"zone": "submerged", "area_m2": 10, "coating_category": "bare"}]},
        "anode": {"type": "stand_off", "length_m": 1, "radius_m": 0.05,
                  "final_length_m": 0.10, "final_radius_m": 0.05},
    }}
    check = CathodicProtection().router(cfg)["results"]["current_output_verification"]
    assert check["anode_resistance_ohm"] == pytest.approx(0.161480, abs=0.0000005)
    assert check["anode_resistance_final_ohm"] == pytest.approx(0.627358, abs=0.0000005)


def test_net_alloy_count_divides_by_utilisation_once():
    required = net_anode_mass(I_c=15, T=25, u=0.80, epsilon=780)
    assert required == pytest.approx(5264.423, abs=0.0005)
    assert anode_count(m_net=required, m_anode=300) == 18


@pytest.mark.parametrize("insert,handling", [(0, 300), (12, 312)])
def test_handling_mass_includes_actual_insert(insert, handling):
    assert gross_anode_mass(m_net=300, m_insert=insert) == handling


@pytest.mark.parametrize("insert", [-1, math.nan, math.inf])
def test_invalid_insert_mass_raises(insert):
    with pytest.raises(ValueError):
        gross_anode_mass(m_net=300, m_insert=insert)


@pytest.mark.parametrize("anode", [
    {"type": "stand_off", "final_length_m": 3, "final_radius_m": 0.20},
    {"type": "bracelet", "length_m": 0.3, "radius_m": 0.2, "final_exposed_area_m2": 1},
    {"type": "bracelet", "exposed_area_m2": 0.1, "final_length_m": 0.3, "final_radius_m": 0.2},
])
def test_depleted_dimensions_cannot_exceed_effective_fresh_geometry(anode):
    with pytest.raises(ValueError):
        verify(anode)


def test_bracelet_null_area_uses_explicit_outer_cylinder():
    assert resistance("bracelet", length_m=0.30, radius_m=0.20, exposed_area_m2=None
                      ) == pytest.approx(0.153910, abs=0.0000005)


def test_direct_check_requires_finite_fresh_comparison_dimension():
    with pytest.raises(ValueError, match="length_m"):
        verify({"type": "flush_mounted", "length_m": math.nan,
                "final_length_m": 1.0, "final_width_m": 0.1, "final_thickness_m": 0.05})


def test_direct_check_requires_finite_reported_mean_demand():
    with pytest.raises(ValueError, match="total_mean_A"):
        _b401_verify_current_output({}, {"anode_count": 1}, 0.119, {
            "total_initial_A": 2.0, "total_mean_A": math.inf, "total_final_A": 2.0,
        })


# #4393 review: the deprecated spreadsheet wrapper splits long and short flush.
_INCH = 0.0254


def _wrapper_flush(L_m, W_m, H_m, rho=0.30):
    import warnings as _w

    from digitalmodel.cathodic_protection.dnv_rp_b401 import flush_anode_resistance

    with _w.catch_warnings():
        _w.simplefilter("ignore", DeprecationWarning)
        return flush_anode_resistance(
            rho * 100.0, L_m / _INCH, W_m / _INCH, H_m / _INCH, 0.05 / _INCH, edition="2010"
        )


@pytest.mark.parametrize(
    ("L_m", "W_m", "H_m", "expected"),
    [
        (2.0, 0.30, 0.0254, 0.30 / (2.0 + 0.30)),  # long: 0.130435, was 0.12200 short
        (1.20, 0.30, 0.0254, 0.30 / (1.20 + 0.30)),  # L = 4W boundary is long: 0.2
        (1.19, 0.30, 0.0254, 0.315 * 0.30 / math.sqrt(1.19 * 0.30)),  # L < 4W: short
        (2.0, 0.30, 0.60, 0.315 * 0.30 / math.sqrt(2.0 * 0.30)),  # L < 4T: short
    ],
)
def test_spreadsheet_flush_wrapper_selects_long_or_short(L_m, W_m, H_m, expected):
    assert _wrapper_flush(L_m, W_m, H_m) == pytest.approx(expected, rel=1e-9)


def test_spreadsheet_flush_wrapper_long_case_value():
    assert _wrapper_flush(2.0, 0.30, 0.0254) == pytest.approx(0.130435, abs=5e-7)


# H_in was unused before #4393, so a placeholder 0 must not select the short
# formula: the calc-009 24 x 5 in anode would give 0.35095 ohm, not 0.420853 ohm.
@pytest.mark.parametrize(
    ("L_m", "W_m", "H_m"),
    [
        (0.6096, 0.127, 0.0),
        (0.6096, 0.127, -0.0635),
        (0.6096, 0.127, math.nan),
        (-0.6096, -0.127, 0.0635),
    ],
)
def test_spreadsheet_flush_wrapper_rejects_invalid_dimensions(L_m, W_m, H_m):
    with pytest.raises(ValueError, match="_in must be a positive finite number"):
        _wrapper_flush(L_m, W_m, H_m, rho=0.31)


# #4349 leftover of #4393: the deprecation guidance must name a replacement that
# gives the same long-flush result, not the short flush formula alone.
def test_flush_wrapper_deprecation_names_the_long_flush_replacement():
    import warnings as _w

    from digitalmodel.cathodic_protection import _kernels
    from digitalmodel.cathodic_protection.dnv_rp_b401 import flush_anode_resistance

    with _w.catch_warnings(record=True) as caught:
        _w.simplefilter("always", DeprecationWarning)
        r_wrapper = flush_anode_resistance(31.0, 24.0, 5.0, 2.5, 2.39, edition="2010")
    message = " ".join(str(w.message) for w in caught)
    guidance = message + (flush_anode_resistance.__doc__ or "")

    # calc-009 long anode: long flush 0.420853 ohm; short flush alone gave 0.35095 ohm.
    assert r_wrapper == pytest.approx(0.420853, rel=1e-5)
    assert _kernels.short_flush_or_bracelet(0.31, 24 * 5 * _INCH**2) == pytest.approx(
        0.35095, rel=1e-4
    )
    for text in (message, flush_anode_resistance.__doc__):
        assert "_kernels.long_flush" in text
        assert "calculate_anode_resistance" in text
    assert "_kernels.short_flush_or_bracelet or" not in guidance
