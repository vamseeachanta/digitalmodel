"""MEDIUM and LOW findings of the fail-open audit #4979: stability, weights, floating.

Each test reproduces the probe of the finding it is named after.
"""

from __future__ import annotations

import math
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.naval_architecture import (
    appendage_submergence as appendage,
    compliance,
    curves_of_form,
    damage_stability,
    floating_platform_stability as platform,
    gyradius,
    hydrostatics,
    inclining_experiment,
    region_report,
    resistance,
    seakeeping,
    stability,
    submarines,
    symmetry_cut,
    trim_hydrostatics,
    weight_control,
)
from digitalmodel.naval_architecture.kcs_geometry import check_surface

NAN = math.nan
INF = math.inf


def _box(x0, x1, y0, y1, z0, z1):
    """Closed box, outward normals."""
    p = [(x, y, z) for z in (z0, z1) for x, y in ((x0, y0), (x1, y0), (x1, y1), (x0, y1))]
    quads = [(3, 2, 1, 0), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)]
    return [t for a, b, c, d in quads for t in ((p[a], p[b], p[c]), (p[a], p[c], p[d]))]


# -- NA-06: platform GM and GZ ------------------------------------------------------


def test_na06_gm_uses_the_waterplane_inertia():
    """100 m x 20 m x 10 m box at 5 m draft: V = 10 000 m3, BM = B2 / (12 T) = 6.667 m."""
    gm = platform.compute_gm(
        10000.0, 4.0, 2.5, 2000.0, gamma_sw=1.0, waterplane_inertia_m4=100 * 20**3 / 12
    )
    assert gm == pytest.approx(2.5 + 20**2 / (12 * 5) - 4.0)


def test_na06_gm_refuses_area_alone():
    with pytest.raises(ValueError, match="waterplane_inertia_m4 is required"):
        platform.compute_gm(10000.0, 10.0, 5.0, 1000.0)


@pytest.mark.parametrize(
    "name",
    ["displacement_t", "kg_m", "kb_m", "waterplane_area_m2", "gamma_sw", "waterplane_inertia_m4"],
)
def test_na06_gm_names_a_bad_input(name):
    good = dict(
        displacement_t=10000.0, kg_m=10.0, kb_m=5.0, waterplane_area_m2=1000.0,
        gamma_sw=1.025, waterplane_inertia_m4=1.0e5,
    )
    with pytest.raises(ValueError, match=name):
        platform.compute_gm(**{**good, name: NAN})
    if name not in ("kg_m", "kb_m"):
        with pytest.raises(ValueError, match=name):
            platform.compute_gm(**{**good, name: -100.0})


def test_na06_kn_without_kg_is_refused():
    with pytest.raises(ValueError, match="kg_m is required"):
        platform.compute_gz_curve(1.0, [0, 30], kn_values=[0, 5.0])


def test_kg_without_kn_is_refused_not_dropped():
    """#5484: KG takes no part in GZ = GM sin(heel); it was ignored without a word."""
    with pytest.raises(ValueError, match="kg_m needs kn_values"):
        platform.compute_gz_curve(1.0, [0, 30], kg_m=10.0)


def test_na06_kn_is_interpolated():
    """KN 5.0 at 5 deg and 9.0 at 10 deg give 8.92 at 9.9 deg; the 5 deg value was used."""
    ((_, gz),) = platform.compute_gz_curve(1.0, [9.9], kg_m=1.0, kn_values=[0, 5.0, 9.0])
    assert gz == pytest.approx(5.0 + 4.0 * 4.9 / 5.0 - math.sin(math.radians(9.9)))


def test_na06_kn_angles():
    ((_, gz),) = platform.compute_gz_curve(
        1.0, [15], kg_m=0.0, kn_values=[0.0, 2.0, 4.0], kn_angles_deg=[0, 10, 30]
    )
    assert gz == pytest.approx(2.5)
    with pytest.raises(ValueError, match="equal"):
        platform.compute_gz_curve(
            1.0, [15], kg_m=0.0, kn_values=[0.0, 2.0], kn_angles_deg=[0, 10, 30]
        )


# -- NA-14: damage stability --------------------------------------------------------


@pytest.mark.parametrize(
    "args, name",
    [
        ((-500.0, 0.9, 2000.0), "compartment_volume_m3"),
        ((500.0, 0.9, -2000.0), "waterplane_area_m2"),
        ((500.0, 0.9, NAN), "waterplane_area_m2"),
    ],
)
def test_na14_sinkage_inputs(args, name):
    with pytest.raises(ValueError, match=name):
        damage_stability.lost_buoyancy_sinkage(*args)


@pytest.mark.parametrize("args", [(1.0, 2000.0, -10000.0), (1.0, -2000.0, 1e4), (NAN, 1.0, 1e4)])
def test_na14_flooded_gm_inputs(args):
    with pytest.raises(ValueError):
        damage_stability.flooded_gm(*args)


def test_na14_flooded_gm_is_a_length():
    """Losing the whole waterplane of a box loses its whole BM, B2 / (12 T) = 6.667 m."""
    lost = 100 * 20**3 / 12
    for density in (1.0, 1.025):
        gm = damage_stability.flooded_gm(5.0, lost, 10000.0 * density, density)
        assert gm == pytest.approx(5.0 - 20**2 / (12 * 5))


def test_na14_short_curve_is_not_evaluated():
    result = damage_stability.check_imo_intact_stability([0, 10, 25], [0, 1.0, 3.0], 1.0)
    rows = {c["name"]: c for c in result["criteria"]}
    assert result["overall_pass"] is False
    for name in ("GZ at 30°", "Area under GZ to 30°", "Area under GZ to 40°", "Area 30° to 40°"):
        assert rows[name]["status"] == "not_evaluated"
        assert rows[name]["value"] is None
        assert rows[name]["pass"] is False
    assert rows["Initial GM"]["status"] == "pass"


@pytest.mark.parametrize(
    "angles, gz",
    [([10, 20, 40], [0, 1, 2]), ([0, 30, 20], [0, 1, 2]), ([0, 30, 40], [0, NAN, 2]), ([0, 40], [0])],
)
def test_na14_bad_curve_is_refused(angles, gz):
    with pytest.raises(ValueError):
        damage_stability.check_imo_intact_stability(angles, gz, 1.0)


def test_na14_gz_is_not_extrapolated():
    with pytest.raises(ValueError, match="outside the GZ curve"):
        damage_stability.interpolate_gz([0, 10, 25], [0, 1.0, 3.0], 30.0)


# -- NA-15: appendage submergence ---------------------------------------------------

_ATTITUDE = appendage.Attitude("c1", 8, 8, 100)
_TRI = ((0, 0, 1), (1, 0, 1), (0, 0, 2))


def test_na15_nan_vertex_is_refused():
    bad = ((0, 0, 1), (1, 0, 1), (0, 0, NAN))
    with pytest.raises(ValueError, match="nonfinite vertex"):
        appendage.check_submergence([("rudder", [_TRI, bad])], [_ATTITUDE])


def test_na15_nothing_to_check_is_refused():
    with pytest.raises(ValueError, match="at least one"):
        appendage.check_submergence([("rudder", [_TRI])], [])
    with pytest.raises(ValueError, match="at least one"):
        appendage.check_submergence([], [_ATTITUDE])
    assert appendage.submergence_report([])["all_fully_submerged"] is None


# -- NA-16, NA-19: ship data --------------------------------------------------------


@pytest.mark.parametrize("draft_ft", [5.0, 60.0, NAN, INF, 0.0, -3.0])
def test_na16_draft_outside_the_table(draft_ft):
    with pytest.raises(ValueError, match="draft_ft"):
        curves_of_form.displacement_at_draft("DDG-51", draft_ft)


def test_na16_table_ends_are_allowed():
    # USNA EN400 Examples 3.5 and 3.1, the only DDG-51 readings held.
    assert curves_of_form.displacement_at_draft("DDG-51", 20.75) == 8443
    assert curves_of_form.displacement_at_draft("DDG-51", 21.0) == 8640


@pytest.mark.parametrize("draft_ft", [16.0, 16.25, 18.0, np.nextafter(20.75, 21), 20.8, 20.9, 22.0])
def test_na16_ffg7_rows_and_unsourced_drafts_refused(draft_ft):
    # 16.0/16.25 ft (3992/4092 LT) are FFG-7 rows; 22.0 ft (9100 LT) had no source.
    with pytest.raises(ValueError, match="draft_ft"):
        curves_of_form.displacement_at_draft("DDG-51", draft_ft)


def test_na16_numpy_draft_types():
    assert curves_of_form.displacement_at_draft("DDG-51", np.int32(21)) == 8640
    assert curves_of_form.displacement_at_draft("DDG-51", np.float32(20.75)) == 8443


@pytest.mark.parametrize("draft_ft", [True, np.bool_(True), None, "21",
                                      np.timedelta64(21, "D"), 21j])
def test_na16_non_real_draft_refused(draft_ft):
    with pytest.raises(ValueError, match="draft_ft"):
        curves_of_form.displacement_at_draft("DDG-51", draft_ft)


def _ship(monkeypatch, **record):
    from digitalmodel.naval_architecture import ship_data

    monkeypatch.setattr(ship_data, "get_ship", lambda _: record)


def test_na19_unmapped_type_is_refused(monkeypatch):
    _ship(monkeypatch, vessel_type="hovercraft", displacement_lt=1000.0)
    with pytest.raises(ValueError, match="hovercraft"):
        gyradius.gyradius_for_fleet_vessel("X")


def test_na19_estimated_displacement_is_stated(monkeypatch):
    _ship(monkeypatch, vessel_type="fpso", loa_ft=900.0, beam_ft=150.0, draft_ft=50.0)
    estimated = gyradius.gyradius_for_fleet_vessel("X")
    assert "displacement estimated" in estimated.assumptions[0]
    _ship(monkeypatch, vessel_type="fpso", displacement_lt=1000.0)
    assert gyradius.gyradius_for_fleet_vessel("X").assumptions == ()


# -- NA-21, NA-22 -------------------------------------------------------------------


def test_na21_default_wind_pressure_is_stated(monkeypatch):
    monkeypatch.setattr(compliance, "imo_weather_criterion", lambda **kw: {"p": kw["wind_pressure_pa"]})
    args = ([0, 40], [0, 1], 1.5, 100.0, 20.0, 6.0, 8000.0, 0.62)
    defaulted = compliance.check_imo_weather(*args, {"kg_m": 7.5})
    assert defaulted["p"] == 504.0
    assert "wind_pressure_pa = 504 Pa" in defaulted["defaulted_inputs"][0]
    supplied = compliance.check_imo_weather(*args, {"kg_m": 7.5, "wind_pressure_pa": 504.0})
    assert "defaulted_inputs" not in supplied


@pytest.mark.parametrize("tan_phi", [0.0, -0.01, NAN, INF])
def test_na22_inclining_gm_inputs(tan_phi):
    with pytest.raises(ValueError, match="tan_phi"):
        hydrostatics.gm_from_inclining_experiment(1, 1, 1000, tan_phi)
    assert hydrostatics.gm_from_inclining_experiment(1, -1, 1000, -0.01) == pytest.approx(0.1)


def test_na22_weight_change_inputs():
    with pytest.raises(ValueError, match="whole displacement"):
        hydrostatics.vertical_cg_after_weight_change(100.0, 5.0, -100.0, 5.0)
    with pytest.raises(ValueError, match="weight_kg_ft"):
        hydrostatics.vertical_cg_after_weight_change(100.0, 5.0, 10.0, NAN)


@pytest.mark.parametrize(
    "passed, kg_m, status",
    [(True, 5.0, "pass"), (False, 5.0, "not_evaluated"), (True, -0.1, "not_evaluated")],
)
def test_na22_inclining_status(passed, kg_m, status):
    ship = inclining_experiment.ShipCondition(1000.0, kg_m, 50.0)
    result = inclining_experiment.IncliningResult(
        ship, ship, 8.0, 1.0, 0.0, SimpleNamespace(passed=passed)
    )
    assert result.status == status


# -- NB-11, NB-12: weight control ---------------------------------------------------


@pytest.mark.parametrize(
    "entry", [{}, {"weight_pct": 10}, {"weight_fraction": 0.1},
              {"weight_fraction": 0.1, "vcg_allowance_m": 0.1, "note": 1}]
)
def test_nb11_margin_keys_are_required(entry):
    raw = {s.value: entry for s in weight_control.WeightStatus}
    with pytest.raises(ValueError, match="needs exactly the keys"):
        weight_control.MarginPolicy.from_mapping(raw)


def test_nb12_dropped_tcg_is_reported():
    total = SimpleNamespace(margined_t=100.0, vcg_m=5.0, lcg_m=50.0, tcg_m=0.25)
    with pytest.warns(UserWarning, match="TCG 0.250 m"):
        (item,) = weight_control.lightship_items(SimpleNamespace(total=total))
    assert item.weight_t == 100.0


# -- NB-15 to NB-18 -----------------------------------------------------------------


@pytest.mark.parametrize(
    "call, name",
    [
        (lambda: seakeeping.motion_sickness_incidence(-0.2), "vertical_accel_rms_g"),
        (lambda: seakeeping.motion_sickness_incidence(NAN), "vertical_accel_rms_g"),
        (lambda: seakeeping.motion_sickness_incidence(0.1, 0.0), "exposure_hours"),
        (lambda: seakeeping.simple_heave_rao(0.8, 0.8, NAN), "damping_ratio"),
        (lambda: seakeeping.simple_heave_rao(0.8, 0.9, -0.1), "damping_ratio"),
        (lambda: seakeeping.natural_heave_period(-1.0, 100.0), "displacement_tonnes"),
        (lambda: seakeeping.encounter_frequency(0.5, NAN, 0.0), "speed_ms"),
        (lambda: stability.free_surface_correction(-3000.0, 20, 22, 40, 30, 1.99), "displacement_lt"),
        (lambda: stability.free_surface_correction(3000.0, 20, 22, 40, 30, -1.99), "rho_fluid"),
        (lambda: stability.free_surface_correction(3000.0, 20, 22, 40, NAN, 1.99), "tank_breadth_ft"),
        (lambda: stability.gz_from_cross_curves(30, NAN, 20), "kn_ft"),
        (lambda: stability.gz_with_tcg_correction(1.0, NAN, 30), "tcg_ft"),
        (lambda: resistance.ittc_1957_cf(10.0), "Reynolds number"),
        (lambda: resistance.ittc_1957_cf(100.0), "Reynolds number"),
        (lambda: resistance.ittc_1957_cf(NAN), "Reynolds number"),
        (lambda: resistance.shaft_horsepower(1000, NAN), "Propulsive coefficient"),
        (lambda: resistance.reynolds_number(100.0, 10.0, 0.0), "nu"),
        (lambda: submarines.submerged_bg_after_weight_shift(-5000, 15, 14, 50, 5, 25), "displacement_lt"),
        (lambda: submarines.density_compensation(5000, 0.0, 1.99), "rho_initial"),
        (lambda: submarines.mbt_capacity(5000, 4000), "submerged_disp_lt"),
    ],
)
def test_nb15_to_nb18_bad_input_is_named(call, name):
    with pytest.raises(ValueError, match=name):
        call()


# -- NB-19, NB-20, NB-23: geometry --------------------------------------------------


def test_nb19_no_region_is_refused():
    with pytest.raises(ValueError, match="at least one region"):
        symmetry_cut.check_symmetry_cut([], location_in_mesh=(0.0, 0.0, 0.0))
    empty = symmetry_cut.SymmetryCutReport({}, (0.0, 0.0, 0.0), True, ())
    assert empty.ok is False


def test_nb20_open_region_has_no_volume():
    from digitalmodel.naval_architecture.hull_regions import PreparedRegion

    hull = _box(0, 10, -1, 1, 0, 2)
    fin = _box(4, 5, -0.2, 0.2, -1, 0.5)[:-1]  # one triangle short
    regions = [
        PreparedRegion("hull", "hull", tuple(hull), check_surface(hull)),
        PreparedRegion("fin", "appendage", tuple(fin), check_surface(fin)),
    ]
    result = region_report.region_set(regions, 1.0, subdivision_depth=1)
    assert result.volumes["hull"] == pytest.approx(20.0)
    assert result.volumes["fin"] is None
    assert any("'fin' is not watertight" in note for note in result.notes)


def test_nb23_fully_submerged_hull_is_refused():
    tris = _box(0, 50, -5, 5, 0, 10)
    assert trim_hydrostatics.hydrostatics_at(tris, draft_m=10.0).displaced_volume_m3 == pytest.approx(5000)
    with pytest.raises(ValueError, match="fully submerged"):
        trim_hydrostatics.hydrostatics_at(tris, draft_m=10.5)


@pytest.mark.parametrize("options", [{"draft_m": NAN}, {"draft_m": 4.0, "water_density_t_m3": -1.025}])
def test_nb23_inputs(options):
    with pytest.raises(ValueError, match="draft_m|water_density_t_m3"):
        trim_hydrostatics.hydrostatics_at(_box(0, 50, -5, 5, 0, 10), **options)


def test_boolean_turning_draft():
    from digitalmodel.naval_architecture.depth_validity import turning_depth_warning

    with pytest.raises(ValueError):
        turning_depth_warning(20, True)
