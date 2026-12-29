"""Section, criteria, end equations, design and surrogate guards."""

import json
import math
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.installation.pipelay.ils import study, surrogate
from digitalmodel.installation.pipelay.ils.closed_form import lay_line, overbend_end_curvature
from digitalmodel.installation.pipelay.ils.criteria import (
    GRADE_SMYS_PA,
    overbend_check,
    sagbend_check,
    sagbend_strain_limit,
)
from digitalmodel.installation.pipelay.ils.end_strain import (
    overbend_end_strain,
    overbend_end_strains,
    sagbend_end_strain,
)
from digitalmodel.installation.pipelay.ils.model import InLineStructure, SlayCase, SlayModel
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.screening import lay_geometry

STEEL = PipeSection(0.4, 0.02, 450e6)
ELASTIC = replace(STEEL, hardening_exponent=None)
CASE = SlayCase(STEEL, 1000.0, 150.0, 0.0, 200.0, 700e3,
                InLineStructure(4.0, 50e3, STEEL.bending_stiffness_nm2 / 0.2))


# -- section --------------------------------------------------------------------

def test_stress_is_smys_at_half_a_percent_strain():
    assert float(STEEL.stress(np.array([0.005]))[0][0]) == pytest.approx(450e6, rel=1e-9)


def test_moment_curve_limits():
    """Elastic EI at small curvature; between yield and full plastic moment later."""
    ei = math.pi / 64 * (0.4**4 - 0.36**4) * 207e9
    small = float(STEEL.moment(np.array([1e-4]))[0][0])
    assert small == pytest.approx(ei * 1e-4, rel=1e-3)
    plastic_moment = 450e6 * (0.4**3 - 0.36**3) / 6
    at_one_percent = float(STEEL.moment(np.array([0.05]))[0][0])
    assert 0.95 * plastic_moment < at_one_percent < 1.1 * plastic_moment


def test_curvature_inverts_moment():
    kappa = np.array([-0.03, -0.001, 0.0, 0.004, 0.02])
    for section in (STEEL, ELASTIC):
        assert section.curvature(section.moment(kappa)[0]) == pytest.approx(kappa, abs=1e-12)


@pytest.mark.parametrize("change", [
    {"wall_thickness_m": 0.2}, {"outer_diameter_m": -1.0}, {"smys_pa": float("nan")},
    {"smys_pa": 1.1e9}, {"hardening_exponent": 1.0}])
def test_bad_sections_are_rejected(change):
    with pytest.raises(ValueError):
        replace(STEEL, **change)


# -- criteria -------------------------------------------------------------------

def test_overbend_check_by_hand():
    """0.2 % bending + 700 kN / (207 GPa * 0.023876 m2) = 0.2142 % against 0.250 %."""
    check = overbend_check("x", bending_strain=0.002, tension_n=700e3, section=STEEL,
                           grade="X65", analysis="static")
    assert check.demand == pytest.approx(0.002 + 700e3 / (207e9 * 0.0238761), rel=1e-5)
    assert check.limit == 0.0025 and check.passes
    dynamic = overbend_check("x", bending_strain=0.002, tension_n=700e3, section=STEEL,
                             grade="X65", analysis="dynamic", dynamic_factor=1.5)
    assert dynamic.limit == 0.00305 and not dynamic.passes


def test_sagbend_check_by_hand():
    """No depth: stress = N/A + E*strain = 29.3 + 207 = 236.3 MPa, limit 391.5 MPa."""
    check = sagbend_check("x", bending_strain=0.001, effective_tension_n=700e3, depth_m=0.0,
                          section=ELASTIC)
    assert check.demand == pytest.approx(700e3 / 0.0238761 / 1e6 + 207.0, rel=1e-4)
    assert check.limit == pytest.approx(391.5)


def test_sagbend_strain_limit_is_the_inverse_of_the_check():
    limit = sagbend_strain_limit(effective_tension_n=500e3, depth_m=300.0, section=STEEL)
    at_limit = sagbend_check("x", bending_strain=limit, effective_tension_n=500e3,
                             depth_m=300.0, section=STEEL)
    assert at_limit.utilisation == pytest.approx(1.0, rel=1e-6)
    assert sagbend_strain_limit(effective_tension_n=500e3, depth_m=9000.0, section=STEEL) == 0


# -- geometry and end equations ---------------------------------------------------

def test_lay_line_agrees_with_the_existing_catenary():
    line = CASE.line()
    existing = lay_geometry(
        method="S-Lay", outer_diameter_m=0.4, suspended_height_m=line.departure_height_m,
        submerged_weight_n_per_m=1000.0, horizontal_tension_n=line.horizontal_tension_n,
        stinger_radius_m=200.0)
    assert line.suspended_length_m == pytest.approx(existing.suspended_length_m)
    assert line.layback_m == pytest.approx(existing.touchdown_offset_m)
    assert math.degrees(line.lift_off_angle_rad) == pytest.approx(
        existing.departure_angle_from_horizontal_deg)


def test_tension_below_the_pipe_column_weight_is_rejected():
    with pytest.raises(ValueError, match="lay tension"):
        lay_line(tension_n=100e3, top_height_m=150.0, submerged_weight_n_per_m=1000.0,
                 stinger_radius_m=200.0)


def test_end_equations_reduce_to_the_elastic_closed_forms():
    elastic = replace(CASE, section=ELASTIC)
    _, sag = study.closed_form_strains(elastic)
    assert sagbend_end_strain(elastic) == pytest.approx(sag, rel=1e-9)
    phi = elastic.line().lift_off_angle_rad
    drop = 1000.0 * 200 * (1 - math.cos(phi))
    for found, tension, weight in zip(overbend_end_strains(elastic), (700e3, 700e3 - drop),
                                      (1000.0, 1000.0 * math.cos(phi))):
        hog = overbend_end_curvature(
            tension_n=tension, normal_weight_n_per_m=weight,
            bending_stiffness_nm2=STEEL.bending_stiffness_nm2, stinger_radius_m=200.0,
            structure_length_m=4.0, end_flexibility_m=0.2) * 0.2
        assert found == pytest.approx(hog, rel=1e-4)


def test_yielding_raises_the_end_strain():
    """Same lay, smaller stinger radius: plasticity concentrates strain at the ends."""
    tight = replace(CASE, stinger_radius_m=90.0)
    assert overbend_end_strain(tight) > 1.3 * overbend_end_strain(
        replace(tight, section=ELASTIC))


def test_a_stinger_that_is_too_short_raises_the_strain():
    """The pipe alone needs more than 20 deg; on a shorter arc it bends over the end."""
    bare = replace(CASE, structure=None)
    strains = []
    for angle in (None, 60.0, 18.0):
        model = SlayModel(replace(bare, stinger_exit_angle_deg=angle))
        strains.append(-model.strains(model.solve()[1]).min())
    assert strains[1] == pytest.approx(strains[0], rel=0.01)
    assert strains[2] > 1.5 * strains[0]


def test_rollers_raise_the_peak_moment():
    bare = replace(CASE, structure=None)
    strains = [-SlayModel(c).strains(SlayModel(c).solve()[1]).min()
               for c in (bare, replace(bare, roller_spacing_m=9.0))]
    assert strains[1] > 1.02 * strains[0]


# -- design and surrogate -----------------------------------------------------------

def test_design_is_reproducible_and_invertible():
    first, again = study.design(20, 5), study.design(20, 5)
    assert first == again != study.design(20, 6)
    for sample in first:
        case = study.case_from_sample(sample)
        assert study.cut_reasons(case) == []
        assert study.sample_from_case(case) == pytest.approx(sample, rel=1e-9)


def test_surrogate_accepts_the_centre_and_refuses_outside():
    model = surrogate.Surrogate.load()
    found = model.predict(CASE)
    for target in ("hog", "sag"):
        assert 0 < found[target].strain <= found[target].upper_strain
    too_long = replace(CASE, structure=replace(CASE.structure, length_m=14.0))
    with pytest.raises(surrogate.OutsideValidityError, match="length_to_diameter"):
        model.predict(too_long)


@pytest.mark.parametrize("change, reason", [
    ({"roller_spacing_m": 9.0}, "rollers"),
    ({"stinger_exit_angle_deg": 30.0}, "limited length"),
    ({"weight_in_air_n_per_m": 3000.0}, "weight in air"),
    ({"seabed_stiffness_n_per_m2": 1e5}, "seabed"),
    ({"section": replace(STEEL, hardening_exponent=15.0)}, "steel curve"),
    ({"water_depth_m": 1500.0, "tension_n": 1.8e6}, "top_height_m"),
    ({"water_depth_m": 30.0, "tension_n": 700e3}, "top_height_m"),
])
def test_each_unsampled_feature_is_refused(change, reason):
    with pytest.raises(surrogate.OutsideValidityError, match=reason):
        surrogate.Surrogate.load().predict(replace(CASE, **change))


def test_very_flexible_ends_are_refused():
    soft = replace(CASE.structure, end_rotational_stiffness_nm_per_rad=
                   STEEL.bending_stiffness_nm2 / 3.5)
    with pytest.raises(surrogate.OutsideValidityError, match="end flexibility"):
        surrogate.Surrogate.load().predict(replace(CASE, structure=soft))


def test_every_sampled_bound_is_enforced():
    """One quantity at a time moved 5 % beyond each bound of the box."""
    middle = {p.name: math.sqrt(p.lower * p.upper) if p.log else (p.lower + p.upper) / 2
              for p in study.PARAMETERS}
    assert surrogate.validity_reasons(study.case_from_sample(middle)) == []
    for p in study.PARAMETERS:
        for value in (p.lower * 0.95, p.upper * 1.05):
            case = study.case_from_sample({**middle, p.name: value})
            assert any(p.name in r for r in surrogate.validity_reasons(case)), (p.name, value)


def test_strain_above_the_fitted_maximum_is_refused():
    tight = replace(CASE, stinger_radius_m=82.0,
                    structure=replace(CASE.structure, length_m=9.5))
    with pytest.raises(surrogate.OutsideValidityError, match="above the fitted maximum"):
        surrogate.Surrogate.load().predict(tight)


def test_stored_model_matches_the_sampled_range_and_grades():
    data = json.loads(surrogate.MODEL_PATH.read_text(encoding="utf-8"))
    assert data["validity"] == {p.name: [p.lower, p.upper] for p in study.PARAMETERS}
    smys = data["validity"]["smys_pa"]
    assert all(smys[0] <= s <= smys[1] for s in GRADE_SMYS_PA.values())
    assert data["study"]["sets"]["train"]["seed"] != data["study"]["sets"]["held_out"]["seed"]


ANCHORS = json.loads((Path(__file__).parent / "held_out_anchors.json").read_text())


@pytest.mark.parametrize("anchor", ANCHORS, ids=lambda a: f"case{a['case']}")
def test_held_out_anchors(anchor):
    """Retained held-out cases: the beam model still gives the recorded strains."""
    case = study.case_from_sample(anchor["sample"])
    model = SlayModel(case)
    hog = model.position(anchor["hog_position_m"])
    sag = model.position(anchor["sag_position_m"])
    assert hog.hog_strain == pytest.approx(anchor["ils_hog_strain"], rel=0.02)
    assert sag.sag_strain == pytest.approx(anchor["ils_sag_strain"], rel=0.01)
    found = surrogate.Surrogate.load().predict(case)
    assert found["hog"].strain == pytest.approx(anchor["ils_hog_strain"], rel=0.12)
    assert found["sag"].strain == pytest.approx(anchor["ils_sag_strain"], rel=0.05)


def test_review_emerged_pipe():
    case = replace(CASE, section=ELASTIC, water_depth_m=90, firing_line_height_m=10,
                   weight_in_air_n_per_m=2500, tension_n=350e3)
    assert case.line().horizontal_tension_n == 235e3
    lam = math.sqrt(ELASTIC.bending_stiffness_nm2 / 235e3)
    strain = sagbend_end_strain(case)
    assert strain == pytest.approx(.2 * (25 + lam) / (235 * (lam + .2)))
    check = sagbend_check("sag", bending_strain=strain, effective_tension_n=235e3,
                          depth_m=90, section=ELASTIC)
    assert check.demand == pytest.approx(407.51, abs=.01)
    assert not check.passes


def test_review_inconsistent_grade():
    with pytest.raises(ValueError, match="SMYS"):
        overbend_check("hog", bending_strain=.0023, tension_n=700e3,
                       section=replace(STEEL, smys_pa=360e6), grade="X70", analysis="static")


def test_review_sagbend_grid():
    with pytest.raises(ValueError, match="sagbend_points"):
        SlayModel(replace(CASE, section=ELASTIC)).sweep(sagbend_points=0)


@pytest.mark.parametrize("settings,angle", [
    (dict(roller_spacing_m=12, stinger_exit_angle_deg=18), 17.4397),
    (dict(water_depth_m=50, tension_n=150e3, stinger_radius_m=500), 20.3832),
])
def test_review_last_loaded_stinger(settings, angle):
    # Final roller edge is at 61/200 rad. Continuous contact reaches
    # atan2(174.1487, 18.6920 + 450) in the shallow case.
    model = SlayModel(replace(CASE, section=ELASTIC, **settings))
    assert model._lift_off_deg(model.solve()[1]) == pytest.approx(angle, abs=.01)


@pytest.mark.parametrize("step", [0, -1, math.nan, math.inf])
@pytest.mark.parametrize("name", ["fine_m", "coarse_m"])
def test_review_mesh(name, step):
    with pytest.raises(ValueError, match=name):
        SlayModel(CASE, **{name: step})


def test_review_compressive_strain():
    with pytest.raises(ValueError, match="strain"):
        replace(STEEL, hardening_exponent=20).stress(-.005)


def test_review_missing_position():
    model = SlayModel(replace(CASE, section=ELASTIC))
    model.position(45)
    with pytest.raises(ValueError, match="centre"):
        model.position(None)
    with pytest.raises(ValueError, match="structure"):
        SlayModel(replace(CASE, structure=None)).position(45)


def test_review_degenerate_fit():
    with pytest.raises(ValueError, match="constant"):
        surrogate.fit_target(np.ones((2, 8)), np.full(2, .002), np.full(2, .003),
                             "hog", degree=1, ridge=1e-5, maximum_strain=.006)


def test_review_invalid_prediction():
    data = json.loads(surrogate.MODEL_PATH.read_text())
    data["targets"]["hog"]["upper_factor"] = math.nan
    with pytest.raises(ValueError, match="finite"):
        surrogate.Surrogate(data).predict(CASE)


def _review_row(radius):
    case = SlayCase(PipeSection(.3239, .016, 450e6), 500, 150, 0, radius, 300e3,
                    InLineStructure(3, 9806.65, 200e6))
    return dict(study.sample_from_case(case), status="ok", ils_hog_strain=.002449758,
                ils_sag_strain=.001, tension_n=case.tension_n)


@pytest.mark.parametrize("count", [0, 1])
def test_review_small_training_table(tmp_path, count):
    from digitalmodel.installation.pipelay.ils.train import train

    (tmp_path / "manifest.json").write_text("{}")
    study.write_rows(tmp_path / "train.csv", [_review_row(130)] * count)
    study.write_rows(tmp_path / "held_out.csv", [_review_row(114)])
    with pytest.raises(ValueError, match="usable"):
        train(tmp_path, compare_boosting=False)


@pytest.mark.parametrize("missing", [True, False])
def test_review_held_out_static_strain(tmp_path, missing):
    from digitalmodel.installation.pipelay.ils.train import train

    rows = [dict(a["sample"], status="ok", ils_hog_strain=a["ils_hog_strain"],
                 ils_sag_strain=a["ils_sag_strain"]) for a in ANCHORS]
    (tmp_path / "manifest.json").write_text("{}")
    study.write_rows(tmp_path / "train.csv", rows + [_review_row(130)])
    held = [_review_row(114)]
    if missing:
        held.append(dict(held[0], ils_hog_strain=math.nan))
    study.write_rows(tmp_path / "held_out.csv", held)
    if missing:
        with pytest.raises(ValueError, match="finite"):
            train(tmp_path, compare_boosting=False)
    else:
        # 0.002449758 + 300000/(207e9 * .015476742) exceeds 0.0025.
        metrics = train(tmp_path, compare_boosting=False)["targets"]["hog"]["held_out"]
        assert (metrics["static_limit_failures"], metrics["passes"]) == (1, 0)
