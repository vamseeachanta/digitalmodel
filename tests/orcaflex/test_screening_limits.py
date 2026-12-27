"""Station, environment, installation and mooring checks with independent hand values."""

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.orcaflex import code_check_engine as checks
from digitalmodel.orcaflex import model_builder as models
from digitalmodel.orcaflex import mooring_design as mooring
from digitalmodel.orcaflex.batch_parametric import CaseResult, ParametricResultsSummary
from digitalmodel.orcaflex.environment import CurrentProfile, WaveSpectrumParams
from digitalmodel.orcaflex.fowt_mooring_workflow import FOWTMooringWorkflow
from digitalmodel.orcaflex.installation_analysis import SlingConfig, SplashZoneInput
from digitalmodel.orcaflex.mooring_design_fowt import DynamicCableConfig, check_watch_circle_vs_cable
from digitalmodel.orcaflex.mooring_workflow import MooringMBLWorkflow


def test_extreme_fibre():
    pipe = checks.APIRP2RDInput()
    # Z = pi (D^4 - d^4)/(32 D) = 0.00112182 m³, extreme stress = 356.56 MPa.
    for moment in (400, -400):
        result = checks.check_api_rp_2rd(pipe, [0], [0], [moment])[0]
        assert result.utilisation == pytest.approx(356.56 / (0.67 * 448), rel=2e-5)
        assert not result.pass_


@pytest.mark.parametrize("value", [True, np.bool_(True)])
def test_boolean_design_factor(value):
    with pytest.raises(ValueError, match="design_factor"):
        checks.APIRP2RDInput(design_factor=value)


CABLE = dict(suspended_length=250, hang_off_elevation=80, nominal_horizontal_span=220, mbr_limit_m=50)


def test_boolean_workflow_radius():
    with pytest.raises(ValueError, match="watch_circle_radius"):
        FOWTMooringWorkflow().router({"fowt_mooring": {"watch_circle_radius": True, "cable": CABLE}})


def test_unrounded_envelope():
    result = checks.check_api_rp_2rd(checks.APIRP2RDInput(), [0], [5932.955602], [0])[0]
    assert not result.pass_
    env = checks.UtilisationEnvelope(arc_lengths=[0], utilisations=[result.utilisation])
    assert not env.to_dict()["overall_pass"]
    assert env.max_utilisation == pytest.approx(1.000020)


@pytest.mark.parametrize("values", [[0.6], [0.6, -1.4], [0.6, -np.inf]])
def test_invalid_envelope(values):
    env = checks.UtilisationEnvelope(arc_lengths=[0, 10], utilisations=values)
    assert not env.passes()


@pytest.mark.parametrize("bearing,angle", [(0, 90), (90, 0), (180, 270), (270, 180)])
def test_east_north_axes(bearing, angle):
    # Orcina direction conventions, positive CCW from +X, propagation toward bearing.
    current = CurrentProfile(direction=bearing).to_orcaflex_dict()
    assert set(current["CurrentDirection"]) == {angle}
    assert WaveSpectrumParams(direction=bearing).to_orcaflex_dict()["WaveDirection"] == angle


def test_critical_finite_only():
    cases = [CaseResult(case_id=str(i), status="completed", max_utilisation=u)
             for i, u in enumerate([np.nan, None, 1.4])]
    summary = ParametricResultsSummary(results=cases)
    assert summary.get_critical_case("max_utilisation").max_utilisation == 1.4
    assert ParametricResultsSummary(results=cases[:2]).get_critical_case("max_utilisation") is None


def test_zero_frequency_panel():
    f = np.r_[0.0, np.arange(80, 501) / 1000]
    s = WaveSpectrumParams().spectral_density(f)
    # Composite trapezoidal integral including the 0 to 0.08 Hz panel.
    assert np.sum((s[1:] + s[:-1]) * np.diff(f) / 2) == pytest.approx(9 / 16)


@pytest.mark.parametrize("bad", [
    np.r_[np.arange(11) / 100, np.nan],
    np.r_[np.arange(11) / 100, np.inf],
    np.r_[-0.01, np.arange(11) / 100],
    [0.0, 0.05, True],
    [0.0, 0.05, None],
    np.array([0, 5], dtype="timedelta64[s]"),
    np.ma.masked_array([0.0, 0.05, 0.1], [0, 1, 0]),
])
def test_spectrum_refuses_bad_frequencies(bad):
    # A NaN made the m0 integral NaN and skipped normalisation (#8861 round 2):
    # the finite bins integrated to 0.292753 m^2 instead of 9/16.
    with pytest.raises((TypeError, ValueError)):
        WaveSpectrumParams().spectral_density(bad)


def test_spectrum_integer_grid():
    s = WaveSpectrumParams().spectral_density(np.arange(0, 51, dtype=np.int32) / 100)
    assert np.sum((s[1:] + s[:-1]) * 0.01 / 2) == pytest.approx(9 / 16)


def test_sling_revalidation():
    with pytest.raises(ValueError):
        SlingConfig(most_loaded_share=0.5, sling_mbl_kN=np.inf).calculate_sling_tension(800)
    sling = SlingConfig(most_loaded_share=0.5)
    assert sling.calculate_sling_tension(800)["achieved_safety_factor"] == 3.10
    sling.most_loaded_share = np.nan
    with pytest.raises(ValueError):
        sling.calculate_sling_tension(800)


def test_buoy_tonnes():
    # Orcina SI units, 5000 kg = 5 t.
    assert models.Buoy6DConfig().to_orcaflex_dict()["Mass"] == 5


def test_steel_annulus():
    od, bore = 0.4064, 0.3556
    props = models.build_scr_model(riser_od=od, riser_id=bore)["line_types"]["SCR_Steel"]
    area = math.pi * (od**2 - bore**2) / 4
    assert props["mass_per_unit_length"] == pytest.approx(7850 * area)
    assert props["axial_stiffness"] == pytest.approx(210e9 * area)
    assert props["bending_stiffness"] == pytest.approx(210e9 * math.pi * (od**4 - bore**4) / 64)
    assert models.LineSectionProperties(**props).weight_in_water_per_m == pytest.approx(1036.55, abs=0.01)


def test_pre_entry_inertia():
    result = SplashZoneInput(submerged_weight_kN=435, projected_area_m2=2.25,
                             height_m=2.875).calculate_splash_zone_loads()
    # Tension just above water at peak upward tip acceleration is a lower bound.
    assert result["max_dynamic_hook_load_kN"] >= 500 * (1 + 1.5 * (math.pi / 4)**2 / 9.80665)


def test_still_water_entry():
    result = SplashZoneInput(crane_tip_heave_m=0).calculate_splash_zone_loads()
    assert result["slamming_force_kN"] == pytest.approx(0.5 * 1.025 * 5 * 25 * 0.25**2, abs=0.05)


def test_submerged_lowering():
    result = SplashZoneInput(crane_tip_heave_m=0, slam_coefficient=0).calculate_splash_zone_loads()
    assert result["min_dynamic_hook_load_kN"] == pytest.approx(350 - 1.025 * 25 * 0.25**2, abs=0.05)


def test_mooring_chord():
    line = models.build_mooring_line(1000, 1000)["objects"]["line"]
    assert math.hypot(990, line["EndBX"], line["EndBY"]) <= 1000
    with pytest.raises(ValueError):
        models.build_mooring_line(1000, 900)


def test_lazy_wave_chord():
    # 1450 m < hypot(1490, 400, 20) = 1542.89 m.
    with pytest.raises(ValueError, match="span"):
        models.build_lazy_wave_model(1500, 100)


def test_chain_capacities():
    # InterMoor Product Manual, chain breaking loads, p. 50 (kN).
    keys = ["R4_76mm_chain", "R4_84mm_chain", "R4S_84mm_chain", "R5_84mm_chain"]
    assert [mooring.MOORING_MATERIAL_LIBRARY[k].mbl for k in keys] == [6001, 7208, 7997, 8418]
    design = mooring.MooringLineDesign(segments=[dict(material_key=keys[-1], length=500)])
    fixtures = Path(__file__).resolve().parents[1] / "citations" / "fixtures"
    row = design.check_mbl_with_safety_factor(5070, repo_root=fixtures)["results"][keys[-1]]
    assert row["utilisation_with_sf"] == round(5070 * 1.67 / 8418, 4)
    assert not row["passes"]


@pytest.mark.parametrize("value", [-5200, True, -np.inf, np.nan])
def test_tension_domain(value):
    design = mooring.MooringLineDesign()
    for check in [design.check_mbl, design.check_mbl_with_safety_factor]:
        with pytest.raises(ValueError, match="max_tension_kn"):
            check(value)
    with pytest.raises(ValueError, match="max_tension_kn"):
        MooringMBLWorkflow().router({"basename": "mooring_mbl", "mooring_mbl_design": {"max_tension_kn": value}})


def test_piecewise_equilibrium():
    # Continuous H, vertical increments w ds, rises 128.076 + 1304.617 + 57.307 m.
    result = mooring.MooringLineDesign(target_pretension=500).estimate_catenary()
    assert result.horizontal_tension == pytest.approx(214.80, abs=0.01)
    assert result.grounded_length == pytest.approx(146.278, abs=0.01)
    assert result.anchor_radius == pytest.approx(77.464 + 1236.430 + 139.058 + 146.278, abs=0.01)


def test_spread_depth():
    design = mooring.MooringLineDesign(water_depth=100, fairlead_depth=0, target_pretension=300,
                                       segments=[dict(material_key="R4_76mm_chain", length=500)])
    layout = mooring.SpreadMooringConfig(water_depth=200, line_design=design).generate_layout()
    assert layout[0]["anchor_radius"] == pytest.approx(500 - math.sqrt(80000) + 100 * math.acosh(3), abs=0.05)


@pytest.mark.parametrize("value", [True, np.bool_(True)])
def test_boolean_cable_dimensions(value):
    with pytest.raises(ValueError):
        check_watch_circle_vs_cable(value, DynamicCableConfig(**CABLE))
    for name in CABLE:
        with pytest.raises(ValueError, match=name):
            DynamicCableConfig(**{**CABLE, name: value})


@pytest.mark.parametrize("depth,tension", [(110, 200), (10, np.nan)])
def test_catenary_domain(depth, tension):
    with pytest.raises(ValueError):
        mooring.solve_catenary(100, 300, 1000, depth, tension)


def test_text_sag_flag():
    with pytest.raises(ValueError, match="catenary"):
        mooring.estimate_line_length(100, 3, "false")
    assert mooring.estimate_line_length(100, 3, False) == 300


def test_mooring_source():
    # Faltinsen (1990), table of contents, mooring systems begin on p. 257.
    for doc in (mooring.__doc__, mooring.solve_catenary.__doc__):
        assert "Faltinsen" in doc and "ch. 8" in doc.lower()
