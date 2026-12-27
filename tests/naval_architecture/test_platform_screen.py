"""Platform feasibility screen (PRO-162, #5483): four engines in order, one table.

The inputs are the registry example's, all invented. Each number in the table is
compared with the engine called alone on the same inputs, and the riser travel sum is
checked by hand.
"""

import copy
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.drilling_riser.heave_response import RiserTravelInput, riser_travel
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen
from digitalmodel.naval_architecture.platform_screen import (
    FAIL,
    NOT_EVALUATED,
    PASS,
    platform_screen,
)
from digitalmodel.naval_architecture.semisub_heave import G, HeaveInput, heave_screen, members_from_semi
from digitalmodel.naval_architecture.semisub_stability import SemiInput, semisub_stability

EXAMPLE = Path(__file__).resolve().parents[2] / "examples/workflows/platform-screen/input.yml"


def example_inputs() -> dict:
    data = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))["platform_screen"]
    data.pop("case")
    data.pop("outputs")
    return data


def four_lines() -> dict:
    """The example with one line per corner: quicker, for the refusal and failure cases."""
    data = example_inputs()
    data["mooring"]["lines"] = data["mooring"]["lines"][::2]
    return data


@pytest.fixture(scope="module")
def inputs():
    """The example, off the centre and in denser water, so LCG and density are carried."""
    data = example_inputs()
    data["hull"].update(lcg_m=1.5, rho_t_m3=1.026)
    data["riser"]["tensioner_x_m"] = 3.0
    return data


@pytest.fixture(scope="module")
def result(inputs):
    return platform_screen(copy.deepcopy(inputs), with_sensitivity=False)


def row(result, check):
    (found,) = [r for r in result["table"] if r["check"] == check]
    return found


def test_every_number_matches_the_engine_called_alone(inputs, result):
    # mooring
    mooring = screen({**copy.deepcopy(inputs["mooring"]), "water_depth": inputs["water_depth_m"]})
    assert row(result, "mooring safety factor, intact")["value"] == mooring["intact"]["min_safety_factor"]
    assert (row(result, "mooring safety factor, worst line lost")["value"]
            == mooring["worst_case_min_safety_factor"])

    # stability, with the vertical loads as weights at the fairleads and the tensioner
    hull = copy.deepcopy(inputs["hull"])
    draft = hull["draft_m"]
    weight, moment = hull["weight_t"], hull["weight_t"] * hull["kg_m"]
    long_moment = hull["weight_t"] * hull["lcg_m"]
    fairlead = {line["name"]: line["fairlead"] for line in inputs["mooring"]["lines"]}
    pull = 0.0
    for line in mooring["intact"]["lines"]:
        t = math.sqrt(line["fairlead_tension_N"] ** 2 - line["horizontal_tension_N"] ** 2) / (G * 1000)
        pull += t
        moment += t * (draft + fairlead[line["line"]][2])
        long_moment += t * fairlead[line["line"]][0]
    riser_t = inputs["riser"]["top_tension_n"] / (G * 1000)
    moment += riser_t * (draft + inputs["riser"]["tensioner_elevation_m"])
    long_moment += riser_t * inputs["riser"]["tensioner_x_m"]
    total = weight + pull + riser_t
    hull.update(weight_t=total, kg_m=moment / total, lcg_m=long_moment / total)
    assert result["engines"]["stability"]["loads"]["lcg_with_loads_m"] == pytest.approx(
        long_moment / total, rel=1e-12)
    semi = SemiInput.from_dict(hull)
    stab = semisub_stability(semi)
    assert row(result, "GM, intact")["value"] == pytest.approx(stab.gm_trans_m, rel=1e-12)
    agree = row(result, "weight plus vertical loads within the displacement at the draft")
    assert agree["value"] == pytest.approx(total, rel=1e-12)
    assert agree["limit"] == pytest.approx(stab.displacement_t, rel=1e-12)
    ballast = row(result, "ballast needed within the tanks, largest tank unavailable")
    assert ballast["value"] == pytest.approx(stab.ballast.required_t, rel=1e-12)
    assert ballast["limit"] == pytest.approx(stab.ballast.usable_with_one_unavailable_t, rel=1e-12)
    heel = row(result, "flooded equilibrium heel, worst compartment")
    assert heel["value"] == pytest.approx(max(abs(f.equilibrium_heel_deg) for f in stab.flooded), rel=1e-12)

    # heave: the mass is the weight plus the ballast; the vertical loads are not mass
    mass = weight + stab.ballast.required_t
    heave = heave_screen(HeaveInput(members=members_from_semi(semi), mass_t=mass,
                                    water_depth_m=inputs["water_depth_m"],
                                    rho_t_m3=inputs["hull"]["rho_t_m3"],
                                    added_mass_t=inputs["heave"]["added_mass_t"],
                                    damping_kn_s_m=inputs["heave"]["damping_kn_s_m"]),
                         (inputs["sea_state"]["period_s"],))
    amplitude = heave.rao_m_m[0] * 1.86 * inputs["sea_state"]["hs_m"] / 2.0  # 1.86 Hs, not capped here
    engines = result["engines"]
    assert engines["heave"]["design_wave_capped"] is False
    assert engines["heave"]["heave_amplitude_m"] == pytest.approx(amplitude, rel=1e-12)

    # riser travel, intact and worst line lost
    riser, sea = inputs["riser"], inputs["sea_state"]
    common = dict(
        riser_length_m=inputs["water_depth_m"] - riser["wellhead_height_m"] + riser["tensioner_elevation_m"],
        top_tension_n=riser["top_tension_n"], weight_in_water_n_m=riser["weight_in_water_n_m"],
        axial_stiffness_n=riser["axial_stiffness_n"], dynamic_offset_m=sea["dynamic_offset_m"],
        heave_amplitude_m=amplitude, tide_amplitude_m=sea["tide_amplitude_m"],
        draft_change_m=riser["draft_change_m"], up_travel_available_m=riser["up_travel_available_m"],
        down_travel_available_m=riser["down_travel_available_m"],
        neutral_position_basis=riser["neutral_position_basis"])
    intact = riser_travel(RiserTravelInput(steady_offset_m=mooring["intact"]["offset_m"], **common))
    lost = riser_travel(RiserTravelInput(steady_offset_m=mooring["largest_offset_m"], **common))
    assert row(result, "riser up travel")["value"] == pytest.approx(intact.up_travel_m, rel=1e-12)
    assert row(result, "riser down travel, intact")["value"] == pytest.approx(intact.down_travel_m, rel=1e-12)
    assert (row(result, "riser down travel, worst line lost")["value"]
            == pytest.approx(lost.down_travel_m, rel=1e-12))


def test_hand_check_of_the_riser_down_travel_sum(inputs, result):
    eng = result["engines"]
    length = 1000.0 - 5.0 + 20.0
    offset = eng["mooring"]["intact_offset_m"] + 3.0  # steady + dynamic
    set_down = length - math.sqrt(length**2 - offset**2)
    heave = eng["heave"]["rao_m_m"] * 1.86 * 6.0 / 2.0
    down = set_down + heave + 1.0 + 0.5  # + tide + draft change
    up = heave + 1.0 + 0.5  # tensioned neutral: no stretch in the up travel
    assert eng["riser"]["riser_length_m"] == length
    assert row(result, "riser down travel, intact")["value"] == pytest.approx(down, rel=1e-9)
    assert row(result, "riser up travel")["value"] == pytest.approx(up, rel=1e-12)
    assert row(result, "riser down travel, intact")["margin"] == pytest.approx(7.5 - down, rel=1e-9)


def test_table_gives_value_limit_margin_verdict_and_the_governing_check(result):
    for r in result["table"]:
        assert r["verdict"] == PASS
        assert {"value", "limit", "margin", "utilisation"} <= set(r)
    governing = max(result["table"], key=lambda r: r["utilisation"])
    assert result["governing_check"] == governing["check"]
    assert result["overall_verdict"] == PASS


@pytest.mark.slow
def test_sensitivity_names_the_input_that_moves_the_governing_margin_most(inputs, result):
    full = platform_screen(copy.deepcopy(inputs))
    sens = full.pop("sensitivity")
    assert full == result
    assert sens["step_fraction"] == 0.05
    assert set(sens["inputs"]) == {"water_depth_m", "draft_m", "riser_stroke"}
    swings = {name: entry["largest_change"] for name, entry in sens["inputs"].items()}
    assert sens["moves_governing_margin_most"] == max(swings, key=swings.get)
    # The ballast check governs and the stroke does not enter it.
    assert swings["riser_stroke"] == 0.0


def test_a_refused_riser_is_not_evaluated_and_the_screen_does_not_pass():
    data = four_lines()
    data["riser"]["top_tension_n"] = 1.0e6  # below the riser's weight in water, 1500 N/m x 1015 m
    out = platform_screen(data, with_sensitivity=False)
    riser_rows = [r for r in out["table"] if r["engine"] == "riser"]
    assert len(riser_rows) == 3
    for r in riser_rows:
        assert r["verdict"] == NOT_EVALUATED and r["value"] is None
        assert r["reason"].startswith("riser refused: top_tension_n")
    assert out["overall_verdict"] == NOT_EVALUATED


def test_a_refused_mooring_leaves_every_check_that_needs_it_not_evaluated():
    data = four_lines()
    data["mooring"]["lines"] = data["mooring"]["lines"][:2]
    out = platform_screen(data, with_sensitivity=False)
    assert all(r["verdict"] == NOT_EVALUATED for r in out["table"])
    assert "at least three lines" in out["table"][0]["reason"]
    assert out["overall_verdict"] == NOT_EVALUATED
    assert out["governing_check"] is None


def test_no_heave_rao_at_resonance_without_damping_is_not_evaluated():
    data = four_lines()
    del data["heave"]["damping_kn_s_m"]
    base = platform_screen(four_lines(), with_sensitivity=False)
    data["sea_state"]["period_s"] = base["engines"]["heave"]["natural_period_s"]
    out = platform_screen(data, with_sensitivity=False)
    riser_rows = [r for r in out["table"] if r["engine"] == "riser"]
    assert all(r["verdict"] == NOT_EVALUATED for r in riser_rows)
    assert "no RAO within 15 %" in riser_rows[0]["reason"]
    assert out["overall_verdict"] == NOT_EVALUATED


def test_a_short_stroke_fails_and_governs():
    data = four_lines()
    data["riser"]["up_travel_available_m"] = 2.0
    out = platform_screen(data, with_sensitivity=False)
    up = row(out, "riser up travel")
    assert up["verdict"] == FAIL and up["margin"] < 0 and up["utilisation"] > 1
    assert out["overall_verdict"] == FAIL
    governing = max(out["table"], key=lambda r: r["utilisation"])
    assert out["governing_check"] == governing["check"]
    assert governing["engine"] == "riser"


def test_weight_above_the_displacement_is_a_disagreement():
    data = four_lines()
    data["hull"]["weight_t"] = 31000.0  # above 30,700.8 t at the 20 m draft
    out = platform_screen(data, with_sensitivity=False)
    assert row(out, "weight plus vertical loads within the displacement at the draft")["verdict"] == FAIL
    assert row(out, "ballast needed within the tanks, largest tank unavailable")["verdict"] == NOT_EVALUATED
    assert out["overall_verdict"] == FAIL


@pytest.mark.parametrize("section, key", [("criteria", "gm_min_m"), ("riser", "top_tension_n"),
                                          ("sea_state", "hs_m"), ("hull", "draft_m")])
def test_a_missing_input_is_refused_by_name(section, key):
    data = example_inputs()
    del data[section][key]
    with pytest.raises(ValueError, match=f"{section}: missing input {key}"):
        platform_screen(data)


@pytest.mark.parametrize("section", ["platform_screen", "riser", "hull", "criteria"])
def test_an_unknown_input_is_refused_by_name(section):
    data = example_inputs()
    target = data if section == "platform_screen" else data[section]
    target["top_tensoin_n"] = 1.0
    with pytest.raises(ValueError, match=f"{section}: unknown input top_tensoin_n"):
        platform_screen(data)


def test_the_mooring_takes_the_water_depth_from_the_top_level():
    data = example_inputs()
    data["mooring"]["water_depth"] = 500.0
    with pytest.raises(ValueError, match="mooring: unknown input water_depth"):
        platform_screen(data)


def test_the_draft_sensitivity_moves_the_fairleads_and_the_tensioner_with_the_hull():
    from digitalmodel.naval_architecture.platform_screen import _varied

    data = example_inputs()
    deeper = _varied(data, "draft_m", 1.05)  # 20 m -> 21 m
    assert deeper["hull"]["draft_m"] == pytest.approx(21.0)
    assert deeper["riser"]["tensioner_elevation_m"] == pytest.approx(19.0)
    assert all(line["fairlead"][2] == pytest.approx(-16.0) for line in deeper["mooring"]["lines"])
    # The keel-relative heights stay fixed on the platform.
    assert deeper["hull"]["draft_m"] + deeper["riser"]["tensioner_elevation_m"] == pytest.approx(40.0)


@pytest.mark.parametrize("key", ["mooring_sf_intact_min", "mooring_sf_line_lost_min"])
@pytest.mark.parametrize("value", [0, 0.99, math.inf, math.nan])
def test_breaking_load_is_a_lower_bound(key, value):
    data = example_inputs()
    data["criteria"][key] = value
    with pytest.raises(ValueError, match=key):
        platform_screen(data)


def test_boolean_wave_height():
    data = example_inputs()
    data["sea_state"]["hs_m"] = True
    with pytest.raises(ValueError, match="hs_m"):
        platform_screen(data)


def test_integer_line_names_preserve_loads():
    data = example_inputs()
    data["hull"].pop("compartments")
    baseline = platform_screen(data, with_sensitivity=False)
    for i, line in enumerate(data["mooring"]["lines"], 1):
        line["name"] = i
    result = platform_screen(data, with_sensitivity=False)
    assert row(result, "mooring safety factor, intact")["value"] == pytest.approx(4.133221)
    assert row(result, "GM, intact")["value"] == row(baseline, "GM, intact")["value"]


def test_empty_fairlead_refuses_draft_sensitivity():
    data = four_lines()
    data["mooring"]["lines"][0]["fairlead"] = []
    result = platform_screen(data)
    assert result["overall_verdict"] == NOT_EVALUATED
    assert "refused" in result["sensitivity"]["inputs"]["draft_m"]["up"]
