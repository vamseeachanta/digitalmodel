"""Calculation-report template: answer first, code spread and sign-off, FEA capacity, working behind."""
from copy import deepcopy
from html import escape
import hashlib
from pathlib import Path
import re
import runpy

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.fea_capacity import (
    CODE_NOT_HELD, FEA, PADEYE_ROWS, CapacityRow, capacity_rows, fea_preparation,
)
from digitalmodel.code_sensitivity.report import fmt_number, render_report
from digitalmodel.code_sensitivity.workflow import router

ROOT = Path(__file__).resolve().parents[2]
N001, D273 = "DNVGL-ST-N001 (2016-06)", "DNV 2.7-3 (2011-05)"
PADEYE = dict(gross_mass_t=40., plate_thickness_mm=50., pin_diameter_mm=80.,
              hole_diameter_mm=82., outer_radius_mm=100., yield_strength_mpa=355.)
PIPE = dict(outside_diameter_m=0.508, wall_thickness_m=0.0222, smys_mpa=450.0, smts_mpa=531.0)
WALL = dict(outside_diameter_m=0.508, corrosion_allowance_m=0.001, smys_mpa=448.0, smts_mpa=531.0)
F101 = "DNV-ST-F101 (factors of DNV-OS-F101, 2013)"

# One case per registered module that runs two or more codes; inputs from the module's own tests.
CASES = {
    "pressure_containment": ({**PIPE, "internal_pressure_mpa": 10.0}, "API RP 1111"),
    "collapse": ({**PIPE, "external_pressure_mpa": 10.0}, "API RP 1111"),
    "propagating_buckle": ({**WALL, "wall_thickness_m": 0.0254, "external_pressure_mpa": 6.0}, F101),
    "required_wall_thickness": ({**WALL, "internal_pressure_mpa": 20.0}, F101),
    "sn_fatigue": ({"stress_range_mpa": 50.0, "thickness_mm": 16.0}, "DNV-RP-C203"),
    "sn_fatigue_damage": ({"stress_range_mpa": 50.0, "thickness_mm": 16.0, "block_cycles": 1e6}, "DNV-RP-C203"),
    "sn_fatigue_knee": ({}, "DNV-RP-C203"),
    "mooring_strength": ({"mean_tension_kn": 1500.0, "dynamic_tension_kn": 1500.0, "mbs_kn": 6000.0},
                         "API RP 2SK (2005)"),
    "cathodic_protection": ({"surface_area_m2": 100.0, "design_life_years": 20.0}, "DNV-RP-B401 (2021)"),
    "viv_screening": (dict(direction="cross_flow", od_m=0.5, wt_m=0.05, span_length_m=20.0, e_modulus_pa=2e11,
                           steel_density_kgm3=7800.0, content_density_kgm3=1000.0, water_density_kgm3=1000.0,
                           current_velocity_ms=3.5, seabed_gap_m=0.5, structural_damping=0.015, gamma_on_IL=1.1,
                           gamma_on_CF=1.2, gamma_k=1.15), "DNV-RP-F105 (2006), free-span onset"),
    "wind_basis": ({"speed_m_s": 30.0, "period_s": 600}, "OCIMF MEG4 (2018)"),
    "lifting_padeye": (PADEYE, N001),
    "lift_dynamic_factor": ({"gross_mass_t": 40.0}, N001),
    "morison_member": (dict(diameter_m=1.5, water_depth_m=40.0, wave_height_m=5.0, wave_period_s=9.0,
                            current_speed_ms=0.6, roughness_m=0.02, surface="rough", storm_type="extratropical",
                            kinematics_factor=0.95, structure="four_leg_end_on", stretching="none"),
                       "DNV-RP-C205 (2010)"),
    "berth_line_limit": (dict(tension_kn=300.0, line_mbl_kn=784.5, ship_design_mbl_kn=640.0,
                              pretension_percent_mbl=7.5), "OCIMF MEG4 (2018)"),
    "tank_vertical_acceleration": (dict(length_m=320.0, beam_m=58.0, block_coefficient=0.82,
                                        scantling_draft_m=21.0, draft_m=21.0, design_speed_kn=15.5, x_m=272.0,
                                        offset_starboard_m=20.0, sea="head"),
                                   "ABS SVR (2014) 5C-1-3/5.7"),
    "mooring_line_fatigue": (dict(component="studless_chain", diameter_mm=84.0, tension_range_kn=100.0,
                                  cycles_per_year=1.0e6, service_life_years=20.0, adjacent_damage_ratio=0.9),
                             "API RP 2SK (2005)"),
    "corroded_pipe_pressure": (dict(outside_diameter_mm=508.0, wall_thickness_mm=12.7, defect_depth_mm=5.08,
                                    defect_length_mm=254.0, smys_mpa=360.0, smts_mpa=460.0, maop_mpa=11.45),
                               "ASME B31G (2012), original"),
    "tubular_column_compression": (dict(outside_diameter_mm=508.0, wall_thickness_mm=12.7, effective_length_m=15.0,
                                        yield_strength_mpa=345.0, axial_force_kn=2500.0),
                                   "API RP 2A-WSD (21st edition)"),
    "berthing_energy": (dict(displacement_t=50_000.0, lbp_m=175.0, beam_m=30.0, draft_m=11.0, dwt_t=40_000.0,
                             water_depth_m=13.2, contact_x_from_bow_m=43.75, fender_rated_energy_knm=700.0),
                        "PIANC WG33 (2002)"),
    "lift_point_tension": (dict(gross_mass_t=40.0, net_area_mm2=4000.0, yield_strength_mpa=355.0), N001),
    "towline_mbl": (dict(bollard_pull_t=60.0, selected_mbl_t=140.0), "DNVGL-RU-SHIP Pt.5 Ch.10 (2020)"),
    "splash_corrosion_allowance": (dict(design_life_yr=25.0, provided_allowance_mm=10.0), "NORSOK M-001 Rev. 4 (2004)"),
    "bracelet_anode_mass": (dict(outer_diameter_m=0.3239, wall_thickness_m=0.0159, length_m=10_000.0,
                                 field_joint_area_fraction=0.04, fluid_temperature_c=60.0, design_life_years=25.0,
                                 bracelet_net_mass_kg=100.0, bracelet_length_m=0.5, bracelet_thickness_m=0.05,
                                 provided_net_mass_kg=180.0), "DNV-RP-F103 (2010)"),
    "plate_longitudinal_buckling": (dict(breadth_mm=800.0, thickness_mm=15.0, yield_strength_mpa=355.0,
                                         applied_stress_mpa=200.0), "DNV-RP-C201"),
}


def padeye():
    return code_sensitivity("lifting_padeye", PADEYE, N001)


def sections(doc):
    front, rest = doc.split('<section class="capacity">')
    capacity, appendix = rest.split('<section class="appendix">')
    return front, capacity, appendix


def test_every_module_with_two_codes_has_a_template_case():
    assert set(CASES) == {m for m, e in REGISTRY.items() if len(e.codes) >= 2}


@pytest.mark.parametrize("module", sorted(CASES))
def test_every_module_renders_the_template_in_order(module):
    inputs, code = CASES[module]
    result = code_sensitivity(module, inputs, code)
    before = deepcopy(result)
    doc = render_report(result, revision="r2")
    assert result == before
    front, capacity, appendix = sections(doc)
    # Answer first, then inputs, spread, conclusion, FEA status and blank sign-off on page 1.
    assert front.index('class="answer"') < front.index("<h2>Inputs</h2>") < front.index("<h2>Other codes</h2>")
    assert front.index("FEA capacity:") < front.index('class="signoff"')
    assert '<td></td><td></td><td></td><td></td>' in front
    assert "Calculation report r2" in front
    # Page 2 lists every code value beside the other capacity bases; the appendix keeps the working.
    assert "Capacity: codes and FEA side by side" in capacity
    for row in result["codes"]:
        assert row["code"].replace("&", "&amp;") in capacity
        if row["value"] is not None:
            assert f'<td>{fmt_number(row["value"])}</td>' in capacity  # five significant figures, no exponent
    assert not re.search(r"<td>-?\d(\.\d+)?e[+-]\d+</td>", doc)  # no exponent form in any table cell
    assert "Appendix — full working" in appendix
    assert doc.count("page-break-before: always") == 1  # one CSS rule covers both breaks
    assert ".capacity, .appendix { break-before: page; page-break-before: always; }" in doc


def test_module_without_registered_fea_says_so():
    result = code_sensitivity("berth_line_limit", *CASES["berth_line_limit"])
    doc = render_report(result)
    assert "FEA capacity: no FEA method is registered for this module; code capacity only." in doc
    assert "No FEA or other capacity method is registered for this module." in doc
    assert fea_preparation(result) is None


def test_padeye_r2_answer_and_fea_placeholder():
    doc = render_report(padeye(), revision="r2")
    front, capacity, _ = sections(doc)
    assert ("Governing utilisation of the padeye checks: DNVGL-ST-N001 (2016-06) gives 0.86366, PASS. "
            "Other comparable codes: DNV 2.7-3 (2011-05) 1.4358, FAIL. Comparable codes change the verdict. "
            "FEA capacity: not established (6 methods listed on page 2, none solved)") in front
    assert '<td class="pass">PASS</td>' in capacity and '<td class="fail">FAIL</td>' in capacity
    for row in PADEYE_ROWS:
        assert escape(row.basis) in capacity and not row.established
    assert "Table 5.4" in capacity and "Table 5.5" in capacity and "3-3.3" in capacity
    assert "SACS" in capacity


def test_padeye_fe_input_is_derived_from_the_chosen_code():
    result = padeye()
    prep = fea_preparation(result)
    steps = next(r for r in result["codes"] if r["code"] == N001)["steps"]
    assert f"{steps['design load']['value'] * 1000.0 * 1.0}" in prep.text  # fy_total, N, vertical
    allowable = 355.0 / (355.0 / steps["allowable stress"]["value"])
    assert f"allow = {allowable}" in prep.text
    assert "QUALIFICATION PENDING" in prep.text
    assert prep.sha256 == hashlib.sha256(prep.text.encode("utf-8")).hexdigest()
    assert fea_preparation(padeye()).text == prep.text
    doc = render_report(result)
    _, capacity, appendix = sections(doc)
    assert prep.sha256 in capacity and prep.sha256 in appendix
    assert "Prepared FE input (not solved)" in appendix and "<details>" in appendix


def test_solved_fea_row_appears_beside_the_codes_with_its_evidence():
    solved = CapacityRow(FEA, "ASME BPVC VIII-2 (2021) Part 5, 5.2.3 limit-load analysis", "Limit load",
                         "1.5 x design load (Table 5.4)", "external program", value=0.7, verdict=True,
                         evidence="Synthetic run 7, mesh 2.5 mm, sha256 abc")
    doc = render_report(padeye(), fea=[solved])
    front, capacity, _ = sections(doc)
    assert "FEA capacity: 1 of 1 methods established; see page 2." in front
    assert "Synthetic run 7, mesh 2.5 mm, sha256 abc" in capacity
    assert f"{0.7 / padeye()['codes'][0]['value']:.5g}" in capacity


def test_empty_fea_list_suppresses_registered_rows():
    doc = render_report(padeye(), fea=())
    assert "no FEA method is registered" in doc
    assert "5.2.3 limit-load" not in doc


@pytest.mark.parametrize("kwargs, match", [
    (dict(kind="guess"), "kind"),
    (dict(value=0.5), "evidence"),
    (dict(verdict=True), "verdict requires a value"),
    (dict(status=""), "missing evidence"),
    (dict(value=float("nan"), evidence="x"), "finite"),
    (dict(value=True, evidence="x"), "finite"),
    (dict(basis=""), "required"),
])
def test_capacity_row_refuses_unsupported_values(kwargs, match):
    base = dict(kind=FEA, basis="b", method="m", acceptance="a", tool="t", status="no solved FE model")
    with pytest.raises(ValueError, match=match):
        CapacityRow(**{**base, **kwargs})


def test_fea_rows_are_escaped_and_typed():
    row = CapacityRow(CODE_NOT_HELD, "<script>x</script>", "m", "a", "t", status="s")
    doc = render_report(padeye(), fea=[row])
    assert "<script>x" not in doc and "&lt;script&gt;x" in doc
    with pytest.raises(TypeError):
        render_report(padeye(), fea=[{"basis": "dict"}])


def test_registered_rows_hold_no_values():
    assert capacity_rows("lifting_padeye") == PADEYE_ROWS
    assert capacity_rows("wind_basis") == ()
    assert {r.kind for r in PADEYE_ROWS} == {FEA, CODE_NOT_HELD}


def test_committed_padeye_r4_matches_the_example_script(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "docs/domains/lifting").mkdir(parents=True)
    runpy.run_path(str(ROOT / "examples/code_sensitivity/padeye_spread.py"), run_name="__main__")
    built = (tmp_path / "docs/domains/lifting/code-spread-40t.html").read_bytes()
    assert built == (ROOT / "docs/domains/lifting/code-spread-40t.html").read_bytes()


def test_workflow_writes_the_template_report(tmp_path):
    cfg = {"_config_dir_path": str(tmp_path), "code_sensitivity": {
        "module": "lifting_padeye", "code": D273, "inputs": PADEYE,
        "outputs": {"directory": "out", "report_html": "padeye.html", "report_revision": "r2"}}}
    payload = router(cfg)["code_sensitivity"]
    doc = Path(payload["report_html"]).read_text(encoding="utf-8")
    assert "Calculation report r2" in doc and "DNV 2.7-3 (2011-05) gives 1.4358, FAIL" in doc
    assert Path(payload["summary_json"]).is_file()
