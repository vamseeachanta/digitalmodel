"""code_sensitivity: one case through every code a module holds.

Reference values are the code-variation study's figure data (19 Dec 2026), recomputed
on main; each assertion names the case. Where the study used a value that no module
function gives, the test pins the module value and the docstring says why.
"""
from __future__ import annotations

import json

import pytest

from digitalmodel.code_sensitivity import PENDING, REGISTRY, code_sensitivity

# 508 x 22.2 mm X65, UOE, mill tolerance 1.0 mm (study cases for containment and collapse).
PIPE = dict(outside_diameter_m=0.508, wall_thickness_m=0.0222, fabrication_tolerance=1.0 / 22.2,
            smys_mpa=450.0, smts_mpa=531.0, fabrication_type="uoe")


def row(result, code):
    return next(r for r in result["codes"] if r["code"] == code)


F101 = "DNV-ST-F101 (factors of DNV-OS-F101, 2013)"


def test_pressure_containment_matches_the_study_and_leaves_riser_codes_out():
    res = code_sensitivity("pressure_containment", {**PIPE, "internal_pressure_mpa": 10.0}, "API RP 1111")
    # API RP 1111 line pipe: 29.05 MPa allowed (study row 22, recomputed).
    assert 10.0 / row(res, "API RP 1111")["value"] == pytest.approx(29.05, abs=0.005)
    # F101 medium class: the analyser takes the given pressure as incidental (gamma_inc 1.0 in the steps);
    # the study divided by 1.10 to state a design pressure, 30.2 MPa.
    f101 = row(res, F101)
    assert f101["steps"]["incidental to design pressure factor"]["value"] == 1.0
    assert 10.0 / f101["value"] / 1.10 == pytest.approx(30.18, abs=0.005)
    # Riser codes are shown with their value and reason, and left out of the spread.
    for code in ("DNV-ST-F201", "API RP 2RD", "API STD 2RD"):
        assert not row(res, code)["comparable"] and row(res, code)["ratio_to_chosen"] is None
        assert "riser code" in row(res, code)["reason"]
    assert row(res, "API RP 2RD")["value"] > res["highest"]["value"]  # would be highest if averaged in
    assert res["highest"]["code"] == "ISO 13623" and res["lowest"]["code"] == F101
    assert res["most_onerous_code"] == "ISO 13623"
    # ISO 13623 differs from API RP 1111 by its design factor.
    assert row(res, "ISO 13623")["main_cause"] == "design factor"
    # B31.8 reports a design pressure only: the step that differs cannot be separated.
    assert row(res, "ASME B31.8")["cause_not_separable"] and row(res, "ASME B31.8")["main_cause"] is None
    assert not res["verdict_changes"]


def test_a_verdict_that_changes_with_the_code_is_reported():
    res = code_sensitivity("pressure_containment", {**PIPE, "internal_pressure_mpa": 30.0}, F101)
    assert row(res, F101)["verdict"] is True
    assert res["verdict_changes"]
    assert set(res["codes_with_another_verdict"]) == {"API RP 1111", "ASME B31.8", "ASME B31.4", "ISO 13623", "PD 8010-2"}
    assert "DNV-ST-F201" not in res["codes_with_another_verdict"]  # not comparable for a pipeline


def test_collapse_matches_the_study():
    res = code_sensitivity("collapse", {**PIPE, "external_pressure_mpa": 10.0}, "API RP 1111")
    # API RP 1111, factor 0.6: 16.39 MPa (study row 18).
    assert 10.0 / row(res, "API RP 1111")["value"] == pytest.approx(16.39, abs=0.005)
    assert row(res, "API RP 1111")["steps"]["collapse factor"]["value"] == 0.6
    low = code_sensitivity("collapse", {**PIPE, "external_pressure_mpa": 10.0, "safety_class": "low"}, F101)
    # F101 low safety class: 20.4 MPa, 2,030 m of seawater (study row 18).
    allowed = 10.0 / row(low, F101)["value"]
    assert allowed == pytest.approx(20.4, abs=0.05)
    assert allowed / (1025 * 9.81 / 1e6) == pytest.approx(2030, abs=5)
    assert "DNV-ST-F201" in {c["code"] for c in res["not_comparable"]}


def test_sn_fatigue_matches_the_study():
    res = code_sensitivity("sn_fatigue", {"stress_range_mpa": 50.0, "thickness_mm": 16.0}, "DNV-RP-C203")
    # 50 MPa, 16 mm, air: DNV 12.9 and API WJ 43.2 million cycles, ratio 3.34 (study row 2).
    assert row(res, "DNV-RP-C203")["value"] / 1e6 == pytest.approx(12.92, abs=0.005)
    assert row(res, "API RP 2A-WSD")["value"] / 1e6 == pytest.approx(43.17, abs=0.005)
    assert row(res, "API RP 2A-WSD")["ratio_to_chosen"] == pytest.approx(3.342, abs=0.0005)
    assert row(res, "API RP 2A-WSD")["main_cause"] == "log10 of curve intercept a1"
    # Below each curve's reference thickness no correction acts.
    assert all(r["steps"]["thickness correction factor"]["value"] == 1.0 for r in res["codes"])
    # 32 mm: the API curve corrects (reference 16 mm), DNV and BS (25 mm) by their own exponents.
    thick = code_sensitivity("sn_fatigue", {"stress_range_mpa": 50.0, "thickness_mm": 32.0}, "DNV-RP-C203")
    assert row(thick, "API RP 2A-WSD")["steps"]["thickness correction factor"]["value"] == pytest.approx(2 ** 0.25)
    # The study's BS 7608 class TJ has no library curve; it is listed, not invented.
    assert any(c["code"] == "BS 7608 class TJ" for c in res["not_comparable"])


def test_an_unconfirmed_curve_is_an_unavailable_row_and_the_others_still_run():
    res = code_sensitivity("sn_fatigue", {"stress_range_mpa": 50.0, "thickness_mm": 16.0, "api_class": "E"},
                           "DNV-RP-C203")
    api = row(res, "API RP 2A-WSD")
    assert not api["available"] and "not confirmed" in api["reason"] and api["value"] is None
    assert row(res, "BS 7608")["ratio_to_chosen"] is not None


def test_a_utilisation_at_one_within_rounding_passes_as_in_the_analyser():
    from digitalmodel.common.limits import within_limit

    res = code_sensitivity("pressure_containment", {**PIPE, "internal_pressure_mpa": 10.0}, "API RP 1111")
    pressure = 10.0 / row(res, "API RP 1111")["value"]  # utilisation 1 up to rounding
    at_limit = code_sensitivity("pressure_containment", {**PIPE, "internal_pressure_mpa": pressure}, "API RP 1111")
    value = row(at_limit, "API RP 1111")["value"]
    assert row(at_limit, "API RP 1111")["verdict"] is within_limit(value, 1.0) is True


def test_sn_fatigue_gives_a_verdict_only_against_design_cycles():
    res = code_sensitivity("sn_fatigue", {"stress_range_mpa": 50.0, "thickness_mm": 16.0, "design_cycles": 2e7},
                           "API RP 2A-WSD")
    assert row(res, "API RP 2A-WSD")["verdict"] is True and row(res, "DNV-RP-C203")["verdict"] is False
    assert res["verdict_changes"]


def test_mooring_strength_matches_the_study():
    case = {"mean_tension_kn": 1500.0, "dynamic_tension_kn": 1500.0, "mbs_kn": 6000.0}
    res = code_sensitivity("mooring_strength", case, "API RP 2SK (2005)")
    req = {r["code"]: r["steps"].get("required breaking strength", {}).get("value") for r in res["codes"]}
    assert req["API RP 2SK (2005)"] == pytest.approx(5000.0)  # study row 16, 3000 kN dynamic
    assert req["DNV-OS-E301 (2010)"] == pytest.approx(4105.26, abs=0.01)  # study 4110 to three figures
    cc2 = code_sensitivity("mooring_strength", {**case, "consequence_class": 2}, "DNV-OS-E301 (2010)")
    assert row(cc2, "DNV-OS-E301 (2010)")["steps"]["required breaking strength"]["value"] == pytest.approx(5530, abs=5)
    # The 2021 function takes a characteristic capacity, not a breaking strength.
    e2021 = row(res, "DNV-OS-E301 (2021)")
    assert not e2021["available"] and "characteristic_capacity_kn" in e2021["reason"]
    given = code_sensitivity("mooring_strength", {**case, "pretension_kn": 1500., "characteristic_capacity_kn": 0.95 * 6000.0},
                             "DNV-OS-E301 (2021)")
    # Study row 16: 4184 kN at 0.95 MBS. With a capacity given, the E301 rows state a characteristic capacity.
    e2021 = row(given, "DNV-OS-E301 (2021)")["steps"]
    assert "required breaking strength" not in e2021
    assert e2021["required characteristic capacity"]["value"] / 0.95 == pytest.approx(4184, abs=1)
    e2010 = row(given, "DNV-OS-E301 (2010)")["steps"]
    assert e2010["required characteristic capacity"]["value"] / 0.95 == pytest.approx(4105.26, abs=0.01)
    assert row(given, "API RP 2SK (2005)")["steps"]["required breaking strength"]["value"] == pytest.approx(5000.0)


def test_cathodic_protection_matches_the_study_and_states_the_iso_scope():
    res = code_sensitivity("cathodic_protection", {"surface_area_m2": 100.0, "design_life_years": 20.0},
                           "DNV-RP-B401 (2021)")
    # 100 m2 bare steel, temperate, 0-30 m, 20 years: 973 kg for every B401 edition (study row 12).
    for edition in ("2010", "2017", "2021"):
        assert row(res, f"DNV-RP-B401 ({edition})")["value"] == pytest.approx(973.3, abs=0.05)
    iso = row(res, "ISO 15589-2")
    assert not iso["comparable"] and "pipeline code" in iso["reason"]
    # The study's 662 kg used the 2004 edition's values by hand (85 mA/m2, 2500 A-h/kg, 0.90). The module
    # now has 2500 A-h/kg (Table 4) and 0.90 (7.4) but keeps 100 mA/m2 (issue 4276):
    # 100 m2 x 0.100 A/m2 x 20 yr x 8760 h / (2500 x 0.90) = 778.67 kg (was 973.3 kg with 2000 A-h/kg).
    assert iso["value"] == pytest.approx(778.67, abs=0.01)
    assert iso["value"] * 85.0 / 100.0 == pytest.approx(662, abs=1)
    assert any("4276" in note for note in iso["notes"])
    pipeline = code_sensitivity("cathodic_protection", {"surface_area_m2": 100.0, "design_life_years": 20.0,
                                                        "structure_type": "pipeline"}, "DNV-RP-B401 (2021)")
    assert row(pipeline, "ISO 15589-2")["comparable"]


@pytest.mark.parametrize("module", ["on_bottom_stability", "tubular_joints"])
def test_a_module_with_fewer_than_two_codes_refuses_and_names_the_missing_ones(module):
    with pytest.raises(ValueError, match="no spread to show") as info:
        code_sensitivity(module, {}, "any")
    assert all(o.code in str(info.value) for o in REGISTRY[module].other_codes)


def test_refusals():
    with pytest.raises(ValueError, match="unknown module"):
        code_sensitivity("nothing", {}, "x")
    with pytest.raises(ValueError, match="unknown inputs"):
        code_sensitivity("sn_fatigue", {"stress_range_mpa": 50, "thickness_mm": 16, "thickness": 16}, "BS 7608")
    with pytest.raises(ValueError, match="missing inputs"):
        code_sensitivity("sn_fatigue", {"stress_range_mpa": 50}, "BS 7608")
    with pytest.raises(ValueError, match="unknown code"):
        code_sensitivity("sn_fatigue", {"stress_range_mpa": 50, "thickness_mm": 16}, "DNV")
    with pytest.raises(ValueError, match="does not answer this case"):
        code_sensitivity("pressure_containment", {**PIPE, "internal_pressure_mpa": 10.0}, "DNV-ST-F201")
    with pytest.raises(ValueError, match="cannot run this case"):
        code_sensitivity("mooring_strength", {"mean_tension_kn": 1, "dynamic_tension_kn": 1, "mbs_kn": 10},
                         "DNV-OS-E301 (2021)")
    with pytest.raises(ValueError, match="finite"):
        code_sensitivity("sn_fatigue", {"stress_range_mpa": float("nan"), "thickness_mm": 16}, "BS 7608")


def test_the_same_inputs_give_the_same_result():
    case = {**PIPE, "internal_pressure_mpa": 12.5}
    first = code_sensitivity("pressure_containment", case, "ASME B31.8")
    second = code_sensitivity("pressure_containment", dict(reversed(list(case.items()))), "ASME B31.8")
    assert json.dumps(first, sort_keys=True) == json.dumps(second, sort_keys=True)
    assert "does not say which code to use" in first["statement"]


def test_pending_modules_are_not_also_registered():
    sources = {m for e in REGISTRY.values() for m in e.source_modules}
    assert not set(PENDING) & sources


def test_the_worked_example_table_is_current():
    import importlib.util
    from pathlib import Path

    path = Path(__file__).resolve().parents[2] / "examples/workflows/code-sensitivity/build_example.py"
    spec = importlib.util.spec_from_file_location("code_sensitivity_example", path)
    example = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(example)
    readme = example.README.read_text(encoding="utf-8")
    assert f"{example.START}\n{example.table(example.run())}\n{example.END}" in readme
    assert example.FIGURE.is_file()


def test_comparable_pass_and_fail_are_reported_even_if_chosen_has_no_verdict():
    from dataclasses import replace
    from digitalmodel.code_sensitivity import CodeEntry, CodeRun
    from digitalmodel.code_sensitivity.core import run_module

    def entry(label, verdict):
        return CodeEntry(label, "synthetic", lambda _: CodeRun(1.0, verdict, {}, "synthetic"), "test")

    module = replace(REGISTRY["towline_mbl"], codes=(
        entry("chosen", None), entry("passes", True), entry("fails", False),
    ))
    result = run_module(module, {"bollard_pull_t": 60}, "chosen")
    assert result["verdict_changes"]
    assert result["codes_with_another_verdict"] == []  # no pairwise verdict against the chosen code


@pytest.mark.parametrize("mean,pre,dynamic,capacity", [(400, 200, 250, 1000), (500, 300, 200, 1020)])
def test_e301_2021_splits_the_mean(mean, pre, dynamic, capacity):
    case = dict(mean_tension_kn=mean, dynamic_tension_kn=dynamic, mbs_kn=1100,
                characteristic_capacity_kn=capacity, consequence_class=2)
    code = "DNV-OS-E301 (2021)"
    missing = code_sensitivity("mooring_strength", case, "API RP 2SK (2005)")
    assert not row(missing, code)["available"]
    result = code_sensitivity("mooring_strength", dict(case, pretension_kn=pre), code)
    assert row(result, code)["value"] == pytest.approx((1.2 * pre + 1.9 * (mean - pre + dynamic)) / capacity)
    assert row(result, code)["verdict"] is False


@pytest.mark.parametrize("pre", [500, 650, 700])
def test_leeward_pretension_preserves_independent_checks(pre):
    case = dict(mean_tension_kn=450, dynamic_tension_kn=200, pretension_kn=pre,
                mbs_kn=1200, characteristic_capacity_kn=1000)
    result = code_sensitivity("mooring_strength", case, "API RP 2SK (2005)")
    # API 2SK Table 5, E301 (2010) D202 and E301 (2021) Ch.2 Sec.2 Table 1, CC1.
    assert row(result, "API RP 2SK (2005)")["value"] == pytest.approx(650 / (0.60 * 1200))
    assert row(result, "DNV-OS-E301 (2010)")["value"] == pytest.approx(1.3 * 650 / 1000)
    latest = row(result, "DNV-OS-E301 (2021)")
    if pre > 650:
        assert not latest["available"] and latest["verdict"] is None
    else:
        assert latest["value"] == pytest.approx((1.2 * pre + 1.45 * (650 - pre)) / 1000)


@pytest.mark.parametrize("module,count", [("sn_fatigue", "design_cycles"), ("sn_fatigue_damage", "block_cycles")])
@pytest.mark.parametrize("field,bad", [("stress_range_mpa", True), ("stress_range_mpa", 0),
                                       ("cycles", True), ("cycles", float("inf")), ("thickness_mm", True)])
def test_invalid_fatigue_block(module, count, field, bad):
    case = {"stress_range_mpa": 100, "thickness_mm": 25, count: 1e7}
    case[count if field == "cycles" else field] = bad
    if module == "sn_fatigue_damage" and field == "stress_range_mpa" and bad == 0:
        result = code_sensitivity(module, case, "DNV-RP-C203")
        assert row(result, "DNV-RP-C203")["value"] == 0
    else:
        with pytest.raises(ValueError):
            code_sensitivity(module, case, "DNV-RP-C203")


@pytest.mark.parametrize("change", [dict(coating_breakdown_factor=False), dict(surface_area_m2=True),
                                    dict(design_life_years=True), dict(coating_breakdown_factor=1.1)])
def test_anode_demand_inputs(change):
    case = dict(surface_area_m2=100, design_life_years=20)
    code = "DNV-RP-B401 (2021)"
    with pytest.raises(ValueError):
        code_sensitivity("cathodic_protection", {**case, **change}, code)
    assert row(code_sensitivity("cathodic_protection", case, code), code)["value"] == pytest.approx(973.33333)


def _output_case(tmp_path, **outputs):
    return {"_config_dir_path": str(tmp_path), "_config_file_path": str(tmp_path / "input.json"),
            "code_sensitivity": {"module": "cathodic_protection", "code": "DNV-RP-B401 (2021)",
                                 "inputs": {"surface_area_m2": 100, "design_life_years": 20},
                                 "outputs": {"directory": ".", **outputs}}}


@pytest.mark.parametrize("outputs", [dict(summary_json="case.json", report_html="./case.json"),
                                     dict(summary_json="input.json"), dict(report_html="input.json")])
def test_output_collisions_are_refused_before_writes(tmp_path, outputs):
    from digitalmodel.code_sensitivity.workflow import router

    source = tmp_path / "input.json"
    source.write_text("original")
    with pytest.raises(ValueError):
        router(_output_case(tmp_path, **outputs))
    assert source.read_text() == "original"
    assert list(tmp_path.iterdir()) == [source]


@pytest.mark.parametrize("outputs", [
    dict(summary_json="case.json", report_html="case.json "), dict(summary_json="case.json", report_html="case.json."),
    dict(summary_json="case.json", report_html="CASE.JSON"), dict(summary_json="input.json "),
    dict(report_html="input.json.."), dict(directory="out ", summary_json="a.json"),
    dict(summary_json="out./case.json"), dict(summary_json="case.json", report_html="sub/../case.json. "),
    dict(summary_json="case.json", report_html="case.json::$DATA"),
    dict(summary_json="case.json::$DATA", report_html="case.json"),
    dict(summary_json="case.json", report_html="case.json:s"), dict(directory="out:s", summary_json="a.json"),
    dict(summary_json="case.json", report_html="case.json\t")])
def test_windows_aliases_are_refused_before_writes(tmp_path, outputs):
    # second reader, round 2, point 2: Windows drops a trailing space or period from each path
    # component and compares names without case, so these names reach one file there.
    # Round 3, point 1: "case.json::$DATA" is the default data stream of case.json (Microsoft,
    # "File Streams (Local File Systems)"), so a colon in a component is refused; so are control
    # characters, which Windows reserves in names and which would fail only after the JSON write.
    from digitalmodel.code_sensitivity.workflow import router

    source = tmp_path / "input.json"
    source.write_text("original")
    with pytest.raises(ValueError):
        router(_output_case(tmp_path, **outputs))
    assert source.read_text() == "original"
    assert list(tmp_path.iterdir()) == [source]


@pytest.mark.parametrize("prefix", ["\\\\?\\", "//?/", "\\\\.\\", "\\??\\", "\\\\?\\UNC\\"])
@pytest.mark.parametrize("prefixed", ["report_html", "summary_json"])
def test_extended_length_and_device_prefixes_are_refused_before_writes(tmp_path, prefix, prefixed):
    # second reader, round 4, point 1: Path.resolve keeps "\\?\", so "\\?\<dir>\case.json"
    # and "case.json" compared as two names on Windows and the HTML overwrote the JSON.
    from digitalmodel.code_sensitivity.workflow import router

    source = tmp_path / "input.json"
    source.write_text("original")
    names = {"summary_json": "case.json", "report_html": "case.json"}
    names[prefixed] = prefix + str(tmp_path.resolve() / "case.json")
    with pytest.raises(ValueError, match="prefix"):
        router(_output_case(tmp_path, **names))
    assert source.read_text() == "original"
    assert list(tmp_path.iterdir()) == [source]


@pytest.mark.parametrize("relative", ["summary_json", "report_html"])
def test_config_directory_prefix_is_refused_before_writes(tmp_path, monkeypatch, relative):
    from digitalmodel.code_sensitivity.workflow import router

    # A backslash prefix is relative on POSIX. Keep even a failed run in the fixture.
    monkeypatch.chdir(tmp_path)
    source = tmp_path / "input.json"
    source.write_text("original")
    target = str(tmp_path.resolve() / "case.json")
    names = {"summary_json": target, "report_html": target}
    names[relative] = "case.json"
    cfg = _output_case(tmp_path, **names)
    cfg["_config_dir_path"] = "\\\\?\\" + str(tmp_path.resolve())
    with pytest.raises(ValueError, match="prefix"):
        router(cfg)
    assert source.read_text() == "original"
    assert list(tmp_path.iterdir()) == [source]


@pytest.mark.parametrize("key, value", [("_config_dir_path", ""), ("_config_file_path", False),
                                       ("_config_file_path", None), ("_config_file_path", "")])
def test_invalid_configuration_paths_are_refused(tmp_path, monkeypatch, key, value):
    from digitalmodel.code_sensitivity.workflow import router

    monkeypatch.chdir(tmp_path)
    cfg = _output_case(tmp_path, summary_json="case.json")
    cfg[key] = value
    with pytest.raises(ValueError, match=key):
        router(cfg)
    assert not list(tmp_path.iterdir())


def test_dot_components_are_not_windows_aliases(tmp_path):
    from digitalmodel.code_sensitivity.workflow import router

    router(_output_case(tmp_path, directory="./sub/..", summary_json="./nested/../case.json", report_html="case.html"))
    assert json.loads((tmp_path / "case.json").read_text())["result"]["module"] == "cathodic_protection"
    assert (tmp_path / "case.html").read_text().lstrip().startswith("<")


@pytest.mark.parametrize("outputs", [dict(summary_json=None), dict(report_html=True), dict(summary_json="")])
def test_invalid_filenames_are_refused_before_writes(tmp_path, outputs):
    from digitalmodel.code_sensitivity.workflow import router

    with pytest.raises(ValueError):
        router(_output_case(tmp_path, **outputs))
    assert not list(tmp_path.iterdir())


def test_nested_summary(tmp_path):
    from digitalmodel.code_sensitivity.workflow import router

    router(_output_case(tmp_path, summary_json="nested/case.json"))
    assert json.loads((tmp_path / "nested/case.json").read_text())["result"]["module"] == "cathodic_protection"
