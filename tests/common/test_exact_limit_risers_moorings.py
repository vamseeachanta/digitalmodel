"""Exact-limit verdicts of the mooring, riser, pipelay and OrcaFlex screening checks."""

import sys
import tempfile
import warnings
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.mooring_analysis_workflow import assess_case
from digitalmodel.mooring_fatigue import workflow as mf
from digitalmodel.mooring_resilience import screening as mr
from digitalmodel.orcaflex import code_check_engine as cce
from digitalmodel.orcaflex import installation_analysis as ia
from digitalmodel.orcaflex import mooring_design as md
from digitalmodel.orcaflex import mooring_design_fowt as fowt
from digitalmodel.orcaflex import pipelay_analysis as pa
from digitalmodel.orcaflex.reporting.sections import code_check as cc_section
from digitalmodel.parametric import query
from digitalmodel.pipelay import workflow as pipelay
from digitalmodel.riser import effective_tension as et
from digitalmodel.riser_configuration_screen import workflow as rcs
from digitalmodel.riser_fatigue import buoyancy_screening as bs
from digitalmodel.riser_fatigue import touchdown as td
from digitalmodel.riser_fatigue import workflow as rf
from digitalmodel.riser_reporting import fatigue as rr
from digitalmodel.solvers.orcaflex import calm_workflow as calm
from digitalmodel.solvers.orcaflex import operability_analysis as op
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis import (
    fender_forces as ff,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.models import (
    FenderData,
    FenderForceData,
)
from digitalmodel.solvers.orcaflex.reporting.models.design_checks import UtilizationData
from digitalmodel.solvers.orcaflex.reporting.section_builders import design_checks as sb_dc
from digitalmodel.solvers.orcaflex.reporting.section_builders import executive_summary as sb_ex
from digitalmodel.spectral_fatigue import workflow as sf
from digitalmodel.synthetic_rope_mooring_fatigue import workflow as srm

from tests.common.limit_probe import Probe, assert_exact_limit

TMP = tempfile.mkdtemp()
TESTS = Path(__file__).resolve().parent.parent
SN_BASIS = "Synthetic F1 detail with specified protection"


def _assess(capacity):
    case = {"case_id": "c", "basis_sha256": "h", "condition": "intact", "removed_line": None,
            "active_lines": ["L1"]}
    result = {"basis_sha256": "h", "tensions_kn": {"L1": 1000.0}, "offset_xy_m": [1.0, 2.0],
              "solver_version": "v", "source": "s"}
    return assess_case(case, result, capacities_kn={"L1": capacity},
                       limit={"ratio": 1.0, "source": "t"})["status"]


# 30,000 cycles at 100 MPa give damage 0.5, so the DFF limit is 2.
_MF_LINE = {"id": "L1", "material": "CHAIN",
            "stress_range_bins": [{"stress_range_MPa": 100.0, "n_cycles": 3.0e4}]}


def _mf_settings(dff):
    return {"design_life_years": 25.0, "dff": dff, "output_dir": TMP,
            "sn_curve": {"curve": "DNVGL-OS-E301:studless_chain"}, "lines": [_MF_LINE]}


def _mf_router(dff):
    return mf.router({"mooring_fatigue": _mf_settings(dff), "_config_dir_path": TMP}
                     )["mooring_fatigue"]["screening_status"]


def _mf_line(dff):
    settings = _mf_settings(dff)
    curve = mf._line_curve(_MF_LINE, settings)
    return mf._evaluate_line(_MF_LINE, curve, 25.0, dff)[1]["passes_dff"]


def _traffic(util, margin):
    return mr._traffic_light(util, margin, False)


def _viv_segment():
    return {"id": "w", "outer_diameter_mm": 273.1, "wall_thickness_mm": 22.2,
            "viv_exclusion": {"reason": "Isolated wave contribution test", "evidence": "Synthetic"},
            "wave": {"scf_basis": "Synthetic hot-spot stress includes concentration",
                     "histogram_basis": {"period_years": 1.0, "evidence": "Synthetic counts"},
                     "scf": 1.0, "histogram_period_years": 1.0,
                     "stress_ranges_MPa": [10.0, 20.0], "cycles": [1.0e6, 5.0e4]}}


def _rf_router(dff):
    cfg = {"basename": "riser_fatigue", "_config_dir_path": TMP,
           "riser_fatigue": {"design_life_years": 25.0, "dff": dff, "output_dir": TMP,
                             "sn_curve": {"curve": "F1", "environment": "seawater_cp",
                                          "basis": SN_BASIS},
                             "segments": [_viv_segment()]}}
    return rf.router(cfg)["riser_fatigue"]["screening_status"]


def _rf_segment(dff):
    summary = rf._evaluate_segment(_viv_segment(), 25.0, dff, "F1", "seawater_cp", SN_BASIS)[1]
    return summary["passes_dff"]


def _touchdown(dff):
    section = td.RiserSection(outer_diameter_mm=323.9, wall_thickness_mm=25.0)
    inp = td.TouchdownFatigueInput(
        scf_basis="Synthetic hot-spot stress includes concentration", sn_basis=SN_BASIS,
        histogram_basis={"period_years": 1.0, "evidence": "Synthetic annual cycle counts"},
        section=section, stress_ranges_mpa=[60.0], cycles=[1.1e4], sn_class="F1",
        environment="seawater_cp", scf=1.0, design_life_years=25.0, dff=dff,
        histogram_period_years=1.0)
    return td.assess_touchdown_fatigue(inp).pass_fail


def _report_row(life):
    required = 64.0
    return {"segment_id": "s", "wave_damage": 0.1, "viv_damage": 0.1, "total_damage": 0.2,
            "fatigue_life_years": life, "required_life_years": required,
            "dff_margin": life / required, "passes_dff": True}


def _validate_report(life):
    row = _report_row(life)
    results = {"segments": [row], "screening_status": "pass", "governing_segment": "s",
               "governing_dff_margin": row["dff_margin"]}
    try:
        rr._validate_results(results, {"design_life_years": 8.0, "dff": 8.0})
    except ValueError as error:
        return str(error)
    return "accepted"


def _atlas(value):
    return SimpleNamespace(
        atlas_id="a", provenance={}, response="r", max_rel_error=0.0,
        validation_unavailable_reason=None,  # validated, so the verdict is reached (#5744)
        predict=lambda point: SimpleNamespace(value=value, in_range=True, reason=""),
        local_error=lambda point: 0.0)


def _utilisation_result(u):
    return query._utilisation_result(_atlas(0.0), u, [u, u], 0.0)["screening_status"]


_BINS = {"tension_range_bins": [{"tension_range_kN": 1.0, "n_cycles": 1.0}],
         "design_life_years": 25.0, "dff": 10.0}
_ANNUAL = {"design_life_years": 25.0, "dff": 10.0}


def _jlay(allowable):
    example = TESTS.parent / "examples/workflows/jlay-pipelay/input.yml"
    settings = yaml.safe_load(example.read_text())["pipelay"]
    settings["config"]["allowable_sagbend_strain"] = allowable
    settings.pop("operability")
    return pipelay.run_jlay(settings)["screening_status"]


def _reel(allowable):
    pipe = SimpleNamespace(outer_diameter=0.3, total_od=0.3, submerged_weight_per_m=1000.0)
    config = {"reel_core_radius_m": 10.0, "allowable_reeling_strain": allowable,
              "straightener_efficiency": 0.9, "residual_out_of_straightness_span_m": 10.0}
    return pipelay._reel_result(pipe, config)["screening_status"]


def _pipe_check(check, pipe, **arrays):
    arc = np.array([0.0])
    return [r.model_dump(by_alias=True)["pass"] for r in check(pipe, arc, **arrays)][0]


def _sling(hook):
    return ia.SlingConfig(allow_equal_load_share=True).calculate_sling_tension(hook)["pass"]


def _mbl_sf(tension):
    root = TESTS / "citations" / "fixtures"
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        result = md.MooringLineDesign().check_mbl_with_safety_factor(
            tension, condition="intact", repo_root=root)
    return [v["passes"] for v in result["results"].values()][0]


def _watch_circle(mbr):
    cable = fowt.DynamicCableConfig(
        suspended_length=100.0, hang_off_elevation=10.0, nominal_horizontal_span=98.0,
        mbr_limit_m=mbr, mooring_type=fowt.MooringType.CATENARY, floater_type=fowt.FloaterType.SEMI)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return fowt.WatchCircleConstraint(watch_circle_radius=1.0, cable=cable).check().passes


def _code_check_section(util):
    cc = SimpleNamespace(Name="c", Utilisation=util)
    model = SimpleNamespace(codeChecks=[cc])
    previous = sys.modules.get("OrcFxAPI")
    sys.modules["OrcFxAPI"] = SimpleNamespace()
    try:
        return 'class="pass"' in cc_section.build_code_check(model, None)
    finally:
        if previous is None:
            del sys.modules["OrcFxAPI"]
        else:
            sys.modules["OrcFxAPI"] = previous


def _buckling(force, length=np.pi, pitch=np.pi):
    return et.buckling_screen(
        et.Pipe(2, 4), effective_tension_n=force, youngs_modulus_pa=40000 / (15 * np.pi),
        conduit_id_m=4.02, effective_length_m=length, helical_pitch_m=pitch)


def _excursion(**fields):
    names = ("top_tension_N", "sag_bend_radius_m", "hog_bend_radius_m", "hog_clearance_m",
             "interference_clearance_m")
    return SimpleNamespace(name="near", **(dict.fromkeys(names) | fields))


def _constraint(field, check, **base):
    limits = SimpleNamespace(max_top_tension_N=100.0, min_bend_radius_m=100.0,
                             min_hog_clearance_m=100.0, min_interference_clearance_m=100.0)
    def run(x):
        response = SimpleNamespace(excursions=[_excursion(**{field: x})])
        return {c.name: c.status for c in bs._constraints(response, limits)}[check]
    return run


def _fender(force):
    data = FenderForceData(filename="f.csv", timestamp=None, raw_dataframe=None,
                           fenders=[FenderData("F1", (0, 0, 0), [], force, 400.0, 1, 1.0)])
    return ff.FenderForcesAnalyzer().calculate_utilization(data, {"F1": 1000.0}).overloaded_fenders


def _headings(tension):
    results = pd.DataFrame({"heading": [0.0], "max_tension": [tension]})
    analyzer = op.OperabilityAnalyzer(TMP)
    return analyzer.generate_critical_headings_report(results, 6000.0, 2.0)["status"][0]


def _bar_colours(uc):
    seen = []
    fake = SimpleNamespace(Bar=lambda **kw: seen.append(kw["marker_color"]) or kw,
                           Figure=lambda *a, **k: SimpleNamespace(
                               add_vline=lambda **kw: None, update_layout=lambda **kw: None,
                               to_html=lambda **kw: ""))
    report = SimpleNamespace(
        design_checks=SimpleNamespace(checks=[UtilizationData(name="n", uc=uc)], code="c",
                                      conflict_count=0),
        overall_pass=True, recommendations=[])
    return report, fake, seen


def _section_colour(builder, module):
    def run(uc):
        report, fake, seen = _bar_colours(uc)
        original, module.go = module.go, fake
        try:
            html = builder(report)
        finally:
            module.go = original
        return tuple(seen[0]) if seen else html
    return run


def _executive_colour(uc):
    report, fake, seen = _bar_colours(uc)
    original, sb_ex.go = sb_ex.go, fake
    try:
        sb_ex._build_executive_summary_html(report)
    finally:
        sb_ex.go = original
    return tuple(seen[0])


def _calm_prepared():
    cfg = yaml.safe_load((TESTS / "solvers/orcaflex/fixtures/calm_spm_arithmetic.yml").read_text())
    return calm.prepare_campaign(cfg, TESTS.parent, Path(TMP) / "models")


_PREPARED = []


def _calm_status(value):
    if not _PREPARED:
        _PREPARED.append(_calm_prepared())
    prepared = _PREPARED[0]
    case = prepared["cases"][0]
    row = {"case_id": case["case_id"], "model_sha256": case["model_sha256"],
           "evidence_kind": "solver_export", "solver_version": "v", "source": "s",
           "period_s": [0, 100],
           "extrema": {name: {"max": value if name == "Mooring_1" else 60,
                              "unit": "1/m" if name == "TransferHose" else "kN",
                              "quantity": quantity, "coverage": "whole_line"}
                       for name, quantity in prepared["required_outputs"].items()}}
    criteria = {name: {"value": 4 if name == "TransferHose" else 100,
                       "unit": "m" if name == "TransferHose" else "kN", "source": "s"}
                for name in prepared["required_outputs"]}
    checks = calm.assess_results(prepared, [row], criteria)["checks"]
    return [c["status"] for c in checks if c["object"] == "Mooring_1"][0]


def _location(design_life):
    location = {"id": "u", "sea_states": [{"occurrence_fraction": 1, "frequency_Hz": [0, 1, 2],
                                           "stress_psd_MPa2_Hz": [0, 1, 0]}]}
    return sf._evaluate_location(location, sf.METHODS["dirlik"], "dirlik", 3.0, 12.0,
                                 design_life, 3.0)[1]["passes"]


def _rope_line(**changes):
    values = dict(total_damage=0.001, lm=0.3, min_ratio=0.5, design_life_years=25.0, dff=3.0,
                  creep_safety_factor=2.0,
                  creep={"reference_life_years": 1000.0, "load_ratio_ref": 0.3,
                         "decades_per_load_ratio": 10.0},
                  min_tension={"min_ratio_allow": 0.1})
    values |= changes
    return srm._line_summary("L", "POLYESTER", None, values.pop("total_damage"), values.pop("lm"),
                             values.pop("min_ratio"), values.pop("creep"),
                             values.pop("min_tension"),
                             values.pop("design_life_years"), values.pop("dff"),
                             values.pop("creep_safety_factor"))["passes"]


PROBES = [
    Probe("mooring_analysis_workflow", _assess, 2000.0, 500.0, "assess_case"),
    Probe("mooring_fatigue.workflow", _mf_router, 1.0, 1e6, "mf_router"),
    Probe("mooring_fatigue.workflow", _mf_line, 1.0, 1e6, "mf_line"),
    Probe("mooring_resilience.screening", lambda u: _traffic(u, 10.0), 0.95, 2.0, "traffic_util"),
    Probe("mooring_resilience.screening", lambda m: _traffic(0.5, m), 1.5, 0.5, "traffic_fatigue"),
    Probe("orcaflex.code_check_engine",
          lambda t: _pipe_check(cce.check_api_rp_2rd, cce.APIRP2RDInput(),
                                tensions_kN=[t], bending_moments_kNm=[10.0]),
          100.0, 1e6, "api_2rd"),
    Probe("orcaflex.code_check_engine",
          lambda m: _pipe_check(cce.check_dnv_os_f201, cce.DNVOSF201Input(),
                                tensions_kN=[100.0], bending_moments_kNm=[m]),
          10.0, 1e6, "dnv_f201"),
    Probe("orcaflex.code_check_engine",
          lambda t: cce.check_mooring_api_2sk("L", t, 10000.0).pass_,
          1000.0, 1e5, "mooring_2sk"),
    Probe("orcaflex.code_check_engine",
          lambda u: cce.UtilisationEnvelope(utilisations=[u]).passes(1.0), 0.5, 2.0, "envelope"),
    Probe("orcaflex.installation_analysis", _sling, 100.0, 1e5, "sling"),
    Probe("orcaflex.mooring_design", _mbl_sf, 3000.0, 1e5, "mbl_sf"),
    Probe("orcaflex.mooring_design_fowt", _watch_circle, 1.0, 1e4, "watch_circle"),
    Probe("orcaflex.pipelay_analysis",
          lambda t: pa.SLayConfig(lay_tension=t).calculate_departure_angle_table()[0]["feasible"],
          800.0, 100.0, "departure_table"),
    Probe("orcaflex.reporting.sections.code_check", _code_check_section,
          0.5, 2.0, "code_check_section"),
    Probe("parametric.query", _utilisation_result, 0.5, 2.0, "query_utilisation"),
    Probe("parametric.query",
          lambda d: query._handle_fatigue_bins(_atlas(d), _BINS)["screening_status"],
          0.01, 1.0, "query_fatigue_bins"),
    Probe("parametric.query",
          lambda a: query._handle_annual_damage(_atlas(a), _ANNUAL)["screening_status"],
          0.001, 0.1, "query_annual"),
    Probe("pipelay.workflow", _jlay, 0.003, 0.001, "jlay"),
    Probe("pipelay.workflow", _reel, 0.1, 0.001, "reel"),
    Probe("riser.effective_tension", lambda f: _buckling(f).sinusoidal_onset_reached,
          -20000.0, -5000.0, "buckle_sinusoidal"),
    Probe("riser.effective_tension", lambda f: _buckling(f).helical_onset_reached,
          -80000.0, -20000.0, "buckle_helical"),
    Probe("riser_configuration_screen.workflow", lambda d: rcs._limit(d, 100.0)["status"],
          50.0, 200.0, "rcs_limit"),
    Probe("riser_fatigue.buoyancy_screening",
          _constraint("top_tension_N", "top_tension"), 50.0, 200.0, "bs_top_tension"),
    Probe("riser_fatigue.buoyancy_screening",
          _constraint("sag_bend_radius_m", "sag_bend_radius"), 200.0, 50.0, "bs_sag_radius"),
    Probe("riser_fatigue.touchdown", _touchdown, 1.0, 10.0, "touchdown"),
    Probe("riser_fatigue.workflow", _rf_router, 1.0, 1e6, "rf_router"),
    Probe("riser_fatigue.workflow", _rf_segment, 1.0, 1e6, "rf_segment"),
    Probe("riser_reporting.fatigue", _validate_report, 128.0, 32.0, "report_validate"),
    Probe("solvers.orcaflex.calm_workflow", _calm_status, 50.0, 200.0, "calm"),
    Probe("solvers.orcaflex.mooring_analysis.comprehensive_analysis.fender_forces", _fender,
          500.0, 990.0, "fender"),
    Probe("solvers.orcaflex.operability_analysis", _headings, 2800.0, 5000.0, "headings"),
    Probe("solvers.orcaflex.reporting.models.design_checks",
          lambda u: UtilizationData(name="n", uc=u).derived_pass_fail, 0.5, 2.0, "uc_model"),
    Probe("solvers.orcaflex.reporting.section_builders.design_checks",
          _section_colour(sb_dc._build_design_checks_html, sb_dc), 0.9, 2.0, "dc_colour_pass"),
    Probe("solvers.orcaflex.reporting.section_builders.design_checks",
          _section_colour(sb_dc._build_design_checks_html, sb_dc), 0.5, 0.85, "dc_colour_warn"),
    Probe("solvers.orcaflex.reporting.section_builders.executive_summary",
          _executive_colour, 0.9, 2.0, "ex_colour_pass"),
    Probe("solvers.orcaflex.reporting.section_builders.executive_summary",
          _executive_colour, 0.5, 0.85, "ex_colour_warn"),
    Probe("spectral_fatigue.workflow", _location, 20.0, 1e5, "spectral_location"),
    Probe("synthetic_rope_mooring_fatigue.workflow", lambda d: _rope_line(total_damage=d),
          0.001, 100.0, "rope_fatigue"),
    Probe("synthetic_rope_mooring_fatigue.workflow", lambda s: _rope_line(creep_safety_factor=s),
          2.0, 1e6, "rope_creep"),
    Probe("synthetic_rope_mooring_fatigue.workflow", lambda r: _rope_line(min_ratio=r),
          0.5, 0.01, "rope_compression"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)
