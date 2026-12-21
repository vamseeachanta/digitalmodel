"""Exact-limit verdicts of the hull screening, hydrodynamics and river current checks."""

import json
import tempfile
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

import numpy as np
import pytest

from digitalmodel import decision_spine as ds
from digitalmodel.hull_girder_screening import workflow as hgw
from digitalmodel.hull_wastage_screen import screen as hws
from digitalmodel.hydrodynamics import berth_mooring as bm
from digitalmodel.hydrodynamics import berth_mooring_report as bmr
from digitalmodel.hydrodynamics import berthing_energy as be
from digitalmodel.hydrodynamics import seakeeping as sk
from digitalmodel.hydrodynamics import sloshing as sl
from digitalmodel.hydrodynamics.parametric_hull_analysis import passing_ship_sweep as pss
from digitalmodel.hydrodynamics.parametric_hull_analysis import squat as sq
from digitalmodel.hydrodynamics.parametric_hull_analysis import squat_screening as sqs
from digitalmodel.hydrodynamics.river_currents import examples as rex
from digitalmodel.hydrodynamics.river_currents import vessel_forces as rvf

from tests.common.limit_probe import Probe, assert_exact_limit

ROOT = Path(__file__).resolve().parents[2]


def _spine(x, caution=5.0, limit=10.0):
    return ds._classify(x, caution, limit).name


def _wastage_section(**middle):
    from copy import deepcopy

    data = {"rule_family": "csr", "limits": {"reserve_mm": 0.5, "source": "Synthetic"},
            "elements": [{"id": k, "as_built_mm": 12., "corrosion_mm": 4., "voluntary_mm": 0.,
                          "measured_mm": 10., "uncertainty_mm": 0.} for k in
                         ("bottom", "deck", "middle")],
            "global": {"complete_section": True, "depth_m": 2., "modulus_fraction": .8,
                       "na_corrosion_fraction": .5, "source": "Synthetic",
                       "members": [{"element_id": k, "zone": zone, "span_m": 1., "z_m": z,
                                    "orientation": "vertical" if zone == "neutral_axis"
                                    else "horizontal", "gross_offered_mm": 12.}
                                   for k, zone, z in [("bottom", "bottom", 0.),
                                                      ("deck", "deck", 2.),
                                                      ("middle", "neutral_axis", 1.)]]}}
    return deepcopy(data)


def _wastage_global(**change):
    def run(x):
        data = _wastage_section()
        for key, value in change.items():
            target = data["global"] if key == "modulus_fraction" else data["elements"][2]
            target[key] = value(x) if callable(value) else value
        return hws.assess(data)["checks"]["global"]["status"]
    return run


def _screening_status(x):
    result = SimpleNamespace(closure_ok=True)
    return hgw._screening_status(result, {"shear": (x, 12.0)}, [], [], 1.0)[0]


_BERTH = {}


def _berth():
    if not _BERTH:
        spec = bm.load_spec(ROOT / "examples/domains/mooring/berth_mooring/inputs.yml")
        spec["sampling"]["time_step_s"] = 50
        _BERTH["spec"] = spec
        _BERTH["objects"] = [i["name"] for i in spec["lines"] + spec["fenders"]]
        _BERTH["cases"] = [c["name"] for c in bm.build_campaign(spec)]
    return _BERTH["spec"], _BERTH["objects"], _BERTH["cases"]


def _berth_results(peak, allowable=10.0):
    spec, objects, cases = _berth()
    spec = {**spec, "criteria": {objects[0]: {"allowable_kn": allowable, "source": "synthetic"}}}
    stored = {"solver_version": "synthetic", "input_sha256": bm.input_digest(spec),
              "cases": {c: {o: [1.0, peak if o == objects[0] else 1.0] for o in objects}
                        for c in cases}}
    return spec, stored


def _berth_evaluate(peak):
    spec, stored = _berth_results(peak)
    return bm.evaluate_results(spec, stored)[0]["status"] == "PASS"


def _manifest_accepts(peak):
    spec = {"criteria": {"line_a": {"allowable_kn": 10.0, "source": "synthetic"}}}
    row = {"case": "c", "object": "line_a", "peak_kn": peak, "allowable_kn": 10.0,
           "criterion_source": "synthetic", "status": "PASS", "utilisation": peak / 10.0}
    manifest = {"input_sha256": bm.input_digest(spec), "response": [row]}
    try:
        bmr._check_manifest(spec, manifest)
    except ValueError:
        return False
    return True


def _fender(x):
    row = be.FenderRating("F", "generic", "pneumatic", None, None, None, 400.0, 1000.0,
                          None, None, "synthetic")
    return bool(be.select_fenders([row], required_energy_knm=x))


_SQUAT = {}


def _squat_case():
    if not _SQUAT:
        from digitalmodel.citations.schema import Citation, CitedValue

        root = tempfile.TemporaryDirectory()
        _SQUAT["root"] = root
        reference = Citation(code_id="SYNTHETIC-INPUTS", publisher="Test fixture", revision="1",
                             section="Synthetic", wiki_path="wikis/test/inputs.md",
                             source_sibling="generic")
        depth = Citation(code_id="PIANC-DEPTH-BANDS", publisher="ITTC", revision="2002",
                         section="Appendix A.1, p. 201",
                         wiki_path="wikis/marine-engineering/wiki/standards/pianc-depth-bands.md")
        for c in (sq.ROMISCH_REFERENCE, reference, depth):
            path = Path(root.name) / c.wiki_path
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(f"---\ncode_id: {c.code_id}\npublisher: {c.publisher}\n"
                            f"revision: {c.revision}\n---\nSynthetic.\n", encoding="utf-8")
        _SQUAT["case"] = dict(
            length_bp_m=100.0, beam_m=12.5, block_coefficient=0.8, draft_m=10.0,
            water_depth_m=14.4, speed_ms=4.0,
            critical_speed=CitedValue(8.0, reference, "m/s"),
            minimum_depth_ratio=CitedValue(1.1, reference, "dimensionless"),
            maximum_depth_ratio=CitedValue(2.0, reference, "dimensionless"),
            citation_root=Path(root.name))
        _SQUAT["cited"] = CitedValue
        _SQUAT["unit"] = reference
    return _SQUAT


def _clearance(x):
    s = _squat_case()
    result = sq.clearance_budget(
        sq.romisch_squat(**s["case"]), allowance_m=0.0,
        minimum_clearance=s["cited"](x, s["unit"], "m"), citation_root=s["case"]["citation_root"])
    return result.status


def _squat_hull(**change):
    return sqs.SquatInputs(**(dict(
        length_bp_m=240.0, beam_m=30.0, draught_m=10.0, block_coefficient=0.8,
        water_depth_m=14.4, channel_width_m=300.0, speed_m_s=4.0, gravity_m_s2=9.81,
        channel_kind=sqs.ChannelKind.OPEN) | change))


def _ukc(x):
    budget = sqs.UKCBudget(wave_allowance_m=0.4, tide_m=0.0, density_correction_m=0.0,
                           heel_allowance_m=0.1, minimum_ukc_m=x)
    return sqs.ukc_table(_squat_hull(), [4.0], sqs.Formula.HUUSKA_GULIEV, budget)[0].meets_criterion


def _towing(loads, **kw):
    base = dict(available_pull_N=1e6, efficiency=1.0, reserve_factor=1.0)
    return rvf.towing_assessment(loads, **(base | kw))["go"]


_BASIS = json.loads((ROOT / "examples/hydrodynamics/river_currents/basis.json").read_text("utf-8"))
_LOADS = {"Fx_surge_N": 3000.0, "Fy_sway_N": 4000.0, "Mz_yaw_Nm": -9000.0}


def _example(**change):
    def run(x):
        data = json.loads(json.dumps(_BASIS))
        data["towing"].update({k: x if v is None else v for k, v in change.items()})
        with mock.patch.object(rex, "current_load", lambda *a, **k: dict(_LOADS)):
            return rex.compute(data)["towing"]["go_without_slot"]
    return run


def _operable(x):
    freqs = np.linspace(0.1, 2.0, 100)
    out = sk.operability_analysis(
        freqs, np.ones_like(freqs), [{"hs": 1.0, "tp": 6.0, "probability": 1.0}], {"heave": x})
    return out["sea_state_results"][0]["operable"]


ANNEX_E = dict(
    diameter_m=20.0, fill_height_m=10.0, liquid_density_kg_m3=1000.0, shell_weight_n=1_000_000.0,
    roof_weight_n=200_000.0, bottom_weight_n=190_000.0, shell_cg_m=5.5, roof_cg_m=11.0,
    roof_reaction_n=200_000.0, shell_thickness_m=0.012, sds_g=0.6, sd1_g=0.3, tl_s=8.0,
    importance_factor=1.25, rwi=3.5, rwc=2.0, k=1.5, minimum_ai_g=0.007,
    vertical_acceleration_g=0.0, seismic_use_group="II", available_freeboard_m=1.0,
    purchaser_freeboard=False, annular_resistance_n_per_m=40_000.0)


def _annex(field, result):
    return lambda x: getattr(sl.api650_annex_e(**(ANNEX_E | {field: x})), result)


PROBES = [
    Probe("decision_spine", lambda x: _spine(x) == "NO_GO", 9.0, 11.0, "spine_limit"),
    Probe("decision_spine", lambda x: _spine(x) == "GO", 4.0, 7.0, "spine_caution"),
    Probe("hull_girder_screening.workflow", _screening_status, 0.5, 1.5, "girder_status"),
    Probe("hull_wastage_screen.screen", lambda x: hws.thickness_status(x, 8.0, 8.5) == "RENEW",
          9.0, 7.0, "wastage_renewal"),
    Probe("hull_wastage_screen.screen", _wastage_global(modulus_fraction=lambda x: x),
          0.5, 0.99, "wastage_modulus"),
    Probe("hull_wastage_screen.screen", _wastage_global(measured_mm=lambda x: x),
          10.0, 9.0, "wastage_neutral_axis"),
    Probe("hydrodynamics.berth_mooring", _berth_evaluate, 5.0, 20.0, "berth_peak"),
    Probe("hydrodynamics.berth_mooring_report", _manifest_accepts, 5.0, 20.0, "berth_manifest"),
    Probe("hydrodynamics.berthing_energy", _fender, 300.0, 500.0, "fender_energy"),
    Probe("hydrodynamics.parametric_hull_analysis.squat", _clearance, 0.0, 5.0, "clearance"),
    Probe("hydrodynamics.parametric_hull_analysis.squat_screening", _ukc, 1.0, 5.0, "ukc"),
    Probe("hydrodynamics.river_currents.vessel_forces",
          lambda x: _towing(_LOADS, yaw_capacity_Nm=x), 20000.0, 5000.0, "towing_yaw"),
    Probe("hydrodynamics.river_currents.vessel_forces",
          lambda x: _towing(_LOADS, available_pull_N=x, yaw_capacity_Nm=1e9),
          1e5, 1e3, "towing_pull"),
    Probe("hydrodynamics.river_currents.examples",
          _example(yaw_capacity_Nm=None, available_pull_N=1e9), 5000.0, 500.0, "river_yaw"),
    Probe("hydrodynamics.river_currents.examples",
          _example(available_pull_N=None, yaw_capacity_Nm=1e9), 1e3, 100.0, "river_pull"),
    Probe("hydrodynamics.seakeeping", _operable, 999.0, 0.001, "operable"),
    Probe("hydrodynamics.sloshing",
          lambda x: _annex("sds_g", "anchorage_status")(x) == "no_calculated_uplift",
          0.3, 1.0, "annex_e_j_785"),
    Probe("hydrodynamics.sloshing",
          lambda x: _annex("sds_g", "anchorage_status")(x) == "uplift_requires_further_checks",
          1.0, 2.0, "annex_e_j_154"),
    Probe("hydrodynamics.sloshing",
          lambda x: sl.api650_annex_e(**(ANNEX_E | {"purchaser_freeboard": True,
                                                    "available_freeboard_m": x})).freeboard_ok,
          10.0, 0.01, "annex_e_freeboard"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)


def _sweep_entry(sway, yaw):
    return pss.PassingShipSweepEntry(
        variation_id="base__beam=32.0", hull_params={"beam": 32.0}, separation_m=50.0,
        speed_ms=3.0, water_depth_m=15.0, peak_surge_N=1.0, peak_sway_N=sway, peak_yaw_Nm=yaw,
        depth_class=sq.classify_depth(15.0, 12.0))


@pytest.mark.parametrize("sway,yaw,ok", [
    (1e5 * (1 + 3e-16), 2e6, True), (1e5 * (1 + 1e-6), 2e6, False),
    (-1e5 * (1 + 3e-16), 2e6, True), (1e5, 2e6 * (1 + 3e-16), True),
    (1e5, 2e6 * (1 + 1e-6), False), (1e5, -2e6 * (1 + 1e-6), False),
])
def test_pianc_operability_limits(sway, yaw, ok):
    frame = pss.pianc_operability_check([_sweep_entry(sway, yaw)], 1e5, 2e6)
    assert bool(frame["acceptable"].iloc[0]) is ok


@pytest.mark.parametrize("excess,ok", [(3e-16, True), (1e-6, False)])
def test_first_crossing_limit(excess, ok):
    t, level = np.array([0.0, 1.0, 2.0]), 10.0
    v = np.array([1.0, level * (1 + excess), 20.0 if ok else level * (1 + excess)])
    lead = ds._first_crossing(t, v, level, 0.0)
    assert (lead == 2.0) if ok else (lead == 1.0)
