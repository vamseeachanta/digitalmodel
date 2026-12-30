# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic exchange fixtures; expected quantities are hand calculations."""

import copy
import importlib
import json
import math
import os
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.riser_results.exporter import _row_float, build_documents, export_results
from digitalmodel.riser_results.native import final_touchdown
from digitalmodel.riser_results.schema import number, read_document, validate_document, vector
from digitalmodel.structural.rainflow_cycles import count_cycles


@pytest.fixture
def case():
    # Frozen matrix row, restricted to the fields extraction needs.
    return {
        "case_id": "R10-W1-SCR", "outside_diameter_mm": "273.100",
        "wall_thickness_mm": "25.600", "checked_wall_mm": "19.4000",
        "fatigue_stationary_seconds": "3600", "fatigue_seas": "F03;F04;F05",
    }


@pytest.fixture
def settings():
    return {
        "analysis_type": "dynamic", "load_condition": "extreme",
        "smys_MPa": 450, "design_case_factor": 1.2,
        "load_case": {"id": "nominal", "wave": {"toward_deg": 180},
                      "current": {"speed_m_s": 0}, "offset": 0},
        "period_s": [150, 3750], "fibres_deg": [0, 180], "scf": 1.2,
        "sea_state": {"id": "F03", "Hs_m": 2.112264, "Tp_s": 6.59,
                      "direction_deg": 180, "occurrence": 0.015},
    }


@pytest.fixture
def snapshot():
    """Four stations; a 40 MPa signed range and one complete cycle per hour."""
    profiles = {
        "effective_tension": {"static": [2000, 1500, 1000, 500],
                              "min": [1000, 500, -100, 0],
                              "max": [3000, 2500, 2000, 500]},
        "bending_moment": {"static": [0, 1000, 2000, 0],
                           "min": [0, 0, 0, 0], "max": [0, 2000, 4000, 0]},
        # Hand check: 180 MPa / ((2/3) * 450 * 1.2 MPa) = 0.5.
        "von_mises_stress": {"static": [90e6, 100e6, 120e6, 0],
                             "min": [80e6, 90e6, 100e6, 0],
                             "max": [120e6, 150e6, 180e6, 0]},
    }
    histories = [
        {"name": name, "arc_length": arc, "fibre_deg": fibre,
         "stress": [0, 40e6, 0]}
        for name, arc in [("hang_off", 0), ("touchdown", 20)]
        for fibre in [0, 180]
    ]
    return {
        "data_basis": "synthetic", "software": {"name": "synthetic", "version": "fixture"},
        "units": {"length": "m", "force": "N", "moment": "N.m",
                  "stress": "Pa", "angle": "rad"},
        "arc_length": [0, 10, 20, 30], "contact_nodes": [0, 10, 20, 30],
        "profiles": profiles,
        "times_s": [150, 1950, 3750], "touchdown_arc_length": [20, 20, 20],
        "earlier_contacts": [[10], [10], [10]],
        "top_angle": {"static": math.pi / 18, "history": [0, math.pi / 9, math.pi / 18]},
        "hang_off_tension": {"static": 2000, "history": [1000, 3000, 2000]},
        "stress_geometry": {"outside_diameter_m": 0.2731, "checked_wall_m": 0.0194},
        "stress_histories": histories,
    }


@pytest.fixture
def run():
    return {"input_sha256": "a" * 64, "result_file": "synthetic.sim",
            "date": "2026-10-26T00:00:00Z"}


def test_hand_checked_strength_and_units(case, settings, snapshot, run):
    strength, fatigue = build_documents(snapshot, case, settings, run)
    validate_document(strength, "strength")
    validate_document(fatigue, "fatigue")
    assert strength["effective_tension_kN"] == [3, 2.5, 2, 0.5]
    assert strength["envelopes"]["effective_tension_kN"]["min"][2] == -0.1
    assert strength["bending_moment_kNm"] == [0, 2, 4, 0]
    assert strength["von_mises_utilisation"][2] == pytest.approx(0.5)
    assert strength["utilisation_method"]["allowable_MPa"] == pytest.approx(360)
    assert strength["max_utilisation"] == {"value": 0.5, "arc_length_m": 20,
                                           "location": "touchdown"}
    assert strength["touchdown"]["stress_range_MPa"] == 40
    assert strength["top_angle_deg"] == pytest.approx(
        {"static": 10, "dynamic_min": 0, "dynamic_max": 20})
    assert strength["hang_off_tension_kN"] == {"static": 2, "dynamic_max": 3}
    assert strength["touchdown"]["earlier_contacts_m"] == [[10], [10], [10]]


def test_hand_checked_benchmark_damage(case, settings, snapshot, run):
    _, fatigue = build_documents(snapshot, case, settings, run)
    # One cycle per 3600 s, 1.5% of 8760 h: 131.4 cycles/year.
    # N(1.2*40 MPa) = 2e6 * (80/48)^3, annual D = 0.0000141912.
    assert fatigue["damage_per_year"] == pytest.approx(0.0000141912)
    assert fatigue["life_years"] == pytest.approx(1 / 0.0000141912)
    assert fatigue["damage_basis"] == "air-equivalent benchmark damage"
    for hot in fatigue["hot_spots"]:
        assert hot["cycles_per_year"] == pytest.approx(131.4)
        assert hot["range_histogram"] == [{"stress_range_MPa": 40, "cycles": 1}]
        assert hot["scf"] == 1.2


@pytest.mark.parametrize("signal, expected", [
    ([0, 10], [(10, 0.5)]),
    ([0, 10, 0], [(10, 0.5), (10, 0.5)]),
    ([0, 10, 5, 15, 0], [(5, 1), (15, 0.5), (15, 0.5)]),
    ([0, 0, 10, 10, 0, 0], [(10, 0.5), (10, 0.5)]),
    ([3, 3, 3], []),
])
def test_rainflow_full_half_cycles(signal, expected):
    assert [(cycle.range_value, cycle.count) for cycle in count_cycles(signal)] == expected


def test_zero_damage_has_no_established_life(case, settings, snapshot, run):
    for history in snapshot["stress_histories"]:
        history["stress"] = [7, 7, 7]
    _, fatigue = build_documents(snapshot, case, settings, run)
    assert fatigue["damage_per_year"] == 0
    assert fatigue["life_years"] is None


@pytest.mark.parametrize("mutation", [
    lambda s: s["arc_length"].__setitem__(1, 0),
    lambda s: s["profiles"]["bending_moment"]["max"].pop(),
    lambda s: s["profiles"]["von_mises_stress"]["max"].__setitem__(0, float("nan")),
    lambda s: s["units"].__setitem__("force", "unknown"),
    lambda s: s["times_s"].__setitem__(-1, 3000),
    lambda s: s["touchdown_arc_length"].__setitem__(0, 10),
    lambda s: s["stress_histories"].pop(),
    lambda s: s["stress_histories"][0].__setitem__("stress", [1, 2]),
    lambda s: s["stress_geometry"].__setitem__("checked_wall_m", 0.0256),
])
def test_reject_bad_extraction(case, settings, snapshot, run, mutation):
    mutation(snapshot)
    with pytest.raises(ValueError):
        build_documents(snapshot, case, settings, run)


@pytest.mark.parametrize("mutation", [
    lambda d: d.pop("touchdown"),
    lambda d: d.pop("utilisation_method"),
    lambda d: d["arc_length_m"].__setitem__(1, 0),
    lambda d: d["effective_tension_kN"].pop(),
    lambda d: d["run"].__setitem__("input_sha256", "bad"),
    lambda d: d["run"].__setitem__("date", "yesterday"),
    lambda d: d["max_utilisation"].__setitem__("value", 8),
    lambda d: d["top_angle_deg"].__setitem__("dynamic_max", -1),
])
def test_shared_validator_rejects_mutations(case, settings, snapshot, run, mutation):
    strength, _ = build_documents(snapshot, case, settings, run)
    mutation(strength)
    with pytest.raises(ValueError):
        validate_document(strength, "strength")


def test_parser_rejects_duplicate_keys_and_nonfinite(tmp_path):
    path = tmp_path / "invalid.json"
    for content in ['{"case_id":"a","case_id":"b"}', '{"damage":NaN}']:
        path.write_text(content)
        with pytest.raises(ValueError):
            read_document(path)


def test_export_files_hashes_and_no_partial_invalid_output(tmp_path, case, settings, snapshot):
    sim = tmp_path / "synthetic.sim"
    sim.write_bytes(b"synthetic simulation")
    inp = tmp_path / "synthetic.dat"
    inp.write_bytes(b"synthetic input")

    class FakeAdapter:
        def read(self, result_file, case_row, options):
            assert result_file == sim
            return copy.deepcopy(snapshot)

    out = tmp_path / "results" / case["case_id"]
    paths = export_results(sim, inp, case, settings, out, FakeAdapter())
    assert {p.name for p in paths} == {"strength.json", "fatigue-F03.json"}
    import hashlib
    strength = read_document(out / "strength.json")
    assert strength["run"]["input_sha256"] == hashlib.sha256(inp.read_bytes()).hexdigest()
    assert strength["run"]["result_file"] == "synthetic.sim"
    assert strength["run"]["result_sha256"] == hashlib.sha256(sim.read_bytes()).hexdigest()
    validate_document(strength, "strength")
    snapshot["arc_length"][1] = 0
    bad_out = tmp_path / "invalid"
    with pytest.raises(ValueError):
        export_results(sim, inp, case, settings, bad_out, FakeAdapter())
    assert not bad_out.exists()


def test_imports_do_not_attempt_licensed_api():
    # Reject import attempts before the finder can load a binding or a mock.
    script = '''
import importlib.abc
import sys
class Deny(importlib.abc.MetaPathFinder):
    def find_spec(self, fullname, path=None, target=None):
        if fullname.split('.')[0] in {'OrcFxAPI', 'OrcaWave', 'aqwa'}:
            raise AssertionError('licensed import attempted')
sys.meta_path.insert(0, Deny())
import digitalmodel.riser_results
import digitalmodel.riser_results.exporter
import digitalmodel.riser_results.native
import digitalmodel.riser_results.__main__
'''
    result = subprocess.run(
        [sys.executable, "-c", script], capture_output=True, text=True,
        env={**os.environ, "PYTHONPATH": str(Path(__file__).resolve().parents[2] / "src")})
    assert result.returncode == 0, result.stderr


def test_cli_uses_injected_adapter(tmp_path, case, settings, snapshot, monkeypatch):
    cli = importlib.import_module("digitalmodel.riser_results.__main__")
    sim = tmp_path / "synthetic.sim"
    sim.write_bytes(b"synthetic simulation")
    (tmp_path / "synthetic.dat").write_bytes(b"synthetic input")
    manifest = {"case_row": case, "input_file": "synthetic.dat", "extraction": settings}
    sim.with_suffix(".export.json").write_text(json.dumps(manifest))

    class FakeAdapter:
        def read(self, *args):
            return snapshot

    monkeypatch.setattr(cli, "load_adapter", lambda: FakeAdapter())
    out = tmp_path / "results" / case["case_id"]
    assert cli.main(["export", "--sim", str(sim), "--case", case["case_id"],
                     "--out", str(out)]) == 0
    assert (out / "fatigue-F03.json").is_file()
    assert cli.main(["export", "--sim", str(sim), "--case", "incorrect",
                     "--out", str(out)]) == 2


@pytest.mark.parametrize("force,moment,stress,angle,length", [
    ("kN", "kN.m", "MPa", "deg", "m"),
    ("N", "N.m", "kPa", "rad", "mm"),
])
def test_equivalent_unit_systems(case, settings, snapshot, run, force, moment, stress, angle, length):
    # Independent SI prefix definitions; neither expected values nor factors use the exporter.
    force_factor = {"kN": 0.001, "N": 1}[force]
    moment_factor = {"kN.m": 0.001, "N.m": 1}[moment]
    stress_factor = {"MPa": 1e-6, "kPa": 0.001}[stress]
    angle_factor = {"deg": 180 / math.pi, "rad": 1}[angle]
    length_factor = {"m": 1, "mm": 1000}[length]
    for name, factor in (("effective_tension", force_factor),
                          ("bending_moment", moment_factor),
                          ("von_mises_stress", stress_factor)):
        for bound in ("static", "min", "max"):
            snapshot["profiles"][name][bound] = [x * factor for x in snapshot["profiles"][name][bound]]
    snapshot["arc_length"] = [x * length_factor for x in snapshot["arc_length"]]
    snapshot["contact_nodes"] = [x * length_factor for x in snapshot["contact_nodes"]]
    snapshot["touchdown_arc_length"] = [x * length_factor for x in snapshot["touchdown_arc_length"]]
    snapshot["earlier_contacts"] = [[x * length_factor for x in row] for row in snapshot["earlier_contacts"]]
    for row in snapshot["stress_histories"]:
        row["arc_length"] *= length_factor
        row["stress"] = [x * stress_factor for x in row["stress"]]
    for name, factor in (("top_angle", angle_factor), ("hang_off_tension", force_factor)):
        snapshot[name]["static"] *= factor
        snapshot[name]["history"] = [x * factor for x in snapshot[name]["history"]]
    snapshot["units"] = dict(zip(("force", "moment", "stress", "angle", "length"),
                                 (force, moment, stress, angle, length)))
    strength, fatigue = build_documents(snapshot, case, settings, run)
    assert strength["max_utilisation"]["value"] == pytest.approx(0.5)
    assert strength["touchdown"]["stress_range_MPa"] == pytest.approx(40)
    assert strength["top_angle_deg"]["dynamic_max"] == pytest.approx(20)
    assert fatigue["damage_per_year"] == pytest.approx(0.0000141912)


def test_static_result_has_no_fabricated_dynamic_values(case, settings, snapshot, run):
    settings["analysis_type"] = "static"
    settings["load_condition"] = "functional"
    settings["design_case_factor"] = 1
    settings.pop("sea_state")
    snapshot["touchdown_arc_length"] = [20]
    snapshot["earlier_contacts"] = [[10]]
    strength, fatigue = build_documents(snapshot, case, settings, run)
    assert fatigue is None
    assert strength["von_mises_utilisation"][2] == pytest.approx(0.4)  # 120/300 MPa
    assert strength["top_angle_deg"]["dynamic_min"] is None
    assert strength["hang_off_tension_kN"]["dynamic_max"] is None
    assert strength["touchdown"]["stress_range_MPa"] is None
    validate_document(strength, "strength")


def test_does_not_count_a_moving_maximum_as_a_material_history(case, settings, snapshot, run):
    snapshot["touchdown_arc_length"] = [10, 20, 20]
    for fibre in [0, 180]:
        snapshot["stress_histories"].append({
            "name": "touchdown", "arc_length": 10, "fibre_deg": fibre,
            "stress": [100e6, 100e6, 100e6],
        })
    strength, fatigue = build_documents(snapshot, case, settings, run)
    # A moving maximum jumps from 100 to 40 MPa; each real history is independent.
    assert strength["touchdown"]["stress_range_MPa"] == 40
    constant = [h for h in fatigue["hot_spots"] if h["arc_length_m"] == 10]
    assert all(h["damage_per_year"] == 0 for h in constant)
    assert fatigue["damage_per_year"] == pytest.approx(0.0000141912)


@pytest.mark.parametrize("mutation", [
    lambda d: d["sea_state"].__setitem__("occurrence", 1.5),
    lambda d: d["sea_state"].__setitem__("id", "../invalid"),
    lambda d: d["hot_spots"][0].__setitem__("scf", 0),
    lambda d: d["hot_spots"][0]["range_histogram"][0].__setitem__("cycles", -0.5),
    lambda d: d.__setitem__("life_years", 0),
    lambda d: d.__setitem__("damage_per_year", 1),
    lambda d: d["hot_spots"].append(copy.deepcopy(d["hot_spots"][0])),
    lambda d: d.__setitem__("hot_spots", []),
])
def test_fatigue_validator_rejects_mutations(case, settings, snapshot, run, mutation):
    _, fatigue = build_documents(snapshot, case, settings, run)
    mutation(fatigue)
    with pytest.raises(ValueError):
        validate_document(fatigue, "fatigue")


def test_export_resumes_matching_digests_and_refuses_replacement(tmp_path, case, settings, snapshot):
    sim, inp, out = tmp_path / "synthetic.sim", tmp_path / "synthetic.dat", tmp_path / "results"
    sim.write_bytes(b"synthetic")
    inp.write_bytes(b"synthetic input")
    reads = []

    class FakeAdapter:
        def read(self, *args):
            reads.append(True)
            return snapshot

    paths = export_results(sim, inp, case, settings, out, FakeAdapter())
    original = {p.name: p.read_bytes() for p in paths}
    assert export_results(sim, inp, case, settings, out, FakeAdapter()) == paths
    assert len(reads) == 1
    assert {p.name: p.read_bytes() for p in paths} == original
    sim.write_bytes(b"different synthetic result")
    with pytest.raises(FileExistsError):
        export_results(sim, inp, case, settings, out, FakeAdapter())
    assert {p.name: p.read_bytes() for p in paths} == original


def test_digest_change_during_extraction_is_rejected(tmp_path, case, settings, snapshot):
    sim, inp, out = tmp_path / "synthetic.sim", tmp_path / "synthetic.dat", tmp_path / "results"
    sim.write_bytes(b"synthetic")
    inp.write_bytes(b"synthetic input")

    class ChangingAdapter:
        def read(self, *args):
            sim.write_bytes(b"changed synthetic result")
            return snapshot

    with pytest.raises(ValueError, match="changed during extraction"):
        export_results(sim, inp, case, settings, out, ChangingAdapter())
    assert not out.exists()


def test_cli_retry_does_not_reload_binding(tmp_path, case, settings, snapshot, monkeypatch):
    cli = importlib.import_module("digitalmodel.riser_results.__main__")
    sim = tmp_path / "synthetic.sim"
    sim.write_bytes(b"synthetic simulation")
    (tmp_path / "synthetic.dat").write_bytes(b"synthetic input")
    sim.with_suffix(".export.json").write_text(json.dumps({
        "case_row": case, "input_file": "synthetic.dat", "extraction": settings,
    }))

    class FakeAdapter:
        def read(self, *args):
            return snapshot

    monkeypatch.setattr(cli, "load_adapter", lambda: FakeAdapter())
    args = ["export", "--sim", str(sim), "--case", case["case_id"],
            "--out", str(tmp_path / "results")]
    assert cli.main(args) == 0

    def forbidden():
        raise AssertionError("completed export must not load a binding")

    monkeypatch.setattr(cli, "load_adapter", forbidden)
    assert cli.main(args) == 0


@pytest.mark.parametrize("mutation", [
    lambda d: d["envelopes"]["bending_moment_kNm"]["max"].pop(),
    lambda d: d["envelopes"]["bending_moment_kNm"]["max"].__setitem__(1, -1),
])
def test_shared_validator_checks_envelopes(case, settings, snapshot, run, mutation):
    strength, _ = build_documents(snapshot, case, settings, run)
    mutation(strength)
    with pytest.raises(ValueError):
        validate_document(strength, "strength")


@pytest.mark.parametrize("mutation", [
    pytest.param(lambda d: d["von_mises_stress_MPa"].__setitem__(2, 720), id="stress-only"),
    pytest.param(lambda d: (
        d["von_mises_stress_MPa"].__setitem__(2, 720),
        d["envelopes"]["von_mises_stress_MPa"]["max"].__setitem__(2, 720),
    ), id="stress-and-envelope"),
    pytest.param(lambda d: d["envelopes"]["von_mises_stress_MPa"]["max"].__setitem__(2, 720),
                 id="envelope-only"),
    pytest.param(lambda d: d["envelopes"]["von_mises_stress_MPa"]["static"].__setitem__(1, 720),
                 id="static-governs"),
    pytest.param(lambda d: d["von_mises_stress_MPa"].__setitem__(0, -120), id="negative-stress"),
    pytest.param(lambda d: d["envelopes"]["von_mises_stress_MPa"]["min"].__setitem__(0, -1),
                 id="negative-minimum"),
    pytest.param(lambda d: d["envelopes"]["von_mises_stress_MPa"]["static"].__setitem__(0, -1),
                 id="negative-static"),
    pytest.param(lambda d: d["von_mises_stress_MPa"].pop(), id="unaligned-stress"),
    pytest.param(lambda d: d.pop("von_mises_stress_MPa"), id="missing-stress"),
    pytest.param(lambda d: d.pop("envelopes"), id="missing-envelopes"),
    pytest.param(lambda d: d["utilisation_method"].__setitem__("allowable_MPa", 720),
                 id="changed-allowable"),
    pytest.param(lambda d: d["von_mises_utilisation"].__setitem__(0, 0.1),
                 id="nongoverning-utilisation"),
])
def test_strength_validator_reconciles_stress(case, settings, snapshot, run, mutation):
    strength, _ = build_documents(snapshot, case, settings, run)
    mutation(strength)
    with pytest.raises(ValueError):
        validate_document(strength, "strength")


def test_strength_validator_reconciles_static_stress(case, settings, snapshot, run):
    settings.update(analysis_type="static", load_condition="functional", design_case_factor=1)
    settings.pop("sea_state")
    snapshot["touchdown_arc_length"] = [20]
    strength, _ = build_documents(snapshot, case, settings, run)
    strength["von_mises_stress_MPa"][2] = 720
    strength["envelopes"]["von_mises_stress_MPa"]["static"][2] = 720
    with pytest.raises(ValueError):
        validate_document(strength, "strength")


def test_static_stress_can_govern_dynamic_utilisation(case, settings, snapshot, run):
    snapshot["profiles"]["von_mises_stress"]["static"][2] = 360e6
    strength, _ = build_documents(snapshot, case, settings, run)
    assert strength["von_mises_stress_MPa"][2] == 360
    assert strength["von_mises_utilisation"][2] == 1
    validate_document(strength, "strength")


@pytest.mark.parametrize("mutation", [
    pytest.param(lambda d: d["hot_spots"][0]["range_histogram"][0].__setitem__("stress_range_MPa", 400),
                 id="histogram-range"),
    pytest.param(lambda d: d["hot_spots"][0]["range_histogram"][0].__setitem__("cycles", 0.5),
                 id="histogram-half-cycle"),
    pytest.param(lambda d: d["hot_spots"][0].__setitem__("cycles_per_year", 100), id="annual-cycles"),
    pytest.param(lambda d: d["hot_spots"][0].__setitem__("damage_per_year", 0), id="station-damage"),
    pytest.param(lambda d: d["hot_spots"][0].__setitem__("scf", 2), id="scf"),
    pytest.param(lambda d: d["sn_curve"].__setitem__("m", 2), id="slope"),
    pytest.param(lambda d: d["sn_curve"].__setitem__("log_a", 12), id="intercept"),
    pytest.param(lambda d: d["sn_curve"].__setitem__("thickness_correction", 2), id="thickness"),
    pytest.param(lambda d: d.__setitem__("duration_s", 7200), id="duration"),
    pytest.param(lambda d: d.__setitem__("annual_hours_basis", 1000), id="annual-hours"),
    pytest.param(lambda d: d["sea_state"].__setitem__("occurrence", 0.03), id="occurrence"),
    pytest.param(lambda d: d.pop("duration_s"), id="missing-duration"),
    pytest.param(lambda d: d.pop("annual_hours_basis"), id="missing-annual-hours"),
    pytest.param(lambda d: d.__setitem__("duration_s", 0), id="zero-duration"),
    pytest.param(lambda d: d.__setitem__("annual_hours_basis", 0), id="zero-annual-hours"),
    pytest.param(lambda d: d["hot_spots"][0].pop("range_histogram"), id="missing-histogram"),
    pytest.param(lambda d: d["hot_spots"][0].pop("damage_per_year"), id="missing-station-damage"),
])
def test_fatigue_validator_recomputes_histogram(case, settings, snapshot, run, mutation):
    _, fatigue = build_documents(snapshot, case, settings, run)
    mutation(fatigue)
    with pytest.raises(ValueError):
        validate_document(fatigue, "fatigue")


RECORD_URI = "https://strathprints.strath.ac.uk/id/eprint/52862"
PAPER_DOI = "10.1016/j.matdes.2015.04.046"


@pytest.mark.parametrize("source", [
    "Independent arithmetic fixture",
    pytest.param(RECORD_URI + "0", id="longer-record"),
    pytest.param(PAPER_DOI + "0", id="longer-doi"),
    pytest.param("IIW FAT800", id="longer-class"),
    pytest.param("IIW FAT90", id="other-class"),
])
def test_fatigue_validator_independent_arithmetic(case, settings, snapshot, run, source):
    _, fatigue = build_documents(snapshot, case, settings, run)
    fatigue.update(duration_s=7200, annual_hours_basis=1000)
    fatigue["sea_state"]["occurrence"] = 0.2
    fatigue["sn_curve"].update(
        name="Synthetic curve", source=source,
        m=2, log_a=8, thickness_correction=2,
    )
    # 1000*3600/7200*0.2 = 100 repetitions/year; stress factor = 1.5*2.
    # D = 100*(0.5*60^2 + 2*120^2)/1e8 = 0.0306, cycles = 250.
    for hot in fatigue["hot_spots"]:
        hot.update(scf=1.5, stress_range_MPa=40,
                   range_histogram=[{"stress_range_MPa": 20, "cycles": 0.5},
                                    {"stress_range_MPa": 40, "cycles": 2}],
                   cycles_per_year=250, damage_per_year=0.0306)
    # A lower-damage first station must not determine the aggregate.
    fatigue["hot_spots"][0].update(
        stress_range_MPa=10, range_histogram=[{"stress_range_MPa": 10, "cycles": 1}],
        cycles_per_year=100, damage_per_year=0.0009)
    fatigue.update(damage_per_year=0.0306, life_years=1 / 0.0306)
    validate_document(fatigue, "fatigue")
    fatigue["hot_spots"][0]["damage_per_year"] = 0.001
    with pytest.raises(ValueError):
        validate_document(fatigue, "fatigue")


@pytest.mark.parametrize("kind, source", [
    ("strength", None),
    ("fatigue", None),
    pytest.param("renamed-curve", None, id="original-citation"),
    pytest.param("renamed-curve", RECORD_URI, id="record-uri"),
    pytest.param("renamed-curve", PAPER_DOI, id="doi-only"),
    pytest.param("renamed-curve", "Toumpis et al. 2015, https://doi.org/" + PAPER_DOI
                 + " section 3.2.1 / Figure 16, IIW FAT80", id="doi-citation"),
    pytest.param("renamed-curve", "IIW FAT80, 80 MPa at 2 million cycles, m=3", id="source-class"),
    pytest.param("renamed-curve", "IIW_fat_80MPa", id="source-separators"),
    pytest.param("renamed-curve", RECORD_URI + " section 3.2.1 / Figure 16, IIW FAT80",
                 id="record-citation"),
])
def test_retry_rejects_inconsistent_arithmetic_without_reading(
        tmp_path, case, settings, snapshot, kind, source):
    sim, inp, out = tmp_path / "synthetic.sim", tmp_path / "synthetic.dat", tmp_path / "results"
    sim.write_bytes(b"synthetic simulation")
    inp.write_bytes(b"synthetic input")
    reads = []

    class FakeAdapter:
        def read(self, *args):
            reads.append(True)
            return snapshot

    adapter = FakeAdapter()
    paths = export_results(sim, inp, case, settings, out, adapter)
    path = paths[0 if kind == "strength" else 1]
    doc = read_document(path)
    if kind == "strength":
        doc["von_mises_stress_MPa"][2] = 720
        doc["envelopes"]["von_mises_stress_MPa"]["max"][2] = 720
    elif kind == "renamed-curve":
        # Only the citation identifies the benchmark on this retry.
        if source is not None:
            doc["sn_curve"]["source"] = source
        doc["sn_curve"].update(name="Screening curve", log_a=math.log10(2 * 2_000_000 * 80**3))
        for hot in doc["hot_spots"]:
            hot["damage_per_year"] /= 2
        doc["damage_per_year"] /= 2
        doc["life_years"] *= 2
    else:
        doc["hot_spots"][0]["range_histogram"][0]["stress_range_MPa"] = 400
    path.write_text(json.dumps(doc))
    retained = {p: p.read_bytes() for p in paths}
    with pytest.raises(ValueError):
        export_results(sim, inp, case, settings, out, adapter)
    assert len(reads) == 1
    assert {p: p.read_bytes() for p in paths} == retained


def test_enforced_factor_records_versioned_assumption(case, settings, snapshot, run):
    strength, _ = build_documents(snapshot, case, settings, run)
    method = strength["utilisation_method"]
    assert method["design_case_factor"] == 1.2
    assert method["design_case_factor_source"] == (
        "docs/domains/risers/results-exchange/basis-v1.md#strength-screening-inputs")
    assert method["design_case_factor_status"] == "assumed, based on previous experience"
    basis = Path(method["design_case_factor_source"].split("#")[0])
    assert basis.is_file()
    assert "extreme `C_f=1.2`" in basis.read_text()


@pytest.mark.parametrize("condition,factor", [("extreme", 1), ("functional", 1.2)])
def test_enforced_factor_rejects_other_values(case, settings, snapshot, run, condition, factor):
    settings.update(load_condition=condition, design_case_factor=factor)
    with pytest.raises(ValueError, match="screening basis"):
        build_documents(snapshot, case, settings, run)


def _static(settings, snapshot):
    settings.update(analysis_type="static", load_condition="functional", design_case_factor=1)
    settings.pop("sea_state")
    snapshot.update(touchdown_arc_length=[20], earlier_contacts=[[10]])


@pytest.mark.parametrize("mutation, message", [
    (lambda d: d["effective_tension_kN"].__setitem__(0, True), "expected a number"),
    (lambda d: d["software"].__setitem__("version", " "), "nonempty text"),
    (lambda d: d.__setitem__("arc_length_m", []), "nonempty array"),
    (lambda d: d.__setitem__("note", [float("inf")]), "nonfinite JSON number"),
    (lambda d: d["run"].__setitem__("result_file", "folder/synthetic.sim"), "basename"),
    (lambda d: d["utilisation_method"].__setitem__("allowable_MPa", 0), "must be positive"),
    (lambda d: d["max_utilisation"].__setitem__("arc_length_m", 0), "inconsistent station"),
    (lambda d: d["touchdown"].__setitem__("utilisation", 0.1), "touchdown: inconsistent"),
    (lambda d: d["touchdown"].__setitem__("stress_range_MPa", None), "missing dynamic value"),
    (lambda d: d["top_angle_deg"].update(dynamic_min=15, dynamic_max=5), "inverted dynamic range"),
    (lambda d: d.__setitem__("envelopes", []), "invalid document structure"),
])
def test_strength_rules_name_the_defect(case, settings, snapshot, run, mutation, message):
    strength, _ = build_documents(snapshot, case, settings, run)
    mutation(strength)
    with pytest.raises(ValueError, match=message):
        validate_document(strength, "strength")


@pytest.mark.parametrize("mutation, message", [
    (lambda d: d["envelopes"]["effective_tension_kN"].__setitem__("min", [1, 1, 1, 1]),
     "static envelope"),
    (lambda d: d["hang_off_tension_kN"].__setitem__("dynamic_max", 3), "static result"),
])
def test_static_documents_carry_no_dynamic_values(case, settings, snapshot, run, mutation, message):
    _static(settings, snapshot)
    strength, _ = build_documents(snapshot, case, settings, run)
    mutation(strength)
    with pytest.raises(ValueError, match=message):
        validate_document(strength, "strength")


@pytest.mark.parametrize("mutation, message", [
    (lambda d: d["sea_state"].__setitem__("Tp_s", 0), "Tp_s"),
    (lambda d: d["sn_curve"].__setitem__("m", 0), "slope"),
    (lambda d: d["sn_curve"].__setitem__("log_a", -400), "S-N intercept"),
    (lambda d: d["sn_curve"].__setitem__("thickness_correction", 0), "thickness correction"),
    (lambda d: d["hot_spots"][0].__setitem__("name", "sag"), "unexpected name"),
    (lambda d: d["hot_spots"][0].__setitem__("range_histogram", {}), "expected array"),
    (lambda d: d.__setitem__("hot_spots", [h for h in d["hot_spots"] if h["name"] == "touchdown"]),
     "both regions"),
])
def test_fatigue_rules_name_the_defect(case, settings, snapshot, run, mutation, message):
    _, fatigue = build_documents(snapshot, case, settings, run)
    mutation(fatigue)
    with pytest.raises(ValueError, match=message):
        validate_document(fatigue, "fatigue")


def test_zero_damage_rejects_a_recorded_life(case, settings, snapshot, run):
    for history in snapshot["stress_histories"]:
        history["stress"] = [7, 7, 7]
    _, fatigue = build_documents(snapshot, case, settings, run)
    fatigue["life_years"] = 1e9
    with pytest.raises(ValueError, match="zero damage requires null"):
        validate_document(fatigue, "fatigue")


def test_unknown_kind_and_non_object_json_are_rejected(tmp_path, case, settings, snapshot, run):
    strength, _ = build_documents(snapshot, case, settings, run)
    with pytest.raises(ValueError, match="unknown document kind"):
        validate_document(strength, "motion")
    path = tmp_path / "array.json"
    path.write_text("[1, 2]")
    with pytest.raises(ValueError, match="expected a JSON object"):
        read_document(path)


@pytest.mark.parametrize("edit, message", [
    (lambda c, o, s: c.update(wall_thickness_mm="15.0"), "nominal or checked section"),
    (lambda c, o, s: c.update(fatigue_seas="F04;F05"), "absent from the frozen case row"),
    (lambda c, o, s: c.update(fatigue_stationary_seconds="7200"), "shorter than frozen"),
    (lambda c, o, s: o.update(scf=0), "scf: must be positive"),
    (lambda c, o, s: o.update(fibres_deg=[0, 360]), "unique angles"),
    (lambda c, o, s: o["sea_state"].update(occurrence=1.5), "annual fraction"),
    (lambda c, o, s: o.update(analysis_type="modal"), "static or dynamic"),
    (lambda c, o, s: o.update(analysis_type="static"), "requires dynamic histories"),
    (lambda c, o, s: o.update(design_case_factor=1.0), "versioned screening basis"),
    (lambda c, o, s: o.pop("fibres_deg"), "incomplete or invalid"),
    (lambda c, o, s: s["profiles"]["bending_moment"]["min"].__setitem__(1, 9000), "inverted"),
    (lambda c, o, s: s["profiles"]["von_mises_stress"]["min"].__setitem__(0, -1), "negative"),
    (lambda c, o, s: s["times_s"].__setitem__(1, 150), "time samples must increase"),
    (lambda c, o, s: s.update(touchdown_arc_length=[20, 20, 25]), "extracted material station"),
    (lambda c, o, s: s["stress_histories"].append(s["stress_histories"][0]), "duplicate material"),
])
def test_exporter_rules_name_the_defect(case, settings, snapshot, run, edit, message):
    edit(case, settings, snapshot)
    with pytest.raises(ValueError, match=message):
        build_documents(snapshot, case, settings, run)


def test_export_refuses_unsafe_names_and_partial_output(tmp_path, case, settings, snapshot):
    sim, inp, out = tmp_path / "synthetic.sim", tmp_path / "synthetic.dat", tmp_path / "results"
    sim.write_bytes(b"synthetic")
    inp.write_bytes(b"synthetic input")

    class FakeAdapter:
        def read(self, *args):
            raise AssertionError("nothing may be read before these checks")

    unsafe = {**settings, "sea_state": {**settings["sea_state"], "id": "../F03"}}
    with pytest.raises(ValueError, match="invalid sea state identifier"):
        export_results(sim, inp, case, unsafe, out, FakeAdapter())
    out.mkdir()
    (out / "strength.json").write_text("{}")
    with pytest.raises(FileExistsError, match="partial output"):
        export_results(sim, inp, case, settings, out, FakeAdapter())
    assert not (out / "fatigue-F03.json").exists()


# Fixes from the riser_results module report code review (#7991).

@pytest.mark.parametrize("value", [10**400, -(10**400), 10**309], ids=["1e400", "-1e400", "1e309"])
def test_f1_integer_too_large_for_float_is_value_error(value):
    # F1: math.isfinite and float() raised OverflowError, which the CLI does not catch.
    with pytest.raises(ValueError, match="invalid numeric value"):
        number(value, "x")
    with pytest.raises(ValueError):
        vector([0, value], "x")


def test_f1_final_touchdown_overflow_is_value_error():
    with pytest.raises(ValueError):
        final_touchdown([0, 10**400], [1.0, 0.0], 0.0)


@pytest.mark.parametrize("value", [True, False])
def test_f2_case_row_boolean_is_refused(value):
    # F2: float(True) == 1.0 read a boolean as a 1 mm diameter or a 1 s duration.
    with pytest.raises(ValueError, match="fatigue_stationary_seconds"):
        _row_float({"fatigue_stationary_seconds": value}, "fatigue_stationary_seconds")


def test_case_row_text_and_numbers_still_accepted():
    assert _row_float({"d": "273.100"}, "d") == 273.1
    assert _row_float({"d": 3600}, "d") == 3600.0


def test_allowable_matches_strength(case, settings, snapshot, run):
    snapshot["profiles"]["von_mises_stress"]["max"][2] = 330e6
    strength, _ = build_documents(snapshot, case, settings, run)
    strength["utilisation_method"]["smys_MPa"] = 375  # 300 MPa allowable, utilisation 1.10
    with pytest.raises(ValueError, match="allowable"):
        validate_document(strength, "strength")


@pytest.mark.parametrize("field", ["effective_tension_kN", "bending_moment_kNm", "hang_off_tension_kN"])
def test_load_summaries(case, settings, snapshot, run, field):
    strength, _ = build_documents(snapshot, case, settings, run)
    if field == "hang_off_tension_kN":
        snapshot["hang_off_tension"]["history"] = [1000, 1500, 1000]
        with pytest.raises(ValueError, match="tension"):
            build_documents(snapshot, case, settings, run)
    else:
        strength[field][2] /= 10
        with pytest.raises(ValueError, match="envelope"):
            validate_document(strength, "strength")


@pytest.mark.parametrize("fault", ["fibre", "sea", "duration", "occurrence"])
def test_retry_checks_request(tmp_path, case, settings, snapshot, fault):
    sim, inp = tmp_path / "test.sim", tmp_path / "test.dat"
    sim.write_bytes(b"simulation")
    inp.write_bytes(b"input")

    class Adapter:
        def read(self, *args):
            return snapshot

    args = sim, inp, case, settings, tmp_path / "out", Adapter()
    _, path = export_results(*args)
    doc = read_document(path)
    if fault == "fibre":
        doc["hot_spots"].pop(1)
    elif fault == "sea":
        doc["sea_state"]["id"] = "F04"
    else:
        if fault == "duration":
            doc["duration_s"] *= 10
        else:
            doc["sea_state"]["occurrence"] /= 10
        for hot in doc["hot_spots"]:
            hot["cycles_per_year"] /= 10
            hot["damage_per_year"] /= 10
        doc["damage_per_year"] /= 10
        doc["life_years"] *= 10
    validate_document(doc, "fatigue")
    path.write_text(json.dumps(doc))
    with pytest.raises(ValueError):
        export_results(*args)


@pytest.mark.parametrize("recorded", [0, 20])
def test_missing_counted_peak(case, settings, snapshot, run, recorded):
    _, doc = build_documents(snapshot, case, settings, run)
    for hot in doc["hot_spots"]:
        if not recorded:
            hot.update(range_histogram=[], cycles_per_year=0, damage_per_year=0)
        else:
            hot["stress_range_MPa"] = recorded
    if not recorded:
        doc.update(damage_per_year=0, life_years=None)
    with pytest.raises(ValueError, match="histogram"):
        validate_document(doc, "fatigue")


def test_null_extraction(tmp_path, case):
    from digitalmodel.riser_results.__main__ import main

    sim = tmp_path / "test.sim"
    sim.touch()
    sim.with_suffix(".dat").touch()
    sim.with_suffix(".export.json").write_text(json.dumps(
        {"input_file": "test.dat", "case_row": case, "extraction": None}))
    assert main(["export", "--sim", str(sim), "--case", case["case_id"], "--out", str(tmp_path)]) == 2


@pytest.fixture
def bracketed_contact(snapshot, settings):
    # Contact at 15 m lies between two fixed stress samples.
    snapshot.update(contact_nodes=[0, 5, 15, 25, 30], touchdown_arc_length=[15]*3,
                    earlier_contacts=[[], [], []])
    for fibre in settings["fibres_deg"]:
        snapshot["stress_histories"].append(
            {"name": "touchdown", "arc_length": 10, "fibre_deg": fibre, "stress": [0, 80e6, 0]})
    snapshot["profiles"]["von_mises_stress"]["max"][2] = 396e6
    return snapshot


def test_export_brackets_node_contact(case, settings, bracketed_contact, run):
    strength, fatigue = build_documents(bracketed_contact, case, settings, run)
    td = strength["touchdown"]
    assert td["dynamic_arc_min_m"] == td["dynamic_arc_max_m"] == 15
    assert td["arc_length_m"] == 20
    assert td["utilisation"] == pytest.approx(396 / 360)
    assert td["stress_range_arc_m"] == 10
    assert td["stress_range_MPa"] == 80
    assert fatigue["damage_per_year"] == pytest.approx(131.4 * 1.2**3 / 2e6)


@pytest.mark.parametrize("change", [
    {"contact_arc_m": 31}, {"contact_arc_m": None}, {"contact_arc_m": 5},
    {"arc_length_m": 10, "utilisation": 120 / 360}, {"dynamic_arc_min_m": 15},
    {"stress_range_MPa": 40},
])
def test_static_contact_must_bound_governing_station(
        tmp_path, case, settings, bracketed_contact, change):
    settings["analysis_type"] = "static"
    settings.pop("sea_state")
    bracketed_contact.update(touchdown_arc_length=[15], earlier_contacts=[[]])
    bracketed_contact["profiles"]["von_mises_stress"]["static"][1:3] = [120e6, 396e6]
    sim, inp = tmp_path / "test.sim", tmp_path / "test.dat"
    sim.touch()
    inp.touch()

    class Adapter:
        def read(self, *args):
            return bracketed_contact

    args = sim, inp, case, settings, tmp_path / "out", Adapter()
    path, = export_results(*args)
    doc = read_document(path)
    td = doc["touchdown"]
    assert td["contact_arc_m"] == 15 and td["arc_length_m"] == 20
    assert td["utilisation"] == pytest.approx(396 / 360)
    td.update(change)
    with pytest.raises(ValueError, match="touchdown"):
        validate_document(doc, "strength")
    path.write_text(json.dumps(doc))
    with pytest.raises(ValueError, match="touchdown"):
        export_results(*args)


@pytest.mark.parametrize("change", [
    {"arc_length_m": 10, "utilisation": 150 / 360}, {"dynamic_arc_min_m": 16},
    {"dynamic_arc_max_m": 31}, {"contact_arc_m": 15}, {"stress_range_arc_m": 30},
    {"fibre_deg": 360},
])
def test_dynamic_touchdown_reconciles_bounds(case, settings, bracketed_contact, run, change):
    strength, _ = build_documents(bracketed_contact, case, settings, run)
    strength["touchdown"].update(change)
    with pytest.raises(ValueError, match="touchdown"):
        validate_document(strength, "strength")


@pytest.mark.parametrize("change", [
    {"stress_range_MPa": 40}, {"stress_range_arc_m": 20}, {"fibre_deg": 90},
    {"stress_range_arc_m": 20, "stress_range_MPa": 40},
])
def test_retry_reconciles_governing_range(tmp_path, case, settings, bracketed_contact, change):
    sim, inp = tmp_path / "test.sim", tmp_path / "test.dat"
    sim.touch()
    inp.touch()

    class Adapter:
        def read(self, *args):
            return bracketed_contact

    args = sim, inp, case, settings, tmp_path / "out", Adapter()
    path, _ = export_results(*args)
    assert export_results(*args)[0] == path
    strength = read_document(path)
    strength["touchdown"].update(change)
    path.write_text(json.dumps(strength))
    with pytest.raises(ValueError, match="touchdown"):
        export_results(*args)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.float32("nan"), None, np.timedelta64(15, "s"),
    np.datetime64("2026-01-01"), 15 + 0j, "15m",
])
def test_touchdown_numeric_domains(case, settings, bracketed_contact, run, bad):
    with pytest.raises(ValueError, match="contact nodes"):
        build_documents({**bracketed_contact, "contact_nodes": [0, bad, 15, 25, 30]},
                        case, settings, run)
    strength, _ = build_documents(bracketed_contact, case, settings, run)
    for key in ("stress_range_arc_m", "dynamic_arc_min_m", "dynamic_arc_max_m",
                "arc_length_m", "utilisation", "stress_range_MPa", "fibre_deg"):
        changed = copy.deepcopy(strength)
        changed["touchdown"][key] = bad
        with pytest.raises(ValueError):
            validate_document(changed, "strength")
    settings["analysis_type"] = "static"
    settings.pop("sea_state")
    bracketed_contact.update(touchdown_arc_length=[15], earlier_contacts=[[]])
    strength, _ = build_documents(bracketed_contact, case, settings, run)
    strength["touchdown"]["contact_arc_m"] = bad
    with pytest.raises(ValueError):
        validate_document(strength, "strength")


def test_numpy_stations_and_missing_column(case, settings, bracketed_contact, run):
    bracketed_contact["touchdown_arc_length"] = [np.int32(15)] * 3
    bracketed_contact["contact_nodes"] = np.array([0, 5, 15, 25, 30], dtype=np.int32)
    strength, _ = build_documents(bracketed_contact, case, settings, run)
    assert strength["touchdown"]["dynamic_arc_min_m"] == 15
    with pytest.raises(ValueError, match="contact nodes"):
        build_documents({**bracketed_contact, "contact_nodes": np.ma.masked_all(5)},
                        case, settings, run)
    bracketed_contact["profiles"]["von_mises_stress"].pop("max")
    with pytest.raises(ValueError):
        build_documents(bracketed_contact, case, settings, run)

def test_numeric_case_row_and_profile_types(case, settings, snapshot, run):
    for value in (np.bool_(True), np.complex128(1), np.timedelta64(1, "s"), "1_0", None):
        with pytest.raises(ValueError, match="fatigue_stationary_seconds"):
            _row_float({"fatigue_stationary_seconds": value}, "fatigue_stationary_seconds")
    for column in (np.ma.array([0, 10, 20, 30], mask=True), [0, 10, 20, np.timedelta64(30, "s")],
                   [0, 10, 20, True], [None] * 4, [float("nan")] * 4, [0, 10, 20, 30j]):
        snapshot["arc_length"] = column
        with pytest.raises(ValueError):
            build_documents(snapshot, case, settings, run)


def test_numpy_scalars_survive_export_and_retry(tmp_path, case, settings, snapshot):
    case["fatigue_stationary_seconds"] = np.int32(3600)
    settings.update(smys_MPa=np.int32(450), fibres_deg=[np.int32(0), np.int32(180)])
    snapshot["touchdown_arc_length"] = np.array([20, 20, 20], dtype=np.int32)
    sim, inp = tmp_path / "test.sim", tmp_path / "test.dat"
    sim.touch()
    inp.touch()

    class Adapter:
        def read(self, *args):
            return snapshot

    args = sim, inp, case, settings, tmp_path / "out", Adapter()
    paths = export_results(*args)
    assert export_results(*args) == paths
    assert read_document(paths[0])["touchdown"]["utilisation"] == pytest.approx(180 / 360)


def test_contact_nodes_must_be_ordered(case, settings, bracketed_contact, run):
    bracketed_contact["contact_nodes"] = [0, 15, 5, 25, 30]
    with pytest.raises(ValueError, match="contact nodes"):
        build_documents(bracketed_contact, case, settings, run)
