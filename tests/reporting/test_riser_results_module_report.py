# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7991)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path
from unittest.mock import Mock

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_riser_results_module_report.py"
REPORT = ROOT / "docs/reports/modules/riser_results"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")

# FAT80 single slope: a = 2e6 * 80**3; annual multiplier 8760 h * 3600 / 3600 s * 0.015.
INTERCEPT = 2_000_000 * 80.0**3
MULTIPLIER = 8760 * 3600 / 3600 * 0.015
TOUCHDOWN_DAMAGE = ((1.2 * 30) ** 3 + (1.2 * 50) ** 3) / INTERCEPT * MULTIPLIER
HANG_OFF_DAMAGE = ((1.2 * 15) ** 3 + (1.2 * 25) ** 3) / INTERCEPT * MULTIPLIER


def builder():
    spec = importlib.util.spec_from_file_location("riser_results_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def assert_oracle(data):
    s, st, f = data["dynamic_strength"], data["static_strength"], data["dynamic_fatigue"]
    close(s["utilisation_method"]["allowable_MPa"], 450 * 2 / 3 * 1.2)
    close(st["utilisation_method"]["allowable_MPa"], 450 * 2 / 3 * 1.0)
    for actual, expected in zip(s["von_mises_utilisation"], [120 / 360, 150 / 360, 180 / 360, 0], strict=True):
        close(actual, expected)
    for actual, expected in zip(st["von_mises_utilisation"], [90 / 300, 100 / 300, 120 / 300, 0], strict=True):
        close(actual, expected)
    assert s["max_utilisation"]["arc_length_m"] == 20 and s["max_utilisation"]["location"] == "touchdown"
    for actual, expected in zip(s["effective_tension_kN"], [3000, 2500, 2000, 500], strict=True):
        close(actual, expected)
    close(s["top_angle_deg"]["dynamic_max"], 12)
    close(s["hang_off_tension_kN"]["dynamic_max"], 3000)
    close(s["touchdown"]["stress_range_MPa"], 50)
    assert data["rainflow_touchdown_MPa"] == [[30.0, 1.0], [50.0, 0.5], [50.0, 0.5]]
    assert TOUCHDOWN_DAMAGE == pytest.approx(3.370410e-5, rel=1e-6)
    for hot in f["hot_spots"]:
        expected = TOUCHDOWN_DAMAGE if hot["name"] == "touchdown" else HANG_OFF_DAMAGE
        close(hot["damage_per_year"], expected)
        close(hot["cycles_per_year"], 2 * MULTIPLIER)
    close(f["damage_per_year"], TOUCHDOWN_DAMAGE)
    close(f["life_years"], 1 / TOUCHDOWN_DAMAGE)
    assert all(row["refused"] for row in data["refusals"])


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["dynamic_fatigue"]["damage_per_year"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


@pytest.mark.parametrize("source", [
    "IIW FAT80, 80 MPa at 2 million cycles, m=3",
    "IIW FAT class 80, 80 MPa at 2 million cycles, m=3",
    "https://doi.org/10.1016/j.matdes.2015.04.046",
    "10.1016/j.matdes.2015.04.046 section 3.2.1 / Figure 16, IIW FAT80",
])
@pytest.mark.parametrize("retry", [False, True])
def test_fat80_source_rejects_doubled_life(tmp_path, source, retry):
    from digitalmodel.riser_results import validate_document
    from digitalmodel.riser_results.exporter import export_results

    module = builder()
    sim, inp = tmp_path / "synthetic.sim", tmp_path / "synthetic.dat"
    sim.write_bytes(b"simulation")
    inp.write_bytes(b"input")
    adapter = Mock()
    adapter.read.return_value = module.dynamic_snapshot()
    args = sim, inp, module.CASE, module.DYNAMIC_OPTIONS, tmp_path / "out", adapter
    _, path = export_results(*args)
    doc = json.loads(path.read_text(encoding="utf-8"))
    close(doc["life_years"], 1 / TOUCHDOWN_DAMAGE)
    doc["sn_curve"].update(name="Screening curve", source=source,
                           log_a=math.log10(2 * INTERCEPT))
    for hot in doc["hot_spots"]:
        hot["damage_per_year"] /= 2
    doc["damage_per_year"] /= 2
    doc["life_years"] *= 2
    path.write_text(json.dumps(doc), encoding="utf-8")
    with pytest.raises(ValueError, match="FAT80"):
        if retry:
            export_results(*args)
        else:
            validate_document(doc, "fatigue")
    adapter.read.assert_called_once()

    doc["sn_curve"]["source"] = (
        "Synthetic FAT800, FAT class 800, record 528620, 10.1016/j.matdes.2015.04.0460"
    )
    validate_document(doc, "fatigue")


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


@pytest.mark.parametrize("slope, intercept", [(3, 2 * INTERCEPT), (2, INTERCEPT)])
def test_named_fat80_rejects_recalculated_curve(slope, intercept):
    from digitalmodel.riser_results import validate_document

    fatigue = builder().calculate()["dynamic_fatigue"]
    fatigue["sn_curve"].update(m=slope, log_a=math.log10(intercept))
    for hot in fatigue["hot_spots"]:
        hot["damage_per_year"] = MULTIPLIER * sum(
            row["cycles"] * (row["stress_range_MPa"] * hot["scf"]) ** slope / intercept
            for row in hot["range_histogram"]
        )
    fatigue["damage_per_year"] = max(h["damage_per_year"] for h in fatigue["hot_spots"])
    fatigue["life_years"] = 1 / fatigue["damage_per_year"]
    with pytest.raises(ValueError, match="FAT80"):
        validate_document(fatigue, "fatigue")


FAT80_NAME = "FAT80 single-slope screening benchmark"
PAPER_URL = "https://strathprints.strath.ac.uk/52862/"
RECORD_URI = "https://strathprints.strath.ac.uk/id/eprint/52862"
PAPER_DOI = "10.1016/j.matdes.2015.04.046"
OTHER_SOURCE = "Alternate benchmark citation"
UNDERSCORED_NAME = "FAT80_single-slope_screening_benchmark"
COMPACT_CITATION = PAPER_URL + " section 3.2.1/Figure 16"


@pytest.mark.parametrize("name, source", [
    pytest.param(FAT80_NAME + " ", OTHER_SOURCE, id="space"),
    pytest.param(FAT80_NAME + "\t", OTHER_SOURCE, id="tab"),
    pytest.param(FAT80_NAME + "\u00a0", OTHER_SOURCE, id="nonbreaking-space"),
    pytest.param(FAT80_NAME.replace("-", " "), OTHER_SOURCE, id="space-for-hyphen"),
    pytest.param(FAT80_NAME.replace("-", "\u2011"), OTHER_SOURCE, id="nonbreaking-hyphen"),
    pytest.param(FAT80_NAME + "\u200b", OTHER_SOURCE, id="zero-width-space"),
    pytest.param("FAT80", OTHER_SOURCE, id="short"),
    pytest.param("FAT 80", OTHER_SOURCE, id="short-spaced"),
    pytest.param(FAT80_NAME.upper(), OTHER_SOURCE, id="uppercase"),
    pytest.param(FAT80_NAME.replace(" screening", "  screening"), OTHER_SOURCE, id="double-space"),
    pytest.param("\t\u00a0".join(FAT80_NAME.lower().split()), OTHER_SOURCE, id="mixed"),
    # Exercise each identifier alone as well as the two reported combinations.
    pytest.param("IIW_FAT80", OTHER_SOURCE, id="leading-underscore"),
    pytest.param(UNDERSCORED_NAME, OTHER_SOURCE, id="trailing-underscore"),
    pytest.param("IIWFAT80", OTHER_SOURCE, id="prefix"),
    pytest.param("FAT80MPa", OTHER_SOURCE, id="units"),
    pytest.param("FAT 80MPa", OTHER_SOURCE, id="spaced-units"),
    pytest.param("FAT80m3", OTHER_SOURCE, id="slope-suffix"),
    pytest.param("Screening curve", PAPER_URL, id="url-only"),
    pytest.param("Screening curve", RECORD_URI, id="record-uri"),
    pytest.param("Screening curve", PAPER_DOI, id="doi-only"),
    pytest.param("Screening curve", "Toumpis et al. 2015, https://doi.org/" + PAPER_DOI
                 + " section 3.2.1 / Figure 16, IIW FAT80", id="doi-citation"),
    pytest.param("Screening curve", "IIW FAT80, 80 MPa at 2 million cycles, m=3", id="source-class"),
    pytest.param("Screening curve", "IIW_fat_80MPa", id="source-separators"),
    pytest.param("Screening curve", RECORD_URI + " section 3.2.1 / Figure 16, IIW FAT80",
                 id="record-citation"),
    pytest.param("Screening curve", COMPACT_CITATION, id="compact-citation"),
    pytest.param("Screening curve", PAPER_URL.rstrip("/").upper() + "#fig16", id="url-fragment"),
    pytest.param("Screening curve", PAPER_URL + ", section 3.2.1 / Figure 16", id="comma-citation"),
    pytest.param("Screening curve", PAPER_URL.replace("https:", "http:"), id="http-citation"),
    pytest.param("Screening curve", "Toumpis et al. 2015, " + PAPER_URL, id="author-first"),
    pytest.param("Screening curve", PAPER_URL.removeprefix("https://"), id="bare-address"),
    pytest.param("IIW_FAT80", PAPER_URL, id="iiw-and-url"),
    pytest.param(UNDERSCORED_NAME, COMPACT_CITATION, id="underscores-and-citation"),
])
def test_fat80_rejects_doubled_life_after_json_round_trip(tmp_path, name, source):
    from digitalmodel.riser_results import read_document, validate_document

    fatigue = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["dynamic_fatigue"]
    fatigue["sn_curve"].update(name=name, source=source, log_a=math.log10(2 * INTERCEPT))
    for hot in fatigue["hot_spots"]:
        hot["damage_per_year"] /= 2
    fatigue["damage_per_year"] /= 2
    fatigue["life_years"] *= 2
    path = tmp_path / "fatigue.json"
    path.write_text(json.dumps(fatigue), encoding="utf-8")
    with pytest.raises(ValueError, match="FAT80"):
        validate_document(read_document(path), "fatigue")


def test_fat80_accepts_matching_numpy_integers_without_renaming():
    from digitalmodel.riser_results import validate_document

    fatigue = builder().calculate()["dynamic_fatigue"]
    curve = fatigue["sn_curve"]
    name = f" {curve['name'].upper()} "
    curve.update(name=name, m=np.int32(3))
    fatigue["duration_s"] = np.int32(fatigue["duration_s"])
    fatigue["hot_spots"][0]["range_histogram"][0]["cycles"] = np.int32(1)
    validate_document(fatigue, "fatigue")
    assert curve["name"] == name


def test_fatigue_coverage_is_one_evaluated_sea():
    fatigue = builder().calculate()["dynamic_fatigue"]
    assert fatigue["sea_state"]["id"] == "S1"
    assert "one sea state" in fatigue["limitations"]


def test_touchdown_scope_matches_station_check():
    from digitalmodel.riser_results import validate_document

    module = builder()
    data = module.calculate()
    page = module.render(data)
    doc = data["dynamic_strength"]
    td = doc["touchdown"]
    assert td["dynamic_arc_min_m"] == td["dynamic_arc_max_m"] == 20
    for arc, utilisation in [(10, 150 / 360), (30, 0)]:
        td.update(arc_length_m=arc, utilisation=utilisation)
        with pytest.raises(ValueError, match="touchdown"):
            validate_document(doc, "strength")
    td.update(arc_length_m=10, dynamic_arc_min_m=10, utilisation=150 / 360)
    with pytest.raises(ValueError, match="governing station"):
        validate_document(doc, "strength")
    td.update(arc_length_m=20, utilisation=150 / 360)
    with pytest.raises(ValueError, match="touchdown"):
        validate_document(doc, "strength")
    assert "any structural or arithmetic inconsistency" not in page
    assert "checks the recorded touchdown bounds" in page
    assert "stress_range_arc_m" in page
