# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7120).

Revision A covers screen.py; revision B adds pitting.py; revision C adds the
unstiffened plate path of buckling.py; revision D adds the tm_csv.py reader;
revision E adds the worked global check of screen.global_screen; revision F
adds workflow.py; revision G adds the stiffened-panel path of buckling.py;
revision I fixes finding F8 in workflow.py.
"""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

from digitalmodel.hull_wastage_screen.screen import assess

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_hull_wastage_screen_module_report.py"
REPORT = ROOT / "docs/reports/modules/hull_wastage_screen"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("hull_wastage_screen_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def status(lower, renewal, boundary):
    """Hand rule of the report section 4 (equality passes)."""
    return "RENEW" if lower < renewal else "MONITOR" if lower < boundary else "ACCEPT"


def assert_oracle(data):
    w = data["worked"]
    csr, z7 = w["csr_element"], w["z7_element"]
    # CSR: renewal 12 - 3 - 1 = 8 mm, boundary 8.5 mm, lower bound 9.0 - 0.2 = 8.8 mm.
    close(csr["renewal_mm"], 8.0)
    close(csr["monitor_boundary_mm"], 8.5)
    close(csr["lower_bound_mm"], 8.8)
    close(csr["allowable_margin_mm"], 4.0)
    close(csr["renewal_margin_mm"], 0.8)
    assert csr["status"] == "ACCEPT"
    # UR Z7: boundary 10 - 0.75 x 3 = 7.75 mm, lower bound 7.6 - 0.1 = 7.5 mm.
    close(z7["renewal_mm"], 7.0)
    close(z7["monitor_boundary_mm"], 7.75)
    close(z7["lower_bound_mm"], 7.5)
    close(z7["renewal_margin_mm"], 0.5)
    assert z7["status"] == "MONITOR"
    # Missing global, buckling and pitting checks block an overall pass.
    assert w["missing_checks"] == {"global": "NOT_EVALUATED", "buckling": "NOT_EVALUATED",
                                   "pitting": "NOT_EVALUATED"}
    assert w["csr_decision"]["status"] == w["z7_decision"]["status"] == "NOT_EVALUATED"
    assert w["csr_decision"]["decision"]["verdict"] == "ESCALATE"
    for point in data["sweep"]:
        m = point["measured_mm"]
        assert point["csr_status"] == status(m - 0.2, 8.0, 8.5), m
        assert point["z7_status"] == status(m - 0.1, 7.0, 7.75), m


def assert_pitting_oracle(data):
    """Revision B: pitting.py worked by hand on a 4 x 5 grid of 20 equal cells.

    Representative 10.000 mm and pit threshold 0.9 give a 9.000 mm cutoff;
    a cell is a pit below the cutoff, and 4-connected pit cells are one pit.
    CSR renewal 8.000 mm, boundary 8.500 mm, uncertainty 0.200 mm.
    """
    p = data["pitting"]
    expected = {
        # case: (pit count, pitted cells, intensity %, class, minimum mm, lower bound mm, status)
        "scattered": (1, 1, 5.0, "SCATTERED", 8.9, 8.7, "ACCEPT"),
        "adjacent_at_limit": (1, 2, 10.0, "AT_OR_ABOVE_LIMIT", 8.9, 8.7, "NOT_EVALUATED"),
        "diagonal_at_limit": (2, 2, 10.0, "AT_OR_ABOVE_LIMIT", 8.9, 8.7, "NOT_EVALUATED"),
        "deep_pit": (1, 1, 5.0, "SCATTERED", 7.9, 7.7, "RENEW"),
    }
    assert set(p["cases"]) == set(expected)
    for name, (count, cells, percent, label, minimum, lower, state) in expected.items():
        f = p["cases"][name]
        assert (f["pit_count"], f["pitted_cells"], f["total_cells"]) == (count, cells, 20), name
        close(f["threshold_mm"], 9.0)
        close(f["intensity_percent"], percent)
        close(f["minimum_mm"], minimum)
        close(f["lower_bound_mm"], lower)
        assert (f["intensity_class"], f["status"]) == (label, state), name
    # A grid missing for a measured element blocks a pitting pass.
    assert p["missing_grid"] == {"status": "NOT_EVALUATED", "missing_grids": ["q"]}
    # A 14.000 mm reading on a 12.000 mm plate: buckling refuses it, the
    # local and pitting screens accept it (report finding F1).
    assert p["over_nominal"] == {"local": "ACCEPT", "buckling": "NOT_EVALUATED",
                                 "pitting": "ACCEPT"}


# Revision C hand constants: E 206000 MPa, nu 0.3, b 800 mm, a 2400 mm (a/b 3, k 4).
PLATE_D = math.pi ** 2 * 206000.0 / (12.0 * (1.0 - 0.3 ** 2))  # 186184.845 MPa
SIGMA_E_NOMINAL = 4.0 * PLATE_D * (12.0 / 800.0) ** 2  # 167.566 MPa at 12.000 mm
SIGMA_E_CURRENT = 4.0 * PLATE_D * (8.8 / 800.0) ** 2  # 90.113 MPa at 8.800 mm


def assert_buckling_oracle(data):
    """Revision C: plate_screen and buckling_screen worked by hand.

    CSR plate as revision A (as-built 12.000 mm, lower bound 8.800 mm),
    simply supported, uniform longitudinal compression, gamma_m 1.15.
    """
    b = data["buckling"]
    # Nominal elastic stress 167.566 MPa: at most 0.5 x 355 = 177.5 MPa, so the
    # elastic branch applies; above 0.5 x 235 = 117.5 MPa, so fy 235 is refused.
    assert 0.5 * 235.0 < SIGMA_E_NOMINAL <= 0.5 * 355.0
    accept, renew = b["accept"], b["renew"]
    assert accept["status"] == "ACCEPT" and renew["status"] == "RENEW"
    close(accept["utilization"], 50.0 * 1.15 / SIGMA_E_CURRENT)  # 0.638
    close(renew["utilization"], 90.0 * 1.15 / SIGMA_E_CURRENT)  # 1.149
    for case in (accept, renew):
        close(case["remaining_thickness_mm"], 8.8)
        close(case["capacity_retained_fraction"], (8.8 / 12.0) ** 2)  # 0.538
    close(b["limit_stress_mpa"], SIGMA_E_CURRENT / 1.15)  # 78.359 MPa at u = 1
    # fy 235 MPa: 167.566 > 117.5 MPa, so the inelastic branch is refused.
    assert b["inelastic_nominal"]["status"] == "NOT_EVALUATED"
    assert b["transverse"]["status"] == "NOT_EVALUATED"
    assert b["shear"]["status"] == "NOT_EVALUATED"
    assert b["combined"]["status"] == "RENEW"
    assert [c["status"] for c in b["combined"]["cases"]] == ["ACCEPT", "RENEW"]
    assert all(c["code_qualified"] is False for c in b["combined"]["cases"])
    assert b["overall_with_accept"] == "NOT_EVALUATED"  # global and pitting still missing


def test_committed_buckling_matches_hand_calculation():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_buckling_oracle(data)


def test_api_replay_buckling_matches_hand_calculation():
    assert_buckling_oracle(builder().calculate())


def test_wrong_buckling_value_fails_oracle():
    data = builder().calculate()
    data["buckling"]["accept"]["utilization"] *= 1.001
    with pytest.raises(AssertionError):
        assert_buckling_oracle(data)


def test_committed_results_match_hand_calculation():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_oracle(data)
    assert_pitting_oracle(data)


def test_api_replay_matches_hand_calculation():
    data = builder().calculate()
    assert_oracle(data)
    assert_pitting_oracle(data)


def test_wrong_pitting_value_fails_oracle():
    data = builder().calculate()
    data["pitting"]["cases"]["scattered"]["intensity_percent"] += 0.001
    with pytest.raises(AssertionError):
        assert_pitting_oracle(data)


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["csr_element"]["renewal_mm"] += 0.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_sweep_crosses_every_status():
    sweep = builder().calculate()["sweep"]
    for key in ("csr_status", "z7_status"):
        assert {p[key] for p in sweep} == {"RENEW", "MONITOR", "ACCEPT"}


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


def test_report_does_not_claim_pitting_refuses_above_nominal():
    """Revision A said pitting returned NOT_EVALUATED above nominal; it returns ACCEPT."""
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "the buckling and pitting checks return NOT_EVALUATED" not in text


def assert_csv_oracle(data):
    c = data["csv"]
    raw = c["text"].encode("utf-8")
    # One row, one element: the CSR plate of revision A, millimetres unconverted.
    assert c["elements"] == [{"id": "plate", "as_built_mm": 12.0, "measured_mm": 9.0,
                              "uncertainty_mm": 0.2, "corrosion_mm": 3.0, "voluntary_mm": 1.0}]
    assert c["provenance"] == {"schema": "hull-wastage-elements/v1", "units": "mm",
                               "sha256": hashlib.sha256(raw).hexdigest(), "record_count": 1}
    # The imported element screens as the inline one: lower bound 8.8 mm, ACCEPT.
    assert c["imported_element"] == data["worked"]["csr_element"]
    assert c["imported_element"]["status"] == "ACCEPT"
    refused = c["refusals"]
    assert refused["whitespace_id"].startswith("CSV row 3 field id")
    assert refused["comma_decimal"].startswith("CSV row 2 field measured_mm")
    assert refused["inch_header"].startswith("CSV row 1 field header")
    assert refused["duplicate_id"].startswith("CSV row 3 field id")


def test_committed_csv_matches_hand_oracle():
    assert_csv_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_csv_matches_hand_oracle():
    assert_csv_oracle(builder().calculate())


def test_wrong_csv_value_fails_oracle():
    data = builder().calculate()
    data["csv"]["elements"][0]["measured_mm"] = 9.1
    with pytest.raises(AssertionError):
        assert_csv_oracle(data)


def test_report_lists_f6_as_fixed_with_the_csv_refusals():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F6, fixed (revision D).</b>" in page
    assert "Table 7. CSV refusals, each naming its row and field." in page
    assert "CSV row 3 field id: nonempty unique identifier without surrounding whitespace" in page


def section_by_hand(t):
    """Revision E section, plate thickness t [m] on every member (CSR Ch13 Sec2 [2.2.2]).

    Bottom strake 2.0 m wide at z = 0, deck strake 1.0 m wide at z = 2.0 m and a
    1.0 m vertical web centred at z = 1.0 m; depth D = 2.0 m.
    """
    area = 2 * t + t + t
    na = (2 * t * 0.0 + t * 2.0 + t * 1.0) / area
    inertia = (2 * t * na**2 + t * (2.0 - na) ** 2 + t * (1.0 - na) ** 2
               + 2.0 * t**3 / 12 + 1.0 * t**3 / 12 + t * 1.0**3 / 12)
    return {"area_m2": area, "neutral_axis_m": na, "inertia_m4": inertia,
            "sm_deck_m3": inertia / (2.0 - na), "sm_keel_m3": inertia / na}


def assert_global_oracle(data):
    g = data["global"]
    # Gross offered 12 - 1 = 11 mm on every member; NA = (0.011 x 2 + 0.011 x 1) / 0.044 = 0.75 m.
    gross = section_by_hand(0.011)
    close(gross["area_m2"], 0.044)
    close(gross["neutral_axis_m"], 0.75)
    for case, lower_mm in (("renew", 8.8), ("accept", 10.3)):
        r = g[case]
        assert set(r["gross"]) == set(gross)
        for key, value in gross.items():
            close(r["gross"][key], value)
        measured = section_by_hand(lower_mm / 1000)
        for key, value in measured.items():
            close(r["measured"][key], value)
        for key in ("sm_deck_m3", "sm_keel_m3"):
            close(r["modulus_ratios"][key], measured[key] / gross[key])
        # Neutral-axis zone: the 1.0 m web at its lower bound, against 11 - 0.5 x 3 = 9.5 mm.
        close(r["na_area_m2"], lower_mm / 1000)
        close(r["na_required_m2"], 0.0095)
    renew, accept = g["renew"], g["accept"]
    # 8.8 mm: both moduli at 0.800 of gross, below 0.9; web area 0.0088 < 0.0095 m2.
    assert renew["status"] == "RENEW"
    assert renew["failed_checks"] == ["deck_modulus", "bottom_modulus", "neutral_axis_area"]
    assert round(renew["modulus_ratios"]["sm_deck_m3"], 3) == 0.800
    assert g["renew_local_status"] == "ACCEPT"
    # 10.3 mm: ratio 0.936 >= 0.9 and web area 0.0103 >= 0.0095 m2.
    assert accept["status"] == "ACCEPT" and accept["failed_checks"] == []
    assert round(accept["modulus_ratios"]["sm_keel_m3"], 3) == 0.936
    assert accept["age_applicability"]["status"] == "AGE_THRESHOLD_MET"
    assert accept["age_applicability"]["applicable"] is True
    assert g["percentage_family"]["status"] == "NOT_EVALUATED"
    assert g["incomplete_section"]["status"] == "NOT_EVALUATED"
    # F7: one web from keel to deck (top at D >= 0.9D) cannot sit in the neutral-axis zone.
    assert g["full_depth_web_refusal"] == "deck zone must match geometry above or crossing the 0.9D line"
    # F9 (revision H): every member read at 0.200 mm, lower bound 0.200 - 0.200 = 0 mm.
    assert g["consumed_section"] == {"status": "RENEW",
                                     "reason": "Section contains a fully consumed member",
                                     "consumed_members": ["bottom", "deck", "web"]}


def test_committed_global_matches_hand_calculation():
    assert_global_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_global_matches_hand_calculation():
    assert_global_oracle(builder().calculate())


def test_wrong_global_value_fails_oracle():
    data = builder().calculate()
    data["global"]["renew"]["measured"]["inertia_m4"] *= 1.001
    with pytest.raises(AssertionError):
        assert_global_oracle(data)


WORKFLOW_SECTIONS = [
    "Summary", "Representative thickness measurements", "Hull girder", "Buckling",
    "Pitting intensity", "Method and basis", "CSR input deviations", "Way forward",
    "Limitations", "Sources and selected basis", "Revision history",
]


def assert_workflow_oracle(data):
    """Revision F: workflow.router on the revision A CSR plate, written to a fresh folder."""
    w = data["workflow"]
    assert w["files"] == ["hull-wastage.html", "hull-wastage.json"]
    # The JSON record is the assess() result itself, unchanged by the router.
    assert w["saved_equals_assess"] is True
    # Lower bound 9.000 - 0.200 = 8.800 mm >= 8.500 mm: ACCEPT; global, buckling
    # and pitting are not supplied, so the overall status is NOT_EVALUATED.
    assert w["element_status"] == "ACCEPT"
    close(w["lower_bound_mm"], 8.8)
    assert w["status"] == "NOT_EVALUATED"
    assert w["html_sections"] == WORKFLOW_SECTIONS
    assert w["html_has_verdict"] is True
    # An element ID with markup is written escaped, never as a tag.
    assert w["escaped_id"] == {"escaped": True, "raw": False}
    # F8: without an issue mapping the HTML revision row carries the run date.
    assert w["revision_row_dated"] is True and w["revision_rows"] == 1
    # Revision I: a configured issue sets the row, and repeated runs are byte-identical.
    assert w["configured_issue"] == {"revision": "G", "date": "2026-12-25",
                                     "note": "Re-issue with a configured revision."}
    assert w["configured_row"] is True and w["configured_runs_identical"] is True
    assert w["bad_date_refusal"] == "issue date must be an ISO date string, YYYY-MM-DD"
    assert w["bad_date_wrote_files"] is False
    assert w["reissue_refusal"] == "Use a fresh output directory to retain previous analysis revisions"
    assert w["both_inputs_refusal"] == "Supply either elements or elements_csv, never both"
    assert w["reissue_left_files_unchanged"] is True


def test_committed_workflow_matches_hand_oracle():
    assert_workflow_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_workflow_matches_hand_oracle():
    assert_workflow_oracle(builder().calculate())


def test_wrong_workflow_value_fails_oracle():
    data = builder().calculate()
    data["workflow"]["html_sections"] = data["workflow"]["html_sections"][1:]
    with pytest.raises(AssertionError):
        assert_workflow_oracle(data)


def test_report_records_revision_f_and_finding_f8():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Revision F" in page and "<b>F8, fixed (revision I).</b>" in page
    assert "<code>workflow.py</code>" in page


# Revision G hand constants: the revision C plate field with one flat-bar
# stiffener, web 150 mm high, the web a second CSR element (lower bound 8.800 mm).
# fy 355 MPa, E 206000 MPa, nu 0.3, s 800 mm, l = l_T 2400 mm, gamma_m 1.15.
FY, E, NU, S, L, H, GAMMA = 355.0, 206000.0, 0.3, 800.0, 2400.0, 150.0, 1.15
G_SHEAR = E / (2.0 * (1.0 + NU))  # 79230.769 MPa


def reduced(fr, lam, mu):
    """DNV-RP-C201 (2010) Eq. 7.23 and Eq. 7.30 form: fk/fr for lambda > 0.2 (0.6 for fT)."""
    a = 1.0 + mu + lam ** 2
    return fr * (a - math.sqrt(a ** 2 - 4.0 * lam ** 2)) / (2.0 * lam ** 2)


def flat_bar_trip(t_w, beta):
    """Flat-bar fT, Eq. 7.34 with l_T = l, then the Sec. 7.5.2 reduction."""
    f_et = (beta + 2.0 * (H / L) ** 2) * G_SHEAR * (t_w / H) ** 2
    lam_t = math.sqrt(FY / f_et)
    if lam_t <= 0.6:
        return FY, lam_t
    return reduced(FY, lam_t, 0.35 * (lam_t - 0.6)), lam_t


def stiffened_hand(t, t_w, sigma):
    """Column (Sec. 7.7.1, no pressure, no shear) and tripping utilisations by hand."""
    # Plate field between stiffeners: k = 4 elastic stress (revision C).
    sigma_e = 4.0 * math.pi ** 2 * E / (12.0 * (1.0 - NU ** 2)) * (t / S) ** 2
    plate_u = sigma * GAMMA / sigma_e
    # Eq. 7.13 to 7.15: effective width with Cys = 1.
    lam_p = 0.525 * (S / t) * math.sqrt(FY / E)
    s_e = S * ((lam_p - 0.22) / lam_p ** 2 if lam_p > 0.673 else 1.0)
    a_w = H * t_w
    a_e = s_e * t + a_w
    y_web = t / 2.0 + H / 2.0  # from plate mid-thickness
    z_p = a_w * y_web / a_e
    i_e = s_e * t ** 3 / 12.0 + s_e * t * z_p ** 2 + t_w * H ** 3 / 12.0 + a_w * (y_web - z_p) ** 2
    r_e = math.sqrt(i_e / a_e)
    z_t = t / 2.0 + H - z_p
    f_e = math.pi ** 2 * E * (r_e / L) ** 2  # Eq. 7.24 with lk = l
    fr_s, _ = flat_bar_trip(t_w, 1.0)  # Sec. 7.5.2, beta = 1.0

    def fk(fr, z):
        lam = math.sqrt(fr / f_e)
        return fr if lam <= 0.2 else reduced(fr, lam, (0.34 + 0.08 * z / r_e) * (lam - 0.2))

    n_sd = sigma * (a_w + S * t)  # Eq. 7.1 on the full plate width
    n_ks = a_e * fk(fr_s, z_t) / GAMMA
    n_kp = a_e * fk(FY, z_p) / GAMMA
    assert n_sd < math.pi ** 2 * E * a_e / (L / r_e) ** 2  # below NE (Eq. 7.72)
    column_u = max(n_sd / n_ks, n_sd / n_kp)  # Eq. 7.50 to 7.53 with M = 0, u = 0
    # Tripping mode: beta from Eq. 7.35 under sigma_x alone.
    f_epx = 3.62 * E * (t / S) ** 2
    lam_e = FY / f_epx
    x3 = sigma / (FY / math.sqrt(1.0 + lam_e ** 2))
    c = (H / S) * (t / t_w) ** 3 * math.sqrt(max(0.0, 1.0 - x3))
    f_t, lam_t = flat_bar_trip(t_w, (3.0 * c + 0.2) / (c + 0.2))
    trip_u = sigma / (f_t / GAMMA)
    return {"plate": plate_u, "column": column_u, "torsional": trip_u, "lambda_T": lam_t,
            "governing": max(plate_u, column_u, trip_u), "section_area": S * t + a_w}


def assert_stiffened_oracle(data):
    """Revision G: the stiffened-panel path of plate_screen worked by hand."""
    k = data["stiffened"]
    accept, renew = k["accept"], k["renew"]
    nominal = stiffened_hand(12.0, 12.0, 50.0)
    for case, sigma, verdict in ((accept, 50.0, "ACCEPT"), (renew, 90.0, "RENEW")):
        hand = stiffened_hand(8.8, 8.8, sigma)
        assert case["status"] == verdict
        assert case["governing_mode"] == "column"
        close(case["plate_utilization"], hand["plate"])
        close(case["column_utilization"], hand["column"])
        close(case["torsional_utilization"], hand["torsional"])
        close(case["utilization"], hand["governing"])
        close(case["section_area_mm2"], hand["section_area"])  # 800 x 8.8 + 150 x 8.8
        close(case["remaining_thickness_mm"], 8.8)
        close(case["web_thickness_mm"], 8.8)
        assert case["flange_element_id"] is None and case["flange_thickness_mm"] == 0.0
    # Retained capacity at the accepted stress: nominal governing over current governing.
    close(accept["capacity_retained_fraction"],
          stiffened_hand(12.0, 12.0, 50.0)["governing"] / stiffened_hand(8.8, 8.8, 50.0)["governing"])
    assert nominal["governing"] < stiffened_hand(8.8, 8.8, 50.0)["governing"]
    assert 0.5 < accept["column_utilization"] < 1.0 < renew["column_utilization"]
    assert k["consumed_web"] == {"status": "RENEW", "reason": "Panel contains a fully consumed member"}
    assert k["short_span"]["status"] == "NOT_EVALUATED"
    assert "at least the stiffener spacing" in k["short_span"]["reason"]
    assert k["flatbar_flange_refusal"] == "flatbar cannot have a flange"


def test_committed_stiffened_matches_hand_calculation():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_stiffened_oracle(data)


def test_api_replay_stiffened_matches_hand_calculation():
    assert_stiffened_oracle(builder().calculate())


def test_wrong_stiffened_value_fails_oracle():
    data = builder().calculate()
    data["stiffened"]["accept"]["torsional_utilization"] *= 1.001
    with pytest.raises(AssertionError):
        assert_stiffened_oracle(data)


def test_report_records_revision_g_stiffened_panel():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Revision G" in page and "stiffened-panel path" in page
    assert "Table 12." in page


def test_report_records_revision_h_and_finding_f9():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<b>F9, fixed (revision H).</b>" in page
    assert "the check is RENEW (Section contains a fully consumed member: bottom, deck, web)" in page


def test_workflow_retention_is_sequential_only():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "never overwritten" not in text
    assert "sequential calls" in text
    assert "Concurrent writers require separate output folders" in text
    assert "exclusive file creation" in text


def test_column_reaches_unity_before_tripping():
    check = assess(builder().stiffened_case(74.76140619307833))["checks"]["buckling"]
    assert check["column_utilization"] == pytest.approx(1.0)
    assert check["torsional_utilization"] == pytest.approx(0.318800, abs=1e-6)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "reduces the stiffener-side column strength" in page
    assert "trips first" not in page


@pytest.mark.parametrize("member", [0, 1])
def test_above_nominal_refusal_uses_lower_bound(member):
    case = builder().stiffened_case(50)
    for reading, status in [(12.1, "ACCEPT"), (12.2, "ACCEPT"), (12.201, "NOT_EVALUATED")]:
        case["elements"][member]["measured_mm"] = reading
        assert assess(case)["checks"]["buckling"]["status"] == status
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "a member whose lower bound exceeds nominal" in page


def test_stiffened_panel_source_qualification():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "October 2010 clause and equation numbers are assumed" in page
    assert "Eq. 7.34 against the October 2002 edition amended in October 2008" in page


def test_thin_web_at_euler_limit_requires_renewal():
    # 50 (800 × 8.8 + 150 × 0.8) = 358000 N exceeds pi² EI/L² = 343875 N.
    result = assess(builder().stiffened_case(50, web_measured=1.0))
    check = result["checks"]["buckling"]
    assert check["status"] == result["status"] == "RENEW"
    assert check["governing_mode"] == "column" and "Euler" in check["reason"]
    json.dumps(result, allow_nan=False)
