# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent casing design-check hand arithmetic and separate delivery-integrity checks."""

import copy
import hashlib
import importlib.util
import json
import math
from html.parser import HTMLParser
from pathlib import Path
import re
import subprocess
import sys

import pytest

from digitalmodel.well.tubulars import (
    IsotropicVmeEnvelope,
    ProductionCasingWell,
    casing,
    check_production_casing,
)

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_well_tubulars_module_report.py"
REPORT = ROOT / "docs/reports/modules/well_tubulars"
ARTIFACTS = {"index.html", "results.json", "changes.json", "manifest.json", "README.md"}
REVISION = "141aa9fad546739326081a121d16454ac96e5be7"

# Synthetic inputs [H], repeated here rather than read from the builder.
OD, WEIGHT, YP = 5.5, 23.0, 110_000.0
WALL = 0.415  # catalog wall as implemented [S]
TD, MUD, TOC, SHOE, PORE, MIX = 10_000.0, 10.0, 4_000.0, 8_000.0, 9.0, 8.4
P_RES, PACKER, GAS, P_FRAC, FRAC = 6_000.0, 8.6, 0.1, 8_000.0, 8.6
# Constants as implemented in the reviewed source [S]; not standards values.
G_PPG, STEEL_PPG, WALL_FACTOR, K_EL = 0.052, 65.4, 0.875, 46.95e6
DF_BURST, DF_COLLAPSE, DF_TENSION, DF_TRIAXIAL = 1.25, 1.1, 1.4, 1.25


def builder():
    spec = importlib.util.spec_from_file_location("well_tubulars_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    """Roundoff-only tolerance."""
    assert actual == pytest.approx(expected, rel=rel, abs=0)


def external(z):
    """Mud to TOC, mix water to shoe, pore below, as hand arithmetic."""
    p_toc = G_PPG * MUD * TOC
    p_shoe = p_toc + G_PPG * MIX * (SHOE - TOC)
    if z <= TOC:
        return G_PPG * MUD * z
    if z <= SHOE:
        return p_toc + G_PPG * MIX * (z - TOC)
    return p_shoe + G_PPG * PORE * (z - SHOE)


def hand():
    """Independent arithmetic of the implemented forms."""
    d_in = OD - 2 * WALL
    dt = OD / WALL
    area = math.pi / 4 * (OD ** 2 - d_in ** 2)
    burst = WALL_FACTOR * 2 * YP * WALL / OD
    a = 2.8762 + 0.10679e-5 * YP + 0.21301e-10 * YP ** 2 - 0.53132e-16 * YP ** 3
    b = 0.026233 + 0.50609e-6 * YP
    c = -465.93 + 0.030867 * YP - 0.10483e-7 * YP ** 2 + 0.36989e-13 * YP ** 3
    r = b / a
    f = K_EL * (3 * r / (2 + r)) ** 3 / (YP * (3 * r / (2 + r) - r) * (1 - 3 * r / (2 + r)) ** 2)
    g = f * r
    bc = b + c / YP
    dt_yp = (math.sqrt((a - 2) ** 2 + 8 * bc) + (a - 2)) / (2 * bc)
    dt_pt = YP * (a - f) / (c + YP * (b - g))
    assert dt_yp < dt <= dt_pt  # plastic regime for this product
    collapse = YP * (a / dt - b) - c
    burst_rated = 14_520.0  # 14,525 is an exact tie; Python round goes to even
    collapse_rated = round(collapse / 10) * 10
    body = YP * area
    body_rated = round(body / 1000) * 1000
    sitp = P_RES - GAS * TD
    leak_net0 = sitp - external(0.0)
    frac_net0 = P_FRAC - external(0.0)
    bf = 1 - MUD / STEEL_PPG
    t0 = WEIGHT * TD * bf
    d_mean = (OD + d_in) / 2
    hoop = lambda dp: dp * d_mean / (2 * WALL)  # noqa: E731
    sa0 = t0 / area
    st0 = hoop(leak_net0)
    vme_leak = math.sqrt(sa0 ** 2 + st0 ** 2 - sa0 * st0)
    frac_net_td = P_FRAC + G_PPG * FRAC * TD - external(TD)
    vme_frac = abs(hoop(frac_net_td))
    return {
        "d_in": d_in, "dt": dt, "area": area, "burst": burst, "burst_rated": burst_rated,
        "abc": (a, b, c, f, g), "collapse": collapse, "collapse_rated": collapse_rated,
        "body": body, "body_rated": body_rated, "bf": bf, "sitp": sitp, "t0": t0,
        "burst_df": burst_rated / frac_net0, "frac_net0": frac_net0,
        "collapse_load": G_PPG * MUD * TD, "collapse_df": collapse_rated / (G_PPG * MUD * TD),
        "tension_df": body_rated / t0, "vme_leak": vme_leak, "triaxial_df": YP / vme_leak,
        "vme_frac": vme_frac, "frac_triaxial_df": YP / vme_frac,
        # Piecewise-linear in depth, so the minimum lies at an anchor.
        "max_frac": min(burst_rated / DF_BURST - G_PPG * FRAC * z + external(z) for z in (0.0, TOC, SHOE, TD)),
    }


def assert_hand_balance(data):
    """Independent oracle; the report payload never supplies expected values."""
    h = hand()
    i = data["inputs"]
    assert (i["grade"], i["od_in"], i["weight_ppf"]) == ("P110", OD, WEIGHT)
    assert (i["td_ft"], i["mud_ppg"], i["toc_ft"], i["outer_shoe_ft"]) == (TD, MUD, TOC, SHOE)
    assert (i["pore_ppg"], i["mix_water_ppg"], i["packer_fluid_ppg"]) == (PORE, MIX, PACKER)
    assert (i["reservoir_pressure_psi"], i["gas_gradient_psi_ft"]) == (P_RES, GAS)
    assert (i["frac_surface_pressure_psi"], i["frac_fluid_ppg"]) == (P_FRAC, FRAC)
    p = data["product"]
    assert p["wall_in"] == WALL and p["min_yield_psi"] == YP
    close(p["id_in"], h["d_in"])
    close(p["d_over_t"], h["dt"])
    close(p["metal_area_in2"], h["area"])
    close(p["burst_psi"], h["burst"])
    assert p["burst_rated_psi"] == h["burst_rated"]
    for key, expected in zip("ABCFG", h["abc"]):
        close(p["collapse_constants"][key], expected)
    close(p["collapse_psi"], h["collapse"])
    assert p["collapse_regime"] == "plastic"
    close(p["body_yield_lbf"], h["body"])
    close(p["buoyancy_factor"], h["bf"])
    close(p["drift_in"], h["d_in"] - 0.125)
    for row in data["profiles"]:
        z = row["depth_ft"]
        close(row["external_psi"], external(z))
        close(row["leak_internal_psi"], h["sitp"] + G_PPG * PACKER * z)
        close(row["frac_internal_psi"], P_FRAC + G_PPG * FRAC * z)
        close(row["evacuation_external_psi"], G_PPG * MUD * z)
    assert [row["depth_ft"] for row in data["profiles"]] == [0.0, TOC, SHOE, TD]
    ch = data["checks"]
    burst = ch["burst"]
    assert burst["load_case"] == "injection down casing (screen-out)"
    assert burst["rating"] == h["burst_rated"] and burst["governing_depth_ft"] == 0.0
    close(burst["max_load"], h["frac_net0"])
    close(burst["min_design_factor"], h["burst_df"])
    assert burst["required_design_factor"] == DF_BURST and burst["passes"] is True
    col = ch["collapse"]
    assert col["rating"] == h["collapse_rated"] and col["governing_depth_ft"] == TD
    close(col["max_load"], h["collapse_load"])
    close(col["min_design_factor"], h["collapse_df"])
    assert col["required_design_factor"] == DF_COLLAPSE and col["passes"] is True
    ten = ch["tension"]
    assert ten["rating"] == h["body_rated"] and ten["governing_depth_ft"] == 0.0
    close(ten["max_load"], h["t0"])
    close(ten["min_design_factor"], h["tension_df"])
    assert ten["required_design_factor"] == DF_TENSION and ten["passes"] is True
    tri = ch["triaxial"]
    # Finding F1: the triaxial check uses the tubing-leak case, not the governing burst case.
    assert tri["load_case"] == "tubing leak (SITP on packer fluid)"
    assert tri["governing_depth_ft"] == 0.0 and tri["rating"] == YP
    close(tri["max_load"], h["vme_leak"])
    close(tri["min_design_factor"], h["triaxial_df"])
    assert tri["required_design_factor"] == DF_TRIAXIAL and tri["passes"] is True
    ft = data["frac_triaxial"]
    assert ft["load_case"] == burst["load_case"] and ft["governing_depth_ft"] == TD
    close(ft["max_load"], h["vme_frac"])
    close(ft["min_design_factor"], h["frac_triaxial_df"])
    assert ft["min_design_factor"] < tri["min_design_factor"]
    close(data["max_frac_surface_pressure_psi"], h["max_frac"])
    env = data["vme_envelope_probe"]
    assert len(env) == 10
    # Finding F2 closed (#6275, revision C): burst root on F/F_y = -1 .. 1
    # (points 0-4), collapse root on the same forces reversed (points 5-9).
    # dp = q x YP x 2t / D_mean, q = r/2 +/- sqrt(1 - 3 r^2 / 4).
    # Area 6.629624437 in2, F_y 729,258.688 lbf, 110,000 x 0.830 / 5.085 = 17,954.769 psi.
    d_mean = (OD + h["d_in"]) / 2.0
    s_dp = YP * 2.0 * WALL / d_mean
    close(h["area"] * YP, 729_258.688076, rel=1e-11)
    close(s_dp, 17_954.768928, rel=1e-10)
    grid = [-1.0, -0.5, 0.0, 0.5, 1.0]
    expected = [(r, r / 2 + math.sqrt(1 - 0.75 * r * r)) for r in grid]
    expected += [(r, r / 2 - math.sqrt(1 - 0.75 * r * r)) for r in reversed(grid)]
    for (force, dp), (r, q) in zip(env, expected):
        assert force == pytest.approx(r * YP * h["area"], rel=1e-12, abs=1e-6)
        assert dp == pytest.approx(q * s_dp, rel=1e-12, abs=1e-9)
    close(env[4][0], 729_258.688076, rel=1e-11)
    close(env[4][1], 17_954.768928, rel=1e-10)
    close(env[-1][0], -729_258.688076, rel=1e-11)
    for side in (lambda f: f < 0, lambda f: f > 0):
        assert any(side(f) and dp > 0 for f, dp in env)
        assert any(side(f) and dp < 0 for f, dp in env)


def test_public_api_matches_hand_arithmetic():
    """Exercise normal public imports independently of report generation."""
    h = hand()
    product = casing("P110", od_in=OD, weight_ppf=WEIGHT)
    well = ProductionCasingWell(
        td_ft=TD, mud_ppg=MUD, toc_ft=TOC, outer_shoe_ft=SHOE, reservoir_pressure_psi=P_RES,
        packer_fluid_ppg=PACKER, frac_surface_pressure_psi=P_FRAC, frac_fluid_ppg=FRAC,
        mix_water_ppg=MIX, pore_ppg=PORE, gas_gradient_psi_ft=GAS,
    )
    results = check_production_casing(product, WEIGHT, well)
    close(results["burst"].min_design_factor, h["burst_df"])
    close(results["collapse"].min_design_factor, h["collapse_df"])
    close(results["tension"].min_design_factor, h["tension_df"])
    close(results["triaxial"].min_design_factor, h["triaxial_df"])
    envelope = IsotropicVmeEnvelope(product.to_tubular_geometry(), 1.0).compute(10)
    # Finding F2 fixed (#6275): tension and compression each carry burst and collapse.
    for side in (envelope[:, 0] < 0, envelope[:, 0] > 0):
        assert (side & (envelope[:, 1] > 0)).any() and (side & (envelope[:, 1] < 0)).any()


def build_delivery(path):
    output = path / "output"
    subprocess.run(
        [sys.executable, str(SCRIPT), "--scratch", str(path / "scratch"),
         "--output-dir", str(output)], cwd=ROOT, check=True,
        capture_output=True, text=True, timeout=120,
    )
    return output


def test_rebuild_is_byte_identical(tmp_path):
    first = build_delivery(tmp_path / "first")
    second = build_delivery(tmp_path / "second")
    assert {path.name for path in first.iterdir()} == ARTIFACTS
    assert {path.name for path in second.iterdir()} == ARTIFACTS
    for name in ARTIFACTS:
        assert (first / name).read_bytes() == (second / name).read_bytes()
        assert (first / name).read_bytes() == (REPORT / name).read_bytes()


def test_report_values_have_independent_oracles(tmp_path):
    """Neither production replay nor regenerated hashes supply expected numbers."""
    assert_hand_balance(json.loads((REPORT / "results.json").read_text()))
    assert_hand_balance(builder().calculate(tmp_path / "calculation"))


def assert_manifest(directory):
    manifest = json.loads((directory / "manifest.json").read_text())
    assert set(manifest["artifacts"]) == ARTIFACTS - {"manifest.json"}
    assert manifest["reviewed_source_revision"] == REVISION
    assert manifest["sources"]
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((directory / name).read_bytes()).hexdigest() == digest
    for name, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest
    assert manifest["sources"][SCRIPT.relative_to(ROOT).as_posix()] == hashlib.sha256(SCRIPT.read_bytes()).hexdigest()


def test_source_revision_is_named_as_baseline_only():
    """#6330 r3 point 1: 141aa9f predates revision C, so it is a historical baseline.

    The revision C calculation source is given by the digests, not by that SHA.
    """
    manifest = json.loads((REPORT / "manifest.json").read_text())
    assert manifest["reviewed_source_revision_role"] == "historical baseline"
    assert "revision C" in manifest["calculation_source"]
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Reviewed source revision:" not in page
    assert "at reviewed revision" not in page
    assert page.lower().count("historical baseline revision") == 2
    assert "baseline revision alone does not reproduce Table 5" in page


def test_source_statement_does_not_claim_baseline_plus_revision_c_only():
    """#6330 r4 point 2: four other main commits after 141aa9f also changed hashed files.

    #5344, #5392, #5750 (adds api_5c3_collapse.py) and #6471 changed the package
    files between 141aa9f and revision C, so "141aa9f plus #6275" does not
    reproduce the digests. The text must name the later main changes and leave
    the digests as the identifier.
    """
    manifest = json.loads((REPORT / "manifest.json").read_text())
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for text in (manifest["calculation_source"], page):
        assert "plus revision C (#6275)" not in text
        assert "plus the revision C change (#6275)" not in text
    assert "later main changes" in manifest["calculation_source"]
    assert "later main changes, including the revision C change (#6275)" in page


def test_revision_d_follows_main_revision_c():
    """#6161 r6 point 1: main's revision C (F2 closed) stays; the sour screen is D."""
    changes = json.loads((REPORT / "changes.json").read_text())
    assert [c["revision"] for c in changes] == ["A", "B", "C", "D"]
    assert "Finding F2 is closed (#6275)" in changes[2]["change"]
    assert "#6050" not in changes[2]["change"]
    assert "#6050" in changes[3]["change"]
    assert "api_5c3_collapse" not in changes[3]["change"]
    manifest = json.loads((REPORT / "manifest.json").read_text())
    assert "revision D (#6050)" in manifest["calculation_source"]
    assert "review_baseline_revision" not in manifest


def test_table5_zero_axial_force_is_not_labelled_tension():
    """Table 5 points 2 and 7 carry F = 0; they are neither tension nor compression."""
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    rows = re.findall(r"<tr><td>(\d)</td><td>([-\d,]+)</td><td>(\w+)</td>", page)
    labels = {int(n): (force, label) for n, force, label in rows}
    assert labels[2] == ("0", "none") and labels[7] == ("0", "none")
    assert labels[0][1] == "compression" and labels[4][1] == "tension"


def test_manifest_binds_delivered_bytes(tmp_path):
    assert_manifest(REPORT)
    assert_manifest(build_delivery(tmp_path / "manifest"))


@pytest.mark.parametrize("factor", [2, -1])
def test_tampered_result_is_detected(tmp_path, monkeypatch, factor):
    """Even coherent regeneration of wrong values fails the independent oracle."""
    build = builder()
    original = build.calculate

    def changed(scratch):
        data = copy.deepcopy(original(scratch))
        data["checks"]["burst"]["min_design_factor"] *= factor
        return data

    monkeypatch.setattr(build, "calculate", changed)
    destination = tmp_path / "coherent"
    build.build(tmp_path / "scratch", destination)
    assert_manifest(destination)  # Internally consistent bytes are insufficient.
    damaged = json.loads((destination / "results.json").read_text())
    with pytest.raises(AssertionError):
        assert_hand_balance(damaged)
    damaged["checks"]["burst"]["min_design_factor"] /= factor
    damaged["checks"]["tension"]["max_load"] *= -1
    (destination / "results.json").write_text(json.dumps(damaged))
    with pytest.raises(AssertionError):
        assert_manifest(destination)
    with pytest.raises(AssertionError):
        assert_hand_balance(damaged)


class Links(HTMLParser):
    def __init__(self):
        super().__init__()
        self.targets = []
        self.ids = set()
        self.scripts = []

    def handle_starttag(self, tag, attributes):
        attrs = dict(attributes)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        for key in ("href", "src"):
            if key in attrs:
                self.targets.append(attrs[key])
        if tag == "script" and "src" in attrs:
            self.scripts.append(attrs["src"])


def test_report_links_and_required_sections():
    page = (REPORT / "index.html").read_text()
    parsed = Links()
    parsed.feed(page)
    assert not parsed.scripts
    assert len(re.findall(r'<h2 id="s\d+">', page)) == 10
    for number in range(1, 11):
        assert f"s{number}" in parsed.ids
    assert page.index("Revision history") < page.index('<h2 id="s2">')
    for target in parsed.targets:
        assert not target.startswith("http"), target  # no external source is cited
        filename, _, anchor = target.partition("#")
        if filename:
            assert (REPORT / filename).is_file(), target
        elif anchor:
            assert anchor in parsed.ids, target
    for term in ("NOT_EVALUATED", "synthetic", "as implemented", "Table 6. Numbers and sources",
                 "finding F1", "finding F2", REVISION, "changes-panel", 'class="hs-doc"'):
        assert term in page
    assert "<clipPath" not in page and "<pattern" not in page
    embedded = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(embedded[1]) == json.loads((REPORT / "results.json").read_text())
    for change in json.loads((REPORT / "changes.json").read_text()):
        assert all(value in page for value in (change["revision"], change["date"]))
        assert change["change"].replace("'", "&#x27;") in page


def test_index_points_to_report():
    assert "reports/modules/well_tubulars/index.html" in (ROOT / "docs/README.md").read_text()


def test_results_replay_public_api_separately(tmp_path):
    """Production replay checks freshness only, independently of the oracle."""
    data = builder().calculate(tmp_path / "replay")
    i = data["inputs"]
    product = casing(i["grade"], od_in=i["od_in"], weight_ppf=i["weight_ppf"])
    well = ProductionCasingWell(
        td_ft=i["td_ft"], mud_ppg=i["mud_ppg"], toc_ft=i["toc_ft"], outer_shoe_ft=i["outer_shoe_ft"],
        reservoir_pressure_psi=i["reservoir_pressure_psi"], packer_fluid_ppg=i["packer_fluid_ppg"],
        frac_surface_pressure_psi=i["frac_surface_pressure_psi"], frac_fluid_ppg=i["frac_fluid_ppg"],
        mix_water_ppg=i["mix_water_ppg"], pore_ppg=i["pore_ppg"], gas_gradient_psi_ft=i["gas_gradient_psi_ft"],
    )
    fresh = {k: v.as_dict() for k, v in check_production_casing(product, i["weight_ppf"], well).items()}
    assert data["checks"] == fresh


def test_scratch_must_be_external(tmp_path):
    with pytest.raises(ValueError, match="outside"):
        builder().build(ROOT / "scratch", tmp_path / "output")


def test_inventory_drift_fails(monkeypatch):
    build = builder()
    inventory = copy.deepcopy(build.INVENTORY)
    inventory["casing.py"].pop("tubing")
    monkeypatch.setattr(build, "INVENTORY", inventory)
    with pytest.raises(ValueError, match="drifted"):
        build.inventory_rows()


def test_embedded_values_are_escaped(tmp_path, monkeypatch):
    build = builder()
    original = build.calculate

    def hostile(scratch):
        data = original(scratch)
        data["inputs"]["depth_reference"] = '</script><script>alert("text")</script>'
        return data

    monkeypatch.setattr(build, "calculate", hostile)
    output = tmp_path / "escaped"
    build.build(tmp_path / "scratch", output)
    page = (output / "index.html").read_text()
    assert '</script><script>alert("text")' not in page
    assert "&lt;/script&gt;" in page
    embedded = re.search(r'<script id="calculation" type="application/json">(.*?)</script>', page, re.S)
    assert json.loads(embedded[1])["inputs"]["depth_reference"].startswith("</script>")
