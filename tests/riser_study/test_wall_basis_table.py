# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Independent frozen-matrix and arithmetic checks for the sizing adapter."""

import csv
import hashlib
import importlib
import json
import math
import re
from pathlib import Path

import pytest

# Frozen sizing matrix: NPS, OD, W1, W2, checked W1, checked W2 (mm).
SECTIONS = [
    (8, 219.1, 21.2, 25.7, 15.55, 19.4875),
    (10, 273.1, 25.6, 31.2, 19.4, 24.3),
    (12, 323.9, 29.7, 36.3, 22.9875, 28.7625),
]
# Regression evidence only; independent equations below check every candidate.
# Frozen sizing readback, in RP2RD/RP1111/STD2RD/F101/guard order.
MAXIMA = [
    (8, 21.2, (0.447779, 0.998184, 0.422672, 0.974242, 0.491240)),
    (8, 25.7, (0.345532, 0.580696, 0.323593, 0.554118, 0.383925)),
    (10, 25.6, (0.447308, 0.996024, 0.422189, 0.972046, 0.490761)),
    (10, 31.2, (0.345382, 0.580148, 0.323451, 0.553573, 0.383758)),
    (12, 29.7, (0.447788, 0.998224, 0.422681, 0.974282, 0.491249)),
    (12, 36.3, (0.346146, 0.582941, 0.324175, 0.556349, 0.384607)),
]


@pytest.fixture(scope="module")
def adapter():
    return importlib.import_module("scripts.riser_study.wall_basis_table")


@pytest.fixture(scope="module")
def selected(adapter):
    basis = adapter.load_basis()
    return {nps: adapter.select_walls(
        next(row for row in adapter.read_matrix() if row["nps_in"] == nps), basis
    ) for nps, *_ in SECTIONS}


@pytest.mark.parametrize("nps,od,w1,w2,c1,c2", SECTIONS)
@pytest.mark.parametrize("option", [0, 1])
def test_selected_walls_reproduce_matrix(adapter, selected, nps, od, w1, w2, c1, c2, option):
    result = selected[nps][option]
    assert result["wall_mm"] == pytest.approx((w1, w2)[option], abs=0.099)
    assert result["checked_wall_mm"] == pytest.approx((c1, c2)[option], abs=1e-10)
    assert result["outside_diameter_mm"] == od
    assert max(row["utilisation"] for row in result["checks"]) <= 1
    if option == 0:
        section = next(row for row in adapter.read_matrix() if row["nps_in"] == nps)
        preceding = adapter.evaluate(section, w1 - 0.1, adapter.load_basis())
        assert max(row["utilisation"] for row in preceding) > 1
    else:
        assert c2 >= 1.25 * c1
        assert (w2 - 0.1) * 0.875 - 3 < 1.25 * c1


@pytest.mark.parametrize("case_id", [
    f"R{nps:02d}-W{option}-{configuration}"
    for nps in (8, 10, 12) for option in (1, 2) for configuration in ("SCR", "SLWR")
])
def test_governing_matches_each_matrix_row(adapter, selected, case_id):
    matrix = next(row for row in adapter.read_matrix() if row["case_id"] == case_id)
    result = selected[matrix["nps_in"]][int(case_id.split("-")[1][1:]) - 1]
    governing = max(result["checks"], key=lambda row: row["utilisation"])
    assert governing["check_id"] == matrix["governing_check"]
    assert governing["check_id"] == "API_RP1111_propagation_empty_1500m"


@pytest.mark.parametrize("nps,wall,expected", MAXIMA)
def test_all_code_maxima_match_frozen_readback(adapter, nps, wall, expected):
    section = next(row for row in adapter.read_matrix() if row["nps_in"] == nps)
    rows = adapter.evaluate(section, wall, adapter.load_basis())
    for key, value in zip(("API RP 2RD", "API RP 1111", "API STD 2RD", "DNV-ST-F101", "pressure guard"), expected):
        assert max(row["utilisation"] for row in rows if row["code"] == key) == pytest.approx(value, abs=0.0000005)


def _independent_checks(od_mm, nominal_mm):
    """Substitute equations cited in wall_basis_derivation.md independently.

    F101 external-pressure checks use f_y = 0.96 SMYS and gamma_SC = 1.14, and
    RP 1111 collapse uses 0.7 for seamless pipe (#5141).

    No production strategies, factors or basis loaders are used. Units are MPa
    and mm; the F101 cubic is normalised by the plastic pressure.
    """
    t = 0.875 * nominal_mm - 3.0
    ratio = t / od_mm
    pi, pe = 20.0, 1025 * 9.80665 * 1500 / 1e6
    sy, su, elastic, nu = 450.0, 535.0, 207000.0, 0.3
    pb = 0.45 * (sy + su) * math.log(1 / (1 - 2 * ratio))
    pel = 2 * elastic * ratio**3 / (1 - nu**2)
    py = 2 * sy * ratio
    pc = 1 / math.sqrt(1 / pel**2 + 1 / py**2)

    # (1-x*pp/pel)*(1-x*x) = x*f0/ratio, with x=pc_dnv/pp and pp = 0.96*py.
    pp = 0.96 * py
    lo, hi = 0.0, min(1.0, pel / pp)
    for _ in range(100):
        x = (lo + hi) / 2
        residual = (1 - x * pp / pel) * (1 - x*x) - x * 0.005 / ratio
        if residual > 0:
            lo = x
        else:
            hi = x
    pc_dnv = pp * (lo + hi) / 2
    assert abs((1 - x * pp / pel) * (1 - x*x) - x * 0.005 / ratio) < 1e-14
    gamma = 1.138 * 1.15 * 1.0
    gamma_external = 1.14 * 1.15 * 1.0
    fcb = min(0.96 * sy, 0.96 * su / 1.15)
    pb_dnv = 2 * ratio / (1 - ratio) * 2 / math.sqrt(3) * fcb
    pb_1111 = pb if 1 / ratio <= 15 else 0.90 * (sy + su) * ratio / (1 - ratio)
    expected = {}
    for condition, internal, external in (("pressure_only", pi, 0), ("empty_1500m", 0, pe)):
        net = internal - external
        groups = {
            "API RP 2RD": {"burst": net / ((2/3) * pb),
                           "collapse": external / ((2/3) * pc),
                           "hoop": abs(net) * (1 - 2 * ratio) / (2 * ratio * 0.6 * sy)},
            "API RP 1111": {"burst": net / (0.72 * pb_1111),
                            "collapse": external / (0.7 * pc),
                            "propagation": external / (0.8 * 24 * sy * ratio**2.4)},
            "API STD 2RD": {"burst": net / (0.8 * pb),
                            "collapse": external / (0.6 * pc), "combined": 0.0},
            "DNV-ST-F101": {"pressure_containment": net * gamma / pb_dnv,
                            "collapse": external * gamma_external / pc_dnv,
                            "propagation_buckling": external * gamma_external / (35 * 0.96 * sy * ratio**2.5),
                            "combined_loading": max(max(net, 0.0), gamma_external * external) / pc_dnv},
        }
        for code, checks in groups.items():
            expected.update({(code, condition, check): value for check, value in checks.items()})
    expected[("pressure guard", "pressure_only", "riser_pressure_guard")] = pi / (0.6 * pb)
    return expected


@pytest.mark.parametrize("nps,od,w1,w2,c1,c2", SECTIONS)
@pytest.mark.parametrize("option", [0, 1])
def test_independent_equations_cover_every_code_and_section(adapter, nps, od, w1, w2, c1, c2, option):
    wall = (w1, w2)[option]
    section = next(row for row in adapter.read_matrix() if row["nps_in"] == nps)
    actual = {(row["code"], row["condition"], row["check"]): row["utilisation"]
              for row in adapter.evaluate(section, wall, adapter.load_basis())}
    expected = _independent_checks(od, wall)
    assert actual.keys() == expected.keys()
    # Production F101 collapse stops at a 1 Pa bracket; reference converges further.
    assert actual == pytest.approx(expected, rel=5e-8, abs=1e-12)
    for code in {key[0] for key in expected}:
        assert max(value for key, value in actual.items() if key[0] == code) == pytest.approx(
            max(value for key, value in expected.items() if key[0] == code), rel=5e-8)


def test_basis_has_versioned_provenance_and_explicit_assumptions(adapter):
    basis = adapter.load_basis()
    assert basis["schema_version"] == 2
    for reference in basis["references"].values():
        assert len(reference["revision"]) == 40
        assert (adapter.ROOT / reference["path"]).is_file()
    for key in ("mill_minus_tolerance", "w2_checked_wall_multiplier", "grid_mm",
                "seawater_density_kg_m3", "gravity_m_s2", "youngs_modulus_pa",
                "poissons_ratio", "temperature_c", "riser_pressure_factor"):
        assert basis[key]["classification"] in {"study convention", "engineering input"}
        assert "assumed, based on previous experience" in basis[key]["source"]
        assert basis[key]["reference"] in basis["references"]
    provenance = basis["matrix_provenance"]
    assert set(provenance["columns"]) == set(adapter.read_matrix()[0])
    assert "assumed, based on previous experience" in provenance["engineering_inputs"]


def test_hand_worked_propagation(adapter):
    # Repository api_rp_1111.py::_check_propagation, independently substituted:
    # p_ext = 1025 * 9.80665 * 1500 = 15077724.375 Pa.
    # t = 0.875 * 21.2 - 3 = 15.55 mm; p_pr = 24*450e6*(15.55/219.1)^2.4.
    # p_pr = 18881434.807117353 Pa; f_p*p_pr = 15105147.845693882 Pa.
    # U = 15077724.375 / 15105147.845693882 = 0.9981844950493682.
    section = adapter.read_matrix()[0]
    rows = adapter.evaluate(section, 21.2, adapter.load_basis())
    row = next(row for row in rows if row["check_id"] == "API_RP1111_propagation_empty_1500m")
    assert row["details"]["p_pr"] == pytest.approx(18881434.807117353, abs=0.01)
    assert row["utilisation"] == pytest.approx(0.9981844950493682, abs=1e-12)


def test_common_wall_is_deducted_exactly_once(adapter):
    geometry = adapter.checked_geometry(219.1, 21.2, 3.0, adapter.load_basis())
    assert geometry.wall_thickness == pytest.approx(0.01555)
    assert geometry.t1 == geometry.t2 == geometry.wall_thickness
    assert geometry.corrosion_allowance == geometry.fabrication_tolerance == 0
    with pytest.raises(ValueError, match="positive"):
        adapter.checked_geometry(219.1, 3.0, 3.0, adapter.load_basis())


def test_all_returned_checks_and_load_conditions_retained(adapter):
    rows = adapter.evaluate(adapter.read_matrix()[0], 21.2, adapter.load_basis())
    expected = {"API RP 1111": {"burst", "collapse", "propagation"},
                "API RP 2RD": {"burst", "collapse", "hoop"},
                "API STD 2RD": {"burst", "collapse", "combined"},
                "DNV-ST-F101": {"pressure_containment", "collapse", "propagation_buckling", "combined_loading"}}
    for code, checks in expected.items():
        for condition in ("pressure_only", "empty_1500m"):
            assert {row["check"] for row in rows if row["code"] == code and row["condition"] == condition} == checks
    assert len(rows) == 27  # (3+3+3+4)*2 plus the separate pressure guard.
    assert {row["code"] for row in rows} == set(expected) | {"pressure guard"}
    guard = next(row for row in rows if row["code"] == "pressure guard")
    # Independent pressure arithmetic using the frozen material and checked wall.
    import math
    pb = 0.45 * (450e6 + 535e6) * math.log(219.1 / (219.1 - 2 * 15.55))
    assert guard["utilisation"] == pytest.approx(20e6 / (0.60 * pb))


@pytest.mark.parametrize("mutation", ["duplicate", "omit", "checked_wall", "grade"])
def test_matrix_rejects_invalid_scope(adapter, tmp_path, mutation):
    rows = adapter.read_matrix()
    if mutation == "duplicate":
        rows[-1] = rows[0]
    elif mutation == "omit":
        rows.pop()
    elif mutation == "checked_wall":
        rows[0]["checked_wall_mm"] = 16.0
    else:
        rows[0]["material_grade"] = "X52"
    path = tmp_path / "matrix.csv"
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=rows[0])
        writer.writeheader()
        writer.writerows(rows)
    with pytest.raises(ValueError):
        adapter.read_matrix(path)


def test_build_reproducibility_and_manifest(adapter, tmp_path):
    first, second = tmp_path / "first", tmp_path / "second"
    manifest = adapter.build(first)
    adapter.build(second)
    for name in ("tab-wt.csv", "tab-wt-checks.csv", "tab-wt.manifest.json"):
        assert (first / name).read_bytes() == (second / name).read_bytes()
    assert manifest == json.loads((first / "tab-wt.manifest.json").read_text())
    assert manifest["table"]["sha256"] == hashlib.sha256((first / "tab-wt.csv").read_bytes()).hexdigest()
    for source in manifest["sources"]:
        assert hashlib.sha256((adapter.ROOT / source["path"]).read_bytes()).hexdigest() == source["sha256"]
        assert not Path(source["path"]).is_absolute()
    assert manifest["artifact"] == "TAB-WT-01"
    assert manifest["table"]["rows"] == 12
    assert manifest["checks_table"]["rows"] == 324
    assert manifest["checks_table"]["sha256"] == hashlib.sha256((first / "tab-wt-checks.csv").read_bytes()).hexdigest()
    with (first / "tab-wt.csv").open() as stream:
        reader = csv.DictReader(stream)
        assert reader.fieldnames == ["case_id", "size_nps_in", "wall_option", "wall_mm", "checked_wall_mm",
                                    "rp1111_utilisation", "rp2rd_utilisation", "std2rd_utilisation",
                                    "f101_utilisation", "pressure_guard_utilisation", "governing_check"]
        summary = list(reader)
    assert len(summary) == 12
    labels = {"rp1111_utilisation": "API RP 1111", "rp2rd_utilisation": "API RP 2RD",
              "std2rd_utilisation": "API STD 2RD", "f101_utilisation": "DNV-ST-F101",
              "pressure_guard_utilisation": "pressure guard"}
    for case in summary:
        matrix = next(row for row in adapter.read_matrix() if row["case_id"] == case["case_id"])
        nominal = float(case["wall_mm"])
        assert nominal == matrix["wall_thickness_mm"]
        assert float(case["checked_wall_mm"]) == matrix["checked_wall_mm"]
        assert case["wall_option"] == case["case_id"].split("-")[1]
        reference = _independent_checks(matrix["outside_diameter_mm"], nominal)
        for field, code in labels.items():
            assert float(case[field]) == pytest.approx(max(v for k, v in reference.items() if k[0] == code), rel=5e-8)
        assert case["governing_check"] == matrix["governing_check"]
    with (first / "tab-wt-checks.csv").open() as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == 12 * 27
    assert {row["case_id"] for row in rows} == {row["case_id"] for row in adapter.read_matrix()}
    for case_id in {row["case_id"] for row in rows}:
        governing = [row for row in rows if row["case_id"] == case_id and row["governing"] == "true"]
        assert len(governing) == 1
        assert governing[0]["check_id"] == "API_RP1111_propagation_empty_1500m"
    assert all(row["commit"] == manifest["commit"] for row in rows)
    assert manifest["limits"]


def test_wall_without_pressure_capacity_fails_instead_of_stopping_the_sweep(adapter):
    """API STD 2RD returns an infinite ratio once the pressure margin is gone.

    NPS 8 at 10 mm: checked wall 0.875*10 - 3 = 5.75 mm, so
    pb = 0.45*(450 + 535)*ln(219.1/207.6) = 23.898 MPa and 20/pb = 0.837 exceeds
    the 0.8 design factor. The 21.2 mm wall of the matrix keeps a finite ratio.
    """
    section = next(row for row in adapter.read_matrix() if row["nps_in"] == 8)
    pb = 0.45 * (450 + 535) * math.log(219.1 / (219.1 - 2 * 5.75))
    assert 20.0 / pb > 0.8
    rows = {(row["code"], row["check"], row["condition"]): row["utilisation"]
            for row in adapter.evaluate(section, 10.0, adapter.load_basis())}
    assert rows[("API STD 2RD", "combined", "pressure_only")] == math.inf
    assert rows[("API STD 2RD", "burst", "pressure_only")] == pytest.approx(20.0 / (0.8 * pb))


def test_undefined_utilisation_still_stops_the_sweep(adapter, monkeypatch):
    section = next(row for row in adapter.read_matrix() if row["nps_in"] == 8)

    class Undefined:
        check_names = ("burst",)

        def run_checks(self, *args):
            return {"burst": (math.nan, {})}

    monkeypatch.setattr(adapter, "STRATEGIES", (("undefined", "undefined", Undefined()),))
    with pytest.raises(ValueError, match="Non-finite"):
        adapter.evaluate(section, 21.2, adapter.load_basis())


def _without_commit(path):
    with path.open() as stream:
        return [{k: v for k, v in row.items() if k != "commit"} for row in csv.DictReader(stream)]


def test_committed_bundle_matches_a_fresh_build(adapter, tmp_path):
    """The committed CSVs and manifest agree with each other and with a rebuild."""
    committed = adapter.DATA
    manifest = json.loads((committed / "tab-wt.manifest.json").read_text())
    fresh = adapter.build(tmp_path)
    for name, key in (("tab-wt.csv", "table"), ("tab-wt-checks.csv", "checks_table")):
        assert hashlib.sha256((committed / name).read_bytes()).hexdigest() == manifest[key]["sha256"]
        assert _without_commit(committed / name) == _without_commit(tmp_path / name)
    with (committed / "tab-wt-checks.csv").open() as stream:
        assert {row["commit"] for row in csv.DictReader(stream)} == {manifest["commit"]}
    assert manifest["selections"] == json.loads(json.dumps(fresh["selections"]))
    assert manifest["limits"] == fresh["limits"]
    # The embedded basis and source digests are current, not only the outputs.
    assert manifest["basis"] == fresh["basis"]
    assert manifest["sources"] == fresh["sources"]
    assert manifest["source_tree_dirty"] is False


def test_f101_rows_name_the_checked_edition(adapter, tmp_path):
    adapter.build(tmp_path)
    with (tmp_path / "tab-wt-checks.csv").open() as stream:
        labels = {row["code_label"] for row in csv.DictReader(stream) if row["check_id"].startswith("F101_")}
    assert labels == {"DNV-ST-F101, DNV-OS-F101 (2013)"}


def test_basis_and_derivation_name_the_checked_edition_and_current_combined_term(adapter):
    """The basis inputs prescribe the edition the rows run as, and the derivation
    gives the implemented combined term, not the pre-#5984 abs(n)/Pcd.

    R08-W1, empty at 1500 m: 1.311 x 15.077724 / 58.052910 = 0.340498; the old
    text gave 15.077724 / 58.052910 = 0.259724.
    """
    from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import CHECKED_EDITION

    assert CHECKED_EDITION == 2013
    factors = adapter.load_basis()["load_conventions"]["factors"]
    assert "F101 (2013)" in factors and "DNV-OS-F101 (2013)" in factors
    assert "2021" not in factors
    text = (adapter.DATA / "wall_basis_derivation.md").read_text(encoding="utf-8")
    assert "F101 (2021)" not in text
    # EDITION_FACTORS[2021] may appear only as the original October lookup.
    assert [line for line in text.splitlines() if "EDITION_FACTORS[2021]" in line and "original" not in line] == []
    assert "EDITION_FACTORS[2013]" in text and "DNV-OS-F101 (2013)" in text
    assert "abs(n)/Pcd" not in text
    assert "combined max(max(n, 0), Ge*external)/Pcd" in text
    reference = _independent_checks(219.1, 21.2)
    empty = reference[("DNV-ST-F101", "empty_1500m", "combined_loading")]
    loaded = reference[("DNV-ST-F101", "pressure_only", "combined_loading")]
    assert f"= {empty:.6f} empty" in text and f"= {loaded:.6f}" in text
    assert empty == pytest.approx(reference[("DNV-ST-F101", "empty_1500m", "collapse")], rel=1e-12)
    assert empty == pytest.approx(0.340498, abs=5e-7)


def _show_pinned(adapter, revision, path):
    """Bytes of path at revision. Skip only when the revision itself is absent
    (shallow or exported checkout); a bad path at a present revision fails."""
    import subprocess

    try:
        present = subprocess.run(["git", "cat-file", "-e", f"{revision}^{{commit}}"],
                                 cwd=adapter.ROOT, capture_output=True).returncode == 0
    except OSError:
        present = False
    if not present:
        pytest.skip("Pinned revision not in this checkout's history")
    shown = subprocess.run(["git", "show", f"{revision}:{path}"], cwd=adapter.ROOT, capture_output=True)
    assert shown.returncode == 0, f"{path} is not at {revision}: {shown.stderr.decode()}"
    return shown.stdout


def test_basis_references_pin_the_bytes_of_their_revision(adapter):
    """Each pinned revision holds the recorded digest, when history is available."""
    for reference in adapter.load_basis()["references"].values():
        data = _show_pinned(adapter, reference["revision"], reference["path"])
        assert hashlib.sha256(data).hexdigest() == reference["sha256"], reference["path"]
    assert "sources digests" in adapter.load_basis()["references_scope"]


def _reference_tables(text):
    """Rows of the two reference tables: {label: (path, [lookups], cell)}."""
    tables, current = [], None
    for line in text.split("## Versioned repository references", 1)[1].split("\n## ", 1)[0].splitlines():
        if line.startswith("| ") and not line.startswith("| ---"):
            label, cell = [c.strip() for c in line.strip("|").split("|")]
            if label == "Reference":
                current = {}
                tables.append(current)
                continue
            names = re.findall(r"`([^`]+)`", cell)
            current[label] = (names[0], [n for n in names[1:] if "*" not in n], cell)
    return tables


def _lookup_present(source, name):
    match = re.fullmatch(r"(\w+)\[(\d+)\]", name)
    if match:  # a dict entry: the table and its key line both exist
        return (re.search(rf"^{match[1]}\b", source, re.M) is not None
                and re.search(rf"^    {match[2]}:", source, re.M) is not None)
    return re.search(rf"\b{re.escape(name)}\b", source) is not None


def test_october_table_names_only_lookups_at_its_revision(adapter):
    """Every lookup in the October table exists at the pinned revision; the
    current F101 lookups do not, so they cannot be attributed to it."""
    text = (adapter.DATA / "wall_basis_derivation.md").read_text(encoding="utf-8")
    tables = _reference_tables(text)
    october = tables[0]
    revision = "3e6db58adf07aef1e7b9516833c4dd8f171030f1"
    assert f"`{revision}`" in text
    by_path = {r["path"]: r for r in adapter.load_basis()["references"].values()}
    for label, (path, lookups, _) in october.items():
        if not path.endswith(".py"):
            continue
        assert by_path[path]["revision"] == revision, label
        source = _show_pinned(adapter, revision, path).decode()
        for name in lookups:
            assert _lookup_present(source, name), f"{label}: {name} not at {revision}"
    assert len(tables) == 2, "the current F101 source needs its own table"
    f101_path, f101_now, _ = tables[1]["F101 (current)"]
    october_f101 = _show_pinned(adapter, revision, f101_path).decode()
    assert not _lookup_present(october_f101, "CHECKED_EDITION")
    assert not _lookup_present(october_f101, "EDITION_FACTORS[2013]")
    assert "CHECKED_EDITION" in f101_now and "EDITION_FACTORS[2013]" in f101_now


def test_current_f101_lookups_are_bound_to_the_manifest_digest(adapter):
    """The current F101 row cites the source digest the manifest records, and
    that digest is the working file's."""
    text = (adapter.DATA / "wall_basis_derivation.md").read_text(encoding="utf-8")
    path, lookups, cell = _reference_tables(text)[1]["F101 (current)"]
    digest = re.findall(r"`([0-9a-f]{64})`", cell)
    source = (adapter.ROOT / path).read_bytes()
    assert digest == [hashlib.sha256(source).hexdigest()]
    manifest = json.loads((adapter.DATA / "tab-wt.manifest.json").read_text())
    assert {"path": path, "sha256": digest[0]} in manifest["sources"]
    for name in lookups[:-1]:  # the last name is the method holding q_external
        assert _lookup_present(source.decode(), name), name
    assert re.search(r"def _check_combined_loading\b[\s\S]*?q_external =", source.decode())
