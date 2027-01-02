"""Fixture provenance and report-mode contracts for issue 2183."""

import hashlib
import re
from pathlib import Path

import pytest
import yaml

from digitalmodel.asset_integrity.riser_joint_ffs import RiserJointFFSWorkflow

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/workflows/riser-joint-ffs/input.yml"


def run_report(tmp_path):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    cfg["Analysis"] = {
        "result_folder": str(tmp_path),
        "analysis_root_folder": str(EXAMPLE.parent),
    }
    return RiserJointFFSWorkflow().router(cfg)["riser_joint_ffs"]


def test_public_report_states_synthetic_data(tmp_path):
    result = run_report(tmp_path)
    provenance = result["provenance"]
    assert provenance["inspection_epoch"] == "synthetic inspection"
    assert provenance["anonymized"] is False
    statement = provenance["anonymization_statement"]
    assert "No value is a field measurement" in statement
    report = Path(result["report_html"]).read_text(encoding="utf-8")
    title = re.search(r"<title>(.*?)</title>", report).group(1)
    date = re.search(r"<strong>Date:</strong> (.*?)</p>", report).group(1)
    assert title == "FFS Assessment Report — Riser fleet — synthetic inspection"
    assert date == "synthetic inspection"
    assert "No value is a field measurement" in report
    record = (
        ROOT
        / "docs/domains/asset-integrity"
        / "riser-joint-ffs-validation-2026-10-10.md"
    ).read_text(encoding="utf-8")
    fixture_paragraph = record.split("The example references ", 1)[1].split("\n\n", 1)[
        0
    ]
    assert "synthetic inspection fixtures" in fixture_paragraph
    assert "no value is a field measurement" in fixture_paragraph
    for metadata in (statement, title, date, fixture_paragraph):
        assert not re.search(r"\b(?:19|20)\d{2}\b", metadata)
    assert "measured fleet" not in report
    assert "no independent qualification of any fleet" in report


def test_validation_record_matches_report_verdicts_and_grid_origin(tmp_path):
    """Table 3 states each grid's reported verdict; scan A grids are separate draws."""
    result = run_report(tmp_path)
    report = Path(result["report_html"]).read_text(encoding="utf-8")
    record = (
        ROOT / "docs/domains/asset-integrity" / "riser-joint-ffs-validation-2026-10-10.md"
    ).read_text(encoding="utf-8")
    assert "same scan" not in record
    assert "two independently generated grids, both assigned to scan A (J01)" in " ".join(
        record.split()
    )
    rows = {
        line.split("|")[1].strip(): line.split("|")[4].strip()
        for line in record.splitlines()
        if line.startswith("| Scan ")
    }
    for grid, csv in (("Scan B ds8", "scan-b"), ("Scan C ds8", "scan-c")):
        cell = re.search(
            rf"<td>ut_grid_scan-{csv[-1]}_ds8.csv</td>(?:<td>[^<]*</td>){{3}}<td>(\w+)</td>",
            report,
        ).group(1)
        assert cell == "NOT_EVALUATED"
        assert rows[grid].startswith("NOT_EVALUATED (incomplete coverage")
        assert "measured stations only: RESTRICTED" in rows[grid]


def test_report_reads_four_grids_and_records_exact_bytes(tmp_path):
    result = run_report(tmp_path)
    assert len(result["scans"]) == 4
    assert len(result["placements"]) == 4  # one placement assessment per scan
    report = Path(result["report_html"]).read_text(encoding="utf-8")
    assert report == (EXAMPLE.parent / "report.html").read_text(encoding="utf-8")
    assert "Provenance" in report and "synthetic" in report.lower()
    assert "anonymi" not in report.lower()
    assert "API 579-1/ASME FFS-1 2021 Edition criteria are applied" not in report
    assert len(result["provenance"]["sources"]) == 6  # grids, register, README
    for source in result["provenance"]["sources"]:
        digest = hashlib.sha256((ROOT / source["path"]).read_bytes()).hexdigest()
        assert digest == source["sha256"]
        assert digest in report
    assert "NaN" not in Path(result["result_json"]).read_text(encoding="utf-8")
    assert "String placement" in report and "Fleet roll-up" in report
    assert "zone_life_margin_multipliers" in report
    assert "weld_default_cvn_joules" in report


@pytest.mark.parametrize("values", ["\n", "0,1\n", "inf,1\n", "-1,1\n", "True,12.7\n"])
def test_invalid_grid_fails_without_report(tmp_path, values):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    grid = tmp_path / "invalid.csv"
    grid.write_text(values)
    cfg["riser_joint_ffs"]["report"]["scans"][0]["grid_csv"] = str(grid)
    cfg["Analysis"] = {
        "result_folder": str(tmp_path),
        "analysis_root_folder": str(EXAMPLE.parent),
    }
    with pytest.raises(ValueError, match="grid"):
        RiserJointFFSWorkflow().router(cfg)
    assert not (tmp_path / "riser-joint-ffs.html").exists()


@pytest.mark.parametrize(
    "method,expected_length",
    [
        ("b31g", 17.751),
        ("modified_b31g", 8.176),
        # F1 x F2 = 0.9 x 0.72 since #5154 (7.664 in with the former F = 0.72)
        ("dnv_f101", 6.355),
    ],
)
def test_envelope_point_against_direct_pressure_engine(method, expected_length):
    from digitalmodel.asset_integrity.ffs_acceptance_curves import _pipe_safe_pressure
    from digitalmodel.asset_integrity.riser_joint_ffs import level1_flaw_envelope

    env = level1_flaw_envelope(
        21.25, 0.875, "X80", 3000, method=method, depth_fracs=[0.75]
    )
    length = env["max_acceptable_length_in"][0]
    assert length == pytest.approx(expected_length, abs=0.0005)
    pressure = _pipe_safe_pressure(method, 21.25, 0.875, 0.75 * 0.875, length, "X80")
    assert pressure == pytest.approx(3000, abs=0.2)  # rounded envelope length
    assert (
        _pipe_safe_pressure(method, 21.25, 0.875, 0.75 * 0.875, length * 0.999, "X80")
        > 3000
    )
    assert (
        _pipe_safe_pressure(method, 21.25, 0.875, 0.75 * 0.875, length * 1.001, "X80")
        < 3000
    )


def test_catalog_does_not_deny_existing_composition_record():
    from digitalmodel.asset_integrity import offering_catalog as catalog

    cat = catalog.load()
    text = catalog.render_markdown(cat)
    assert "workflow (synthetic C-scan fixtures; bounded composition validation)" in text
    counts = cat.summary()
    assert f"{counts['live']} of {counts['total']} rows are `live` today." in text
    # Exercise the original zero-live wording even after a sibling becomes live.
    for industry in cat.ffs["industries"]:
        for asset in industry["assets"]:
            for row in asset["defects"]:
                if row["status"] == "live":
                    row["status"] = "workflow"
    assert cat.summary()["live"] == 0
    assert "`workflow` rows are not qualified as `live`" in catalog.render_markdown(cat)


@pytest.mark.parametrize(
    "field,value",
    [
        ("campaign_years", -1),
        ("campaign_water_depth_ft", 0),
        ("design_pressure_psi", float("nan")),
        ("differential_head_fraction", True),
        ("differential_head_fraction", None),
        ("differential_head_fraction", "1"),
        ("n_campaigns", 0),
    ],
)
def test_invalid_campaign_basis_is_rejected(tmp_path, field, value):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    cfg["riser_joint_ffs"]["report"][field] = value
    cfg["Analysis"] = {
        "result_folder": str(tmp_path),
        "analysis_root_folder": str(EXAMPLE.parent),
    }
    with pytest.raises(ValueError, match="basis"):
        RiserJointFFSWorkflow().router(cfg)
    assert not (tmp_path / "riser-joint-ffs.html").exists()


def test_unmatched_scan_is_rejected(tmp_path):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    cfg["riser_joint_ffs"]["report"]["scans"][0]["joint_id"] = "J-missing"
    cfg["Analysis"] = {
        "result_folder": str(tmp_path),
        "analysis_root_folder": str(EXAMPLE.parent),
    }
    with pytest.raises(ValueError, match="exactly one matching"):
        RiserJointFFSWorkflow().router(cfg)


@pytest.mark.parametrize(
    "field,value",
    [
        ("min_life_years", float("nan")),
        ("min_life_years", float("inf")),
        ("min_life_years", -1),
        ("joint_id", None),
    ],
)
def test_unselected_register_rows_cannot_inflate_fleet(tmp_path, field, value):
    import pandas as pd

    cfg = yaml.safe_load(EXAMPLE.read_text())
    spec = cfg["riser_joint_ffs"]["report"]
    register = pd.read_csv(EXAMPLE.parent / spec["register_csv"])
    assert register.iloc[0]["joint_id"] not in {"J01", "J02", "J03"}  # no grid
    register.loc[0, field] = value
    path = tmp_path / "register.csv"
    register.to_csv(path, index=False)
    spec["register_csv"] = str(path)
    cfg["Analysis"] = {
        "result_folder": str(tmp_path),
        "analysis_root_folder": str(EXAMPLE.parent),
    }
    with pytest.raises(ValueError, match="Line A register"):
        RiserJointFFSWorkflow().router(cfg)
    assert not (tmp_path / "riser-joint-ffs.html").exists()


def _synthetic_report(tmp_path, rows, *, grid="12.7,12.7\n", joint_id="J"):
    from digitalmodel.asset_integrity.riser_joint_report import run_report

    spec = yaml.safe_load(EXAMPLE.read_text())["riser_joint_ffs"]["report"]
    (tmp_path / "register.csv").write_text(
        "component,joint_id,scan_location,min_life_years,corrosion_rate_mm_per_year\n"
        + rows
    )
    (tmp_path / "grid.csv").write_text(grid)
    spec.update(
        register_csv=str(tmp_path / "register.csv"), campaign_water_depth_ft=5,
        scans=[dict(joint_id=joint_id, scan_location="A", grid_csv=str(tmp_path / "grid.csv"))],
    )
    return run_report(spec, dict(analysis_root_folder=EXAMPLE.parent, result_folder=tmp_path))


def test_blank_station_counts_against_coverage(tmp_path):
    # Two 12.700 mm readings over three axial stations cannot establish full coverage.
    result = _synthetic_report(tmp_path, "Line A,J,A,10,0\n", grid="12.7\n\n12.7\n")
    placement = result["joint_governing"][0]
    assert placement["measured_coverage"] == pytest.approx(2 / 3)
    assert placement["verdict"] == "NOT_EVALUATED"


@pytest.mark.parametrize(
    "grid, missing, total",
    [
        ("\n12.7\n12.7\n", 1, 3),
        ("\n12.7,12.7\n12.7,12.7\n", 2, 6),
        ("\n\n12.7,\n12.7,\n", 6, 8),  # Two blank stations and an empty column.
    ],
)
def test_leading_blank_stations_retain_grid_width(tmp_path, grid, missing, total):
    result = _synthetic_report(tmp_path, "Line A,J,A,10,0\n", grid=grid)
    assert result["scans"][0]["unmeasured_cells"] == missing
    placement = result["joint_governing"][0]
    assert placement["measured_coverage"] == pytest.approx((total - missing) / total)
    assert placement["measured_stations_verdict"] == "ACCEPT"
    assert placement["verdict"] == "NOT_EVALUATED"


@pytest.mark.parametrize("reading", ["NaN", "None", "1_2", '"1"2.7', "12.7\x00ERR"])
def test_invalid_reading_is_not_an_empty_cell(tmp_path, reading):
    with pytest.raises(ValueError, match="grid"):
        _synthetic_report(tmp_path, "Line A,J,A,10,0\n", grid=f"12.7,{reading}\n")
    assert not (tmp_path / "riser-joint-ffs.html").exists()


def test_report_preserves_joint_id_digits(tmp_path):
    # Joint 1 has 10 years and covers three years. Joint 001 has one year.
    result = _synthetic_report(
        tmp_path, "Line A,001,B,1,0\nLine A,1,A,10,0\n", joint_id=1,
    )
    assert result["scans"][0]["joint_governing_life_years"] == 10
    assert result["rollup"]["n_joints"] == 2


def test_numeric_joint_minimum_with_text_in_other_component(tmp_path):
    # min(10, 2) = 2 years, below the three-year mid-zone requirement.
    result = _synthetic_report(
        tmp_path, "Line A,J,A,10,0\nLine A,J,B,2,0\nLine B,J,A,unknown,0\n"
    )
    assert result["scans"][0]["joint_governing_life_years"] == 2
    assert result["joint_governing"][0]["verdict"] == "REPAIR"
    assert result["rollup"]["campaigns"][0]["repair_joints"] == 1


@pytest.mark.parametrize("values", ["True,0", "10,False"])
def test_register_boolean_is_neither_life_nor_growth(tmp_path, values):
    with pytest.raises(ValueError):
        _synthetic_report(tmp_path, f"Line A,J,A,{values}\n")


def test_placement_uses_worst_joint_life_and_governing_measured_scan(tmp_path):
    import pandas as pd

    cfg = yaml.safe_load(EXAMPLE.read_text())
    spec = cfg["riser_joint_ffs"]["report"]
    register = pd.read_csv(EXAMPLE.parent / spec["register_csv"])
    row = (
        register[(register.component == "Line A") & (register.joint_id == "J01")]
        .iloc[0]
        .copy()
    )
    row["scan_location"] = "Other End"
    row["min_life_years"] = 0.1
    register = pd.concat([register, row.to_frame().T], ignore_index=True)
    path = tmp_path / "register.csv"
    register.to_csv(path, index=False)
    spec["register_csv"] = str(path)
    cfg["Analysis"] = {
        "result_folder": str(tmp_path),
        "analysis_root_folder": str(EXAMPLE.parent),
    }
    result = RiserJointFFSWorkflow().router(cfg)["riser_joint_ffs"]
    scan_placements = [p for p in result["placements"] if p["joint_id"] == "J01"]
    assert all(p["min_life_years"] == 0.1 for p in scan_placements)
    assert all(p["verdict"] == "REPAIR" for p in scan_placements)
    governing = next(p for p in result["joint_governing"] if p["joint_id"] == "J01")
    assert governing["acceptable_depth_ft"] == min(
        p["acceptable_depth_ft"] for p in scan_placements
    )
    assert len(result["joint_governing"]) == 3


@pytest.mark.parametrize("method", ["b31g", "modified_b31g", "dnv_f101"])
def test_high_pressure_campaign_envelope_has_strict_reduction(method):
    from digitalmodel.asset_integrity.riser_joint_ffs import level1_flaw_envelope

    basis = dict(
        od_in=21.25,
        wt_in=0.875,
        grade="X80",
        design_pressure_psi=3000,
        method=method,
        depth_fracs=[0.75],
    )
    start = level1_flaw_envelope(**basis)
    end = level1_flaw_envelope(
        **basis, corrosion_rate_in_per_yr=0.25 / 25.4, campaign_years=3
    )
    assert end["max_acceptable_length_in"][0] < start["max_acceptable_length_in"][0]


@pytest.mark.parametrize(
    "method,limit",
    [
        ("b31g", 0.80),
        ("modified_b31g", 0.80),
        ("dnv_f101", 0.85),
        ("bs7910_option1_fad", 0.60),
    ],
)
@pytest.mark.parametrize("growth_rate", [0.0, 0.01])
def test_report_flags_depth_applicability_at_each_campaign(method, limit, growth_rate):
    from digitalmodel.asset_integrity.riser_joint_ffs import level1_flaw_envelope
    from digitalmodel.asset_integrity.riser_joint_report import _envelope_sections

    args = {"region": "weld"} if method == "bs7910_option1_fad" else {"method": method}
    basis = dict(
        od_in=21.25,
        wt_in=0.875,
        grade="X80",
        design_pressure_psi=500,
        depth_fracs=[limit - 0.05, limit, limit + 0.05],
        **args,
    )
    start = level1_flaw_envelope(**basis)
    end = level1_flaw_envelope(
        **basis, corrosion_rate_in_per_yr=growth_rate, campaign_years=3
    )
    rendered = "".join(
        _envelope_sections(
            {
                "scans": [
                    {
                        "scan": "synthetic",
                        "measured_min_wt_in": 0.6,
                        "unmeasured_cells": 0,
                        "envelopes": {method: {"start": start, "campaign_end": end}},
                    }
                ]
            }
        )
    )
    cells = [row.split("</tr>")[0] for row in rendered.split("<tr>")[2:]]
    assert "OUT OF APPLICABILITY" not in cells[0]
    assert cells[1].count("Not evaluated: OUT OF APPLICABILITY") == int(growth_rate > 0)
    assert cells[2].count("Not evaluated: OUT OF APPLICABILITY") == 2


def test_hash_bound_report_sources_preserve_bytes_under_autocrlf(tmp_path):
    import os
    import subprocess

    # A disposable Git repository prevents conversion probes modifying caller state.
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_SYSTEM=os.devnull)

    def git(*args):
        return subprocess.run(
            ["git", *args], cwd=tmp_path, env=env, check=True, capture_output=True
        )

    git("init", "-q")
    git("config", "core.autocrlf", "true")
    git("config", "core.safecrlf", "false")
    paths = [Path(".gitattributes"), EXAMPLE.parent.relative_to(ROOT) / "report.html"]
    paths += [
        p.relative_to(ROOT)
        for p in (ROOT / "tests/asset_integrity/test_data/synthetic_riser_inspection").iterdir()
        if p.is_file()
    ]
    expected = {str(p): (ROOT / p).read_bytes() for p in paths}
    for name, data in expected.items():
        target = tmp_path / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)
    git("add", "--", *expected)
    git("checkout-index", "--all", "--prefix=converted/")
    for name, data in expected.items():
        assert (tmp_path / "converted" / name).read_bytes() == data, name
