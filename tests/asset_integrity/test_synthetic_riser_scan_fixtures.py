"""Synthetic riser-inspection fixtures exercise the canonical FFS chain (#1293).

The grids are SYNTHETIC UT C-scan grids (mm) and the registers are synthetic
per-scan GML results and a weld flaw register, all written by the seeded
generator scripts/ffs/generate_synthetic_riser_scans.py. See
test_data/synthetic_riser_inspection/README.md.
"""

import subprocess
import sys


from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
    FFSComponent,
    assess_component,
)
from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

DATA = Path(__file__).parent / "test_data" / "synthetic_riser_inspection"

NOMINAL_OD_IN = 21.25
NOMINAL_WT_IN = 0.875  # 22.225 mm

GRIDS = {
    "severe_ds8": ("ut_grid_scan-a_ds8.csv", 375),
    "severe_worstzone": ("ut_grid_scan-a_window_fullres.csv", 500),
    "moderate_ds8": ("ut_grid_scan-b_ds8.csv", 407),
    "mild_ds8": ("ut_grid_scan-c_ds8.csv", 375),
}


@pytest.mark.parametrize("name", GRIDS)
def test_grid_parses_to_physical_thickness(name):
    fname, n_axial = GRIDS[name]
    df = GridParser.from_csv(str(DATA / fname), input_units="mm")
    assert df.shape == (n_axial, 64)
    values = df.to_numpy()
    assert np.isfinite(values).sum() > 0.5 * values.size
    # physical envelope: ~15.0-24.0 mm generated -> inches
    assert np.nanmin(values) > 14.9 / 25.4
    assert np.nanmax(values) < 24.0 / 25.4
    # corrosion: every scan sits below nominal somewhere
    assert np.nanmin(values) < NOMINAL_WT_IN


def test_severe_worstzone_runs_canonical_ffs_chain():
    component = FFSComponent(
        component_id="scan-a",
        design_code="B31.8",
        nominal_od_in=NOMINAL_OD_IN,
        nominal_wt_in=NOMINAL_WT_IN,
        design_pressure_psi=500.0,
        smys_psi=80_000.0,
        corrosion_rate_in_per_yr=0.25 / 25.4,
    )
    result = assess_component(
        component,
        str(DATA / "ut_grid_scan-a_window_fullres.csv"),
        input_units="mm",
    )
    # PITTING joined the routing set in #1269: this scan's isolated sharp
    # minima on a near-nominal background are detected as pit morphology.
    assert result.assessment_type in {"GML", "LML", "PITTING"}
    assert result.t_measured_min_in == pytest.approx(15.38 / 25.4, abs=0.02)
    assert result.t_measured_avg_in < NOMINAL_WT_IN
    if result.rsf is not None:
        assert 0.0 < result.rsf <= 1.0


def test_gml_results_register_schema_and_ordering():
    reg = pd.read_csv(DATA / "gml_results_register.csv")
    assert len(reg) == 130  # 26 joints: two main-tube ends + three auxiliary lines
    assert set(reg["component"]) == {"Line A", "Line B", "Line C", "Line D"}
    assert reg["joint_id"].str.fullmatch(r"J\d{2}").all()
    assert (reg["notes"] == "synthetic").all()
    # life is (average wall - required wall) / rate, to the register's rounding
    life = (reg["measured_avg_wt_mm"] - reg["min_required_wt_mm"]) / reg[
        "corrosion_rate_mm_per_year"
    ]
    assert np.allclose(life, reg["min_life_years"], atol=0.006)
    # severity ordering of the three grid joints (joint-end scans picked per README)
    main = reg[reg["component"] == "Line A"]
    severe = main[(main["joint_id"] == "J01") & (main["scan_location"] == "End 1")]
    mild = main[(main["joint_id"] == "J03") & (main["scan_location"] == "End 2")]
    assert severe["min_life_years"].min() < 5.0
    assert mild["min_life_years"].min() > 25.0
    # required-minimum WT is a constant collapse limit per component
    assert main["min_required_wt_mm"].nunique() == 1


def test_flaw_register_schema():
    flaws = pd.read_csv(DATA / "flaw_register.csv")
    assert list(flaws.columns) == [
        "joint_id", "weld", "flaw_length_mm", "flaw_depth_mm", "flaw_type", "zones",
    ]
    assert len(flaws) == 3
    assert set(flaws["flaw_type"]) == {"ext", "emb", "int"}
    assert (flaws["flaw_depth_mm"] < flaws["flaw_length_mm"]).all()


def test_committed_fixtures_match_the_seeded_generator():
    """The fixtures are reproducible from the committed generator, byte for byte."""
    root = Path(__file__).resolve().parents[2]
    run = subprocess.run(
        [sys.executable, str(root / "scripts/ffs/generate_synthetic_riser_scans.py"), "--check"],
        capture_output=True, text=True, cwd=root,
    )
    assert run.returncode == 0, run.stdout + run.stderr


def test_check_flags_a_fixture_whose_line_endings_changed(tmp_path, monkeypatch):
    """--check compares bytes: a CRLF copy of a fixture is stale, not equal."""
    import importlib.util

    root = Path(__file__).resolve().parents[2]
    spec = importlib.util.spec_from_file_location(
        "_gen_synthetic_riser_scans", root / "scripts/ffs/generate_synthetic_riser_scans.py"
    )
    gen = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(gen)
    for name in gen.build():
        (tmp_path / name).write_bytes((DATA / name).read_bytes())
    monkeypatch.setattr(gen, "OUT", tmp_path)
    assert gen.main(["--check"]) == 0
    crlf = (DATA / "flaw_register.csv").read_bytes().replace(b"\n", b"\r\n")
    (tmp_path / "flaw_register.csv").write_bytes(crlf)
    assert gen.main(["--check"]) == 1
    (tmp_path / "flaw_register.csv").unlink()
    assert gen.main(["--check"]) == 1
