import math
from pathlib import Path

import pandas as pd
import pytest

from tests.example_snapshot import case_output_path


def assert_hydrodynamics_workflow(workflow_id: str, cfg: dict, case_dir: Path) -> None:
    if workflow_id == "hydro-coefficients":
        _assert_hydro_coefficients(cfg, case_dir)
        return
    if workflow_id == "wave-spectra":
        _assert_wave_spectra(cfg, case_dir)
        return
    if workflow_id == "passing-ship":
        _assert_passing_ship(cfg, case_dir)
        return
    raise AssertionError(f"Missing hydrodynamics workflow assertion for {workflow_id}")


def _read_case_csv(reported: str, writer_root: Path, case_dir: Path) -> pd.DataFrame:
    return pd.read_csv(case_output_path(reported, writer_root, case_dir))


def _assert_hydro_coefficients(cfg: dict, case_dir: Path) -> None:
    from digitalmodel.marine_ops.marine_engineering.hydrodynamic_coefficients import (
        workflow as writer,
    )

    summary = cfg["hydro_coefficients"]
    queries = _read_case_csv(summary["query_csv"], writer.REPO_ROOT, case_dir)

    assert summary["n_frequencies"] == 2
    assert summary["frequency_min_rad_s"] == pytest.approx(0.5)
    assert summary["frequency_max_rad_s"] == pytest.approx(1.5)
    assert summary["causality"]["dof_i"] == "Surge"
    assert summary["causality"]["dof_j"] == "Surge"
    assert summary["causality"]["is_valid"] is True
    assert summary["causality"]["max_error"] == pytest.approx(0.0, abs=1.0e-9)

    assert len(queries) == 2
    heave = queries.loc[queries["dof_i"] == "Heave"].iloc[0]
    assert heave["frequency_rad_s"] == pytest.approx(1.0)
    assert heave["added_mass"] == pytest.approx(345.0)
    assert heave["damping"] == pytest.approx(48.0)


def _assert_wave_spectra(cfg: dict, case_dir: Path) -> None:
    from digitalmodel.hydrodynamics.wave_spectrum import workflow as writer

    summary = cfg["wave_spectra"]
    spectrum = _read_case_csv(summary["spectrum_csv"], writer.REPO_ROOT, case_dir)
    omega_p = 2.0 * math.pi / summary["Tp"]

    assert summary["spectrum"] == "pierson_moskowitz"
    assert summary["Hs_input"] == pytest.approx(2.5)
    assert summary["Hs_check"] == pytest.approx(2.5, rel=0.05)
    assert summary["m0"] == pytest.approx(2.5**2 / 16.0, rel=0.05)
    assert summary["peak_frequency"] == pytest.approx(omega_p, abs=0.02)
    assert summary["points"] == 231
    assert len(spectrum) == 231
    assert (spectrum["S"] >= 0.0).all()


def _assert_passing_ship(cfg: dict, case_dir: Path) -> None:
    from digitalmodel.hydrodynamics.passing_ship import workflow as writer

    summary = cfg["passing_ship"]
    results = _read_case_csv(summary["results_csv"], writer.REPO_ROOT, case_dir)
    row = results.iloc[0]

    assert summary["formulation"] == "wang_infinite_depth"
    assert summary["separation_m"] == pytest.approx(100.0)
    assert summary["stagger_m"] == pytest.approx(50.0)
    assert summary["velocity_m_s"] == pytest.approx(4.0)
    # Independent 80 by 80 Gauss-Legendre quadrature, Varyani et al. (2003), 2.4–2.6.
    assert summary["forces"]["surge_N"] == pytest.approx(25464.991851)
    assert summary["forces"]["sway_N"] == pytest.approx(69968.911320)
    assert summary["forces"]["yaw_Nm"] == pytest.approx(2526976.979521)

    assert len(results) == 1
    assert row["surge_N"] == pytest.approx(summary["forces"]["surge_N"])
    assert row["sway_N"] == pytest.approx(summary["forces"]["sway_N"])
    assert row["yaw_Nm"] == pytest.approx(summary["forces"]["yaw_Nm"])
