"""Validation tests for the laminar flat-plate (Blasius) case (#1167).

ALWAYS (no OpenFOAM): the analytical Blasius references return known values and
the case builder produces a structurally valid case directory.

CONDITIONALLY (solver-capable host only): the case is solved via OpenFOAMRunner
and the extracted Cf/Cd are compared to Blasius within 5%; otherwise skipped.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.solvers.openfoam.runner import (
    OpenFOAMRunConfig,
    OpenFOAMRunner,
    OpenFOAMRunStatus,
)
from digitalmodel.solvers.openfoam.validation import (
    BLASIUS_TOLERANCE,
    FLAT_PLATE_CASE,
    FlatPlateConfig,
    blasius_cf,
    blasius_delta99,
    blasius_plate_cd,
    build_flat_plate_case,
)
from digitalmodel.solvers.openfoam.validation.flat_plate import (
    _CF_COEFF,
    _DELTA99_COEFF,
    _PLATE_CD_COEFF,
    BLASIUS_SOLVE_TOLERANCE,
    blasius_cf,
    blasius_delta99,
    extract_plate_blasius_errors,
    extract_plate_mean_cf_error,
    plate_blasius_errors,
)

from .conftest import assert_valid_case_dir, solver_capable


# --------------------------------------------------------------------------- #
#  Analytical reference functions — always run                                #
# --------------------------------------------------------------------------- #


def test_blasius_cf_known_answer() -> None:
    re_x = 1.0e5
    assert blasius_cf(re_x) == pytest.approx(_CF_COEFF / math.sqrt(re_x))
    # Spot value: 0.664 / sqrt(1e5) ~= 2.0997e-3.
    assert blasius_cf(re_x) == pytest.approx(2.0997e-3, rel=1e-3)


def test_blasius_cf_scales_inverse_sqrt() -> None:
    # Cf(4*Re) = Cf(Re) / 2.
    assert blasius_cf(4.0e5) == pytest.approx(blasius_cf(1.0e5) / 2.0)


def test_blasius_delta99_known_answer() -> None:
    x, re_x = 1.0, 1.0e5
    assert blasius_delta99(x, re_x) == pytest.approx(
        _DELTA99_COEFF * x / math.sqrt(re_x)
    )
    # 5.0 * 1.0 / sqrt(1e5) ~= 0.015811 m.
    assert blasius_delta99(x, re_x) == pytest.approx(0.0158113, rel=1e-4)


def test_blasius_plate_cd_known_answer() -> None:
    re_l = 1.0e5
    assert blasius_plate_cd(re_l) == pytest.approx(_PLATE_CD_COEFF / math.sqrt(re_l))


@pytest.mark.parametrize("bad", [0.0, -1.0])
def test_reference_functions_reject_nonpositive(bad: float) -> None:
    with pytest.raises(ValueError):
        blasius_cf(bad)
    with pytest.raises(ValueError):
        blasius_delta99(1.0, bad)
    with pytest.raises(ValueError):
        blasius_plate_cd(bad)


def test_validation_case_reference_and_tolerance() -> None:
    assert FLAT_PLATE_CASE.tolerance == BLASIUS_TOLERANCE
    # An exact reference value is trivially within tolerance.
    assert FLAT_PLATE_CASE.within_tolerance(
        "cf_at_re_1e5", FLAT_PLATE_CASE.reference["cf_at_re_1e5"]
    )
    # A 6% deviation fails the 5% gate.
    measured = FLAT_PLATE_CASE.reference["cf_at_re_1e5"] * 1.06
    assert not FLAT_PLATE_CASE.within_tolerance("cf_at_re_1e5", measured)


# --------------------------------------------------------------------------- #
#  Config consistency — always run                                            #
# --------------------------------------------------------------------------- #


def test_config_velocity_is_self_consistent() -> None:
    cfg = FlatPlateConfig(re_l=1.0e5, plate_length=1.0, nu=1.0e-6)
    # U = Re_L * nu / L.
    assert cfg.free_stream_velocity == pytest.approx(0.1)
    # Re_x at the trailing edge recovers re_l.
    assert cfg.reynolds_at(cfg.plate_length) == pytest.approx(cfg.re_l)


# --------------------------------------------------------------------------- #
#  Case builder — always run (no OpenFOAM needed)                             #
# --------------------------------------------------------------------------- #


def test_build_produces_valid_case_dir(tmp_path) -> None:
    case_dir = build_flat_plate_case(FlatPlateConfig(), parent_dir=tmp_path)
    assert_valid_case_dir(case_dir)
    # simpleFoam (single-phase, steady) + laminar closure.
    control = (case_dir / "system" / "controlDict").read_text()
    assert "simpleFoam" in control
    turb = (case_dir / "constant" / "turbulenceProperties").read_text()
    assert "laminar" in turb


# --------------------------------------------------------------------------- #
#  Solve assertion — gated to solver-capable hosts                            #
# --------------------------------------------------------------------------- #


def test_flat_plate_solve_matches_blasius(tmp_path) -> None:
    """End-to-end: mesh + solve the verified case, then check the computed skin
    friction against Blasius. Gated to solver-capable hosts (skipped in dry-run
    CI). The case is the one validated in the report
    docs/api/cfd/flat-plate-blasius-verification.html (mean Cf error 4.6%)."""
    if not solver_capable(tmp_path):
        pytest.skip("OpenFOAM not available — run gated to solver-capable hosts")
    pytest.importorskip("pyvista")

    cfg = FlatPlateConfig()
    case_dir = build_flat_plate_case(cfg, parent_dir=tmp_path)
    runner = OpenFOAMRunner(OpenFOAMRunConfig(to_vtk=False))
    result = runner.run(case_dir)
    assert result.status == OpenFOAMRunStatus.COMPLETED, result.error_message

    # #1167 gate at every developed station (1500 <= Re_x <= Re_L): local
    # Cf(x) and delta99(x) within 5% of Blasius, scaled by the edge velocity.
    errors = extract_plate_blasius_errors(case_dir, cfg)
    n_developed = sum(1 for i in range(220) if (i + 0.5) * 0.1 / 220 >= 0.015)
    assert errors.n_stations == n_developed == 187
    assert errors.cf_max <= BLASIUS_SOLVE_TOLERANCE, (
        f"max local Cf error {errors.cf_max:.2%} exceeds {BLASIUS_SOLVE_TOLERANCE:.0%} "
        f"(mean {errors.cf_mean:.2%}; v2606 max 1.45%)"
    )
    assert errors.delta99_max <= BLASIUS_SOLVE_TOLERANCE, (
        f"max delta99 error {errors.delta99_max:.2%} exceeds {BLASIUS_SOLVE_TOLERANCE:.0%} "
        f"(mean {errors.delta99_mean:.2%}; v2606 max 3.09%)"
    )
    # Edge scaling may not hide a wrong outer flow: U_e within 5% of U.
    assert abs(errors.edge_velocity_ratio - 1.0).max() <= BLASIUS_SOLVE_TOLERANCE

    # Inlet-velocity mean kept as a coarse cross-check (v2606: 4.65%).
    mean_err, n = extract_plate_mean_cf_error(case_dir, cfg)
    assert n == 187
    assert mean_err <= BLASIUS_SOLVE_TOLERANCE


def test_solve_tolerance_is_the_issue_gate() -> None:
    """#1167 asks for Cf and delta99 within 5%; the solve test uses that gate."""
    assert BLASIUS_SOLVE_TOLERANCE == BLASIUS_TOLERANCE == 0.05


# --------------------------------------------------------------------------- #
#  Extractor logic on synthetic fields — always run (no OpenFOAM, no pyvista)  #
# --------------------------------------------------------------------------- #

# 220 plate faces over 0.1 m as in the builder; 187 lie at Re_x >= 1500.
_PLATE_X = [(i + 0.5) * 0.1 / 220 for i in range(220)]


def _exact_fields(edge_ratio: float = 1.0):
    """Fields that match Blasius exactly at every developed station.

    Each column holds two cells at 0.9*d and 1.1*d with u = [0.98, 1] U_e,
    so the 0.99 U_e crossing is exactly d = 5x/sqrt(Re_e); the wall shear
    gives Cf = 0.664/sqrt(Re_e) on U_e.
    """
    cfg = FlatPlateConfig()
    u_e = edge_ratio * cfg.free_stream_velocity
    tau, cx, cy, cu = [], [], [], []
    for x in _PLATE_X:
        re_e = u_e * x / cfg.nu
        tau.append(0.5 * u_e**2 * blasius_cf(re_e))
        d = blasius_delta99(x, re_e)
        cx += [x, x]
        cy += [0.9 * d, 1.1 * d]
        cu += [0.98 * u_e, u_e]
    return cfg, list(_PLATE_X), tau, cx, cy, cu


def test_exact_fields_give_zero_error_at_all_187_stations() -> None:
    cfg, px, tau, cx, cy, cu = _exact_fields(edge_ratio=1.027)
    e = plate_blasius_errors(px, tau, cx, cy, cu, cfg)
    assert e.n_stations == 187
    assert e.cf_max == pytest.approx(0.0, abs=1e-12)
    assert e.delta99_max == pytest.approx(0.0, abs=1e-12)
    assert e.edge_velocity_ratio == pytest.approx(1.027)


def test_one_local_cf_failure_is_caught_although_the_mean_passes() -> None:
    # One station 6% high: mean 6%/187 = 0.032%, max 6%.
    cfg, px, tau, cx, cy, cu = _exact_fields()
    tau[-1] *= 1.06
    e = plate_blasius_errors(px, tau, cx, cy, cu, cfg)
    assert e.cf_mean < 0.001
    assert e.cf_max == pytest.approx(0.06)
    assert e.cf_max > BLASIUS_SOLVE_TOLERANCE


def test_column_whose_first_cell_exceeds_99_percent_is_not_dropped() -> None:
    # Review counterexample: u = [1, 1] at [0.9d, 1.1d]. Interpolating from
    # the no-slip wall gives 0.99*0.9d = 0.891d, a 10.9% error.
    cfg, px, tau, cx, cy, cu = _exact_fields()
    cu[-2] = cu[-1]
    e = plate_blasius_errors(px, tau, cx, cy, cu, cfg)
    assert e.n_stations == 187
    assert e.delta99_max == pytest.approx(0.109)
    assert e.delta99_max > BLASIUS_SOLVE_TOLERANCE


def test_missing_or_invalid_column_raises() -> None:
    cfg, px, tau, cx, cy, cu = _exact_fields()
    with pytest.raises(ValueError, match="no cell column"):
        plate_blasius_errors(px, tau, cx[:-2], cy[:-2], cu[:-2], cfg)
    cu[-1] = cu[-2] = 0.0
    with pytest.raises(ValueError, match="no positive velocity"):
        plate_blasius_errors(px, tau, cx, cy, cu, cfg)


class _FakeReader:
    """Stands in for pyvista.OpenFOAMReader; records nothing on disk."""

    def __init__(self, path, fields):
        self.path, self.time_values, self._fields = path, [0.0, 800.0], fields

    def set_active_time_value(self, value):
        pass

    def enable_all_patch_arrays(self):
        pass

    def read(self):
        import numpy as np
        from types import SimpleNamespace as NS

        _, px, tau, cx, cy, cu = self._fields
        plate_pts = np.column_stack([px, np.zeros(len(px)), np.zeros(len(px))])
        wss = np.column_stack([tau, np.zeros(len(tau)), np.zeros(len(tau))])
        cell_pts = np.column_stack([cx, cy, np.zeros(len(cx))])
        vel = np.column_stack([cu, np.zeros(len(cu)), np.zeros(len(cu))])
        plate = NS(cell_centers=lambda: NS(points=plate_pts, cell_data={"wallShearStress": wss}))
        internal = NS(cell_centers=lambda: NS(points=cell_pts, cell_data={"U": vel}))
        return {"boundary": {"plate": plate}, "internalMesh": internal}


@pytest.fixture
def fake_pyvista(monkeypatch):
    import sys
    from types import SimpleNamespace as NS

    fields = _exact_fields()
    monkeypatch.setitem(
        sys.modules, "pyvista", NS(OpenFOAMReader=lambda path: _FakeReader(path, fields))
    )
    return fields


@pytest.mark.parametrize(
    "extract", [extract_plate_blasius_errors, extract_plate_mean_cf_error]
)
def test_readers_keep_an_existing_marker_file(tmp_path, fake_pyvista, extract) -> None:
    marker = tmp_path / "fp.foam"
    marker.write_text("keep")
    extract(tmp_path, FlatPlateConfig())
    assert marker.read_text() == "keep"


def test_reader_creates_the_marker_when_absent(tmp_path, fake_pyvista) -> None:
    e = extract_plate_blasius_errors(tmp_path, FlatPlateConfig())
    assert (tmp_path / "fp.foam").read_text() == ""
    assert e.n_stations == 187
