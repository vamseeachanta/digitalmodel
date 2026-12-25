"""PRO-05 fail-closed regressions for parametric hull analysis (HL group).

ABOUTME: Each test pins a HIGH finding from issue #4979 (HL-01, HL-02,
HL-05, HL-06): invalid or missing inputs raise or are marked not evaluated
instead of producing a plausible-looking zero or stationary result.
"""

from __future__ import annotations

from types import SimpleNamespace

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    correct_rao_for_speed,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
    BankSlopeType,
    SweepConfig,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.shallow_water import (
    pianc_bank_suction_force,
)

NAN = float("nan")
_DOFS = ["surge", "sway", "heave", "roll", "pitch", "yaw"]


# ---------------------------------------------------------------------------
# HL-01: PIANC bank suction force
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "kwargs",
    [
        {},  # beam and vessel_length omitted (previous 1 m defaults)
        {"beam": 0.0, "vessel_length": 250.0},
        {"beam": NAN, "vessel_length": 250.0},
        {"beam": 40.0, "vessel_length": 250.0, "bank_clearance": -60.0},
        {"beam": 40.0, "vessel_length": 250.0, "bank_clearance": 10.0},
        {"beam": 40.0, "vessel_length": 250.0, "water_depth": NAN},
        {"beam": 40.0, "vessel_length": NAN},
    ],
)
def test_hl01_bank_suction_invalid_geometry_raises(kwargs):
    args = {
        "speed_ms": 5.0,
        "water_depth": 15.0,
        "midship_area": 384.0,
        "bank_clearance": 60.0,
        "slope": BankSlopeType.STEEP,
    }
    args.update(kwargs)
    with pytest.raises((TypeError, ValueError)):
        pianc_bank_suction_force(**args)
    # Valid geometry: 65062 N/m per unit length; no force in N or moment
    # is computed without a sourced distribution (#6246, #6681).
    result = pianc_bank_suction_force(
        5.0, 15.0, 384.0, 60.0, BankSlopeType.STEEP, beam=40.0, vessel_length=250.0
    )
    assert result.lateral_force_per_length_N_per_m == pytest.approx(65062, rel=1e-3)
    assert math.isnan(result.lateral_force_N)
    assert math.isnan(result.yaw_moment_Nm)


# ---------------------------------------------------------------------------
# HL-02: forward-speed RAO remap
# ---------------------------------------------------------------------------


def _rao(n_omega: int = 40) -> SimpleNamespace:
    omegas = np.linspace(0.2, 2.0, n_omega)
    return SimpleNamespace(
        omegas=omegas,
        headings=np.deg2rad([0.0, 90.0, 180.0]),
        rao_amplitude=np.ones((n_omega, 3, 6)),
        rao_phase=np.zeros((n_omega, 3, 6)),
        dof_names=_DOFS,
    )


def test_hl02_missing_rao_data_raises():
    empty = SimpleNamespace(
        omegas=None, headings=None, rao_amplitude=None, rao_phase=None, dof_names=None
    )
    with pytest.raises(ValueError):
        correct_rao_for_speed(empty, forward_speed=8.0)


def test_hl02_unmapped_encounter_band_is_not_zero_response():
    out = correct_rao_for_speed(_rao(), forward_speed=8.0)
    amp = out.rao_amplitude
    # Unit input RAOs: no output point may be a fabricated zero response.
    assert not np.any(amp == 0.0)
    # Unmapped points are NaN and marked invalid in the coverage mask.
    mask = out.encounter_valid_mask
    assert mask.shape == amp.shape[:2]
    assert np.all(np.isnan(amp[~mask]))
    np.testing.assert_allclose(amp[mask], 1.0)
    # Following seas (0 rad) cover only part of the shared grid at 8 m/s.
    assert not mask[:, 0].all()


# ---------------------------------------------------------------------------
# HL-05 / HL-06: parametric sweep
# ---------------------------------------------------------------------------


def _catalog():
    from digitalmodel.hydrodynamics.hull_library.catalog import HullCatalog
    from digitalmodel.hydrodynamics.hull_library.profile_schema import (
        HullProfile,
        HullStation,
        HullType,
    )

    profile = HullProfile(
        name="base",
        hull_type=HullType.BARGE,
        stations=[
            HullStation(x_position=x, waterline_offsets=[(0, 5), (10, 5)])
            for x in (0, 50, 100)
        ],
        length_bp=100,
        beam=10,
        draft=5,
        depth=10,
        source="pro05 synthetic",
    )
    cat = HullCatalog()
    cat.register_hull(profile)
    return cat


def _stub_solver(monkeypatch, rao_factory):
    import digitalmodel.hydrodynamics.capytaine as cap

    calls: dict = {"bem": 0}

    def fake_bem(body, waves, solver, compute_hydrostatics=True):
        calls["bem"] += 1
        return object()

    monkeypatch.setattr(cap, "run_bem_analysis", fake_bem, raising=False)
    monkeypatch.setattr(cap, "compute_rao", lambda bem: rao_factory(), raising=False)
    return calls


def test_hl05_forward_speed_sweep_is_not_labelled_as_speed_corrected(
    monkeypatch, tmp_path
):
    from digitalmodel.hydrodynamics.capytaine.models import RAOResult
    from digitalmodel.hydrodynamics.parametric_hull_analysis.sweep import (
        run_parametric_sweep,
    )

    omegas = np.array([0.5, 1.0])

    def rao():
        return RAOResult(
            rao_amplitude=np.ones((2, 1, 6)),
            rao_phase=np.zeros((2, 1, 6)),
            omegas=omegas,
            headings=np.array([0.0]),
            dof_names=_DOFS,
        )

    _stub_solver(monkeypatch, rao)
    cfg = SweepConfig(base_hull_id="base", forward_speed_ms=6.0, target_panels=200)
    with pytest.raises((NotImplementedError, ValueError)):
        run_parametric_sweep(cfg, _catalog(), tmp_path)


def test_hl06_missing_solver_rao_is_not_stored_as_zero(monkeypatch, tmp_path):
    from digitalmodel.hydrodynamics.capytaine.models import RAOResult
    from digitalmodel.hydrodynamics.parametric_hull_analysis.sweep import (
        run_parametric_sweep,
    )

    def rao():
        return RAOResult(
            rao_amplitude=None,
            rao_phase=None,
            omegas=np.array([0.5]),
            headings=np.array([0.0]),
        )

    _stub_solver(monkeypatch, rao)
    cfg = SweepConfig(base_hull_id="base", target_panels=200)
    with pytest.raises(ValueError, match="rao_amplitude"):
        run_parametric_sweep(cfg, _catalog(), tmp_path)
    assert not (tmp_path / "rao_database.parquet").exists()
