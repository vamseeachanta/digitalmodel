"""Resolver vessel mass against the built-in hull set (#6747, PR #6853).

Built-in displacements come from an assumed block coefficient, so the resolver
scales that Cb to the target: mass = Cb * rho * L * B * T of the target, never
above the target's own box. A semi-submersible has no Cb (its L x B x T box
encloses open water), so a semi match without a supplied displacement or Cb
raises instead of falling back to the 0.65 box estimate.

Hand values (rho = 1025 kg/m^3):
- 95 x 17 x 5.0 -> FST-100, Cb 0.85: 0.85 * 1025 * 8075 = 7,035,343.75 kg
  (the unscaled record, 8,625,375 kg, is above the 8,276,875 kg box).
- 48 x 11.5 x 1.9 -> BOX-50, Cb 1.0: 1025 * 1048.8 = 1,075,020 kg.
- 40 x 10 x 1.5 -> BOX-50, Cb 1.0: 1025 * 600 = 615,000 kg.
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.assumption_ledger import (
    AssumptionSource,
)
from digitalmodel.hydrodynamics.diffraction.resolver import (
    MissingInertiaError,
    PrincipalDimensions,
    ResolverInputs,
    resolve,
)


def _mesh(tmp_path: Path) -> str:
    path = tmp_path / "box.gdf"
    path.write_text(
        "# box\n1.0 9.80665\n0 0\n2\n"
        "0 0 -2\n10 0 -2\n10 4 -2\n0 4 -2\n0 0 0\n10 0 0\n10 4 0\n0 4 0\n",
        encoding="utf-8",
    )
    return str(path)


def _resolve(tmp_path, mode="free_floating", **dims):
    return resolve(
        "ship_raos",
        ResolverInputs(
            estimate_inertia=True,
            mesh_file=_mesh(tmp_path),
            water_depth=500.0,
            inertia_mode=mode,
            dimensions=PrincipalDimensions(**dims),
        ),
    )


def _mass_record(ledger):
    return next(r for r in ledger if r.field == "vessel.inertia.mass")


@pytest.mark.parametrize(
    "loa, beam, draft, expected_kg",
    [
        (95.0, 17.0, 5.0, 7_035_343.75),
        (48.0, 11.5, 1.9, 1_075_020.0),
        (40.0, 10.0, 1.5, 615_000.0),
        (100.0, 18.0, 5.5, 8_625_375.0),
    ],
)
def test_builtin_mass_scales_assumed_cb_to_target(tmp_path, loa, beam, draft, expected_kg):
    spec, ledger = _resolve(tmp_path, loa=loa, beam=beam, draft=draft)
    mass = spec.vessel.inertia.mass
    assert mass == pytest.approx(expected_kg, rel=1e-12)
    assert mass <= 1025.0 * loa * beam * draft * (1 + 1e-12)
    rec = _mass_record(ledger)
    assert rec.source == AssumptionSource.DATABASE_LOOKUP
    assert "assumed Cb" in rec.basis


def test_builtin_mass_never_exceeds_target_box(tmp_path):
    rng = np.random.default_rng(6853)
    from digitalmodel.hydrodynamics.hull_library.lookup import _BUILTIN_DIMENSIONS

    for hull_id, L, B, T in _BUILTIN_DIMENSIONS:
        if hull_id.startswith("SEMI"):
            continue
        for _ in range(5):
            loa = float(L + rng.uniform(-30, 30))
            beam = float(max(1.0, B + rng.uniform(-6, 6)))
            draft = float(max(0.5, T + rng.uniform(-2, 2)))
            try:
                spec, _ = _resolve(tmp_path, loa=max(5.0, loa), beam=beam, draft=draft)
            except MissingInertiaError:
                continue
            box = 1025.0 * max(5.0, loa) * beam * draft
            assert spec.vessel.inertia.mass <= box * (1 + 1e-12)


def test_semi_match_without_displacement_raises(tmp_path):
    with pytest.raises(MissingInertiaError, match="SEMI-100"):
        _resolve(tmp_path, loa=100.0, beam=80.0, draft=22.0)
    with pytest.raises(MissingInertiaError, match="semi-submersible"):
        _resolve(tmp_path, mode="explicit", loa=110.0, beam=78.0, draft=21.0)


def test_semi_match_uses_supplied_displacement(tmp_path):
    spec, ledger = _resolve(
        tmp_path, loa=100.0, beam=80.0, draft=22.0, displacement_t=50_000.0
    )
    assert spec.vessel.inertia.mass == 50_000_000.0
    # A supplied value is not an assumption, so the ledger does not list it.
    assert not any(r.field == "vessel.inertia.mass" for r in ledger)


def test_semi_match_uses_supplied_block_coefficient(tmp_path):
    # 0.3 * 1025 * 100 * 80 * 22 = 54,120,000 kg
    spec, _ = _resolve(tmp_path, loa=100.0, beam=80.0, draft=22.0, block_coefficient=0.3)
    assert spec.vessel.inertia.mass == pytest.approx(54_120_000.0, rel=1e-12)


def test_supplied_displacement_beats_lookup(tmp_path):
    """FST-100 dimensions with a user 8,000 t: the mass is 8,000 t, not the record's."""
    spec, ledger = _resolve(tmp_path, loa=100.0, beam=18.0, draft=5.5, displacement_t=8000.0)
    assert spec.vessel.inertia.mass == 8_000_000.0
    assert not any(r.field == "vessel.inertia.mass" for r in ledger)
    # The lookup still ran and still validates the supplied displacement.
    assert any(r.field == "vessel.hull_lookup" for r in ledger)


@pytest.mark.parametrize("bad", [math.nan, 0.0, -1.0])
def test_bad_supplied_displacement_rejected(tmp_path, bad):
    with pytest.raises(ValueError):
        _resolve(tmp_path, loa=100.0, beam=18.0, draft=5.5, displacement_t=bad)


def test_supplied_displacement_above_box_rejected(tmp_path):
    # Box of 100 x 18 x 5.5 in seawater: 10,147.5 t.
    with pytest.raises(ValueError, match="exceeds"):
        _resolve(tmp_path, loa=100.0, beam=18.0, draft=5.5, displacement_t=10_148.0)


def test_numpy_integer_dimensions(tmp_path):
    spec, _ = _resolve(
        tmp_path, loa=np.int32(100), beam=np.int32(18), draft=np.float64(5.5)
    )
    assert spec.vessel.inertia.mass == pytest.approx(8_625_375.0, rel=1e-12)
