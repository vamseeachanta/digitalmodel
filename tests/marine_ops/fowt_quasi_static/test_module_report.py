# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Hand checks and rebuild contract of the fowt_quasi_static module report (#3318)."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[3]
REPORT = ROOT / "docs/reports/modules/fowt_quasi_static"
BASIS = ROOT / "docs/domains/orcaflex/wind/fowt-volturnus/basis.yml"


def _builder():
    spec = importlib.util.spec_from_file_location("fowt_module_report", REPORT / "build_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_grounded_solver_refuses_lift_off():
    from digitalmodel.marine_ops.fowt_quasi_static.mooring import grounded_horizontal_tension

    # Irvine: at lift-off s = L. The anchor tangent is horizontal.
    a = (850**2 - 186**2) / (2 * 186)
    limit = a * math.acosh(1 + 186 / a)
    assert limit == pytest.approx(822.601, abs=0.001)
    assert grounded_horizontal_tension(limit, 186, 850, 5846) == pytest.approx(5846 * a)
    with pytest.raises(ValueError, match="fully suspended"):
        grounded_horizontal_tension(825, 186, 850, 5846)


def test_grounded_solver_at_and_just_beyond_lift_off():
    from digitalmodel.marine_ops.fowt_quasi_static.mooring import grounded_horizontal_tension

    # L = 300, z = 100 gives a = (90000 - 10000) / 200 = 400 m.
    span = 400 * math.acosh(1.25)
    args = (np.int32(100), np.int32(300), np.int32(5846))
    assert grounded_horizontal_tension(span, *args) == 2_338_400
    assert grounded_horizontal_tension(span - 1e-6, *args) < 2_338_400
    with pytest.raises(ValueError, match="fully suspended"):
        grounded_horizontal_tension(math.nextafter(span, math.inf), *args)


def test_grounded_solver_requires_positive_real_inputs():
    from digitalmodel.marine_ops.fowt_quasi_static.mooring import grounded_horizontal_tension

    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, 0, -1,
                np.timedelta64(1, "ns"), np.datetime64("2026-01-01"), 1j, "1", "bad"):
        for name in ("weight", "rise", "distance", "length"):
            inputs = dict(distance=813, rise=186, length=850, weight=5846)
            inputs[name] = bad
            with pytest.raises((TypeError, ValueError), match=name):
                grounded_horizontal_tension(**inputs)


def test_integer_force_rao_preserves_spectral_energy():
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics

    omega = np.linspace(0.5, 1, 20001)
    force = np.full(omega.shape, 70000, dtype=np.int32)
    stats = wave_statistics(omega, force, np.full_like(omega, 2), 10800)
    # Unit area under the spectrum, m2/m0 = (1 - 0.5**3) / (3 * 0.5).
    cycles = 10800 * math.sqrt(7 / 12) / (2 * math.pi)
    assert stats["rms"] == pytest.approx(70000)
    assert stats["maximum"] == pytest.approx(70000 * math.sqrt(2 * math.log(cycles)))


def test_fixed_draft_reaction_opposes_vertical_resultant(record):
    # Table 5 uses upward positive. Equilibrium requires the opposite reaction.
    assert record["hydrostatics"]["vertical_imbalance_n"] == pytest.approx(-1.72245e6)
    summary = _builder().build(record).split('id="section-2"')[0]
    assert "downward resultant" in summary and "upward reaction" in summary
    assert 'data-scale="-1e-06">1.72245</span> MN' in summary


def test_grounded_catenary_against_hand_closed_form():
    # Irvine (1981): s = sqrt(z^2 + 2az), x_s = a*acosh(1 + z/a), L - X = s - x_s.
    # a = 1000 m, z = 186 m, L = 850 m: s = sqrt(406596) = 637.6488 m,
    # x_s = 1000*acosh(1.186) = 600.8393 m, X = 850 - 637.6488 + 600.8393 = 813.1905 m.
    # With w = 5846 N/m the horizontal tension is H = w*a = 5,846,000 N.
    from digitalmodel.marine_ops.fowt_quasi_static.mooring import grounded_horizontal_tension
    assert math.sqrt(186.0**2 + 2 * 1000 * 186.0) == pytest.approx(637.6488, abs=1e-4)
    assert 1000 * math.acosh(1.186) == pytest.approx(600.8393, abs=1e-4)
    tension = grounded_horizontal_tension(813.1905264704194, 186.0, 850.0, 5846.0)
    assert tension == pytest.approx(5_846_000.0, rel=1e-6)


def test_narrow_band_statistics_against_hand_moments():
    # Unit RAO, constant density 2 m^2 s/rad on 0.5..1.0 rad/s:
    # m0 = 2*0.5 = 1 m^2, m2 = 2*(1 - 0.125)/3 = 0.583333 m^2/s^2,
    # N = 10800/(2*pi*sqrt(1/0.583333)) = 1312.81, max = sqrt(2*ln N) = 3.78944 m.
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    omega = np.linspace(0.5, 1.0, 20001)
    stats = wave_statistics(omega, np.ones_like(omega), np.full_like(omega, 2.0), 10800.0)
    assert stats["m0"] == pytest.approx(1.0, rel=1e-9)
    assert stats["m2"] == pytest.approx(0.5833333, rel=1e-6)
    assert stats["rms"] == pytest.approx(1.0, rel=1e-9)
    assert stats["significant"] == pytest.approx(2.0, rel=1e-9)
    assert stats["maximum"] == pytest.approx(3.78944, rel=1e-5)


def test_jonswap_zeroth_moment_is_hs_squared_over_sixteen_for_peaked_sea():
    # Full-axis normalisation: m0 = Hs^2/16 = 10.7^2/16 = 7.155625 m^2 for gamma = 2.75.
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum
    omega = np.linspace(1e-3, 40.0, 400001)
    density = spectrum(omega, 10.7, 14.2, 2.75)
    trapezoid = getattr(np, "trapezoid", None) or np.trapz
    assert trapezoid(density, omega) == pytest.approx(7.155625, rel=1e-4)


def test_rigid_body_mass_matrix_coupling_terms():
    # Rigid body about the origin: M[0,4] = m*z_G, M[1,3] = -m*z_G, M[2,3] = m*y_G.
    from digitalmodel.marine_ops.fowt_quasi_static.basis import aggregate
    from digitalmodel.marine_ops.fowt_quasi_static.response import mass_matrix
    basis = yaml.safe_load(BASIS.read_text())
    reading = basis["system"]["adopted_reading"]
    data = aggregate(basis, reading)
    matrix = mass_matrix(basis, reading)
    mass, z_g = data["mass"], data["cg"][2]
    assert matrix[0, 4] == pytest.approx(mass * z_g, rel=1e-12)
    assert matrix[1, 3] == pytest.approx(-mass * z_g, rel=1e-12)
    assert matrix[2, 3] == pytest.approx(0.0, abs=1e-6)  # y_G set to zero by symmetry
    np.testing.assert_allclose(matrix, matrix.T, rtol=0, atol=1e-6)


def test_submerged_volume_against_independent_polygon_union():
    # Cross-check: plan area from a shapely union of 4096-segment circles and the
    # pontoon rectangles; V = h_p*A_union + (T - h_p)*A_columns.
    from shapely import affinity
    from shapely.geometry import Point, box
    from shapely.ops import unary_union

    from digitalmodel.marine_ops.fowt_quasi_static.geometry import analytical_volume
    basis = yaml.safe_load(BASIS.read_text())
    g = {k: v["value"] for k, v in basis["geometry"].items() if isinstance(v, dict)}
    centres = [(0.0, 0.0, g["central_column_diameter"] / 2)] + [
        (g["outer_column_radius"] * math.cos(math.radians(a)),
         g["outer_column_radius"] * math.sin(math.radians(a)), g["outer_column_diameter"] / 2)
        for a in g["column_azimuths"]]
    circles = [Point(x, y).buffer(r, quad_segs=1024) for x, y, r in centres]
    arms = [affinity.rotate(box(0, -g["pontoon_width"] / 2, g["outer_column_radius"],
                                g["pontoon_width"] / 2), a, origin=(0, 0))
            for a in g["column_azimuths"]]
    union_area = unary_union(circles + arms).area
    column_area = sum(math.pi * r * r for *_, r in centres)
    expected = g["pontoon_height"] * union_area + (g["draft"] - g["pontoon_height"]) * column_area
    assert analytical_volume(basis) == pytest.approx(expected, rel=1e-5)


@pytest.fixture(scope="module")
def record():
    pytest.importorskip("moorpy")  # fowt extra; its domain gate installs it
    return _builder().calculate()


def test_report_record_matches_published_comparators(record):
    # Allen et al. (2020) Table 6: pretension 2437 kN; Table 2: displacement 20206 m^3.
    assert record["published"]["pretension"]["value"] == 2_437_000.0
    for difference in record["mooring"]["pretension_difference_percent"]:
        assert abs(difference) < 0.1
    assert abs(record["hydrostatics"]["volume_difference_percent"]) < 0.01
    # Conservation: the vertical imbalance is buoyancy - weight + mooring vertical.
    h = record["hydrostatics"]
    assert h["vertical_imbalance_n"] == pytest.approx(
        h["buoyancy_n"] - h["weight_n"] + h["mooring_vertical_n"], rel=1e-4)
    intact = record["mooring"]["cases"]["intact"]
    assert intact["offset_m"][0] > 0 and intact["horizontal_residual_within_1_n"]
    assert intact["offset_m"][1] == 0.0  # 0 degree heading: no sway by symmetry
    assert max(line["utilisation"] for line in intact["lines"]) < 1.0
    damaged = record["mooring"]["cases"]["line_1_removed"]
    assert damaged["horizontal_residual_within_1_n"]
    assert damaged["offset_m"][0] > record["mooring"]["anchor_x_m"][1]
    # The published mass balances buoyancy less mooring load (Allen et al. 2020, Table 1).
    assert abs(h["balancing_mass_difference_percent"]) < 0.05


def test_committed_report_rebuilds_byte_identical(record, tmp_path):
    _builder().write(tmp_path)
    for name in ("index.html", "results.json", "changes.json", "manifest.json"):
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_deliverables_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for name, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest, name
