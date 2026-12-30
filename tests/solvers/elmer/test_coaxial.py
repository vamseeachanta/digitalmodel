"""Elmer concentric-cylinder check against the closed-form Laplace solution."""

import datetime
import math
import sys
from pathlib import Path
from unittest.mock import Mock

import numpy as np
import pytest

from digitalmodel.solvers.elmer import coaxial
from digitalmodel.solvers.elmer.coaxial import (
    coaxial_current_density,
    coaxial_current_per_length,
    coaxial_potential,
    elmer_available,
    solve_coaxial,
)

# r_i = 0.1 m, r_o = 1.0 m, V_i = 1 V, V_o = 0 V, sigma = 4 S/m.
CASE = (0.1, 1.0, 1.0, 0.0)
SIGMA = 4.0


def test_closed_form_values_by_hand():
    # V = 1 - ln(r/0.1)/ln(10): 1 at r_i, 0.5 at sqrt(0.1) m, 0 at r_o.
    radii = [0.1, math.sqrt(0.1), 1.0]
    assert coaxial_potential(radii, *CASE) == pytest.approx([1.0, 0.5, 0.0], abs=1e-12)
    # J_r(1 m) = 4 / ln(10) = 1.737177927 A/m^2; ten times that at r_i.
    j = coaxial_current_density([0.1, 1.0], *CASE, SIGMA)
    assert j == pytest.approx([17.37177927, 1.737177927], rel=1e-9)
    # I' = 2 pi 4 / ln(10) = 10.91501083 A/m, equal to 2 pi r J_r at every r.
    assert coaxial_current_per_length(*CASE, SIGMA) == pytest.approx(10.91501083, rel=1e-9)
    assert 2 * math.pi * 0.1 * j[0] == pytest.approx(10.91501083, rel=1e-9)


def test_numpy_integer_and_empty_inputs():
    r = np.array([1, 2], dtype=np.int32)
    v = coaxial_potential(r, np.int32(1), np.int64(2), np.int32(5), 0)
    assert v == pytest.approx([5.0, 0.0])
    assert coaxial_potential([], *CASE).size == 0


BAD_SCALARS = [
    math.nan, math.inf, True, np.bool_(False), None, 1 + 0j, "1.0",
    datetime.timedelta(1), datetime.datetime(2026, 1, 1),
]


@pytest.mark.parametrize("bad", BAD_SCALARS)
@pytest.mark.parametrize("slot", range(5))
def test_every_scalar_input_refuses_bad_values(bad, slot):
    args = [*CASE, SIGMA]
    args[slot] = bad
    with pytest.raises((TypeError, ValueError)):
        coaxial_current_density(0.5, *args)
    if slot < 4:
        with pytest.raises((TypeError, ValueError)):
            coaxial_potential(0.5, *args[:4])


@pytest.mark.parametrize("bad", [
    [0.5, math.nan], [0.5, True], [0.5, None], [0.5 + 1j], ["0.5"],
    np.array([1], dtype="timedelta64[s]"), np.ma.masked_array([0.5, 0.6], mask=[0, 1]),
    [0.05], [1.5],
])
def test_radii_refuse_bad_or_out_of_range_values(bad):
    with pytest.raises((TypeError, ValueError)):
        coaxial_potential(bad, *CASE)
    with pytest.raises((TypeError, ValueError)):
        coaxial_current_density(bad, *CASE, SIGMA)


@pytest.mark.parametrize("r_i, r_o, sigma", [(1.0, 1.0, 4.0), (2.0, 1.0, 4.0),
                                             (0.0, 1.0, 4.0), (0.1, 1.0, 0.0),
                                             (0.1, 1.0, -4.0)])
def test_domain_limits(r_i, r_o, sigma):
    with pytest.raises(ValueError):
        coaxial_current_per_length(r_i, r_o, 1.0, 0.0, sigma)


@pytest.mark.parametrize("kwargs", [
    {"mesh_size": 0.2}, {"mesh_size": 0.0}, {"mesh_size": math.nan},
    {"mesh_size": True}, {"divisions": True}, {"divisions": 2.0},
    {"divisions": 0}, {"conductivity": None},
])
def test_solver_refuses_bad_inputs_before_running(kwargs, tmp_path):
    args = dict(conductivity=SIGMA, workdir=tmp_path, mesh_size=0.02, divisions=10)
    args.update(kwargs)
    with pytest.raises((TypeError, ValueError)):
        solve_coaxial(*CASE, **args)
    assert not any(tmp_path.iterdir())


@pytest.mark.skipif(not elmer_available(), reason="Elmer FEM or gmsh not installed")
def test_elmer_matches_closed_form_within_two_percent(tmp_path):
    result = solve_coaxial(*CASE, SIGMA, tmp_path, mesh_size=0.02, divisions=20)
    r = result["r"]
    assert r[0] == pytest.approx(0.1) and r[-1] == pytest.approx(1.0) and r.size == 21
    exact_v = coaxial_potential(r, *CASE)
    # Potential error relative to the 1 V drop.
    assert np.max(np.abs(result["potential"] - exact_v)) < 0.02 * 1.0
    # Interior current density; the electrode nodes carry gradient-averaging error.
    exact_j = coaxial_current_density(r[1:-1], *CASE, SIGMA)
    assert np.max(np.abs(result["current_density"][1:-1] / exact_j - 1)) < 0.02
    exact_i = coaxial_current_per_length(*CASE, SIGMA)
    assert result["current_per_length"] == pytest.approx(exact_i, rel=0.02)


# Inputs the scalar guards accept but whose ln(r_o/r_i), V_o - V_i or
# sigma (V_i - V_o) overflow a float; before the fix these returned 0.0 or NaN.
@pytest.mark.parametrize("call", [
    lambda: coaxial_current_per_length(5e-324, 1.0, 1, 0, 4),
    lambda: coaxial_current_per_length(0.1, 1e308, 1, 0, 4),
    lambda: coaxial_current_per_length(0.1, 1.0, 1, 0, 1e308),
    lambda: coaxial_current_per_length(0.1, 1.0, 1e308, -1e308, 4),
    lambda: coaxial_current_density(0.5, 1e-300, 1e10, 1, 0, 4),
    lambda: coaxial_current_density(0.1, 0.1, 1.0, 1, 0, 1e308),
    lambda: coaxial_potential([0.5, 1.0], 5e-324, 1.0, 1, 0),
    lambda: coaxial_potential([0.5, 1e308], 0.1, 1e308, 1, 0),
    lambda: coaxial_potential([0.1, 1.0], 0.1, 1.0, 1e308, -1e308),
    lambda: solve_coaxial(5e-324, 1.0, 1, 0, 4, "unused", 5e-324),
])
def test_overflowing_inputs_are_refused(call):
    with pytest.raises(ValueError, match="fit in a float"):
        call()


def test_large_but_representable_values_stay_finite():
    # V span 1e308 V with ln(r_o/r_i) = 700: V = V_i + span * fraction, no overflow.
    r_o = 0.1 * math.exp(700.0)
    v = coaxial_potential([0.1, 0.1 * math.exp(350.0), r_o], 0.1, r_o, 1e308, 0.0)
    assert v == pytest.approx([1e308, 0.5e308, 0.0], rel=1e-12)
    # Smallest gap: r_o = nextafter(r_i); I' = 2 pi 4 / ln(1 + 2.22e-16) = 1.13e17 A/m.
    r_o = np.nextafter(1.0, 2.0)
    assert coaxial_current_per_length(1.0, r_o, 1, 0, 4) == pytest.approx(
        2 * math.pi * 4 / math.log1p(2.0**-52), rel=1e-12)


# r * ln(r_o / r_i) overflowing (or going subnormal) gave a silent wrong J.
def test_current_density_survives_extreme_radius_products():
    ln_big = math.log(1e308)  # ln(1e308 / 1) = 709.196...
    assert coaxial_current_density(1e308, 1.0, 1e308, 1e300, 0.0, 1e8) == pytest.approx(
        1.0 / ln_big, rel=1e-12)  # 1e308 / (1e308 * 709.196) = 1.41004702e-3 A/m^2
    j = coaxial_current_density([1.0, 1e308], 1.0, 1e308, 1e300, 0.0, 1e8)
    assert j == pytest.approx([1e308 / ln_big, 1.0 / ln_big], rel=1e-12)
    assert coaxial_current_density(1e308, 1.0, 1e308, 1.0, 0.0, 4.0) == pytest.approx(
        4.0 / ln_big / 1e308, rel=1e-10, abs=0)  # 5.64e-311, subnormal
    # r_i = 2**-1074, r_o = 3 r_i: J = 1e-300 / (2**-1074 ln 3) = 1.8423e23 A/m^2.
    assert coaxial_current_density(5e-324, 5e-324, 1.5e-323, 1e-300, 0.0, 1.0) == pytest.approx(
        math.ldexp(1e-300, 1074) / math.log(3.0), rel=1e-12)


# 2 pi sigma (V_i - V_o) overflowed before the division although I' fits.
@pytest.mark.parametrize("args, ln_ratio", [
    ((1e-3, 1.0, 1e308, 0.0, 1.0), math.log(1e3)),    # 9.09584236e307 A/m
    ((1e-3, 1.0, 1.0, 0.0, 1e308), math.log(1e3)),    # 9.09584236e307 A/m
    ((1e-10, 1.0, 1e308, 0.0, 1.0), math.log(1e10)),  # 2.72875271e307 A/m
])
def test_current_per_length_in_range_is_returned(args, ln_ratio):
    assert coaxial_current_per_length(*args) == pytest.approx(
        1e308 * (2 * math.pi / ln_ratio), rel=1e-12)


# r_o = nextafter(r_i): r_o / r_i rounds to 1 + 2**-52 for every r_i, but the
# true ratio is 1 + ulp(r_i) / r_i; the old I' was off by up to a factor of 2.
@pytest.mark.parametrize("r_i", [0.1, 1.5, 1.9999999999999998, 0.02])
def test_smallest_gap_uses_the_exact_ratio(r_i):
    r_o = np.nextafter(r_i, np.inf)
    gap = float(r_o - r_i)  # exact (Sterbenz)
    assert coaxial_current_per_length(r_i, r_o, 1, 0, 4) == pytest.approx(
        2 * math.pi * 4 / math.log1p(gap / r_i), rel=1e-12)
    assert coaxial_current_density(r_i, r_i, r_o, 1, 0, 4) == pytest.approx(
        4 / (r_i * math.log1p(gap / r_i)), rel=1e-12)
    # Two steps carry half the span at the intermediate radius, except
    # across 2.0 where the second step doubles and two thirds remain.
    r_o2 = np.nextafter(r_o, np.inf)
    v = coaxial_potential([r_i, r_o, r_o2], r_i, r_o2, 1.0, 0.0)
    exact_mid = 1 - math.log1p(gap / r_i) / math.log1p(float(r_o2 - r_i) / r_i)
    assert v == pytest.approx([1.0, exact_mid, 0.0], abs=1e-12)
    if r_o == 2.0:
        assert v[1] == pytest.approx(2 / 3, abs=1e-15)


# pytest.approx adds abs=1e-12 unless told otherwise, so tiny values use abs=0.
# sigma (V_i - V_o) below the normal range (1e-340, 1e-320) was rounded to 0 or
# to a subnormal before the frexp split, so J and I' came out 0.0 or 1e-5 low.
LN10 = math.log(10.0)  # ln(1e-299 / 1e-300)


@pytest.mark.parametrize("call, expected", [
    # J = 1e-340 / (1e-300 ln 10) = 4.342944819032518e-41 A/m^2 (old code: 0.0).
    (lambda: coaxial_current_density(1e-300, 1e-300, 1e-299, 1e-170, 0.0, 1e-170), 1e-40 / LN10),
    # J = 1e-320 / (1e-300 ln 10) = 4.342944819032518e-21 A/m^2 (old: 4.34289647e-21).
    (lambda: coaxial_current_density(1e-300, 1e-300, 1e-299, 1e-160, 0.0, 1e-160), 1e-20 / LN10),
    # I' = 2 pi 1e-320 / log1p(2**-52) = 2.8296951008113764e-304 A/m (old: 2.82966360e-304).
    (lambda: coaxial_current_per_length(1.0, np.nextafter(1.0, 2.0), 1e-160, 0.0, 1e-160),
     2 * math.pi / math.log1p(2.0**-52) * 1e-160 * 1e-160),
    # NumPy integer inputs take the same path: 2 pi 4 / ln 10 = 10.91501083 A/m.
    (lambda: coaxial_current_per_length(0.1, 1.0, np.int32(1), np.int64(0), np.int32(4)),
     2 * math.pi * 4 / LN10),
])
def test_underflowing_drive_keeps_its_value(call, expected):
    assert call() == pytest.approx(expected, rel=1e-12, abs=0)


def test_potential_preserves_small_outer_voltage_and_last_interior_point():
    # OpenStax University Physics vol. 2, §8.1. At r = 1 - 2^-53 m,
    # V = 1 + (1e20 - 1) * ln(1/r) / ln(10), evaluated at 80 digits.
    r = math.nextafter(1.0, 0.0)
    v = coaxial_potential([r, 1.0], 0.1, 1.0, 1e20, 1.0)
    assert v == pytest.approx([4822.637332766435, 1.0], rel=1e-13)
    assert isinstance(coaxial_potential(r, 0.1, 1.0, 1e20, 1.0), np.floating)


@pytest.mark.parametrize("current", [coaxial_current_density, coaxial_current_per_length])
def test_nonzero_current_below_float_range_is_not_zero(current):
    # Both 1e-400 / ln(10) and 2 pi times that are below half a float ulp at zero.
    args = (1.0, *CASE[:2]) if current is coaxial_current_density else CASE[:2]
    with pytest.raises(ValueError, match="fit in a float"):
        current(*args, -1e-200, 0, 1e-200)
    assert current(*args, 1, 1, 1e-200) == 0


def test_solver_rejects_overflowing_drive_before_meshing(tmp_path, monkeypatch):
    monkeypatch.setattr(coaxial, "elmer_available", lambda: False)
    with pytest.raises(ValueError, match="conductivity"):
        solve_coaxial(0.1, 1, 1e308, 0, 4, tmp_path, 0.02)


def test_mesh_does_not_finalize_an_existing_session(tmp_path, monkeypatch):
    gmsh = Mock()
    gmsh.isInitialized.return_value = 1
    monkeypatch.setitem(sys.modules, "gmsh", gmsh)
    with pytest.raises(RuntimeError, match="Gmsh"):
        coaxial._mesh_annulus(tmp_path / "annulus.msh", 0.1, 1, 0.02)
    gmsh.finalize.assert_not_called()


@pytest.mark.parametrize("bad", ["nan", "inf", "-inf", ""])
def test_saved_data_rejects_missing_or_nonfinite_results(tmp_path, bad):
    path = tmp_path / "scalars.dat"
    path.with_suffix(".dat.names").write_text("1: potential\n")
    path.write_text(bad + "\n")
    with pytest.raises(ValueError, match="scalars.dat"):
        coaxial._read_saved(path)


@pytest.mark.parametrize("workdir", ["", None, True, 0])
def test_invalid_workdir_is_refused_before_starting(workdir, monkeypatch):
    monkeypatch.setattr(coaxial, "elmer_available", lambda: False)
    with pytest.raises((ValueError, TypeError), match="workdir"):
        solve_coaxial(*CASE, SIGMA, workdir, 0.02)


@pytest.fixture
def saved_case(tmp_path, monkeypatch):
    monkeypatch.setattr(coaxial, "elmer_available", lambda: True)
    monkeypatch.setattr(coaxial, "_mesh_annulus", Mock())
    saved = tmp_path / "saved"
    saved.mkdir()

    def run(command, *, cwd, **kwargs):
        if command[0] == "ElmerSolver":
            for path in saved.iterdir():
                (cwd / path.name).write_bytes(path.read_bytes())

    monkeypatch.setattr(coaxial.subprocess, "run", run)
    (saved / "line.dat.names").write_text(
        "1: coordinate 1\n2: potential\n3: volume current 1\n")
    (saved / "line.dat").write_text("1 0 1.737\n0.1 1 17.37\n")
    (saved / "scalars.dat.names").write_text("1: boundary sum: potential loads over bc inner\n")
    (saved / "scalars.dat").write_text("10.91503\n")
    return tmp_path


def test_saved_case_is_ordered_by_radius(saved_case):
    result = solve_coaxial(*CASE, SIGMA, saved_case, mesh_size=0.1, divisions=1)
    assert result["r"].tolist() == [0.1, 1]
    assert result["potential"].tolist() == [1, 0]
    assert result["current_density"].tolist() == [17.37, 1.737]
    assert result["current_per_length"] == 10.91503


@pytest.mark.parametrize("name, contents", [
    ("scalars.dat", "0.0\n10.91503\n"),
    ("line.dat.names", "1: coordinate 1\n0: potential\n3: volume current 1\n"),
    ("line.dat.names", "1: coordinate 1\n2: potential\n3: volume current 1\n3: potential\n"),
    ("line.dat.names", "1: coordinate 1\n3: potential\n3: volume current 1\n"),
    ("line.dat.names", ""),
    ("scalars.dat.names", ""),
    # One division must span both electrodes, 0.1 and 1 m.
    ("line.dat", "0.1 1 17.37\n0.1 1 17.37\n"),
    ("line.dat", "0.1 1 17.37\n2 0 1.737\n"),
])
def test_solver_refuses_ambiguous_saved_results(saved_case, name, contents):
    (saved_case / "saved" / name).write_text(contents)
    with pytest.raises(ValueError, match=name):
        solve_coaxial(*CASE, SIGMA, saved_case, mesh_size=0.1, divisions=1)


@pytest.mark.parametrize("missing", ["line.dat", "scalars.dat"])
def test_solver_refuses_stale_output(saved_case, missing):
    # At 8 S/m, I' = 16 pi / ln(10) = 21.83002 A/m, twice the old result.
    (saved_case / "saved" / missing).rename(saved_case / missing)
    with pytest.raises(ValueError, match=missing):
        solve_coaxial(*CASE, 2 * SIGMA, saved_case, mesh_size=0.1, divisions=1)


@pytest.mark.parametrize("divisions", [1, 10_000])
def test_solver_refuses_a_partial_line_at_division_limits(saved_case, divisions):
    (saved_case / "saved" / "line.dat").write_text("0.1 1 17.37\n")
    with pytest.raises(ValueError, match="line.dat"):
        solve_coaxial(*CASE, SIGMA, saved_case, mesh_size=0.1, divisions=divisions)


def test_register_identifies_the_checked_elmer_source():
    # The release-26.2.1 tag and the archive's PAX comment identify the same commit.
    register = Path(__file__).resolve().parents[3] / "docs/integrations/open-source-cae-register.md"
    note = next(line for line in register.read_text(encoding="utf-8").splitlines()
                if line.startswith("Elmer FEM 26.2.1 spike"))
    assert "a19504ac53ec222e3355e182b08f2ff280c2203a" in note
    assert "2271444cabdc9ae6185df961d939359062d43b1940ac9a7463a2b8adf7e0009b" in note
