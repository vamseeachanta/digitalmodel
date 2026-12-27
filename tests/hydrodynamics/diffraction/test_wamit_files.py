"""Native WAMIT numeric file reader and writer (#4927).

Tolerances.
* Full precision (17 significant digits, the writer default), arrays read
  with ``dimensional=False``: write-then-read reproduces them exactly
  (``np.array_equal``) and a rewrite is byte-identical.
* Full precision, dimensional (SI) arrays: one division and one
  multiplication by rho*g*L**k each way, rtol 1e-14.
* WAMIT-native precision (7 significant digits): relative error
  <= 5e-7 of each entry (half a unit in the 7th digit), with an absolute
  floor of 1e-12 of the array's largest entry for values near zero.
* Published WAMIT sphere physics checks: hemisphere infinite-frequency heave
  added mass 0.5 rho V (Hulme 1982) within 0.5 %, heave restoring
  rho g pi R^2 within 0.2 % (panel discretisation of the waterline).
"""

from __future__ import annotations

import math
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.wamit_files import (
    WAMIT_FILE_TYPES,
    WamitData,
    from_capytaine,
    motion_rao,
    read_wamit,
    read_wamit_file,
    select_frequencies,
    to_diffraction_results,
    write_wamit,
)

FIXTURE = Path(__file__).parent / "fixtures" / "wamit_wecsim_sphere"
SPHERE = FIXTURE / "sphere"
RHO, G, ULEN = 1025.0, 9.80665, 2.5
SPHERE_RADIUS = 5.0
SPHERE_VOLUME = 2.0 / 3.0 * math.pi * SPHERE_RADIUS**3

ARRAYS = (
    "added_mass", "damping", "added_mass_zero_frequency",
    "added_mass_infinite_frequency", "excitation", "rao",
    "hydrostatic_stiffness", "mean_drift_momentum", "mean_drift_pressure",
)


def _synthetic(n_bodies: int = 2) -> WamitData:
    """Data with every field, two bodies, a non-unit length scale and gaps."""
    rng = np.random.default_rng(4927)
    n = 6 * n_bodies
    periods = np.array([25.0, 12.5, 8.0, 5.5, 3.25])
    headings = np.array([0.0, 45.0, 180.0])
    shape_m = (len(periods), n, n)
    shape_v = (len(periods), len(headings), n)

    def cplx(shape):
        return (rng.normal(size=shape) + 1j * rng.normal(size=shape)) * 10.0 ** rng.integers(-3, 7, shape)

    data = WamitData(
        rho=RHO, g=G, length=ULEN, periods=periods, headings_deg=headings, n_dof=n,
        added_mass=rng.normal(size=shape_m) * 1e5,
        damping=rng.normal(size=shape_m) * 1e4,
        added_mass_zero_frequency=rng.normal(size=(n, n)) * 1e5,
        added_mass_infinite_frequency=rng.normal(size=(n, n)) * 1e5,
        excitation=cplx(shape_v),
        rao=cplx(shape_v),
        hydrostatic_stiffness=rng.normal(size=(n, n)) * 1e6,
        mean_drift_momentum=cplx(shape_v).real + 0j,
        mean_drift_pressure=cplx(shape_v).real + 0j,
    )
    # WAMIT writes far-field drift only for surge, sway and yaw of each body.
    for b in range(n_bodies):
        data.mean_drift_momentum[:, :, 6 * b + 2: 6 * b + 5] = np.nan
    data.excitation[1, 2, 3] = np.nan  # an omitted entry stays omitted
    return data


def _read(stem: Path, **kw) -> WamitData:
    return read_wamit(stem, rho=RHO, g=G, length=ULEN, **kw)


# ---------------------------------------------------------------------------
# Round trip, every file type
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("kind", WAMIT_FILE_TYPES)
def test_round_trip_full_precision(tmp_path, kind):
    data = _synthetic()
    write_wamit(data, tmp_path / "a" / "run", file_types=[kind])
    first = _read(tmp_path / "a" / "run", file_types=[kind])
    fields = {
        "1": ("added_mass", "damping", "added_mass_zero_frequency",
              "added_mass_infinite_frequency"),
        "3": ("excitation",), "4": ("rao",), "hst": ("hydrostatic_stiffness",),
        "8": ("mean_drift_momentum",), "9": ("mean_drift_pressure",),
    }[kind]
    for name in fields:
        expected, got = getattr(data, name), getattr(first, name)
        assert got.shape == expected.shape, name
        assert np.array_equal(np.isnan(got), np.isnan(expected)), name
        np.testing.assert_allclose(got, expected, rtol=1e-14, atol=0, err_msg=name)
    if kind != "hst":
        assert np.array_equal(first.periods, data.periods)
    if kind in ("3", "4", "8", "9"):
        assert np.array_equal(first.headings_deg, data.headings_deg)

    # Non-dimensional (file) values: write then read reproduces the arrays
    # exactly, and the rewritten file is byte-identical.
    nondim = _read(tmp_path / "a" / "run", file_types=[kind], dimensional=False)
    write_wamit(nondim, tmp_path / "b" / "run", file_types=[kind])
    again = _read(tmp_path / "b" / "run", file_types=[kind], dimensional=False)
    for name in fields:
        assert np.array_equal(getattr(nondim, name), getattr(again, name), equal_nan=True), name
    suffix = f"run.{kind}"
    assert (tmp_path / "a" / suffix).read_bytes() == (tmp_path / "b" / suffix).read_bytes()


def test_round_trip_wamit_native_precision(tmp_path):
    data = _synthetic()
    write_wamit(data, tmp_path / "run", significant_digits=7)
    back = _read(tmp_path / "run")
    for name in ARRAYS:
        expected, got = getattr(data, name), getattr(back, name)
        floor = 1e-12 * np.nanmax(np.abs(expected))
        np.testing.assert_allclose(got, expected, rtol=5e-7, atol=floor, err_msg=name)
    first_line = (tmp_path / "run.3").read_text().splitlines()[0]
    assert "E+" in first_line or "E-" in first_line
    assert len(first_line.split()[3]) == len("1.234567E+00")


def test_all_types_merge_into_one_object(tmp_path):
    data = _synthetic()
    paths = write_wamit(data, tmp_path / "run")
    assert [p.suffix for p in paths] == [f".{t}" for t in WAMIT_FILE_TYPES]
    back = _read(tmp_path / "run")
    assert back.n_dof == 12 and back.n_bodies == 2
    assert len(back.source_files) == 6
    for name in ARRAYS:
        assert getattr(back, name) is not None, name


# ---------------------------------------------------------------------------
# Non-dimensionalisation, against hand-computed WAMIT definitions
# ---------------------------------------------------------------------------


def test_nondimensional_exponents_by_hand(tmp_path):
    per, omega, L = 2.0, math.pi, 3.0
    (tmp_path / "x.1").write_text(
        f"{per} 1 1 2.0 4.0\n{per} 1 5 2.0 4.0\n{per} 4 4 2.0 4.0\n"
    )
    (tmp_path / "x.3").write_text(f"{per} 0.0 3 1.0 0.0 1.0 0.0\n{per} 0.0 5 1.0 90.0 0.0 1.0\n")
    (tmp_path / "x.4").write_text(f"{per} 0.0 3 1.0 0.0 1.0 0.0\n{per} 0.0 5 1.0 90.0 0.0 1.0\n")
    (tmp_path / "x.hst").write_text("3 3 2.0\n3 5 2.0\n5 5 2.0\n")
    (tmp_path / "x.8").write_text(f"{per} 0.0 0.0 1 2.0 0.0 2.0 0.0\n{per} 0.0 0.0 6 2.0 0.0 2.0 0.0\n")
    d = read_wamit(tmp_path / "x", rho=1000.0, g=10.0, length=L)
    assert d.added_mass[0, 0, 0] == pytest.approx(2.0 * 1000 * L**3)
    assert d.added_mass[0, 0, 4] == pytest.approx(2.0 * 1000 * L**4)
    assert d.added_mass[0, 3, 3] == pytest.approx(2.0 * 1000 * L**5)
    assert d.damping[0, 0, 0] == pytest.approx(4.0 * 1000 * omega * L**3)
    assert d.damping[0, 3, 3] == pytest.approx(4.0 * 1000 * omega * L**5)
    assert d.excitation[0, 0, 2] == pytest.approx(1000 * 10 * L**2)
    assert d.excitation[0, 0, 4] == pytest.approx(1j * 1000 * 10 * L**3)
    assert d.rao[0, 0, 2] == pytest.approx(1.0)
    assert d.rao[0, 0, 4] == pytest.approx(1j / L)
    assert d.hydrostatic_stiffness[2, 2] == pytest.approx(2.0 * 1000 * 10 * L**2)
    assert d.hydrostatic_stiffness[2, 4] == pytest.approx(2.0 * 1000 * 10 * L**3)
    assert d.hydrostatic_stiffness[4, 4] == pytest.approx(2.0 * 1000 * 10 * L**4)
    assert d.mean_drift_momentum[0, 0, 0] == pytest.approx(2.0 * 1000 * 10 * L)
    assert d.mean_drift_momentum[0, 0, 5] == pytest.approx(2.0 * 1000 * 10 * L**2)
    assert np.isnan(d.mean_drift_momentum[0, 0, 2])
    assert np.isnan(d.excitation[0, 0, 0])  # mode 1 not in file


def test_scales_are_required_and_validated(tmp_path):
    write_wamit(_synthetic(1), tmp_path / "run", file_types=["hst"])
    with pytest.raises(TypeError):
        read_wamit_file(tmp_path / "run.hst")  # no silent rho/g/L defaults
    with pytest.raises(ValueError, match="length"):
        read_wamit_file(tmp_path / "run.hst", rho=RHO, g=G, length=0.0)


# ---------------------------------------------------------------------------
# File-format details
# ---------------------------------------------------------------------------


def test_header_and_fortran_exponent_are_accepted(tmp_path):
    (tmp_path / "h.hst").write_text(
        " WAMIT -- Force Output File -- h.hst   05-Dec-2016\n\n 3 3 7.5D+01\n"
    )
    d = read_wamit_file(tmp_path / "h.hst", rho=1.0, g=1.0, length=1.0)
    assert d.hydrostatic_stiffness[2, 2] == 75.0


def test_written_header_is_skipped(tmp_path):
    data = _synthetic(1)
    write_wamit(data, tmp_path / "run", header=True)
    assert (tmp_path / "run.1").read_text().startswith(" WAMIT-format")
    back = _read(tmp_path / "run")
    np.testing.assert_allclose(back.added_mass, data.added_mass, rtol=1e-14)


def test_bidirectional_drift_lines_are_counted_and_skipped(tmp_path):
    (tmp_path / "b.9").write_text(
        "10.0 0.0 0.0 1 1.0 0.0 1.0 0.0\n10.0 0.0 30.0 1 9.0 0.0 9.0 0.0\n"
    )
    d = read_wamit_file(tmp_path / "b.9", rho=1.0, g=1.0, length=1.0)
    assert d.skipped_bidirectional_lines == 1
    assert d.mean_drift_pressure.shape == (1, 1, 6)
    assert d.mean_drift_pressure[0, 0, 0] == 1.0


def test_bad_inputs_are_refused(tmp_path):
    (tmp_path / "x.2").write_text("1 0 1 1 0 1 0\n")
    with pytest.raises(ValueError, match="unsupported"):
        read_wamit_file(tmp_path / "x.2", rho=1.0, g=1.0, length=1.0)
    (tmp_path / "y.3").write_text("1 0 1 1 0\n")
    with pytest.raises(ValueError, match="columns"):
        read_wamit_file(tmp_path / "y.3", rho=1.0, g=1.0, length=1.0)
    with pytest.raises(FileNotFoundError):
        read_wamit(tmp_path / "nothing", rho=1.0, g=1.0, length=1.0)
    (tmp_path / "z.1").write_text("10 1 1 1 1\n")
    (tmp_path / "z.3").write_text("5 0 1 1 0 1 0\n")
    with pytest.raises(ValueError, match="periods"):
        read_wamit(tmp_path / "z", rho=1.0, g=1.0, length=1.0)


# ---------------------------------------------------------------------------
# Published WAMIT case: floating hemisphere (WEC-Sim BEMIO example)
# ---------------------------------------------------------------------------


@pytest.fixture(scope="module")
def sphere() -> WamitData:
    return read_wamit(SPHERE, rho=1000.0, g=9.81, length=1.0)


def test_sphere_reads_all_files(sphere):
    assert sphere.n_dof == 6
    assert len(sphere.periods) == 26
    assert sphere.headings_deg.tolist() == [0.0]
    assert sphere.added_mass.shape == (26, 6, 6)
    assert sphere.excitation.shape == (26, 1, 6)
    assert sphere.added_mass_zero_frequency is not None
    assert sphere.added_mass_infinite_frequency is not None
    np.testing.assert_allclose(np.sort(sphere.omegas)[:3], [0.1, 0.2, 0.3], rtol=1e-6)


def test_sphere_physics(sphere):
    rho_v = 1000.0 * SPHERE_VOLUME
    a33_inf = sphere.added_mass_infinite_frequency[2, 2] / rho_v
    assert a33_inf == pytest.approx(0.5, rel=5e-3)
    c33 = sphere.hydrostatic_stiffness[2, 2] / (1000.0 * 9.81 * math.pi * SPHERE_RADIUS**2)
    assert c33 == pytest.approx(1.0, rel=2e-3)
    assert np.all(sphere.damping[:, 2, 2] > 0)
    np.testing.assert_allclose(
        sphere.added_mass, np.swapaxes(sphere.added_mass, 1, 2),
        atol=2e-5 * np.abs(sphere.added_mass).max(),  # WAMIT panel symmetry
    )


def test_sphere_heave_haskind_relation(sphere):
    """Haskind relation for an axisymmetric body in heave, water depth 50 m.

    B_ii = k / (8 pi rho g c_g) * integral |X_i(beta)|^2 dbeta (Newman 1977,
    Marine Hydrodynamics, section 6.18). Heave excitation of an
    axisymmetric body does not depend on beta, so
    B33 = k |X3|^2 / (4 rho g c_g), with omega^2 = g k tanh(k h) and
    c_g = omega / (2 k) (1 + 2 k h / sinh(2 k h)). The check ties the .1
    and .3 files and their separate non-dimensionalisations together.
    WAMIT meets it within 0.3 % up to omega = 4 rad/s; above that the
    panel resolution of this run degrades the diffraction solution
    (ratio 0.53 at 8 rad/s), so those points are excluded.
    """
    from scipy.optimize import brentq

    g, depth = 9.81, 50.0
    keep = sphere.omegas <= 4.0
    assert keep.sum() == 23
    for omega, x3, b33 in zip(
        sphere.omegas[keep], np.abs(sphere.excitation[keep, 0, 2]), sphere.damping[keep, 2, 2]
    ):
        k = brentq(lambda kk: g * kk * np.tanh(kk * depth) - omega**2, 1e-9, 100.0)
        c_g = omega / (2 * k) * (1 + 2 * k * depth / np.sinh(2 * k * depth))
        assert k * x3**2 / (4 * 1000.0 * g * c_g) == pytest.approx(b33, rel=3e-3)


def test_sphere_round_trip_is_exact(sphere, tmp_path):
    scales = dict(rho=1000.0, g=9.81, length=1.0)
    names = ("added_mass_zero_frequency", "added_mass_infinite_frequency",
             "hydrostatic_stiffness", "added_mass", "damping", "excitation")
    source = read_wamit(SPHERE, dimensional=False, **scales)
    write_wamit(source, tmp_path / "nondim")
    back = read_wamit(tmp_path / "nondim", dimensional=False, **scales)
    for name in names:
        assert np.array_equal(getattr(back, name), getattr(source, name)), name
    write_wamit(sphere, tmp_path / "sphere")
    back = read_wamit(tmp_path / "sphere", **scales)
    for name in names:
        np.testing.assert_allclose(getattr(back, name), getattr(sphere, name), rtol=1e-14)
    # The original WAMIT lines carry 7 digits; WAMIT-native rewrite of them
    # reproduces the source values exactly.
    write_wamit(sphere, tmp_path / "native", file_types=["hst"], significant_digits=7)
    src = [line.split()[2] for line in (FIXTURE / "sphere.hst").read_text().splitlines()[1:]]
    out = [line.split()[2] for line in (tmp_path / "native.hst").read_text().splitlines()]
    assert [float(v) for v in src] == [float(v) for v in out]


def test_sphere_to_diffraction_results(sphere):
    res = to_diffraction_results(sphere, "wamit_sphere")
    freqs = res.added_mass.frequencies.values
    assert np.all(np.diff(freqs) > 0)
    assert res.phase_convention == "iso_lead"
    assert res.analysis_tool == "WAMIT"
    heave = [m.matrix[2, 2] for m in res.added_mass.matrices]
    expected = sphere.added_mass[np.argsort(sphere.omegas), 2, 2]
    assert np.array_equal(heave, expected)
    assert all(m.source == "solver" for m in res.damping.matrices)
    assert res.added_mass.infinite_frequency.matrix[2, 2] == sphere.added_mass_infinite_frequency[2, 2]


def test_rao_phase_in_diffraction_results(tmp_path):
    data = _synthetic(1)
    data.excitation[1, 2, 3] = 0.3
    res = to_diffraction_results(data, "synthetic")
    order = np.argsort(data.omegas)
    np.testing.assert_allclose(res.raos.heave.magnitude, np.abs(data.rao[order, :, 2]))
    np.testing.assert_allclose(res.raos.heave.phase, np.degrees(np.angle(data.rao[order, :, 2])))


# ---------------------------------------------------------------------------
# Capytaine conversion and OrcFxAPI independence
# ---------------------------------------------------------------------------


def test_from_capytaine_conjugates_and_maps_dofs():
    omegas = np.array([0.5, 1.0])
    exc = np.array([[[1 + 2j, 3 - 1j]], [[0.5j, -2.0]]])  # (omega, heading, dof)
    bem = SimpleNamespace(
        dof_names=["Heave", "Pitch"], omegas=omegas, headings=np.array([np.pi]),
        rho=1025.0, g=9.81, body_name="b",
        added_mass=np.ones((2, 2, 2)), radiation_damping=2 * np.ones((2, 2, 2)),
        excitation_force=exc, hydrostatic_stiffness=np.eye(2) * 7.0,
    )
    rao = SimpleNamespace(rao=exc * 0.1, dof_names=["Heave", "Pitch"],
                          omegas=omegas, headings=bem.headings)
    d = from_capytaine(bem, length=1.0, rao=rao)
    assert d.headings_deg.tolist() == [180.0]
    np.testing.assert_allclose(d.periods, 2 * np.pi / omegas)
    assert d.excitation[0, 0, 2] == 1 - 2j and d.excitation[0, 0, 4] == 3 + 1j
    assert np.isnan(d.excitation[0, 0, 0])
    assert d.added_mass[0, 2, 4] == 1.0 and d.added_mass[0, 0, 0] == 0.0
    assert d.hydrostatic_stiffness[4, 4] == 7.0
    assert d.rao[1, 0, 2] == pytest.approx(-0.05j)


def test_no_orcfxapi_needed(tmp_path):
    script = (
        "import sys; sys.modules['OrcFxAPI'] = None\n"
        "from digitalmodel.hydrodynamics.diffraction.wamit_files import read_wamit, write_wamit, to_diffraction_results\n"
        f"d = read_wamit({str(SPHERE)!r}, rho=1000.0, g=9.81, length=1.0)\n"
        f"write_wamit(d, {str(tmp_path / 's')!r})\n"
        "to_diffraction_results(d, 's')\n"
        "print('ok')\n"
    )
    out = subprocess.run([sys.executable, "-c", script], capture_output=True, text=True, timeout=120)
    assert out.returncode == 0, out.stderr
    assert out.stdout.strip().endswith("ok")


# ---------------------------------------------------------------------------
# RAOs from coefficients, frequency selection, mean-drift mapping
# ---------------------------------------------------------------------------


def test_motion_rao_matches_single_dof_heave(sphere):
    """Uncoupled heave: xi3 = X3 / (C33 - omega^2 (m + A33) + i omega B33)."""
    mass = 1000.0 * SPHERE_VOLUME
    rao = motion_rao(sphere, np.diag([mass] * 3 + [mass * 6.25] * 3))
    w = sphere.omegas
    expected = sphere.excitation[:, 0, 2] / (
        sphere.hydrostatic_stiffness[2, 2]
        - w**2 * (mass + sphere.added_mass[:, 2, 2])
        + 1j * w * sphere.damping[:, 2, 2]
    )
    # Heave couples to the other modes only through WAMIT's ~1e-6 numerical
    # off-diagonal terms.
    np.testing.assert_allclose(rao[:, 0, 2], expected, rtol=1e-5)
    low = np.argmin(w)
    assert abs(rao[low, 0, 2]) == pytest.approx(1.0, rel=0.02)  # long waves: heave follows the surface


def test_motion_rao_round_trips_through_dot4(sphere, tmp_path):
    data = select_frequencies(sphere)
    data.rao = motion_rao(data, np.eye(6) * 1e5 + np.diag([0, 0, 0, 1e6, 1e6, 1e6]))
    write_wamit(data, tmp_path / "s", file_types=["4"])
    back = read_wamit_file(tmp_path / "s.4", rho=1000.0, g=9.81, length=1.0)
    np.testing.assert_allclose(back.rao, data.rao, rtol=1e-14)


def test_select_frequencies(sphere):
    band = select_frequencies(sphere, 1.05, 2.05)
    np.testing.assert_allclose(np.sort(band.omegas), np.arange(1.1, 2.01, 0.1), rtol=1e-6)
    assert band.added_mass.shape == (10, 6, 6)
    assert band.excitation.shape == (10, 1, 6)
    assert band.added_mass_infinite_frequency is sphere.added_mass_infinite_frequency
    with pytest.raises(ValueError):
        select_frequencies(sphere, 100.0, 200.0)


def test_from_capytaine_mean_drift_fills_dot8_and_dot9():
    omegas = np.array([0.5, 1.0])
    bem = SimpleNamespace(
        dof_names=["Surge", "Heave"], omegas=omegas, headings=np.array([0.0]),
        rho=1025.0, g=9.81, body_name="b", added_mass=None, radiation_damping=None,
        excitation_force=None, hydrostatic_stiffness=None,
    )
    far = np.full((2, 1, 6), np.nan + 0j)
    far[:, 0, 0] = [10.0, 20.0]
    near = np.zeros((2, 1, 6), dtype=complex)
    near[:, 0, 0] = [11.0, 19.0]
    drift = SimpleNamespace(omegas=omegas, headings=np.array([0.0]), far_field=far, near_field=near)
    d = from_capytaine(bem, length=1.0, mean_drift=drift)
    assert d.mean_drift_momentum[1, 0, 0] == 20.0 and np.isnan(d.mean_drift_momentum[0, 0, 2])
    assert d.mean_drift_pressure[0, 0, 0] == 11.0
    bad = SimpleNamespace(omegas=omegas * 2, headings=np.array([0.0]), far_field=far, near_field=None)
    with pytest.raises(ValueError, match="frequencies"):
        from_capytaine(bem, length=1.0, mean_drift=bad)


def test_roll_degrees_per_metre(tmp_path):
    # WAMIT 7.4 §3.4 (body motions in waves): rotations in radians, normalised
    # by A / ULEN, so 0.1 / ULEN = 0.01 rad/m = 0.572957795 deg/m.
    path = tmp_path / "roll.4"
    path.write_text("8 0 4 0.1 0 0.1 0\n")
    data = read_wamit_file(path, rho=1025, g=9.81, length=10)
    roll = to_diffraction_results(data, "Box").raos.roll
    assert roll.unit == "deg/m"
    assert roll.magnitude[0, 0] == pytest.approx(0.572957795)


def test_missing_excitation_cannot_establish_zero_motion():
    data = _synthetic(1)
    with pytest.raises(ValueError, match="excitation"):
        motion_rao(data, np.eye(6))


@pytest.mark.parametrize("axis", ["omegas", "headings"])
def test_misaligned_capytaine_grid(axis):
    bem = SimpleNamespace(
        dof_names=["Heave"], omegas=[0.5, 1], headings=[0, np.pi],
        rho=1025, g=9.81, body_name="Box", added_mass=None, radiation_damping=None,
        excitation_force=None, hydrostatic_stiffness=None,
    )
    rao = SimpleNamespace(rao=np.array([[[2], [3]], [[0.5], [1]]]),
                          dof_names=bem.dof_names, omegas=bem.omegas, headings=bem.headings)
    setattr(rao, axis, getattr(bem, axis)[::-1])
    with pytest.raises(ValueError, match="RAO"):
        from_capytaine(bem, length=1, rao=rao)


def test_missing_mass_preserves_existing_file(tmp_path):
    path = tmp_path / "box.1"
    path.write_text("8 3 3 1 0.5\n")
    with pytest.raises(ValueError):
        write_wamit(WamitData(1025, 9.81, 1), tmp_path / "box", file_types=["1"])
    assert path.read_text() == "8 3 3 1 0.5\n"


def test_moving_origin_moments_counted_separately(tmp_path):
    # WAMIT 7.4 §5.2, additional moments must not overwrite modes 4–6.
    path = tmp_path / "box.9"
    path.write_text("".join(f"8 0 0 {i} 1 0 {i} 0\n" for i in [1, 2, 3, 4, 5, 6, -4, -5, -6]))
    data = read_wamit_file(path, rho=1, g=1, length=1)
    assert data.skipped_moving_origin_lines == 3
    np.testing.assert_equal(data.mean_drift_pressure[0, 0], np.arange(1, 7))


def test_moving_origin_moments_are_not_overwritten(tmp_path):
    # WAMIT 7.4 §5.2: rewriting the source without modes -4..-6 would lose them.
    path = tmp_path / "box.9"
    text = "".join(f"8 0 0 {i} 1 0 {i} 0\n" for i in [1, 2, 3, 4, 5, 6, -4, -5, -6])
    path.write_text(text)
    data = read_wamit_file(path, rho=1, g=1, length=1)
    with pytest.raises(ValueError, match="moving-origin"):
        write_wamit(data, tmp_path / "box", file_types=["9"])
    with pytest.raises(ValueError, match="moving-origin"):
        write_wamit(data, tmp_path / "box")
    assert path.read_text() == text
    data.skipped_moving_origin_lines = 0  # explicit acknowledgement
    written = write_wamit(data, tmp_path / "copy", file_types=["9"])
    assert len(written[0].read_text().strip().splitlines()) == 6
