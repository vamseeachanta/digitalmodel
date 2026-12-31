"""Regular (Airy) waves in the MoorDyn writer for the neutral case spec (#7287).

``environment.wave`` with ``theory: airy``, ``height_m``, ``period_s`` and
``heading_deg`` (the direction the waves travel towards, anticlockwise from
global x, as the OrcaFlex bridge passes it to ``WaveDirection``) is written as
MoorDyn 2.7.2 ``WaveKin = 7`` (summing component waves) with a
``wave_frequencies.txt`` beside the input file (MoorDyn-C water kinematics
documentation, "WaveKin = 7", tag v2.7.2: rows ``omega re(a) im(a) beta``,
first row at 0 rad/s).

Comparator (does not import the writer): linear (Airy) wave theory with the
finite-depth dispersion relation omega^2 = g k tanh(k h), solved here by
bisection, and MoorDyn's documented phase convention
zeta = a sin(omega t - k (x cos(beta) + y sin(beta))) with Wheeler stretching
z_s = min(h (z + h) / (h + zeta) - h, 0), so a point above a trough takes the
surface kinematics (MoorDyn source/Waves/SpectrumKin.cpp, v2.7.2):

* u_h = omega a cosh(k (z_s + h)) / sinh(k h) sin(phase)
* u_z = omega a sinh(k (z_s + h)) / sinh(k h) cos(phase)
* du_h/dt = omega^2 a cosh(k (z_s + h)) / sinh(k h) cos(phase)

Line data are invented example inputs (generic 0.1 m line), not a product.
"""

from __future__ import annotations

import math
import re
from pathlib import Path

import pytest

from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.case_spec_moordyn import (
    static_fairlead_loads,
    to_moordyn_input,
    to_moordyn_wave_frequencies,
    wave_kinematics,
)

G = 9.80665  # m/s^2
RHO = 1025.0  # kg/m^3, example input
DEPTH = 100.0  # m, example input
H, T, HEADING = 4.0, 20.0, 30.0  # m, s, deg; example inputs (k h is about 1.2)


def wave_case(wave):
    line = {
        "hydrodynamic_diameter_m": 0.1, "mass_per_length_kg_m": 20.0,
        "axial_stiffness_kn": 1.0e5, "drag_coefficient": 1.2,
        "added_mass_coefficient": 1.0, "axial_drag_coefficient": 0.0,
        "axial_added_mass_coefficient": 0.0, "axial_damping_ratio": 1.0,
        "property_basis": "invented example line, not a product",
        "length_m": 200.0, "number_of_segments": 20,
    }
    env = {"water_depth_m": DEPTH, "water_density_kg_m3": RHO}
    if wave is not None:
        env["wave"] = wave
    return {
        "case_id": "moordyn-wave",
        "basis": {"status": "synthetic", "statement": "line in a regular wave, not a design"},
        "structure": {"type": "mooring", "lines": [{
            "name": "L1",
            "anchor": {"position_m": [0.0, 0.0, -DEPTH]},
            "fairlead": {"position_m": [120.0, 0.0, -10.0]},
            "segments": [line],
        }]},
        "line_types": [],
        "environment": env,
        "soil": {"seabed_friction_coefficient": 0.0},
        "load_case": {"name": "regular wave"},
        "analysis": {"solver": "moordyn", "time_step_s": 1.0e-3},
    }


WAVE = {"theory": "airy", "height_m": H, "period_s": T, "heading_deg": HEADING}


def wavenumber(omega, depth):
    """Finite-depth dispersion omega^2 = g k tanh(k h), by bisection."""
    lo, hi = 1e-9, 10.0 * omega**2 / G + 10.0 / depth
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid * G * math.tanh(mid * depth) < omega**2:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def airy(x, y, z, t):
    a, w, b = H / 2.0, 2.0 * math.pi / T, math.radians(HEADING)
    k = wavenumber(w, DEPTH)
    phase = w * t - k * (x * math.cos(b) + y * math.sin(b))
    zeta = a * math.sin(phase)
    zs = min(DEPTH * (z + DEPTH) / (DEPTH + zeta) - DEPTH, 0.0)
    ch = math.cosh(k * (zs + DEPTH)) / math.sinh(k * DEPTH)
    sh = math.sinh(k * (zs + DEPTH)) / math.sinh(k * DEPTH)
    uh = w * a * ch * math.sin(phase)
    ah = w * w * a * ch * math.cos(phase)
    return (zeta, [uh * math.cos(b), uh * math.sin(b), w * a * sh * math.cos(phase)],
            [ah * math.cos(b), ah * math.sin(b), -w * w * a * sh * math.sin(phase)])


def test_input_file_selects_summed_component_waves():
    text = to_moordyn_input(wave_case(WAVE))
    assert "7    WaveKin" in text.splitlines()
    assert "WaveKin" not in to_moordyn_input(wave_case(None))


def test_wave_frequency_rows_worked_by_hand():
    rows = [r.split() for r in to_moordyn_wave_frequencies(wave_case(WAVE)).splitlines()
            if r.strip()]
    assert [float(v) for v in rows[0]] == [0.0, 0.0, 0.0, 0.0]
    omega, re, im, beta = (float(v) for v in rows[1])
    assert omega == pytest.approx(2.0 * math.pi / 20.0, rel=1e-15)
    assert (re, im) == (2.0, 0.0)  # amplitude H / 2, zero phase
    assert beta == pytest.approx(math.radians(30.0), rel=1e-15)
    assert len(rows) == 2
    assert to_moordyn_wave_frequencies(wave_case(None)) is None


POINTS = [(0.0, 0.0, 0.0), (0.0, 0.0, -30.0), (55.0, -20.0, -60.0), (10.0, 40.0, -95.0)]
TIMES = [0.0, 3.0, 7.5, 12.0, 16.25]


def test_moordyn_kinematics_match_airy_theory():
    pytest.importorskip("moordyn")
    result = wave_kinematics(wave_case(WAVE), POINTS, TIMES)
    assert result["moordyn_version"] == "2.7.2"
    scale_u = math.pi * H / T  # omega a, m/s
    scale_a = scale_u * 2.0 * math.pi / T  # omega^2 a, m/s^2
    checked = 0
    for row in result["rows"]:
        zeta, u, ud = airy(*row["point_m"], row["time_s"])
        assert row["zeta_m"] == pytest.approx(zeta, abs=1e-9 * H)
        for got, want in zip(row["u_m_s"], u):
            assert got == pytest.approx(want, abs=1e-6 * scale_u)
        for got, want in zip(row["ud_m_s2"], ud):
            assert got == pytest.approx(want, abs=1e-6 * scale_a)
        checked += 1
    assert checked == len(POINTS) * len(TIMES)


@pytest.mark.parametrize("wave, message", [
    ({"theory": "stokes5", "height_m": 4.0, "period_s": 10.0, "heading_deg": 0.0}, "theory"),
    # A JONSWAP sea needs its own keys (test_case_spec_moordyn_jonswap_7287.py).
    ({"theory": "jonswap", "height_m": 4.0, "period_s": 10.0, "heading_deg": 0.0}, "height_m"),
    ({"theory": "jonswap", "hs_m": 4.0, "tp_s": 10.0, "heading_deg": 0.0}, "gamma"),
    ({"height_m": 4.0, "period_s": 10.0, "heading_deg": 0.0}, "theory"),
    ({"theory": "airy", "period_s": 10.0, "heading_deg": 0.0}, "height_m"),
    ({"theory": "airy", "height_m": 4.0, "heading_deg": 0.0}, "period_s"),
    ({"theory": "airy", "height_m": 4.0, "period_s": 10.0}, "heading_deg"),
    ({"theory": "airy", "height_m": 0.0, "period_s": 10.0, "heading_deg": 0.0}, "height_m"),
    ({"theory": "airy", "height_m": 4.0, "period_s": -1.0, "heading_deg": 0.0}, "period_s"),
    ({"theory": "airy", "height_m": 4.0, "period_s": 10.0, "heading_deg": 0.0,
      "gamma": 3.3}, "gamma"),
])
def test_unsupported_or_incomplete_waves_are_refused(wave, message):
    with pytest.raises(CaseSpecError, match=message):
        to_moordyn_input(wave_case(wave))


def test_static_solve_refuses_a_wave_case():
    with pytest.raises(CaseSpecError, match="static"):
        static_fairlead_loads(wave_case(WAVE))


def test_stated_kh_matches_the_dispersion_relation():
    # omega = 2 pi / 20 = 0.314159 rad/s, omega^2 / g = 0.010064 1/m, and
    # k tanh(100 k) = 0.010064 gives k = 0.0120503 1/m, so k h = 1.205
    # (L = 521.4 m against L0 = 624.3 m in deep water). Follow-up to #7710.
    kh = wavenumber(2.0 * math.pi / T, DEPTH) * DEPTH
    assert kh == pytest.approx(1.2050297, abs=1e-6)
    root = Path(__file__).resolve().parents[3]
    stated = {
        "docs": re.search(
            r"\(k h about ([0-9.]+)\)",
            (root / "docs/domains/analysis-inputs/case-spec.md").read_text(encoding="utf-8"),
        ),
        "test": re.search(
            r"\(k h is about ([0-9.]+)\)", Path(__file__).read_text(encoding="utf-8")
        ),
    }
    for where, match in stated.items():
        assert match is not None, where
        assert float(match.group(1)) == round(kh, 1), where


@pytest.mark.parametrize("field", ["current", "wave"])
def test_companion_conflict_keeps_first_deck_loads(tmp_path, field):
    from digitalmodel.parametrics.case_spec_moordyn import write_moordyn_input

    case = wave_case(dict(WAVE, height_m=6))
    case["environment"]["current"] = dict(surface_speed_m_s=2, heading_deg=0, profile=[[0, 1], [100, .5]])
    write_moordyn_input(case, tmp_path / "a.txt")
    before = {p: p.read_bytes() for p in tmp_path.iterdir()}
    case["environment"][field]["height_m" if field == "wave" else "surface_speed_m_s"] = 1
    with pytest.raises(CaseSpecError, match="conflicting"):
        write_moordyn_input(case, tmp_path / "b.txt")
    assert before == {p: p.read_bytes() for p in tmp_path.iterdir()}


def test_documented_initial_join():
    from digitalmodel.parametrics import case_spec_moordyn as writer

    assert "level run" in writer.__doc__ and "straight incline" in writer.__doc__
    assert writer._initial_join([0, 0, -150], [760, 0, 0], 800, 300) == [300, 0, -150]


def test_hard_linked_deck_keeps_wave_frequencies(tmp_path):
    # #8944 review round 2, point 2: a deck path that is a hard link to the
    # companion must not overwrite the frequency rows.
    import os

    from digitalmodel.parametrics.case_spec_moordyn import write_moordyn_input

    case = wave_case(WAVE)
    write_moordyn_input(case, tmp_path / "deck.txt")
    companion = tmp_path / "wave_frequencies.txt"
    before = companion.read_bytes()
    os.link(companion, tmp_path / "alias.txt")
    with pytest.raises(CaseSpecError, match="same file"):
        write_moordyn_input(case, tmp_path / "alias.txt")
    assert companion.read_bytes() == before


@pytest.mark.parametrize("hard_links", [True, False])
def test_companion_created_by_a_concurrent_writer_is_checked(tmp_path, monkeypatch, hard_links):
    # #8944 review round 3, point 2: a second writer publishes a 2 m wave's
    # frequency file after this call's conflict checks. The 6 m deck must be
    # refused, not paired with the 1 m amplitude rows.
    from digitalmodel.parametrics.case_spec_moordyn import (
        to_moordyn_wave_frequencies,
        write_moordyn_input,
    )

    companion = tmp_path / "wave_frequencies.txt"
    other = to_moordyn_wave_frequencies(wave_case(dict(WAVE, height_m=2)))
    exists = Path.exists
    raced = []

    def exists_then_race(self, *args, **kwargs):
        result = exists(self, *args, **kwargs)
        if self == companion and not raced:
            raced.append(True)
            companion.write_text(other, encoding="utf-8")
        return result

    monkeypatch.setattr(Path, "exists", exists_then_race)
    if not hard_links:
        def no_link(*args):
            raise PermissionError("no hard links on this file system")

        monkeypatch.setattr("os.link", no_link)
    with pytest.raises(CaseSpecError, match="conflicting"):
        write_moordyn_input(wave_case(dict(WAVE, height_m=6)), tmp_path / "b.txt")
    assert raced
    assert companion.read_text(encoding="utf-8") == other
    assert not (tmp_path / "b.txt").exists()
    assert sorted(p.name for p in tmp_path.iterdir()) == ["wave_frequencies.txt"]


def test_concurrent_identical_writers_share_one_companion(tmp_path, monkeypatch):
    from digitalmodel.parametrics.case_spec_moordyn import (
        to_moordyn_wave_frequencies,
        write_moordyn_input,
    )

    case = wave_case(WAVE)
    companion = tmp_path / "wave_frequencies.txt"
    same = to_moordyn_wave_frequencies(case)
    exists = Path.exists
    raced = []

    def exists_then_race(self, *args, **kwargs):
        result = exists(self, *args, **kwargs)
        if self == companion and not raced:
            raced.append(True)
            companion.write_text(same, encoding="utf-8")
        return result

    monkeypatch.setattr(Path, "exists", exists_then_race)
    write_moordyn_input(case, tmp_path / "b.txt")
    assert companion.read_text(encoding="utf-8") == same
    assert sorted(p.name for p in tmp_path.iterdir()) == ["b.txt", "wave_frequencies.txt"]
