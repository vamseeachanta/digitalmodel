"""pyHAMS matched cases (scripts/oss_pilots/pyhams_matched_cases.py, #5779, pilot P15).

References are closed-form values derived in the script docstring:

- Floating hemisphere, radius a, infinite depth, added mass / (rho 2/3 pi a^3):
  heave 0.830951 (omega -> 0) and 0.5 (omega -> infinity); surge 0.5
  (omega -> 0) and 0.273240 (omega -> infinity), from Legendre series of the
  reflected rigid-lid and phi = 0 problems.
- Haskind relation for an axisymmetric body, deep water:
  B_33 = omega^3 |X_3|^2 / (2 rho g^3) and B_11 = omega^3 |X_1|^2 / (4 rho g^3).
- Truncated cylinder heave: hydrodynamics.diffraction.analytical_cylinder
  (covered by test_oss_pilot_pyhams.py; only surge Haskind is added here).

Solver tests skip when pyhams or capytaine is absent. Tolerances are this
pilot's screening limits, set from the recorded mesh convergence (256 panels
on the hemisphere); they do not come from a standard.
"""

import importlib.util
import math
import sys
from pathlib import Path

import numpy as np
import pytest

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/oss_pilots/pyhams_matched_cases.py"
V = 2 / 3 * math.pi  # hemisphere volume, a = 1 m


@pytest.fixture(scope="module")
def cases():
    spec = importlib.util.spec_from_file_location("_pyhams_matched_cases", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    yield module
    sys.modules.pop(spec.name, None)


# --- closed-form references, no solver --------------------------------------

def test_single_dipole_limits_are_half_the_displaced_mass(cases):
    # Heave at omega -> inf and surge at omega -> 0 reflect to a full sphere in
    # translation, whose added mass is half its displaced mass.
    assert cases.hemisphere_limit("heave", "infinite") == pytest.approx(0.5, abs=1e-10)
    assert cases.hemisphere_limit("surge", "zero") == pytest.approx(0.5, abs=1e-10)


def test_heave_zero_frequency_series(cases):
    # Hand calculation: c_0 = 1/2 gives 3 c_0^2 = 0.75, c_2 = 5/8 adds
    # 3 c_2^2 / 15 = 0.078125; the converged sum is 0.830951.
    assert cases._series("heave", "zero", 2) == pytest.approx(0.75 + 0.078125, rel=1e-9)
    assert cases.hemisphere_limit("heave", "zero") == pytest.approx(0.830951, abs=2e-6)


def test_surge_infinite_frequency_series(cases):
    # Terms fall as n^-3; the extrapolated sums at n = 400 and 800 agree.
    value = cases.hemisphere_limit("surge", "infinite")
    assert value == pytest.approx(0.273240, abs=2e-6)
    assert cases.hemisphere_limit("surge", "infinite", 800) == pytest.approx(value, abs=1e-6)


def test_haskind_deep_water_closed_form(cases):
    omega, x = 1.4, 23000.0
    rho, g = cases.RHO, cases.G
    assert cases.haskind_damping(omega, x, "heave", math.inf) == pytest.approx(
        omega**3 * x * x / (2 * rho * g**3), rel=1e-12)
    assert cases.haskind_damping(omega, x, "surge", math.inf) == pytest.approx(
        omega**3 * x * x / (4 * rho * g**3), rel=1e-12)
    # kh = 200 m * 0.2 = 40: finite depth reduces to deep water.
    assert cases.haskind_damping(omega, x, "heave", 200.0) == pytest.approx(
        cases.haskind_damping(omega, x, "heave", math.inf), rel=1e-9)


def test_finite_depth_wave_number(cases):
    k = cases.deep_or_finite_k(1.0, 10.0)
    assert cases.G * k * math.tanh(k * 10.0) == pytest.approx(1.0, rel=1e-12)


@pytest.mark.parametrize("omega, depth", [(2.0, 1000.0), (1.0, 3500.0), (1.0, 3433.0), (0.05, 1e5)])
def test_wave_number_in_deep_finite_water(cases, omega, depth):
    # kh 408 at (2.0, 1000.0): cosh(kh) ** 2 overflowed before round 4.
    k = cases.deep_or_finite_k(omega, depth)
    assert cases.G * k * math.tanh(k * depth) == pytest.approx(omega * omega, rel=1e-13)
    assert k == pytest.approx(omega * omega / cases.G, rel=1e-13)


def test_haskind_damping_beyond_kh_355(cases):
    # kh = 2.8 ** 2 / G * 1000 m, about 799: equals the deep-water value.
    assert cases.haskind_damping(2.8, 23000.0, "heave", 1000.0) == pytest.approx(
        cases.haskind_damping(2.8, 23000.0, "heave", math.inf), rel=1e-12)


def test_hemisphere_mesh_area_and_outward_normals(cases):
    nodes, panels = cases.hemisphere_panels(1.0, 64, 16)
    assert len(panels) == 64 * 16
    geometry = cases.cyl.panel_normals_and_areas(nodes, panels)
    area = sum(a for _, a in geometry)
    assert area < 2 * math.pi  # inscribed panels
    assert area == pytest.approx(2 * math.pi, rel=3e-3)
    for p, (n, _) in zip(panels, geometry):
        centre = [sum(nodes[v - 1][i] for v in p) / len(p) for i in range(3)]
        assert sum(n[i] * centre[i] for i in range(3)) > 0
        assert all(nodes[v - 1][2] <= 1e-12 for v in p)


def test_missing_pyhams_raises_import_error(cases, monkeypatch):
    monkeypatch.setitem(sys.modules, "pyhams", None)
    nodes, panels = cases.hemisphere_panels(1.0, 8, 2)
    with pytest.raises(ImportError):
        cases.run_pyhams(nodes, panels, math.inf, (1.0,))


def test_unknown_solver_is_refused(cases):
    with pytest.raises(ValueError, match="unknown solver"):
        cases.hemisphere_case("nemoh", (8, 2), (1.0,))


# --- solvers ------------------------------------------------------------------

# Relative limits at 256 panels. Recorded (x86_64, pyHAMS 1.3.1 and
# Capytaine 3.1.0 direct): A33_0 -0.79 %, A33_inf -0.85 / -0.98 %,
# A11_0 -0.24 / -0.43 %, A11_inf +2.20 / +2.17 %.
LIMIT_TOLERANCE = {"A33_0": 0.015, "A33_inf": 0.015, "A11_0": 0.015, "A11_inf": 0.03}
HEMISPHERE_MESH = (32, 8)


def _assert_limits(out):
    for key, tol in LIMIT_TOLERANCE.items():
        assert abs(out["limit_rel"][key]) < tol, (key, out["limit_rel"][key])


def test_pyhams_hemisphere_limits_and_haskind(cases):
    pytest.importorskip("pyhams")
    out = cases.hemisphere_case("pyhams", HEMISPHERE_MESH, (0.99, 1.98))
    _assert_limits(out)
    # Recorded: heave +0.06 to +0.09 %, surge -0.71 to -0.81 %.
    assert all(abs(v) < 0.005 for v in out["haskind_rel"]["B33_Ns_m"])
    assert all(abs(v) < 0.015 for v in out["haskind_rel"]["B11_Ns_m"])


# pyHAMS 1.3.1, 64 panels (16, 4), x86_64: A33_0, A33_inf, A11_0, A11_inf.
LIMIT_KEYS_64 = ("A33_0", "A33_inf", "A11_0", "A11_inf")
REPORT_64_PANELS = [-0.0317, -0.0368, -0.0142, 0.0613]


def test_pyhams_hemisphere_converges_towards_the_series(cases):
    pytest.importorskip("pyhams")
    coarse = cases.hemisphere_case("pyhams", (16, 4), (1.4,))["limit_rel"]
    fine = cases.hemisphere_case("pyhams", HEMISPHERE_MESH, (1.4,))["limit_rel"]
    for key in LIMIT_TOLERANCE:
        assert abs(fine[key]) < abs(coarse[key]) / 2, key
    # 64 panels, recorded in the report (review round 4)
    assert [coarse[k] for k in LIMIT_KEYS_64] == pytest.approx(REPORT_64_PANELS, abs=5e-5)


def test_pyhams_cylinder_surge_haskind(cases):
    pytest.importorskip("pyhams")
    # 192 panels, 10 m depth; recorded at 384 panels: surge -0.58 to -0.69 %.
    out = cases.cylinder_case("pyhams", (24, 4, 4), (1.0,))
    assert abs(out["haskind_rel"]["B11_Ns_m"][0]) < 0.02
    assert abs(out["haskind_rel"]["B33_Ns_m"][0]) < 0.01


def test_capytaine_direct_matches_the_series_and_indirect_lags(cases):
    pytest.importorskip("capytaine")
    direct = cases.hemisphere_case("capytaine-direct", HEMISPHERE_MESH, (1.4,))
    _assert_limits(direct)
    # The default indirect formulation is further from every limit on the same
    # panels. Recorded: A33_0 +2.39 %, A33_inf +3.44 %, A11_0 +4.89 %, A11_inf +7.13 %.
    indirect = cases.hemisphere_case("capytaine", HEMISPHERE_MESH, (1.4,))
    for key in LIMIT_TOLERANCE:
        assert abs(indirect["limit_rel"][key]) > abs(direct["limit_rel"][key]), key



# --- report text against its own tables (review round 2) ---------------------

REPORT = Path(__file__).resolve().parents[2] / "docs/oss-landscape/pyhams-matched-cases.md"


def _table_rows(text: str, first_cell: str) -> list[list[str]]:
    return [
        [c.strip() for c in line.strip("|").split("|")]
        for line in text.splitlines()
        if line.startswith(f"| {first_cell}")
    ]


def _pct(cell: str) -> float:
    return float(cell.replace("%", "").strip())


def test_report_extrapolation_matches_table_1():
    """e_1024 + (e_1024 - e_256) / 3 from Table 1; surge at infinity is +0.213 %, not within 0.2 %."""
    text = REPORT.read_text(encoding="utf-8")
    rows = [r for r in _table_rows(text, "A") if "omega" in r[0]]
    assert len(rows) == 4
    extrapolated = []
    for row in rows:
        e256, e1024 = (_pct(v) for v in row[2].split("/"))
        extrapolated.append(e1024 + (e1024 - e256) / 3)
    assert extrapolated == pytest.approx([-0.00333, 0.01667, 0.04, 0.21333], abs=1e-4)
    assert max(extrapolated) > 0.2
    assert "+0.213 %" in text and "about +0.21 %" in text
    assert "within 0.2 % after" not in text
    # observed order for surge at infinity, 256 -> 1024 panels halves the spacing
    e256, e1024 = (_pct(v) for v in rows[3][2].split("/"))
    assert math.log2(e256 / e1024) == pytest.approx(1.63, abs=0.005)


def test_report_cylinder_indirect_ranges_match_table_3():
    text = REPORT.read_text(encoding="utf-8")
    rows = [r for r in _table_rows(text, "") if r[0] in {"0.5", "1.0", "2.0"} and len(r) == 10]
    assert len(rows) == 3
    a33 = sorted(abs(_pct(r[4])) for r in rows)
    b33 = sorted(abs(_pct(r[8])) for r in rows)
    assert (a33[0], a33[-1]) == (2.16, 2.56)
    assert (b33[0], b33[-1]) == (5.03, 5.53)
    assert "2.16 % to 2.56 %" in text and "5.03 % to 5.53 %" in text
    assert "3 % to 5 % from the cylinder" not in text
    # pyHAMS against Capytaine-direct, B33 at 2 rad/s
    assert 100 * ((1 + _pct(rows[2][6]) / 100) / (1 + _pct(rows[2][7]) / 100) - 1) == pytest.approx(-0.399, abs=5e-4)


def test_report_haskind_caption_renders_as_one_paragraph():
    markdown_it = pytest.importorskip("markdown_it")
    text = REPORT.read_text(encoding="utf-8")
    html = markdown_it.MarkdownIt("commonmark").render(text)
    assert "<code>B / B_Haskind - 1</code>" in html
    caption = html[html.index("Table 2. Floating hemisphere"):]
    caption = caption[: caption.index("</p>")]
    assert "<ol" not in caption and "<ul" not in caption
    assert not any(line.lstrip().startswith("- 1.") for line in text.splitlines())


# --- review round 3 ----------------------------------------------------------


def test_report_does_not_claim_a_proved_convergence_order():
    """Two meshes give pyHAMS orders 1.982, 2.087, 3.000 and 1.632: no asymptotic order is shown."""
    text = REPORT.read_text(encoding="utf-8")
    rows = [r for r in _table_rows(text, "A") if "omega" in r[0]]
    orders = []
    for row in rows:
        e256, e1024 = (abs(_pct(v)) for v in row[2].split("/"))
        orders.append(math.log2(e256 / e1024))
    assert orders == pytest.approx([1.982, 2.087, 3.000, 1.632], abs=5e-4)
    # second order would give 2.20 / 4 = 0.55 % at 1024 panels for surge at infinity, not the 0.71 % reported
    e256, e1024 = (_pct(v) for v in rows[3][2].split("/"))
    assert e256 / 4 == pytest.approx(0.55) and e1024 > 0.55
    flat = " ".join(text.split())
    assert "converges at second order" not in flat
    assert "converge to the series" not in flat
    assert "observed 256 to 1024 panel orders are 1.63 to 3.00" in flat
    assert (round(min(orders), 2), round(max(orders), 2)) == (1.63, 3.00)


def test_report_hemisphere_solver_differences_cover_a33_b33_a11_only():
    """Table 2: largest pyHAMS/Capytaine-direct differences are 0.07 % (A33), 0.24 % (B33), 0.04 % (A11)."""
    text = REPORT.read_text(encoding="utf-8")
    rows = [r for r in _table_rows(text, "") if len(r) == 12 and r[0] in {"0.99", "1.40", "1.98", "2.80"}]
    assert len(rows) == 4
    a33, b33, a11 = (max(abs(_pct(r[i])) for r in rows) for i in (3, 6, 9))
    assert (a33, b33, a11) == (0.07, 0.24, 0.04)
    flat = " ".join(text.split())
    assert "does not compare B11 between solvers" in flat
    assert "2 N s/m" not in flat


@pytest.mark.parametrize("omega, depth", [
    (float("nan"), 10.0), (0.0, 10.0), (-1.0, 10.0), (math.inf, 10.0),
    (1.0, float("nan")), (1.0, 0.0), (1.0, -10.0),
])
def test_wave_number_refuses_nan_and_non_physical_input(cases, omega, depth):
    with pytest.raises(ValueError):
        cases.deep_or_finite_k(omega, depth)


def test_wave_number_and_mesh_accept_numpy_integers(cases):
    assert cases.deep_or_finite_k(np.int32(1), np.int32(10)) == pytest.approx(0.121582, abs=5e-7)
    nodes, panels = cases.hemisphere_panels(np.int32(1), np.int32(8), np.int32(2))
    assert len(nodes) == 17 and len(panels) == 16


@pytest.mark.parametrize("radius", [float("nan"), 0.0, -1.0, math.inf])
def test_hemisphere_mesh_refuses_bad_radius(cases, radius):
    with pytest.raises(ValueError):
        cases.hemisphere_panels(radius)


@pytest.mark.parametrize("n", [3, 64, 200])
def test_gauss_legendre_matches_numpy(cases, n):
    x, w = cases._gauss_legendre(n)
    x_ref, w_ref = np.polynomial.legendre.leggauss(n)
    assert x == pytest.approx(x_ref, abs=1e-13)
    assert w == pytest.approx(w_ref, abs=1e-13)
    assert w.sum() == pytest.approx(2.0, abs=1e-12)


# --- review round 4 ----------------------------------------------------------


def test_report_64_panel_range_matches_its_four_values():
    """64 panels: -3.17, -3.68, -1.42 and +6.13 %; the range is -3.7 % to +6.1 %, not -3.2 %."""
    flat = " ".join(REPORT.read_text(encoding="utf-8").split())
    stated = "At 64 panels pyHAMS gives -3.17 %, -3.68 %, -1.42 % and +6.13 % in table order"
    assert stated in flat
    values = [100 * v for v in REPORT_64_PANELS]
    assert (round(min(values), 1), round(max(values), 1)) == (-3.7, 6.1)
    assert "a range of -3.7 % to +6.1 %" in flat
    assert "-3.2 % to +6.1 %" not in flat
    # 0.4816 rho V for heave at infinity: 0.4816 / 0.5 - 1 = -3.68 %
    assert 100 * (0.4816 / 0.5 - 1) == pytest.approx(values[1], abs=0.01)


def test_cylinder_surge_uses_the_same_denominator_as_heave():
    # 384 panels, 10 m depth, 0.5, 1 and 2 rad/s. Rerun with pyHAMS 1.3.1
    # and Capytaine 3.1.0 direct. Both columns are A11 in kg.
    hams = [674.5549, 700.7974, 853.7899]
    direct = [670.0203, 696.0146, 846.5717]
    gaps = [f"{100 * (h / d - 1):+.2f} %" for h, d in zip(hams, direct)]
    flat = " ".join(REPORT.read_text(encoding="utf-8").split())
    assert f"pyHAMS / Capytaine-direct - 1) gives {gaps[0]}, {gaps[1]} and {gaps[2]}" in flat


@pytest.mark.parametrize("bad", [None, True, np.bool_(True), "1", "", math.nan, -1, math.inf])
def test_physical_inputs_are_real_and_in_range(cases, bad):
    for name, call in [
        ("omega", lambda: cases.deep_or_finite_k(bad, 10)),
        ("radius", lambda: cases.hemisphere_panels(bad)),
        ("radius", lambda: cases.hemisphere_reference(bad)),
        ("x_abs", lambda: cases.haskind_damping(1, bad, "heave", 10)),
    ]:
        with pytest.raises(ValueError, match=name):
            call()


def test_dispersion_at_extreme_scales(cases):
    # tanh(kh) ~ kh at small kh, so k = omega / sqrt(g h).
    assert cases.deep_or_finite_k(1e-40, 10) == pytest.approx(1e-40 / math.sqrt(98.1), rel=1e-13, abs=0)
    assert cases.deep_or_finite_k(2, 1e308) == pytest.approx(4 / 9.81)
    with pytest.raises(ValueError, match="omega"):
        cases.deep_or_finite_k(1e200, math.inf)
    with pytest.raises(ValueError, match="radius"):
        cases.hemisphere_reference(1e200)
    with pytest.raises(ValueError, match="x_abs"):
        cases.haskind_damping(1, 1e200, "heave", 10)
    with pytest.raises(ValueError, match="omega"):
        cases.haskind_damping(4e154, 1, "heave", 10)
    assert cases.haskind_damping(1, 0, "heave", 10) == 0


def test_order_and_mesh_boundaries(cases):
    for bad in (True, 4.5, "4", 0, -1, 10**100):
        with pytest.raises(ValueError, match="n_phi"):
            cases.hemisphere_panels(1, 3, bad)
        with pytest.raises(ValueError, match="nmax"):
            cases.hemisphere_limit("heave", "infinite", bad)
        with pytest.raises(ValueError, match="n"):
            cases._gauss_legendre(bad)
    # The coarse series must reach n=2 for both reflected non-dipole modes.
    with pytest.raises(ValueError, match="nmax"):
        cases.hemisphere_limit("surge", "infinite", 3)
    assert cases.hemisphere_limit("heave", "infinite", 4) == pytest.approx(0.5)
    assert len(cases.hemisphere_panels(1, 3, 1)[1]) == 3
    assert cases._gauss_legendre(1)[1].tolist() == [2.0]
    # Integral of the squared constant polynomial on [-1,1] is one.
    assert cases._legendre_bar(0, 0, np.array([-1, 1]))[0] == pytest.approx([2**-0.5] * 2)


@pytest.mark.parametrize("bad", [[], [0], [False], ["1"], [math.nan], [1, 1], [math.inf], [-1], [1e300]])
def test_solver_inputs_checked_before_native_calls(cases, bad, monkeypatch):
    for name in ("pyhams", "capytaine"):
        monkeypatch.setitem(sys.modules, name, None)
    nodes, panels = cases.hemisphere_panels(1, 8, 2)
    for run in (cases.run_pyhams, cases.run_capytaine):
        with pytest.raises(ValueError, match="omegas"):
            run(nodes, panels, math.inf, bad)


def test_solver_geometry_and_controls(cases, monkeypatch):
    for name in ("pyhams", "capytaine"):
        monkeypatch.setitem(sys.modules, name, None)
    nodes, panels = cases.hemisphere_panels(1, 8, 2)
    for run in (cases.run_pyhams, cases.run_capytaine):
        for depth in (-math.inf, True, 0, 1, math.nan):
            with pytest.raises(ValueError, match="depth"):
                run(nodes, panels, depth, [1])
        with pytest.raises(ValueError, match="panels"):
            run(nodes, [(0, 1, 2)], 10, [1])
        with pytest.raises(ValueError, match="nodes"):
            run([(0, 0, math.nan)], panels, 10, [1])
        with pytest.raises(ValueError, match="nodes"):
            run([(False, 0., 0.), *nodes[1:]], panels, 10, [1])
        with pytest.raises(ValueError, match="limits"):
            run(nodes, panels, 10, [1], limits="no")
    with pytest.raises(ValueError, match="threads"):
        cases.run_pyhams(nodes, panels, 10, [1], threads=0)
    with pytest.raises(ValueError, match="method"):
        cases.run_capytaine(nodes, panels, 10, [1], method="other")
    for depth in (0.5, math.inf):
        with pytest.raises(ValueError, match="depth"):
            cases.cylinder_case(depth=depth)
    for case in (cases.hemisphere_case, cases.cylinder_case):
        with pytest.raises(ValueError, match="mesh"):
            case(mesh=())


@pytest.mark.parametrize("key,values", [
    ("B33_Ns_m", []), ("B11_Ns_m", [-1]), ("B11_Ns_m", [math.nan]), ("X3_N_m", [1, 1]),
    ("X1_N_m", [0]), ("omegas", []),
])
def test_haskind_requires_complete_finite_pairs(cases, key, values):
    result = {k: [1.] for k in ("omegas", "B33_Ns_m", "B11_Ns_m", "X3_N_m", "X1_N_m")}
    result[key] = values
    with pytest.raises(ValueError, match=key):
        cases.haskind_errors(result, 10)


def test_cylinder_reference_in_standalone_solver_environment(cases, monkeypatch):
    # The documented NumPy 2 environment has no installed digitalmodel package.
    monkeypatch.setitem(sys.modules, "digitalmodel.hydrodynamics.diffraction.analytical_cylinder", None)
    result = {k: [1.] for k in ("omegas", "A33_kg", "B33_Ns_m", "B11_Ns_m", "X3_N_m", "X1_N_m")}
    monkeypatch.setattr(cases, "_solve", lambda *args: result)
    ref = cases.cylinder_case(omegas=[1.])["reference"]
    # Table 3, 60-mode eigenfunction solution, g = 9.80665 m/s².
    assert ref["A33_kg"] == pytest.approx([2352.5], abs=0.05)
    assert ref["B33_Ns_m"] == pytest.approx([383.6], abs=0.05)



def test_hams_cannot_broadcast_a_missing_frequency(cases, monkeypatch):
    from types import SimpleNamespace

    def noop(*args, **kwargs):
        pass

    zeros = np.zeros((6, 6, 1))
    ph = SimpleNamespace(create_hams_dirs=noop, write_hydrostatic_file=noop,
                         write_control_file=noop, run_hams=noop,
                         read_wamit1=lambda _: (zeros, zeros, [1.0]),
                         read_wamit3=lambda _: (zeros, None, None, None, [1.0], [0.0]))
    monkeypatch.setitem(sys.modules, "pyhams", SimpleNamespace(pyhams=ph))
    monkeypatch.setattr(cases.cyl, "write_pnl", noop)
    monkeypatch.setattr(np, "loadtxt", noop)
    nodes, panels = cases.hemisphere_panels(1, 3, 1)
    with pytest.raises(RuntimeError, match="frequencies"):
        cases.run_pyhams(nodes, panels, math.inf, [1, 1.000001])


def test_cli_refuses_invalid_mesh_even_without_solvers(cases, monkeypatch):
    monkeypatch.setattr(cases, "_available", lambda name: False)
    with pytest.raises(ValueError, match="n_phi"):
        cases.main(["--meshes", "3"])


def test_hams_rejects_double_exponent_before_fortran(cases, monkeypatch):
    # pyHAMS 1.3.1 appends D0, turning 1e+16 into an invalid 1e+16D0.
    monkeypatch.setitem(sys.modules, "pyhams", None)
    nodes, panels = cases.hemisphere_panels(1, 3, 1)
    with pytest.raises(ValueError, match="depth"):
        cases.run_pyhams(nodes, panels, 1e16, [1])
    with pytest.raises(ImportError):
        cases.run_pyhams(nodes, panels, math.nextafter(1e16, 0), [1])
