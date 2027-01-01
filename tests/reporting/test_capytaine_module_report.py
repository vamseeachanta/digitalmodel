# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the capytaine module report (#3316).

Expected values are the hand calculations H1 to H5 of the report, section 5,
never builder output.
"""
import cmath
import copy
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_capytaine_module_report.py"
REPORT = ROOT / "docs/reports/modules/capytaine"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("capytaine_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def coupled_hand(f_surge, f_pitch):
    """Cramer's rule on the 2 x 2 surge-pitch impedance, exp(-i w t)."""
    w, m, zg = 0.6, 1.0e6, -2.0
    m11, m15, m55 = m, m * zg, 2.0e8 + m * zg**2
    z11 = -w**2 * (m11 + 1.0e5) - 1j * w * 1.0e4 + 1.0e5
    z15 = -w**2 * m15
    z55 = -w**2 * (m55 + 2.0e7) - 1j * w * 1.0e6 + 5.0e8
    det = z11 * z55 - z15 * z15
    return (f_surge * z55 - z15 * f_pitch) / det, (z11 * f_pitch - z15 * f_surge) / det, z11


def assert_hand_values(data):
    # H1: single-DOF heave, omega_n = 1 rad/s.
    hv = data["heave_rao"]
    assert hv["1"]["amplitude_m_m"] == pytest.approx(20.0, **EXACT)
    assert hv["1"]["phase_deg"] == pytest.approx(90.0, **EXACT)
    z = 9.0e5 - 2.5e4j
    assert hv["0.5"]["amplitude_m_m"] == pytest.approx(1.0e6 / abs(z), **EXACT)
    assert hv["0.5"]["phase_deg"] == pytest.approx(math.degrees(math.atan2(2.5e4, 9.0e5)), **EXACT)
    assert data["undamped_resonance_refused"].startswith("Impedance matrix is singular")
    # H2: rigid-body mass about the origin, CoG (0, 0, -2) m.
    rm = data["rigid_mass"]
    assert rm["M11_kg"] == 1.0e6
    assert rm["M15_kg_m"] == pytest.approx(-2.0e6, **EXACT)
    assert rm["M24_kg_m"] == pytest.approx(2.0e6, **EXACT)
    assert rm["M44_kg_m2"] == pytest.approx(1.04e8, **EXACT)
    assert rm["M55_kg_m2"] == pytest.approx(2.04e8, **EXACT)
    assert rm["M66_kg_m2"] == pytest.approx(2.0e8, **EXACT)
    # H3: coupled solve, and the diagonal-only value it differs from.
    for label, (fs, fp) in (("surge_only", (1.0e5, 0.0)), ("pitch_only", (0.0, 1.0e6))):
        surge, pitch, z11 = coupled_hand(fs, fp)
        got = data["coupled_rao"][label]
        assert complex(got["surge_re"], got["surge_im"]) == pytest.approx(surge, rel=1e-10)
        assert complex(got["pitch_re"], got["pitch_im"]) == pytest.approx(pitch, rel=1e-10)
    surge, _, z11 = coupled_hand(1.0e5, 0.0)
    assert data["coupled_surge_amplitude_m_m"] == pytest.approx(abs(surge), rel=1e-10)
    assert data["diagonal_only_surge_amplitude_m_m"] == pytest.approx(abs(1.0e5 / z11), **EXACT)
    assert abs(abs(surge) - abs(1.0e5 / z11)) > 1e-3 * abs(surge)
    # H4: A(T) = a + b T gives a quadratic in T.
    c, a, b, m = 1.2e6 / (4 * math.pi**2), 1.0e5, 2.0e4, 1.0e6
    t_n = (b + math.sqrt(b * b + 4 * c * (m + a))) / (2 * c)
    assert data["natural_period_s"] == pytest.approx(t_n, rel=1e-5)
    assert t_n == pytest.approx(6.353668, rel=1e-6)
    # Finding F4, fixed by #6845: |T - Tn| <= (0.2 + 16 eps) Tn keeps every exact edge.
    flags = data["drag_band_flags"]
    assert set(flags) == {"6", "10"}
    for row in flags.values():
        assert len(row) == 3 and all(flag is True for flag in row)
    # H5: package defaults.
    assert data["period_range"] == {"n": 30, "omega_first_rad_s": pytest.approx(2 * math.pi / 5, **EXACT),
                                    "rho_kg_m3": 1025.0, "g_m_s2": 9.81}
    kt = data["kochin_theta"]
    assert (kt["n"], kt["first_rad"]) == (181, -0.1)
    assert kt["last_rad"] == pytest.approx(2 * math.pi + 0.1, **EXACT)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_heave_phase_follows_capytaine_time_convention():
    """exp(-i w t): Z = K - w^2 (M + A) - i w B, so the resonance phase is +90 deg."""
    phase = math.degrees(cmath.phase(1.0e6 / (-1j * 1.0 * 5.0e4)))
    assert phase == pytest.approx(90.0, **EXACT)
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert data["heave_rao"]["1"]["phase_deg"] == pytest.approx(phase, **EXACT)


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["heave_rao"]["1"]["amplitude_m_m"] = 19.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_the_bound_sources():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    reviewed = manifest["reviewed_sources"]
    assert set(reviewed) == set(module.SPEC.sources)
    changed = [path for path in reviewed if reviewed[path] != manifest["sources"][path]]
    expected = (
        "cylinder_benchmark.py", "docs/agent-pack.md", "lid.py", "mean_drift.py",
        "models.py", "rao.py", "results.py", "screening.py", "screening_io.py", "solver.py",
    )
    assert changed == manifest["changed_since_review"] == [
        f"{module.PACKAGE}/{name}" for name in expected
    ]
    for path in reviewed:
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == manifest["sources"][path]
    try:
        module.kit.check_reviewed_revision(module.SPEC, dict(manifest, sources=reviewed))
    except LookupError as exc:
        pytest.skip(str(exc))


def test_reviewed_revision_is_a_commit_of_main():
    """A squash merge drops the branch commit, so the revision must be on main (#9588).

    A full clone then reports "not a commit of this repository" from
    ``check_reviewed_revision``; this test names the cause instead.
    """
    module = builder()
    git = module.kit._git
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    if git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    main = "refs/remotes/origin/main"
    if git("rev-parse", "--verify", "--quiet", main).returncode:
        pytest.skip("origin/main is unavailable, cannot prove ancestry")
    assert git("merge-base", "--is-ancestor", revision, main).returncode == 0, \
        f"{revision} is not an ancestor of {main}"


def test_findings_name_their_issues():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = page.split('<h2 id="s8">', 1)[1].split('<h2 id="s9">', 1)[0]
    for label, issue in (("F1", "#6741"), ("F2", "#6741"), ("F3", "#6741")):
        assert f"{label} (open, {issue})" in findings
    assert "F4 (fixed, #6742, closed by #6845)" in findings
    assert "F4 (open" not in page
    assert "NOT_EVALUATED" in findings


@pytest.mark.parametrize("omega", [float("nan"), None, True, "1", [], 0, -1, 1e308, 1e-180, 5e-324])
def test_synthetic_bem_refuses_unusable_frequency(omega):
    with pytest.raises((TypeError, ValueError), match="omega"):
        builder()._bem([omega], [[[1]]], [[[0]]], [[[1]]], ["Heave"])


@pytest.mark.parametrize("field, value", [
    (1, [[[True]]]), (2, [[["0"]]]), (2, [[[-1.0]]]), (3, [[[None]]]), (3, []), (4, [""]),
])
def test_synthetic_bem_rejects_malformed_arrays_and_dofs(field, value):
    args = [[1.0], [[[1]]], [[[0]]], [[[1]]], ["Heave"]]
    args[field] = value
    with pytest.raises((ValueError, TypeError)):
        builder()._bem(*args)


def test_build_requires_explicit_directories(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    module = builder()
    with pytest.raises(ValueError, match="output"):
        module.build(tmp_path, "")
    with pytest.raises(ValueError, match="scratch"):
        module.calculate("")


def test_band_rows_survive_sorted_json():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    sections = builder().sections(data)
    summary, results = sections[0], sections[6]
    assert "<td>6</td><td>4.8, 7.2, 6</td>" in results
    assert "<td>10</td><td>8, 12, 10</td>" in results
    assert "four band edges and both centres" in summary


def test_report_methods_and_tolerances():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    sections = builder().sections(data)
    assert "WaveConditions.omega_array()" not in sections[1]
    assert "CapytaineSolver.body()" not in sections[1]
    assert f"{1.2e6 / (4 * math.pi**2):.3f} N/m" in sections[4]
    assert "1e-10" in sections[5]


@pytest.mark.parametrize("value", [True, float("nan"), -1.0])
def test_sections_refuse_invalid_amplitude(value):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["heave_rao"]["1"]["amplitude_m_m"] = value
    with pytest.raises((TypeError, ValueError)):
        builder().sections(data)


def test_text_cannot_signal_a_positive_band_flag():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["drag_band_flags"]["6"][0] = "no"
    with pytest.raises(ValueError):
        builder().sections(data)


def test_integer_cannot_stand_in_for_a_band_flag():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["drag_band_flags"]["6"][0] = 1
    with pytest.raises(AssertionError):
        assert_hand_values(data)
