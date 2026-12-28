# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Rebuild and independent value checks for the AQWA module report (#3314).

Expected values come from hand arithmetic written here or from the worked
values stated in src/digitalmodel/hydrodynamics/aqwa/docs/damping-basis.md,
never from the builder.
"""
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_aqwa_module_report.py"
REPORT = ROOT / "docs/reports/modules/aqwa"
GENERATED = ("index.html", "results.json", "changes.json", "README.md")
DRAG = 4.0 / (3.0 * math.pi) * 1025.0 * 1.0 * 10.0  # (4/(3 pi)) rho Cd A, E1
OMEGA = np.array([0.25, 0.5, 1.0])
# Heading quadrature of the heave RAO rows (0.6, 0.8), (1, 1), (0.2, 0.2).
HEAVE_RMS = np.array([math.sqrt((0.6**2 + 0.8**2) / 2), 1.0, 0.2])
VISCOUS = {"B33": DRAG * OMEGA * HEAVE_RMS,               # E2, X = 1 m x RAO
           "B44": 2 * DRAG * 10.0**3 * OMEGA * 0.1,         # E3, two members, |r| = 10 m
           "B55": np.zeros(3)}                              # no pitch members
RADIATION = {"B33": np.array([3000.0, 2000.0, 1000.0]),
             "B44": np.full(3, 1.0e5), "B55": np.full(3, 5.0e5)}
EXTERNAL = {"B33": np.zeros(3), "B44": np.full(3, 5.0e4), "B55": np.zeros(3)}
# The synthetic inputs restated by hand; results.json must echo exactly these.
INPUTS = {
    "deck6": {"1": [["PERD", 1, 3, [20.0, 10.0, 5.0]], ["DIRN", 1, 3, [-180.0, -90.0, 0.0]]],
              "2": [["FREQ", 0, 5, [0.2, 1.0]], ["HRTZ", 6, 6, [0.25]],
                    ["DIRN", 1, 1, [45.0]]]},
    "omega_rad_s": [0.25, 0.5, 1.0],
    "wave_amplitude": {"value": 1.0, "unit": "m"},
    "heave_rao_m_per_m": [[0.6, 0.8], [1.0, 1.0], [0.2, 0.2]],
    "drag_members": {"heave": [{"cd": 1.0, "area": 10.0}],
                     "roll": [{"cd": 1.0, "area": 10.0, "lever_arm": 10.0},
                              {"cd": 1.0, "area": 10.0, "lever_arm": -10.0}]},
    "fluid_density_kg_m3": 1025.0,
    "radiation": {"B33": [3000.0, 2000.0, 1000.0], "B44": [1.0e5] * 3, "B55": [5.0e5] * 3},
    "external": {"B44": [5.0e4] * 3},
    "resonance_grid_rad_s": [0.2, 0.4, 0.6, 0.8],
    "inertia": {"I33": 1.0e7, "I44": 1.0e9, "I55": 7.0e9},
    "restoring": {"C33": 3.75e6, "C44": 2.0e8, "C55": 2.4e9},
    "total_damping": {"B33": [3.0e5] * 4, "B44": [1.0e7] * 4, "B55": [2.0e8] * 4},
    "added_mass_infinite": {"A33": 5.0e6, "A44": 2.0e8, "A55": 2.5e9},
    # A55 = 3e9 - 1e9 omega at 0.2, 0.4, 0.6 and 0.8 rad/s.
    "added_mass_frequency": {"A33": [5.0e6] * 4, "A44": [2.0e8] * 4,
                             "A55": [2.8e9, 2.6e9, 2.4e9, 2.2e9]},
    "lis_frame": {"freq": [0.5, 2.0], "heave": [1.2, 0.25]},
}


FLAGS = {"velocity_flag", "acceleration_flag", "returns_frame"}


def shown(stored, hand, spec):
    """The stored values print as the hand values at the precision the report shows."""
    stored, hand = np.atleast_1d(stored).tolist(), np.atleast_1d(hand).tolist()
    assert [format(v, spec) for v in stored] == [format(v, spec) for v in hand]


def builder():
    spec = importlib.util.spec_from_file_location("aqwa_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def committed():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def test_rebuild_matches_committed_report(tmp_path):
    out = tmp_path / "out"
    builder().write(out, tmp_path / "scratch")
    for name in GENERATED:
        assert (out / name).read_bytes() == (REPORT / name).read_bytes(), (
            f"{name} differs from a fresh build; rerun the builder (see README.md)")
    fresh = json.loads((out / "manifest.json").read_text())
    kept = json.loads((REPORT / "manifest.json").read_text())
    assert fresh["artifacts"] == kept["artifacts"]
    assert fresh["generator_sha256"] == kept["generator_sha256"]


def test_manifest_binds_committed_bytes():
    manifest = json.loads((REPORT / "manifest.json").read_text())
    assert set(manifest["artifacts"]) == set(GENERATED)
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest


def test_inputs_restate_the_synthetic_basis(committed):
    inputs = dict(committed["inputs"])
    # Table 1: 0.1 rad/m written in deg/m is 0.1 x 180/pi = 18/pi = 5.72957795131.
    roll_rao = inputs.pop("roll_rao_deg_per_m")
    assert roll_rao == pytest.approx(18.0 / math.pi, rel=1e-11)
    shown(roll_rao, 18.0 / math.pi, ".6f")  # Table 1 shows 5.729578
    assert inputs == INPUTS


def test_deck6_grids_against_unit_conversions(committed):
    assert len(committed["deck6"]) == 2
    first, second = committed["deck6"]
    assert set(first) == set(second) == {"structure", "omega_rad_s", "directions_deg"}
    # Exact types: True == 1, so a Boolean structure would pass == and print "True".
    assert [type(r["structure"]) for r in (first, second)] == [int, int]
    assert (first["structure"], second["structure"]) == (1, 2)
    two_pi = 2 * math.pi
    # Table 2 shows omega to six decimals and directions to one.
    shown(first["omega_rad_s"], [two_pi / 20, two_pi / 10, two_pi / 5], ".6f")
    shown(second["omega_rad_s"], [0.2, 0.4, 0.6, 0.8, 1.0, two_pi * 0.25], ".6f")
    assert first["omega_rad_s"] == pytest.approx([two_pi / 20, two_pi / 10, two_pi / 5],
                                                 rel=1e-11)
    assert first["directions_deg"] == [-180.0, -90.0, 0.0]
    # Generated FREQ 0.2-1.0 in five steps, then HRTZ 0.25 Hz.
    assert second["omega_rad_s"] == pytest.approx([0.2, 0.4, 0.6, 0.8, 1.0, two_pi * 0.25],
                                                  rel=1e-11)
    assert second["directions_deg"] == [45.0]


def test_viscous_damping_reproduces_basis_examples(committed):
    row = committed["viscous"]
    assert set(row) == {"omega_rad_s", "heave_heading_rms_m_per_m", "B33_N_s_per_m",
                        "B44_N_m_s_per_rad", "B55_N_m_s_per_rad", "citation_code_id"}
    assert row["omega_rad_s"] == [0.25, 0.5, 1.0]
    # Damping basis E2 and E3 worked values, quoted to the digits shown there.
    assert round(row["B33_N_s_per_m"][1], 1) == 2175.1
    assert round(row["B44_N_m_s_per_rad"][1], 1) == 435023.5
    assert row["heave_heading_rms_m_per_m"] == pytest.approx(HEAVE_RMS, rel=1e-11)
    # K = 4350.23511118: B33 = K omega X = 769.020, 2175.118, 870.047 N s/m.
    assert row["B33_N_s_per_m"] == pytest.approx(VISCOUS["B33"], rel=1e-11)
    # Two members at |r| = 10 m, theta = 0.1 rad: 2 K r^3 omega theta
    # = 217511.756, 435023.511, 870047.022 N m s/rad.
    assert row["B44_N_m_s_per_rad"] == pytest.approx(VISCOUS["B44"], rel=1e-11)
    assert row["B55_N_m_s_per_rad"] == [0.0, 0.0, 0.0]
    # Table 3 precision: omega .2f, RAO .6f, damping .1f.
    shown(row["omega_rad_s"], OMEGA, ".2f")
    shown(row["heave_heading_rms_m_per_m"], HEAVE_RMS, ".6f")
    for key, dof in (("B33_N_s_per_m", "B33"), ("B44_N_m_s_per_rad", "B44"),
                     ("B55_N_m_s_per_rad", "B55")):
        shown(row[key], VISCOUS[dof], ".1f")
    assert row["citation_code_id"] == "AQWA-HARMONIC-1"


def test_combination_totals_and_shares_from_inputs(committed):
    rows = committed["combination"]
    assert set(rows) == {"B33", "B44", "B55"}
    # Totals from the inputs alone, never from the stored viscous row:
    # B33 = 3769.020, 4175.118, 1870.047 N s/m; B44 = 367511.756, 585023.511,
    # 1020047.022 N m s/rad; B55 = 500000 + 0 + 0 = 500000 N m s/rad.
    assert rows["B55"]["total"] == [500000.0, 500000.0, 500000.0]
    for dof, row in rows.items():
        assert set(row) == {"total", "radiation", "viscous", "external"}
        parts = {"radiation": RADIATION[dof], "viscous": VISCOUS[dof],
                 "external": EXTERNAL[dof]}
        total = parts["radiation"] + parts["viscous"] + parts["external"]
        assert row["total"] == pytest.approx(total, rel=1e-11)
        shown(row["total"], total, ".1f")  # Table 4 precision
        for name, part in parts.items():
            assert row[name] == pytest.approx(100.0 * part / total, rel=1e-10, abs=1e-12)
            shown(row[name], 100.0 * part / total, ".3f")
        shares = np.add(np.add(row["radiation"], row["viscous"]), row["external"])
        assert shares == pytest.approx(np.full(3, 100.0), rel=1e-10)
    assert rows["B55"]["radiation"] == [100.0, 100.0, 100.0]


def test_resonance_against_basis_and_hand_roots(committed):
    constant = committed["resonance"]["infinite-frequency added mass"]
    dependent = committed["resonance"]["frequency-dependent added mass"]
    # Damping basis E5: omega_n = 0.40824829, T_n = 15.39059796, zeta = 0.0102062073.
    for rows in (constant, dependent):
        roll = rows["roll"]
        assert round(roll["natural_frequency_rad_s"], 8) == 0.40824829
        assert round(roll["natural_period_s"], 8) == 15.39059796
        assert round(roll["zeta_at_natural_frequency"], 10) == 0.0102062073
        heave = rows["heave"]  # C = (I + A) 0.5^2 by construction
        assert heave["natural_frequency_rad_s"] == pytest.approx(0.5, rel=1e-11)
        assert heave["zeta_at_natural_frequency"] == pytest.approx(3.0e5 / (2 * 1.5e7 * 0.5),
                                                                   rel=1e-11)
    # omega^2 (7e9 + 3e9 - 1e9 omega) = 2.4e9: the one root inside 0.2-0.8 rad/s.
    roots = np.roots([-1.0e9, 1.0e10, 0.0, -2.4e9])
    root = [r.real for r in roots if abs(r.imag) < 1e-9 and 0.2 < r.real < 0.8]
    assert len(root) == 1
    # Every row from the inputs alone: M = I + A, omega = sqrt(C/M) (or the cubic
    # root), T = 2 pi/omega, zeta = B/(2 M omega). Heave M = 1.5e7, omega 0.5,
    # T 12.56637061, zeta 0.02; roll M = 1.2e9, T 15.39059796; pitch with A(inf)
    # M = 9.5e9, T 12.50074943; pitch with A(omega) M = 9497303974.39, T 12.49897550.
    # (I + A, omega_n, B, tolerance); the pitch root has the root-search tolerance.
    hand = {
        "heave": (1.0e7 + 5.0e6, math.sqrt(3.75e6 / 1.5e7), 3.0e5, 1e-11),
        "roll": (1.0e9 + 2.0e8, math.sqrt(2.0e8 / 1.2e9), 1.0e7, 1e-11),
    }
    expected = {
        "infinite-frequency added mass": dict(
            hand, pitch=(7.0e9 + 2.5e9, math.sqrt(2.4e9 / 9.5e9), 2.0e8, 1e-10)),
        "frequency-dependent added mass": dict(
            hand, pitch=(7.0e9 + 3.0e9 - 1.0e9 * root[0], root[0], 2.0e8, 1e-9)),
    }
    assert set(committed["resonance"]) == set(expected)
    for label, modes in expected.items():
        rows = committed["resonance"][label]
        assert set(rows) == set(modes)
        for dof, (mass, omega, damping, rel) in modes.items():
            row = rows[dof]
            assert set(row) == {"natural_frequency_rad_s", "natural_period_s",
                                "zeta_at_natural_frequency", "effective_mass_at_resonance"}
            assert row["effective_mass_at_resonance"] == pytest.approx(mass, rel=rel)
            assert row["natural_frequency_rad_s"] == pytest.approx(omega, rel=rel)
            assert row["natural_period_s"] == pytest.approx(2 * math.pi / omega, rel=rel)
            assert row["zeta_at_natural_frequency"] == pytest.approx(
                damping / (2 * mass * omega), rel=rel)
            # Table 5 prints omega and T to 8 decimals, zeta to 10 and I + A as .6e.
            # A tolerance alone lets the last printed digit change; compare as shown.
            shown(row["natural_frequency_rad_s"], omega, ".8f")
            shown(row["natural_period_s"], 2 * math.pi / omega, ".8f")
            shown(row["zeta_at_natural_frequency"], damping / (2 * mass * omega), ".10f")
            shown(row["effective_mass_at_resonance"], mass, ".6e")
    assert constant["heave"]["zeta_at_natural_frequency"] == pytest.approx(0.02, rel=1e-11)
    assert constant["heave"]["natural_period_s"] == pytest.approx(4 * math.pi, rel=1e-11)


LIS_FLAGS = [(True, True), (True, False), (False, True), (False, False)]


def test_lis_transform_returns_frame_for_every_flag(committed):
    rows = committed["lis_transform"]
    assert [(r["velocity_flag"], r["acceleration_flag"]) for r in rows] == LIS_FLAGS
    assert [r["returns_frame"] for r in rows] == [True] * 4
    for row in rows:
        assert set(row) == {"velocity_flag", "acceleration_flag", "returns_frame",
                            "columns", "heave_vel", "heave_acc"}
        # velocity = omega X = 0.5 x 1.2, 2 x 0.25; acceleration = omega^2 X.
        assert row["heave_vel"] == ([0.6, 0.5] if row["velocity_flag"] else None)
        assert row["heave_acc"] == ([0.3, 1.0] if row["acceleration_flag"] else None)
        assert row["columns"] == (["freq", "heave"]
                                  + (["heave_vel"] if row["velocity_flag"] else [])
                                  + (["heave_acc"] if row["acceleration_flag"] else []))


def test_report_has_ten_sections_and_no_nonfinite_values(committed):
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for number in range(1, 11):
        assert f'<h2 id="s{number}">{number}.' in page
    assert 'id="changes-panel"' in page

    def walk(value):
        if isinstance(value, float):
            assert math.isfinite(value)
        elif isinstance(value, dict):
            for item in value.values():
                walk(item)
        elif isinstance(value, list):
            for item in value:
                walk(item)

    walk(committed)


def test_only_flags_are_booleans(committed):
    """True == 1 and False == 0, so == and approx accept a Boolean for a number."""
    def walk(value, key=None):
        if isinstance(value, bool) or isinstance(value, np.bool_):
            assert key in FLAGS, f"Boolean {value!r} under {key!r}"
        elif isinstance(value, dict):
            for name, item in value.items():
                walk(item, name)
        elif isinstance(value, list):
            for item in value:
                walk(item, key)
        elif key in FLAGS:
            raise AssertionError(f"{key} is {value!r}, not a Boolean")

    walk(committed)


# --- The value checks must catch a wrong number (after-merge read of #5916) ----
# The rebuild check compares a fresh build with the committed files, so a wrong
# number produced by the module and regenerated into both passes it. Only the
# value checks above stand between such a number and the report.
VALUE_CHECKS = (
    test_inputs_restate_the_synthetic_basis,
    test_deck6_grids_against_unit_conversions,
    test_viscous_damping_reproduces_basis_examples,
    test_combination_totals_and_shares_from_inputs,
    test_resonance_against_basis_and_hand_roots,
    test_lis_transform_returns_frame_for_every_flag,
    test_only_flags_are_booleans,
)


def caught(data):
    """True when at least one value check rejects ``data``."""
    for check in VALUE_CHECKS:
        try:
            check(data)
        except Exception:  # noqa: BLE001 - any refusal counts; the control proves none fire
            return True
    return False


def leaves(value, path=()):
    if isinstance(value, dict):
        for key, item in value.items():
            yield from leaves(item, path + (key,))
    elif isinstance(value, list):
        for index, item in enumerate(value):
            yield from leaves(item, path + (index,))
    else:
        yield path, value


def nodes(value, path=()):
    """Every dict entry and list item, so that each can be removed or shortened.

    List items are yielded too: lists nested directly in lists (the heave RAO
    rows, the Deck-6 cards) are then shortened like any other list.
    """
    if isinstance(value, dict):
        for key, item in value.items():
            yield path + (key,), item
            yield from nodes(item, path + (key,))
    elif isinstance(value, list):
        for index, item in enumerate(value):
            yield path + (index,), item
            yield from nodes(item, path + (index,))


def replaced(data, path, value):
    copy = json.loads(json.dumps(data))
    target = copy
    for key in path[:-1]:
        target = target[key]
    target[path[-1]] = value
    return copy


def removed(data, path):
    copy = json.loads(json.dumps(data))
    target = copy
    for key in path[:-1]:
        target = target[key]
    del target[path[-1]]
    return copy


def wrong_values(value):
    """Wrong replacements for one stored value: a small shift, NaN, or a type change."""
    if isinstance(value, bool):
        return [not value]
    if isinstance(value, (int, float)):
        wrong = [value * (1 + 1e-6) + 1e-6, float("nan")]
        # True == 1 and False == 0 in Python, so a Boolean passes an == or approx check.
        return wrong + ([bool(value)] if value in (0, 1) else [])
    if isinstance(value, str):
        return [value + "?"]
    if value is None:
        return [[0.0]]
    raise TypeError(f"unexpected stored value {value!r}")


def test_value_checks_pass_the_committed_record(committed):
    assert not caught(committed)


def test_every_stored_value_is_independently_checked(committed):
    missed = [(path, wrong) for path, value in leaves(committed)
              for wrong in wrong_values(value)
              if not caught(replaced(committed, path, wrong))]
    assert missed == []


def test_a_missing_entry_or_short_list_is_refused(committed):
    missed = []
    for path, value in nodes(committed):
        if not caught(removed(committed, path)):
            missed.append(("removed", path))
        if isinstance(value, list) and value and not caught(
                replaced(committed, path, value[:-1])):
            missed.append(("shortened", path))
    assert missed == []


def regenerated(tmp_path, edit):
    """Wrap the builder's ``calculate`` with ``edit``, write to scratch and reload."""
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = original(scratch)
        edit(data)
        return data

    module.calculate = wrong
    out = tmp_path / "out"
    module.write(out, tmp_path / "scratch")
    page = (out / "index.html").read_text(encoding="utf-8")
    return json.loads((out / "results.json").read_text(encoding="utf-8")), page


def _pitch(data):
    return data["resonance"]["frequency-dependent added mass"]["pitch"]


# The second reader's repros, each regenerated through the builder:
# B55 total 1.0 at 0.25 rad/s (round 1); a Boolean structure number, printed as
# "True" in Table 2 (round 2, point 1); and two pitch values inside the old 1e-9
# tolerance that change the last digit Table 5 prints (round 2, point 2):
# T 12.4989755083 s shows 12.49897551 (true 12.49897550) and
# zeta 0.020945667752 shows 0.0209456678 (true 0.0209456677).
REGENERATED_FAULTS = {
    "b55-total": (lambda d: d["combination"]["B55"]["total"].__setitem__(0, 1.0),
                  "<td>1.0</td>"),
    "structure-bool": (lambda d: d["deck6"][0].__setitem__("structure", True),
                       "<td>True</td>"),
    "pitch-period": (lambda d: _pitch(d).__setitem__("natural_period_s", 12.4989755083),
                     "<td>12.49897551</td>"),
    "pitch-zeta": (lambda d: _pitch(d).__setitem__("zeta_at_natural_frequency",
                                                    0.020945667752),
                   "<td>0.0209456678</td>"),
}


@pytest.mark.parametrize("fault", sorted(REGENERATED_FAULTS))
def test_wrong_value_from_the_builder_is_caught(tmp_path, fault):
    edit, shown = REGENERATED_FAULTS[fault]
    data, page = regenerated(tmp_path, edit)
    assert shown in page  # the wrong value reached the report
    assert caught(data)


def test_stored_values_accept_numpy_integers_and_refuse_nonfinite():
    module = builder()
    assert module.sig(np.int64(7)) == 7.0 and type(module.sig(np.int64(7))) is float
    assert module.sigs(np.arange(3, dtype=np.int32)) == [0.0, 1.0, 2.0]
    assert module.sigs([[np.int16(1), 2], [3.0, np.float32(0.5)]]) == [1.0, 2.0, 3.0, 0.5]
    for bad in (float("nan"), np.float32("inf"), -math.inf):
        with pytest.raises(ValueError, match="non-finite"):
            module.sig(bad)
    with pytest.raises(ValueError, match="non-finite"):
        module.sigs([1.0, np.nan])


def table_row(page, label):
    start = page.index(f"<td>{label}</td>")
    return page[start:page.index("</tr>", start)]


def test_wave_amplitude_is_credited_to_the_builder_not_the_basis():
    # [B] fixes the convention (peak amplitude, metres) and the motion X = 1 m
    # of E2; it does not prescribe a = 1 m. The 1 m input is the builder's [G].
    row = table_row((REPORT / "index.html").read_text(encoding="utf-8"),
                    "Wave amplitude (m)")
    source = row.rsplit("<td>", 1)[1]
    assert source.startswith("[G]")
    assert "[B] peak-amplitude convention" in source


def test_f1_description_separates_the_two_failure_paths():
    # Before the fix: (on, off) and (off, off) returned None to the CSV writer;
    # (off, on) raised AttributeError inside the acceleration step.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    finding = page[page.index("<li>F1 (fixed)."):]
    finding = finding[:finding.index("</li>")]
    assert "AttributeError" in finding
    assert "returned <code>None</code>" in finding
    assert "velocity off and acceleration on" in finding
    summary = page[page.index("<li>Finding F1 is fixed"):]
    assert "AttributeError" in summary[:summary.index("</li>")]
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert any("AttributeError" in c["change"] for c in changes)


@pytest.mark.parametrize("velocity", ["heave", "omega", "acceleration"])
def test_lis_output_collision_leaves_input_intact(velocity):
    import pandas as pd
    from digitalmodel.hydrodynamics.aqwa.aqwa_lis_files import AqwaLISFiles

    frame = pd.DataFrame({"omega": [0.5], "heave": [1.2]})
    original = frame.copy()
    cfg = {"output_transformation": {
        "flag": True, "input": {"columns": {"frequency": "omega", "transform": ["heave"]}},
        "output": {"rao_velocity": {"flag": True, "columns": [velocity]},
                   "rao_acceleration": {"flag": True, "columns": ["acceleration"]}},
    }}
    with pytest.raises(ValueError, match="column"):
        AqwaLISFiles().get_output_transformed_data(frame, cfg)
    pd.testing.assert_frame_equal(frame, original)


def test_heading_rms_requires_every_heading():
    from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_damping import AqwaDamping

    rms = AqwaDamping().compute_heading_rms
    with pytest.raises(ValueError, match="finite"):
        rms([[0.6, np.nan]])
    assert rms([[0.6, 0.8]])[0] == pytest.approx(math.sqrt(0.5))


def test_identified_deck6_header(tmp_path):
    from digitalmodel.hydrodynamics.aqwa.dat_frequency import (
        parse_frequency_records, read_frequency_grid_file,
    )

    # AQWA 2025 R1 section 10.2, optional identifier in columns 5-6.
    path = tmp_path / "grid.dat"
    path.write_text("    AB    FDR1\n      FREQ    0    5       0.2       1.0\n"
                    "      DIRN    1    1       0.0\n END\n")
    assert read_frequency_grid_file(path)[0] == pytest.approx([0.2, 0.4, 0.6, 0.8, 1])
    assert parse_frequency_records(path.read_text().splitlines())[1] == [0.0]
    assert builder().deck6_text().splitlines()[1][10:14] == "FDR1"


def test_deck6_explicit_frequency_padding():
    from digitalmodel.hydrodynamics.aqwa.dat_frequency import parse_frequency_records

    # Section 10.3. Only indices 1 and 2 are declared in the six F10 fields.
    card = "      FREQ    1    2" + "".join(f"{v:10.3f}" for v in (0.2, 0.4, 0, 0, 0, 0))
    assert parse_frequency_records([card])[0] == [0.2, 0.4]


def test_heading_rms_rejects_hidden_measurements_and_non_numeric_inputs():
    from io import StringIO
    from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_damping import AqwaDamping

    rms = AqwaDamping().compute_heading_rms
    sample = np.genfromtxt(StringIO("0.6,\n"), delimiter=",", usemask=True,
                           filling_values=0, ndmin=2)
    with pytest.raises(ValueError, match="heading amplitudes"):
        rms(sample)
    for bad in (None, np.nan, True, np.bool_(False), 1j, np.timedelta64(1, "ns"),
                np.datetime64("2026-01-01"), "invalid"):
        with pytest.raises(ValueError, match="heading amplitudes"):
            rms([[0.6, bad], [0.8, bad]])
    assert rms(np.empty((0, 2))).shape == (0, 2)
    assert rms([[3, 4]], axis=np.int32(1)) == pytest.approx([math.sqrt(12.5)])


def test_heading_rms_requires_an_integer_axis():
    from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_damping import AqwaDamping

    for axis in (None, True, np.bool_(False), np.timedelta64(1, "ns"), np.nan,
                 np.ma.masked, np.datetime64("2026-01-01"), 1j, "invalid", 1.5):
        with pytest.raises(ValueError, match="axis"):
            AqwaDamping().compute_heading_rms([[3, 4]], axis=axis)
