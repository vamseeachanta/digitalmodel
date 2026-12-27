"""Wave excitation at every WAMIT heading of the OC3 spar, ITI barge and MIT/NREL TLP (#7307).

The WAMIT ``.3`` files of the OpenFAST/r-test cases at commit dd5feaaa hold
headings -180 to 180 deg in 10 deg steps. ``generator_data.yml`` keeps the
0 to 180 deg, 30 deg-step table; every heading is written beside it to
``wave_excitation_all_headings.csv`` (the full table inside the YAML would come
to about 979 kB for the spar, against the 1000 kB pre-commit limit).

Comparators: the spot values are the numbers printed in ``Spar.3`` at the
pinned commit; the 30 deg rows must equal the YAML table; the spar must be
axisymmetric and the barge and TLP mirror-symmetric about the x axis
(|X(-b)| = |X(b)|). The symmetry tolerances are panel-mesh representation
tolerances, not engineering allowables.

Phase comparators (complex excitation X = |X| exp(i phase)): mirroring a hull
about the x-z plane maps heading b to -b and changes the sign of sway, roll and
yaw, so phases 1, 3 and 5 at -b equal those at b and phases 2, 4 and 6 differ by
180 deg. For the axisymmetric spar, X1(b) = X1(0) cos b, X2(b) = X1(0) sin b,
X3(b) = X3(0), X5(b) = X5(0) cos b and X4(b) = -X5(0) sin b, so each phase at b
equals the 0 deg phase of its reference mode, plus 180 deg where the factor is
negative. These follow from symmetry alone; they check the file's internal
consistency, not WAMIT against another solver. Values below 1e-3 of the mode's
peak are skipped, because their phase is set by round-off. The 0.002 deg
tolerance covers the printed digits of ``Spar.3`` (largest deviation found
0.00064 deg).
"""
from __future__ import annotations

import csv
import hashlib
import math
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
WIND = ROOT / "docs" / "domains" / "orcaflex" / "wind"
FOLDERS = ("fowt-oc3-hywind", "fowt-iti-barge", "fowt-mit-nrel-tlp")
FILE = "wave_excitation_all_headings.csv"
HEADINGS = [float(h) for h in range(-180, 181, 10)]
COLUMNS = ["heading deg", "period s"] + [c for m in range(1, 7)
                                        for c in (f"|X{m}|", f"phase{m} deg")]


def _load(folder):
    data = yaml.safe_load((WIND / folder / "generator_data.yml").read_text(encoding="utf-8"))
    raw = (WIND / folder / FILE).read_bytes()
    rows = list(csv.reader(raw.decode("utf-8").splitlines()))
    table = {}
    for row in rows[1:]:
        h, *values = (float(v) for v in row)
        table.setdefault(h, []).append(values)
    return data, raw, rows[0], table


@pytest.mark.parametrize("folder", FOLDERS)
def test_every_heading_is_written_and_pinned(folder):
    data, raw, header, table = _load(folder)
    entry = data["hydrodynamics"]["wave_excitation_all_headings_nondimensional"]
    assert header == COLUMNS == entry["columns"]
    assert entry["file"] == FILE
    assert entry["sha256"] == hashlib.sha256(raw).hexdigest()
    assert sorted(table) == HEADINGS == entry["headings_deg"]
    assert all(len(rows) == 100 for rows in table.values())
    assert "OpenFAST/r-test" in entry["source"] and data["reference_commit"] in entry["source"]


@pytest.mark.parametrize("folder", FOLDERS)
def test_thirty_degree_rows_equal_the_yaml_table(folder):
    data, _, _, table = _load(folder)
    by_heading = data["hydrodynamics"]["wave_excitation_by_heading_nondimensional"]["value"]
    for entry in by_heading:
        assert table[entry["heading_deg"]] == entry["value"]


def test_negative_heading_spot_values_from_spar3():
    _, _, _, table = _load("fowt-oc3-hywind")
    row = {r[0]: r for r in table[-120.0]}[125.664]
    # Spar.3: 0.125664E+03 -0.120000E+03 modes 2 and 4.
    assert row[3:5] == [12.22279, -90.0003]
    assert row[7:9] == [748.9713, -90.0003]


def test_spar_is_axisymmetric_at_every_heading():
    _, _, _, table = _load("fowt-oc3-hywind")
    zero = {r[0]: r for r in table[0.0]}
    for h, rows in table.items():
        c, s = abs(math.cos(math.radians(h))), abs(math.sin(math.radians(h)))
        for row in rows:
            x1, x3, x5 = zero[row[0]][1], zero[row[0]][5], zero[row[0]][9]
            for got, ref, factor in ((row[1], x1, c), (row[3], x1, s), (row[5], x3, 1.0),
                                     (row[7], x5, s), (row[9], x5, c)):
                assert abs(got - ref * factor) <= 1e-4 * ref


@pytest.mark.parametrize("folder", ("fowt-iti-barge", "fowt-mit-nrel-tlp"))
def test_hull_is_mirror_symmetric_about_x(folder):
    _, _, _, table = _load(folder)
    peaks = [max(r[1 + 2 * mode] for rows in table.values() for r in rows) for mode in range(6)]
    for h in HEADINGS:
        for plus, minus in zip(table[h], table[-h]):
            assert plus[0] == minus[0]
            for mode, peak in enumerate(peaks):
                assert abs(plus[1 + 2 * mode] - minus[1 + 2 * mode]) <= 1e-4 * peak


PHASE_TOL_DEG = 0.002
SMALL = 1e-3


def _wrap(angle):
    return (angle + 180.0) % 360.0 - 180.0


@pytest.mark.parametrize("folder", ("fowt-iti-barge", "fowt-mit-nrel-tlp"))
def test_mirror_phases_about_x(folder):
    _, _, _, table = _load(folder)
    peaks = [max(r[1 + 2 * mode] for rows in table.values() for r in rows) for mode in range(6)]
    checked = 0
    for h in HEADINGS:
        if h <= 0.0:
            continue
        for plus, minus in zip(table[h], table[-h]):
            for mode, peak in enumerate(peaks):
                if plus[1 + 2 * mode] < SMALL * peak:
                    continue
                shift = 0.0 if mode in (0, 2, 4) else 180.0
                dev = _wrap(minus[2 + 2 * mode] - plus[2 + 2 * mode] - shift)
                assert abs(dev) <= PHASE_TOL_DEG, (folder, h, plus[0], mode + 1, dev)
                checked += 1
    assert checked > 5000


def test_spar_phases_follow_axisymmetry():
    _, _, _, table = _load("fowt-oc3-hywind")
    zero = {r[0]: r for r in table[0.0]}
    peaks = {m: max(r[1 + 2 * (m - 1)] for rows in table.values() for r in rows)
             for m in (1, 3, 5)}
    checked = 0
    for h, rows in table.items():
        c, s = math.cos(math.radians(h)), math.sin(math.radians(h))
        for row in rows:
            ref_row = zero[row[0]]
            for mode, ref, factor in ((1, 1, c), (2, 1, s), (3, 3, 1.0), (5, 5, c), (4, 5, -s)):
                amp_ref, phase_ref = ref_row[1 + 2 * (ref - 1)], ref_row[2 + 2 * (ref - 1)]
                if abs(factor) * amp_ref < SMALL * peaks[ref]:
                    continue
                expected = phase_ref + (0.0 if factor > 0 else 180.0)
                dev = _wrap(row[2 + 2 * (mode - 1)] - expected)
                assert abs(dev) <= PHASE_TOL_DEG, (h, row[0], mode, dev)
                checked += 1
    assert checked > 10000
