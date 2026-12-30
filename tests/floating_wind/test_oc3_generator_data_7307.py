"""OC3-Hywind spar: hydrodynamic generator data from the OpenFAST r-test (#7307).

``docs/domains/orcaflex/wind/fowt-oc3-hywind/generator_data.yml`` is written by
``scripts/fowt/extract_oc3_generator_data.py`` from the OpenFAST/r-test files
at commit dd5feaaa (WAMIT ``Spar.hst`` and ``Spar.1``; HydroDyn input of case
5MW_OC3Spar_DLL_WTurb_WavesIrr). It is the hydrodynamic input of a later
OC3 OrcaFlex builder, in the layout of the OC4 folder.

Spot values are the numbers printed in the pinned source files. The closed-form
comparators below use only the HydroDyn member geometry (joints at z = -120,
-12, -4 and +10 m; diameters 9.4 m and 6.5 m) and ``math``; they do not import
the extraction script. The WAMIT panel model gives the waterline about 0.18 %
smaller than the 6.5 m circle, so the hydrostatic checks hold to a relative
2.5e-3; that bound is a panel-discretisation tolerance, not an engineering
allowable.

The strip-theory member tests read the joints, property sets, simple
coefficients and members from the generator data and rebuild the displaced
volume from those members alone; it must equal PtfmVol0 to 1e-6 relative.
"""
from __future__ import annotations

import importlib.util
import math
import os
from pathlib import Path

import pytest
import yaml

from digitalmodel.common import validate

ROOT = Path(__file__).resolve().parents[2]
FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-oc3-hywind"
SCRIPT = ROOT / "scripts" / "fowt" / "extract_oc3_generator_data.py"
COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
RAW_ENV = "DIGITALMODEL_OC3_RAW"


@pytest.fixture(scope="module")
def data():
    return yaml.safe_load((FOLDER / "generator_data.yml").read_text(encoding="utf-8"))


def _module():
    spec = importlib.util.spec_from_file_location("extract_oc3", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _hydro(data, key):
    return data["hydrodynamics"][key]["value"]


def test_every_value_carries_unit_and_pinned_source(data):
    assert data["reference_commit"] == COMMIT
    for key, entry in data["hydrodynamics"].items():
        assert entry["unit"], key
        assert "OpenFAST/r-test" in entry["source"] and COMMIT in entry["source"], key


def test_spot_values_from_the_pinned_files(data):
    assert _hydro(data, "wamit_length_scale") == 1.0
    assert _hydro(data, "reference_volume") == 8029.21  # HydroDyn PtfmVol0
    hst = _hydro(data, "hydrostatic_stiffness_nondimensional")
    assert hst[2][2] == 33.12247  # Spar.hst 3 3
    assert hst[3][3] == hst[4][4] == -497341.4  # Spar.hst 4 4 and 5 5
    zero = _hydro(data, "added_mass_zero_frequency_nondimensional")
    infinite = _hydro(data, "added_mass_infinite_frequency_nondimensional")
    assert zero[0][0] == 7787.967 and zero[0][4] == -474568.4  # Spar.1 period -1
    assert infinite[0][0] == 7569.865 and infinite[2][2] == 235.3706  # Spar.1 period 0
    assert infinite[4][4] == 37010910.0


def test_additional_stiffness_and_damping_from_hydrodyn(data):
    stiffness = _hydro(data, "additional_linear_stiffness")
    damping = _hydro(data, "additional_linear_damping")
    quadratic = _hydro(data, "additional_quadratic_damping")
    assert stiffness[5][5] == 98340000.0  # AddCLin 6 6, the only non-zero entry
    assert sum(abs(v) for row in stiffness for v in row) == 98340000.0
    assert [damping[i][i] for i in range(6)] == [100000.0, 100000.0, 130000.0, 0.0, 0.0, 13000000.0]
    assert all(v == 0.0 for row in quadratic for v in row)


def test_radiation_table_spans_periods_with_named_columns(data):
    table = data["hydrodynamics"]["radiation_by_period_nondimensional"]
    assert table["columns"][:2] == ["period s", "A11"]
    periods = [row[0] for row in table["value"]]
    assert periods == sorted(periods) and periods[0] > 0.0
    assert all(len(row) == len(table["columns"]) for row in table["value"])


def _member_geometry():
    """Displaced volume and its first moment about SWL from the HydroDyn members."""
    sections = [(-120.0, -12.0, 9.4, 9.4), (-12.0, -4.0, 9.4, 6.5), (-4.0, 0.0, 6.5, 6.5)]
    volume = moment = 0.0
    for z0, z1, d0, d1 in sections:
        h = z1 - z0
        r0, r1 = d0 / 2, d1 / 2
        v = math.pi * h * (r0 * r0 + r0 * r1 + r1 * r1) / 3  # frustum
        # Centroid of a frustum above its larger-radius base z0 (exact for r0 = r1 too).
        zc = z0 + h * (r0 * r0 + 2 * r0 * r1 + 3 * r1 * r1) / (4 * (r0 * r0 + r0 * r1 + r1 * r1))
        volume += v
        moment += v * zc
    return volume, moment


def test_reference_volume_against_member_geometry(data):
    volume, _ = _member_geometry()
    assert _hydro(data, "reference_volume") == pytest.approx(volume, rel=1e-6)


def test_heave_stiffness_against_waterplane_circle(data):
    area = math.pi * 6.5**2 / 4
    assert _hydro(data, "hydrostatic_stiffness_nondimensional")[2][2] == pytest.approx(area, rel=2.5e-3)


def test_roll_stiffness_against_waterplane_inertia_and_buoyancy_moment(data):
    _, moment = _member_geometry()
    expected = math.pi * 6.5**4 / 64 + moment  # C44/(rho g) = I_wp + V z_B, mass term excluded
    assert _hydro(data, "hydrostatic_stiffness_nondimensional")[3][3] == pytest.approx(expected, rel=2.5e-3)


def test_extraction_pins_recorded_source_digests(data):
    module = _module()
    assert set(module.EXPECTED_SHA256) == set(module.FILES)
    assert {module.FILES[k]: v for k, v in module.EXPECTED_SHA256.items()} == data["source_sha256"]


def test_extraction_rejects_unpinned_source_before_parsing(tmp_path):
    module = _module()
    for path in module.FILES.values():
        (tmp_path / Path(path).name).write_bytes(b"not the pinned r-test file\n")
    with pytest.raises(ValueError, match="source digest mismatch"):
        module.build(tmp_path)


@pytest.mark.skipif(not os.environ.get(RAW_ENV), reason=f"raw r-test files not present; set {RAW_ENV}")
def test_extraction_reproduces_committed_file(tmp_path):
    _module().main(["x", os.environ[RAW_ENV], str(tmp_path)])
    assert (tmp_path / "generator_data.yml").read_bytes() == (FOLDER / "generator_data.yml").read_bytes()


def _excitation(data):
    return data["hydrodynamics"]["wave_excitation_by_period_nondimensional"]


def test_excitation_table_spot_values_from_spar3(data):
    table = _excitation(data)
    assert table["columns"] == ["period s", "|X1|", "phase1 deg", "|X3|", "phase3 deg",
                                "|X5|", "phase5 deg"]
    assert table["heading_deg"] == 0.0
    rows = {row[0]: row for row in table["value"]}
    # Spar.3, period 125.664 s, heading 0, modes 1, 3 and 5.
    assert rows[125.664] == [125.664, 14.1137, 89.9997, 31.43565, 0.0003827342,
                             864.8404, -90.0003]
    periods = [row[0] for row in table["value"]]
    assert periods == sorted(periods) and len(periods) == 100
    assert "OpenFAST/r-test" in table["source"] and COMMIT in table["source"]


def _wave_number(omega, depth, g=9.80665):
    """Finite-depth linear dispersion, omega^2 = g k tanh(k h), by bisection."""
    lo, hi = 1e-12, 10.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        lo, hi = (lo, mid) if g * mid * math.tanh(mid * depth) > omega * omega else (mid, hi)
    return lo


def _froude_krylov_heave(period, depth=320.0):
    """Undisturbed-pressure heave force / (rho g A) on the HydroDyn member geometry.

    Pressure on the 9.4 m base at z = -120 m less the pressure on the taper between
    z = -12 m and -4 m (9.4 m to 6.5 m), integrated by the midpoint rule.
    """
    k = _wave_number(2 * math.pi / period, depth)

    def p(z):
        return math.cosh(k * (z + depth)) / math.cosh(k * depth)

    rb, rw, n = 4.7, 3.25, 4000
    dr = (rw - rb) / 8.0
    taper = 0.0
    for i in range(n):
        z = -12.0 + 8.0 * (i + 0.5) / n
        taper += p(z) * 2 * math.pi * (rb + dr * (z + 12.0)) * (-dr) * 8.0 / n
    return p(-120.0) * math.pi * rb * rb - taper


def test_long_wave_heave_excitation_against_froude_krylov(data):
    """At the longest period (ka = 0.004) diffraction is small; WAMIT heave matches the
    undisturbed-pressure force within 5e-3. That bound covers the 0.18 % panel waterline
    and is a representation tolerance, not an engineering allowable."""
    rows = {row[0]: row for row in _excitation(data)["value"]}
    assert rows[125.664][3] == pytest.approx(_froude_krylov_heave(125.664), rel=5e-3)


def test_excitation_rows_have_seven_columns_and_wrapped_phases(data):
    table = _excitation(data)
    for row in table["value"]:
        assert len(row) == len(table["columns"])
        assert all(abs(phase) <= 180.0 for phase in row[2::2])
        assert all(amplitude >= 0.0 for amplitude in row[1::2])


HEADINGS = [0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0]


def _by_heading(data):
    return data["hydrodynamics"]["wave_excitation_by_heading_nondimensional"]


def test_heading_table_spot_values_from_spar3(data):
    table = _by_heading(data)
    assert table["columns"] == ["period s"] + [
        c for m in range(1, 7) for c in (f"|X{m}|", f"phase{m} deg")]
    assert [entry["heading_deg"] for entry in table["value"]] == HEADINGS
    rows = {row[0]: row for row in table["value"][3]["value"]}  # heading 90 deg
    # Spar.3, period 125.664 s, heading 90, modes 2 and 4.
    assert rows[125.664][3:5] == [14.11364, 89.9997]
    assert rows[125.664][7:9] == [864.837, 89.9997]
    assert "OpenFAST/r-test" in table["source"] and COMMIT in table["source"]


def test_heading_zero_matches_the_heading_zero_table(data):
    zero = _by_heading(data)["value"][0]["value"]
    assert [[r[0], *r[1:3], *r[5:7], *r[9:11]] for r in zero] == _excitation(data)["value"]


def test_axisymmetry_does_not_recover_phase(data):
    entries = _by_heading(data)["value"]
    # Spar.3 surge at 125.664 s, 0 and 180 deg. Equal magnitudes hide a sign change.
    first, last = (entry["value"][-1] for entry in (entries[0], entries[-1]))
    assert first[0] == last[0] == 125.664
    assert first[1] == pytest.approx(last[1], rel=1e-4)
    assert first[2] - last[2] == pytest.approx(180.0)
    sources = (FOLDER / "SOURCES.md").read_text(encoding="utf-8")
    assert "no independent comparator checks them" in sources


def test_heading_table_is_axisymmetric(data):
    """Each heading in HEADINGS has 100 finite real rows of 13 fields.

    A positive period in seconds precedes six pairs of nonnegative magnitude
    and phase in [-180, 180] degrees. Yaw magnitude is in [0, 1e-6].

    An axisymmetric spar gives |X1| = |X1(0)| |cos b|, |X2| = |X1(0)| |sin b|,
    |X3| = |X3(0)|, |X4| = |X5(0)| |sin b|, |X5| = |X5(0)| |cos b| and no yaw.
    WAMIT meets this within 1e-4 of the heading-0 amplitude (panel-mesh
    representation tolerance, not an engineering allowable)."""
    entries = _by_heading(data)["value"]
    headings = validate.finite_values("heading_deg", [entry["heading_deg"] for entry in entries])
    assert headings.tolist() == HEADINGS
    series = validate.finite_values("wave excitation", [entry["value"] for entry in entries])
    assert series.shape == (len(HEADINGS), 100, 13)
    zero = {row[0]: row for row in series[0]}
    for heading, rows in zip(headings, series, strict=True):
        b = math.radians(heading)
        c, s = abs(math.cos(b)), abs(math.sin(b))
        for row in rows:
            assert row[0] > 0.0
            assert (row[1:11:2] >= 0.0).all()
            assert 0.0 <= row[11] <= 1e-6
            assert (abs(row[2::2]) <= 180.0).all()
            x1, x3, x5 = zero[row[0]][1], zero[row[0]][5], zero[row[0]][9]
            for got, ref, factor in ((row[1], x1, c), (row[3], x1, s), (row[5], x3, 1.0),
                                     (row[7], x5, s), (row[9], x5, c)):
                assert abs(got - ref * factor) <= 1e-4 * ref


# --- Strip-theory members (HydroDyn MEMBER JOINTS, CYLINDRICAL PROPERTIES, SIMPLE
# COEFFICIENTS model 1, MEMBERS). Spot values are the numbers printed in the pinned
# HydroDyn file; the comparator rebuilds the displaced volume from the extracted
# members only and checks it against PtfmVol0 from the same file.

def _table(data, key):
    entry = data["hydrodynamics"][key]
    return [dict(zip(entry["columns"], row)) for row in entry["value"]]


def test_member_joints_from_hydrodyn(data):
    joints = _table(data, "member_joints")
    assert [j["JointID"] for j in joints] == [1, 2, 3, 4]
    assert [j["Jointzi m"] for j in joints] == [-120.0, -12.0, -4.0, 10.0]
    assert all(j["Jointxi m"] == 0.0 and j["Jointyi m"] == 0.0 for j in joints)
    assert all(j["JointAxID"] == 1 for j in joints)


def test_member_property_sets_from_hydrodyn(data):
    props = _table(data, "member_property_sets")
    assert [(p["PropSetID"], p["PropD m"], p["PropThck m"]) for p in props] == [
        (1, 9.4, 0.0001), (2, 6.5, 0.0001)]


def test_simple_coefficients_from_hydrodyn(data):
    coeffs = data["hydrodynamics"]["member_simple_coefficients"]["value"]
    assert coeffs["SimplCd"] == 0.6  # the only non-zero drag coefficient in the file
    assert coeffs["SimplCa"] == 0.0  # added mass comes from WAMIT (PropPot TRUE)
    assert coeffs["SimplCp"] == 1.0
    assert coeffs["SimplAxCd"] == 0.0 and coeffs["SimplAxCa"] == 1.0
    assert coeffs["SimplCdMG"] == 0.0 and coeffs["SimplCb"] == 1.0
    assert len(coeffs) == 14


def test_members_from_hydrodyn(data):
    members = _table(data, "members")
    assert [(m["MemberID"], m["MJointID1"], m["MJointID2"], m["MPropSetID1"], m["MPropSetID2"])
            for m in members] == [(1, 1, 2, 1, 1), (2, 2, 3, 1, 2), (3, 3, 4, 2, 2)]
    assert all(m["MDivSize m"] == 0.5 and m["MCoefMod"] == 1 and m["PropPot"] is True
               for m in members)


def test_member_volume_below_swl_against_ptfmvol0(data):
    """Frustum volume of the extracted members cut at z = 0 equals PtfmVol0."""
    joints = {j["JointID"]: j["Jointzi m"] for j in _table(data, "member_joints")}
    diam = {p["PropSetID"]: p["PropD m"] for p in _table(data, "member_property_sets")}
    volume = 0.0
    for m in _table(data, "members"):
        z0, z1 = joints[m["MJointID1"]], joints[m["MJointID2"]]
        d0, d1 = diam[m["MPropSetID1"]], diam[m["MPropSetID2"]]
        if z0 >= 0.0:
            continue
        if z1 > 0.0:  # cut at SWL; diameter varies linearly along the member
            d1 = d0 + (d1 - d0) * (0.0 - z0) / (z1 - z0)
            z1 = 0.0
        r0, r1 = d0 / 2, d1 / 2
        volume += math.pi * (z1 - z0) * (r0 * r0 + r0 * r1 + r1 * r1) / 3
    assert volume == pytest.approx(_hydro(data, "reference_volume"), rel=1e-6)


def test_member_entries_cite_hydrodyn_lines(data):
    for key in ("member_joints", "member_property_sets", "member_simple_coefficients", "members"):
        source = data["hydrodynamics"][key]["source"]
        assert "NRELOffshrBsline5MW_OC3Hywind_HydroDyn.dat" in source and "line" in source, key
