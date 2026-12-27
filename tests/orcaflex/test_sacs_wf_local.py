"""Data checks for the synthetic WF/MEMBER2 deck, independent of the converter.

See wf_local/README.md for the hand calculations and SACS2OrcaFlex 1.0.0
references. No solver, network or converter is required for the data checks.
"""

import math
import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

CASE = (
    Path(__file__).resolve().parents[2]
    / "src/digitalmodel/orcaflex/data/sacs_examples/wf_local"
)
DECK = CASE / "sacinp.wf_local"
ENDS = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)
SECTIONS = "LineType, Length, TargetSegmentLength"
# A [cm²], Iy, Iz, J [cm⁴]. DIM by rectangles, PRP from the public
# SACS2OrcaFlex 1.0.0 LIBRARY_SECTIONS IPE200 entry (explicit on SECT).
PROPERTIES = {"DIM": (57, 5334.75, 433.75, 34), "PRP": (28.5, 1943, 142, 6.98)}


def test_hand_reference():
    # Two 12 x 1.5 cm flanges, each 11.25 cm from the neutral axis,
    # plus the 21 x 1 cm web. J is the thin-strip approximation.
    area = 2 * 12 * 1.5 + 21
    iy = 2 * (12 * 1.5**3 / 12 + 18 * 11.25**2) + 21**3 / 12
    iz = (2 * 1.5 * 12**3 + 21) / 12
    j = (2 * 12 * 1.5**3 + 21) / 3
    assert (area, iy, iz, j) == PROPERTIES["DIM"]
    length = math.sqrt(4.5**2 + 0.2**2 + 0.1**2)
    mass_t = 7.85e-4 * (area * length + PROPERTIES["PRP"][0] * 4)
    assert mass_t == pytest.approx(0.2910909301, abs=5e-11)


def test_source_cards():
    """Pin every card, including blanks, so stale conversions fail offline."""
    cards = DECK.read_text(encoding="ascii").splitlines()
    assert cards[:3] == [
        "OPTIONS      MN",
        "LDOPT       NF+Z  1.0250  7.8500-100.000 100.000GLOBMN",
        "SECT",
    ]
    # Properties in 19-48 are A, J, Iy, Iz. Dimensions start at 50.
    area, iy, iz, j = PROPERTIES["PRP"]
    assert cards[3] == f"{'SECT BUILT    WF':49}{12:6.2f}{1.5:5.2f}{24:6.2f}{1:5.2f}"
    assert cards[4] == (
        f"{'SECT USER     WF':18}{area:6.2f}{j:8.2f}{iy:8.1f}{iz:8.1f} "
        f"{10:6.2f}{0.85:5.2f}{20:6.2f}{0.56:5.2f}"
    )
    assert cards[5] == "GRUP"
    for card, name in zip(cards[6:8], ("GRUP DIM BUILT", "GRUP PRP USER"), strict=True):
        assert card == f"{name:30}{20:5.2f}{7.734:5.3f}{35.5:5.2f}{7.85:31.4f}"
    offsets_cm = (20, 10, 5, -30, -10, -5)
    assert cards[8:] == [
        "JOINT",
        "JOINT  101    0.00   0.00   0.00                      111111",
        "JOINT  102    3.00   4.00   0.00",
        "JOINT  103    3.00   4.00   4.00",
        "MEMBER",
        "MEMBER2 101 102 DIM",
        "MEMBER OFFSETS".ljust(35) + "".join(f"{v:6.2f}" for v in offsets_cm),
        "MEMBER  102 103 PRP",
        "END",
    ]


def _check_number(actual, expected, tolerance=0.0):
    # YAML booleans can compare equal to 0 and 1. Never coerce text.
    assert type(actual) in (int, float) and math.isfinite(actual)
    assert abs(actual - expected) <= tolerance, (actual, expected, tolerance)


def _check_vector(actual, expected):
    for value, target in zip(actual, expected, strict=True):
        _check_number(value, target)


def _check_type(record, mode):
    area, iy, iz, j = PROPERTIES[record["Name"]]
    area_m2 = area * 1e-4
    _check_number(record["PoissonRatio"], 0.293)
    if mode == "general":
        assert record["Category"] == "General"
        _check_number(record["ID"], 0)
        _check_number(record["OD"], math.sqrt(4 * area_m2 / math.pi), 5e-7)
        _check_number(record["MassPerUnitLength"], area_m2 * 7.85, 1e-15)
        _check_number(record["EA"], 2e8 * area_m2, 1e-9)
        _check_number(record["EIx"], 2 * iy)
        _check_number(record["EIy"], 2 * iz)
        _check_number(record["GJ"], 0.7734 * j, 1e-12)
        return record["MassPerUnitLength"]

    assert record["Category"] == "Homogeneous pipe"
    _check_number(record["MaterialDensity"], 7.85)
    _check_number(record["E"], 2e8)
    for field in ("AdditionalEI", "CoatingThickness", "LiningThickness"):
        _check_number(record[field], 0)
    # Invert annular A and I for each diameter. Six decimal places in metres.
    mean_square = 8 * math.sqrt(iy * iz) * 1e-8 / area_m2
    half_difference = 2 * area_m2 / math.pi
    od, inner = record["OD"], record["ID"]
    _check_number(od, math.sqrt(mean_square + half_difference), 5e-7)
    _check_number(inner, math.sqrt(mean_square - half_difference), 5e-7)
    return math.pi / 4 * (od**2 - inner**2) * record["MaterialDensity"]


def _check_model(doc, mode):
    assert doc["General"]["UnitsSystem"] == "SI"
    _check_number(doc["Environment"]["WaterDepth"], 100)
    (parent,) = doc["6DBuoys"]
    assert (parent["Name"], parent["Connection"]) == ("COG", "Fixed")
    _check_number(parent["Mass"], 0.001)
    for key in ("InitialPosition", "InitialAttitude"):
        _check_vector(parent[key], (0, 0, 0))

    assert sorted(t["Name"] for t in doc["LineTypes"]) == ["DIM", "PRP"]
    mass_per_m = {t["Name"]: _check_type(t, mode) for t in doc["LineTypes"]}
    # Local +x = (3,4,0)/5, +y = (-4,3,0)/5. See hand construction in README.
    members = {
        "101-102": ("DIM", (0.04, 0.22, 0.05), (2.90, 3.70, -0.05), 50.58530, 91.27177),
        "102-103": ("PRP", (3, 4, 0), (3, 4, 4), 0, 0),
    }
    assert sorted(line["Name"] for line in doc["Lines"]) == sorted(members)
    mass_t = 0.0
    for line in doc["Lines"]:
        group, a, b, azimuth, declination = members[line["Name"]]
        assert line["IncludeTorsion"] is (mode == "general")
        assert line["IncludedInStatics"] is True
        for row, end in zip(line[ENDS], (a, b), strict=True):
            assert row[0] == "COG" and row[-1] is None
            _check_vector(row[1:-1], (*end, azimuth, declination, 0))
        ((name, length, target),) = line[SECTIONS]
        assert name == group
        _check_number(length, math.dist(a, b), 5e-6)
        _check_number(target, length)
        mass_t += length * mass_per_m[name]
    # Reconstruct from the rounded fields, excluding the reference buoy.
    _check_number(
        mass_t, {"general": 0.29109083475, "pipe": 0.291097215921}[mode], 1e-12
    )


def _model(mode):
    return yaml.safe_load((CASE / f"wf_local_{mode}.yml").read_text(encoding="utf-8"))


@pytest.mark.parametrize("mode", ["general", "pipe"])
def test_wf_local_data(mode):
    _check_model(_model(mode), mode)


@pytest.mark.parametrize("bad", [None, False, True, "0", math.nan, math.inf, -1, 1e-8])
def test_invalid_general_inner_diameter_fails(bad):
    doc = _model("general")
    doc["LineTypes"][0]["ID"] = bad
    with pytest.raises(AssertionError):
        _check_model(doc, "general")


def test_swapped_bending_axes_fail_even_with_correct_mass():
    doc = _model("general")
    section = doc["LineTypes"][0]
    section["EIx"], section["EIy"] = section["EIy"], section["EIx"]
    with pytest.raises(AssertionError):
        _check_model(doc, "general")


def test_global_instead_of_local_fails():
    doc = _model("pipe")
    doc["Lines"][0][ENDS][0][1:4] = [0.20, 0.10, 0.05]
    with pytest.raises(AssertionError):
        _check_model(doc, "pipe")


def test_reader_refuses_wf_and_member2():
    # README: registry integration awaits WF sections and MEMBER2 local
    # offsets in sacs_input.py. When the reader learns them, this fails and
    # the README line must change.
    from digitalmodel.orcaflex.sacs_input import SacsInputError, parse_sacinp

    text = DECK.read_text(encoding="latin-1")
    with pytest.raises(SacsInputError, match="line 7: GRUP DIM uses a named section"):
        parse_sacinp(text)
    # Tubular OD/WT in columns 18-29 instead of a named section in 10-16.
    lines = [
        line[:9] + " " * 8 + " 10.00  1.00" + line[29:] if line.startswith("GRUP ") else line
        for line in text.splitlines()
    ]
    with pytest.raises(SacsInputError, match="line 14: MEMBER offset flag '2'"):
        parse_sacinp("\n".join(lines) + "\n")


@pytest.mark.parametrize("mode", ["general", "pipe"])
def test_reproduce_conversion(mode, tmp_path):
    script = os.environ.get("SACS2ORCAFLEX_SCRIPT")
    if not script:
        pytest.skip("set SACS2ORCAFLEX_SCRIPT to the pinned converter for regeneration")
    shutil.copy(DECK, tmp_path)
    output = f"wf_local_{mode}.yml"
    subprocess.run(
        [
            sys.executable,
            "-I",
            str(Path(script).resolve()),
            DECK.name,
            "--section-mode",
            mode,
            "-o",
            output,
        ],
        cwd=tmp_path,
        env={"HOME": str(tmp_path), "PATH": os.defpath},
        check=True,
        timeout=60,
    )
    assert (tmp_path / output).read_bytes() == (CASE / output).read_bytes()
