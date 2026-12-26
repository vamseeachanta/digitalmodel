"""Line sections, the SCR template and unsourced chain masses (#5434, PRO-118)."""

import csv
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.library_generator import (
    UNCONFIRMED_LIBRARY_VALUES,
    csv_row_to_line_type,
    warn_unconfirmed_library_value,
)

ROOT = Path(__file__).resolve().parents[3]
LINES = ROOT / "docs/domains/orcaflex/templates/components/lines"
STEEL = ROOT / "docs/domains/orcaflex/templates/components/materials/steel.csv"
LIBRARY = ROOT / "docs/domains/orcaflex/library/line_types"
TEMPLATE = ROOT / "docs/domains/orcaflex/templates/risers/scr_catenary/model_template.yml"


def _rows():
    for name, key in (("risers.csv", "RiserID"), ("pipelines.csv", "PipelineID")):
        with open(LINES / name, encoding="utf-8") as f:
            for row in csv.DictReader(f):
                yield row[key], row


def test_steel_rows_have_ei_and_ea_of_their_tube():
    # 10 in SCR: EI was 1.85e6 N.m^2 against E I = 1.925e7 (10.4x low).
    modulus = {r["MaterialID"]: float(r["YoungsModulus"]) * 1e6
               for r in csv.DictReader(open(STEEL, encoding="utf-8"))}
    checked = 0
    for rid, row in _rows():
        if row["SectionBasis"].startswith("not confirmed"):
            continue  # titanium grade unstated, flexible pipe, pipe-in-pipe bundle
        e, od, idd = modulus[row["Material"]], float(row["OD"]), float(row["ID"])
        assert float(row["EI"]) == pytest.approx(e * math.pi / 64 * (od**4 - idd**4), rel=1e-4), rid
        assert float(row["EA"]) == pytest.approx(e * math.pi / 4 * (od**2 - idd**2), rel=1e-4), rid
        checked += 1
    assert checked == 10
    unconfirmed = {rid for rid, row in _rows() if row["SectionBasis"].startswith("not confirmed")}
    assert unconfirmed == {"HYBRID_10inch", "FLEX_6inch", "PIPE_10inch_BUNDLE"}


def test_library_files_carry_the_csv_section():
    for rid, row in _rows():
        line = yaml.safe_load((LIBRARY / f"{rid.lower()}.yml").read_text(encoding="utf-8"))
        text = (LIBRARY / f"{rid.lower()}.yml").read_text(encoding="utf-8")
        assert "# Section (#5434)" in text, rid
        expected = csv_row_to_line_type(row)
        assert line["EA"] == pytest.approx(expected["EA"]), rid
        assert line["EI"][0] == pytest.approx(expected["EI"][0]), rid


def test_scr_template_is_in_orcaflex_si_units():
    model = yaml.safe_load(TEMPLATE.read_text(encoding="utf-8"))
    assert model["Environment"]["Density"] == pytest.approx(1.025)
    assert model["Vessel"]["Mass"] == pytest.approx(200000.0)  # te, was 2e8 (kg)
    line = model["Line"]
    assert line["MassPerUnitLength"] == pytest.approx(0.086429)
    assert line["EA"] == pytest.approx(2279100.0)  # kN, was 7.85e8
    assert line["EI"] == pytest.approx(19251.0)


def test_riser_lookup_fills_the_template_in_kn():
    from digitalmodel.solvers.orcaflex.model_generator import OrcaFlexModelGenerator

    generator = OrcaFlexModelGenerator()
    template = yaml.safe_load(TEMPLATE.read_text(encoding="utf-8"))
    model = generator._assemble_model(template, {"riser": {"lookup": "SCR_12inch_X65"}})
    assert model["Line"]["EA"] == pytest.approx(3298400.0)  # 3.2984e9 N in risers.csv
    assert model["Line"]["EI"] == pytest.approx(39073.0)
    assert model["Line"]["MassPerUnitLength"] == pytest.approx(0.125086)


@pytest.mark.parametrize("name", sorted(UNCONFIRMED_LIBRARY_VALUES))
def test_unsourced_chain_mass_is_marked_and_warned(name):
    path = LIBRARY / name
    assert "# MassPerUnitLength: not confirmed (#5434)" in path.read_text(encoding="utf-8")
    with pytest.warns(UserWarning, match="not confirmed"):
        assert warn_unconfirmed_library_value(path)


def test_other_library_files_are_not_warned(recwarn):
    assert warn_unconfirmed_library_value(LIBRARY / "chain_84mm_r3.yml") is None
    assert not recwarn.list


def test_bare_steel_mass_and_stiffness_use_the_same_wall():
    """Compare ten catalogue tubes with the Orcina homogeneous pipe equations (#4007).

    https://www.orcina.com/webhelp/OrcaFlex/Content/html/Homogeneouspipe.htm
    """
    with STEEL.open(encoding="utf-8") as stream:
        materials = {row["MaterialID"]: row for row in csv.DictReader(stream)}
    count = 0
    for name, row in _rows():
        if row["SectionBasis"].startswith("not confirmed"):
            continue
        material = materials[row["Material"]]
        od, wall = float(row["OD"]), float(row["WallThickness"])
        area = math.pi * wall * (od - wall)
        mass = area * float(material["Density"])  # kg/m
        line = yaml.safe_load((LIBRARY / f"{name.lower()}.yml").read_text(encoding="utf-8"))
        assert line["OD"] == od
        assert line["ID"] == pytest.approx(od - 2 * wall), name
        assert float(row["Mass"]) == pytest.approx(mass, abs=0.0005), name
        assert line["MassPerUnitLength"] == pytest.approx(mass / 1000, abs=5e-7), name
        assert line["EA"] == pytest.approx(area * float(material["YoungsModulus"]) * 1000, rel=1e-4)
        count += 1
    assert count == 10


def test_uncertified_sections_are_labelled_and_mass_scaled():
    """Illustrative label and a broad mass-scale guard only (#4007).

    The ratio to displaced mass flags a missing or doubled kg/te conversion
    (a factor of 1000). It does not check EA or EI, and it allows a mass error
    of a few times; test_uncertified_sections_match_their_csv_rows covers the
    sections that have a CSV row.
    """
    steel = {name.lower() for name, row in _rows()
             if not row["SectionBasis"].startswith("not confirmed")}
    count = 0
    for path in LIBRARY.glob("*.yml"):
        if not path.stem.startswith(("umb_", "flex_", "hybrid_", "pipe_", "lwr_")):
            continue
        if path.stem in steel:
            continue
        text = path.read_text(encoding="utf-8")
        assert "Illustrative" in text, path
        line = yaml.safe_load(text)
        displaced = 1.025 * math.pi * line["OD"] ** 2 / 4  # te/m
        # Broad unit guard, including buoyant sections. No design limit implied.
        assert 0.01 < line["MassPerUnitLength"] / displaced < 8, path
        count += 1
    assert count == 14


def _all_csv_rows():
    for name, key in (("risers.csv", "RiserID"), ("pipelines.csv", "PipelineID"),
                      ("umbilicals.csv", "UmbilicalID")):
        with open(LINES / name, encoding="utf-8") as f:
            for row in csv.DictReader(f):
                yield row[key].lower(), row


# Illustrative library sections without a CSV row: no exact comparison exists.
NO_CSV_ROW = {"flex_8inch", "flex_8inch_buoyancy", "flex_12inch",
              "flex_12inch_buoyancy", "lwr_12inch_buoyancy"}


def test_uncertified_sections_match_their_csv_rows():
    """OD, mass, EA and EI equal the CSV row in OrcaFlex units (#4007, #5434).

    CSV kg/m, N and N.m^2 divided by 1000 give te/m, kN and kN.m^2. A factor
    of 1000 or 2 on any of the four fails here.
    """
    rows = dict(_all_csv_rows())
    matched, unmatched = set(), set()
    for path in LIBRARY.glob("*.yml"):
        text = path.read_text(encoding="utf-8")
        if "Illustrative" not in text:
            continue
        row = rows.get(path.stem)
        if row is None:
            unmatched.add(path.stem)
            continue
        line = yaml.safe_load(text)
        assert line["OD"] == pytest.approx(float(row["OD"]), rel=1e-9), path.stem
        assert line["MassPerUnitLength"] == pytest.approx(float(row["Mass"]) / 1e3, rel=1e-9), path.stem
        assert line["EA"] == pytest.approx(float(row["EA"]) / 1e3, rel=1e-9), path.stem
        assert line["EI"][0] == pytest.approx(float(row["EI"]) / 1e3, rel=1e-9), path.stem
        matched.add(path.stem)
    assert unmatched == NO_CSV_ROW
    assert len(matched) == 9  # 6 umbilicals, flex_6inch, hybrid_10inch, pipe_10inch_bundle
