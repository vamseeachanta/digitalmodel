"""Deck fidelity contracts for issue #2080.

The writer must not drop an element group or change a region's material while
still producing a syntactically valid deck. All coordinates, moduli and
memberships are synthetic serialization inputs; no solver is invoked.
"""

import re

import numpy as np
import pytest

from digitalmodel.solvers.calculix.inp_writer import INPWriter

TWO_TETS = {"Tetrahedron 4": {"connectivity": np.array([[0, 1, 2, 3], [1, 2, 3, 4]])}}


def parse_deck(text):
    """Return element IDs per keyword ELSET, *ELSET members and solid sections."""
    elements, sets, solid = {}, {}, []
    rows, ids_only = None, False
    for line in text.splitlines():
        if line.startswith("*"):
            rows = None
            if match := re.match(r"\*ELEMENT, TYPE=\w+, ELSET=(\w+)", line):
                rows, ids_only = elements.setdefault(match[1], []), False
            elif match := re.match(r"\*ELSET, ELSET=(\w+)", line):
                rows, ids_only = sets.setdefault(match[1], []), True
            elif match := re.match(r"\*SOLID SECTION, ELSET=(\w+), MATERIAL=(\w+)", line):
                solid.append((match[1], match[2]))
            continue
        if rows is not None:
            values = [int(v) for v in line.split(",")]
            # An element row starts with its ID; a set row lists IDs only.
            rows.extend(values if ids_only else values[:1])
    return elements, sets, solid


def two_region_writer():
    writer = INPWriter(np.zeros((5, 3)), TWO_TETS)
    writer.add_material("STEEL", 210000.0, 0.3)
    writer.add_material("ALU", 70000.0, 0.33)
    writer.add_element_set("CORE", [0])
    writer.add_element_set("SKIN", [1])
    return writer


def assert_not_written(writer, tmp_path, match):
    target = tmp_path / "deck.inp"
    target.write_bytes(b"previous deck\n")
    with pytest.raises(ValueError, match=match):
        writer.write(target)
    assert target.read_bytes() == b"previous deck\n"


def test_unsupported_element_group_is_rejected_not_dropped(tmp_path):
    elements = {**TWO_TETS, "Pyramid 5": {"connectivity": np.array([[0, 1, 2, 3, 4]])}}
    writer = INPWriter(np.zeros((5, 3)), elements)
    writer.add_material("STEEL", 210000.0, 0.3)
    assert_not_written(writer, tmp_path, r"Unsupported element types \['Pyramid 5'\]")


def test_named_ignored_group_is_excluded_and_supported_rows_are_conserved(tmp_path):
    elements = {
        "Triangle 3": {"connectivity": np.array([[0, 1, 2], [1, 2, 3], [2, 3, 4]])},
        **TWO_TETS,
    }
    writer = INPWriter(np.zeros((5, 3)), elements, ignored_element_types=["Triangle 3"])
    writer.add_material("STEEL", 210000.0, 0.3)
    deck, _, solid = parse_deck(writer.write(tmp_path / "deck.inp").read_text())
    # Two tetrahedra in, two C3D4 rows out, numbered from 1; no triangle rows.
    assert deck == {"EALL": [1, 2]}
    assert solid == [("EALL", "STEEL")]


def test_supported_type_cannot_be_ignored():
    with pytest.raises(ValueError, match="cannot be ignored"):
        INPWriter(np.zeros((5, 3)), TWO_TETS, ignored_element_types=("Tetrahedron 4",))
    with pytest.raises(ValueError, match="collection"):
        INPWriter(np.zeros((5, 3)), TWO_TETS, ignored_element_types="Triangle 3")


def test_two_materials_without_solid_section_are_ambiguous(tmp_path):
    # Before #2080 the deck silently assigned STEEL, the first material, to both.
    assert_not_written(two_region_writer(), tmp_path, "add_solid_section.*found 2")


def test_solid_elements_without_a_material_are_rejected(tmp_path):
    writer = INPWriter(np.zeros((5, 3)), TWO_TETS)
    assert_not_written(writer, tmp_path, "found 0")


def test_explicit_regions_keep_their_material_identity(tmp_path):
    writer = two_region_writer()
    writer.add_solid_section("CORE", "STEEL")
    writer.add_solid_section("SKIN", "ALU")
    deck, sets, solid = parse_deck(writer.write(tmp_path / "deck.inp").read_text())
    assert solid == [("CORE", "STEEL"), ("SKIN", "ALU")]
    assigned = [eid for name, _ in solid for eid in sets[name]]
    # Every exported solid element carries exactly one section.
    assert sorted(assigned) == deck["EALL"] == [1, 2]


@pytest.mark.parametrize("sections, match", [
    ([("CORE", "STEEL")], "Every solid element"),
    ([("CORE", "STEEL"), ("EALL", "ALU")], "disjoint"),
    ([("CORE", "STEEL"), ("SKIN", "TITANIUM")], "material is undefined"),
    ([("EMPTY", "STEEL")], "nonempty"),
])
def test_incomplete_or_ambiguous_solid_sections_are_rejected(tmp_path, sections, match):
    writer = two_region_writer()
    writer.add_element_set("EMPTY", [])
    for elset, material in sections:
        writer.add_solid_section(elset, material)
    assert_not_written(writer, tmp_path, match)


def test_solid_section_cannot_target_shell_elements(tmp_path):
    elements = {**TWO_TETS, "Quadrilateral 4": {"connectivity": np.array([[0, 1, 2, 3]])}}
    writer = INPWriter(np.zeros((5, 3)), elements)
    writer.add_material("STEEL", 210000.0, 0.3)
    writer.add_shell_section("ESHELL_S4", "STEEL", 0.01)
    writer.add_element_set("MIXED", [1, 2])
    writer.add_element_set("FIRST", [0])
    writer.add_solid_section("FIRST", "STEEL")
    writer.add_solid_section("MIXED", "STEEL")
    assert_not_written(writer, tmp_path, "solid-only")


def test_single_material_default_is_unchanged(tmp_path):
    writer = INPWriter(np.zeros((5, 3)), TWO_TETS)
    writer.add_material("STEEL", 210000.0, 0.3)
    text = writer.write(tmp_path / "deck.inp").read_text()
    assert "*SOLID SECTION, ELSET=EALL, MATERIAL=STEEL" in text


def test_case_variant_set_names_are_one_set(tmp_path):
    # CalculiX reads CORE and core as one set {0, 1}, so both sections overlap.
    writer = INPWriter(np.zeros((5, 3)), TWO_TETS)
    writer.add_material("STEEL", 210000.0, 0.3)
    writer.add_material("ALU", 70000.0, 0.33)
    writer.add_element_set("CORE", [0])
    writer.add_element_set("core", [1])
    writer.add_solid_section("CORE", "STEEL")
    writer.add_solid_section("core", "ALU")
    assert_not_written(writer, tmp_path, "disjoint")


def test_force_totals_need_named_nonempty_node_sets(tmp_path):
    writer = INPWriter(np.zeros((5, 3)), TWO_TETS)
    writer.add_material("STEEL", 210000.0, 0.3)
    with pytest.raises(ValueError, match="collection"):
        writer.add_step(dat_force_sets="END")
    writer.add_step(dat_force_sets=("END",))
    assert_not_written(writer, tmp_path, "nonempty node set")
    writer.add_node_set("END", [])
    assert_not_written(writer, tmp_path, "nonempty node set")
