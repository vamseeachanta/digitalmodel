"""Offline contracts for issue #1676's approved compatibility policy.

CIRC/B31 follows the issue's recorded v2.21 rejection, not a universal manual
prohibition. PIPE/B32R follows the approved review's inference from CalculiX
2.22 section 6.3 (general-section expansion to C3D20R). No solver is invoked.
All dimensions and memberships are synthetic serialization inputs.
"""

import pickle

import numpy as np
import pytest

from digitalmodel.solvers.calculix.inp_writer import INPWriter
from tests.solvers.calculix.beam_b32_helpers import build_cantilever


def writer_for(elements):
    writer = INPWriter(np.zeros((8, 3)), elements, ignored_element_types=("Triangle 3",))
    writer.add_material("MAT", 1000., .3)
    writer.add_node_set("FIX", [0])
    # Pending BCs/loads would mutate writer state if serialization were reached.
    writer.add_boundary_condition("FIX", 1)
    writer.add_load("FIX", "cload", 1.)
    return writer


def mixed_writer():
    """Exported IDs: C3D4=0, B32=1,2, B31=3, S4=4; triangles skipped."""
    writer = writer_for({
        "Triangle 3": {"connectivity": np.array([[0, 1, 2], [2, 3, 4]])},
        "Tetrahedron 4": {"connectivity": np.array([[0, 1, 2, 3]])},
        "Line 3": {"connectivity": np.array([[1, 5, 3], [3, 6, 7]])},
        "Line 2": {"connectivity": np.array([[0, 7]])},
        "Quadrilateral 4": {"connectivity": np.array([[0, 1, 2, 3]])},
    })
    writer.add_shell_section("ESHELL_S4", "MAT", .2)
    return writer


def assert_rejected(writer, tmp_path, match, existing=True):
    destination = tmp_path / "deck.inp"
    sentinel = b"original deck\r\n\x00"
    if existing:
        destination.write_bytes(sentinel)
    state = pickle.dumps(vars(writer))
    nodes, elements = writer.nodes, writer.elements
    with pytest.raises(ValueError, match=match):
        writer.write(destination)
    assert pickle.dumps(vars(writer)) == state
    assert writer.nodes is nodes and writer.elements is elements
    if existing:
        assert destination.read_bytes() == sentinel
    else:
        assert not destination.exists()


@pytest.mark.parametrize("existing", [False, True])
@pytest.mark.parametrize("explicit", [False, True])
@pytest.mark.parametrize("shape, gmsh, exported", [
    ("CIRC", "Line 2", "B31"), ("circ", "Line 2", "B31"),
    ("PIPE", "Line 2", "B31"), ("pipe", "Line 2", "B31"),
    ("PIPE", "Line 3", "B32"), ("pipe", "Line 3", "B32"),
])
def test_incompatible_sections_preserve_destination_and_state(
    tmp_path, existing, explicit, shape, gmsh, exported,
):
    width = 2 if gmsh == "Line 2" else 3
    writer = writer_for({gmsh: {"connectivity": np.arange(width).reshape(1, width)}})
    target = "CUSTOM" if explicit else f"EBEAM_{exported}"
    if explicit:
        writer.add_element_set(target, [0])
    dims = (.08, .01) if shape.upper() == "PIPE" else (.05,)
    writer.add_beam_section(target, "MAT", shape, dims)
    assert_rejected(writer, tmp_path, f"{shape.upper()}.*{target}.*{exported}", existing)


@pytest.mark.parametrize("shape", ["CIRC", "PIPE"])
@pytest.mark.parametrize("target", ["UNKNOWN", "EMPTY", "EBEAM_B32"])
def test_unresolved_or_empty_targets_rejected(tmp_path, shape, target):
    writer = writer_for({"Line 3": {"connectivity": np.empty((0, 3), dtype=int)}})
    writer.add_element_set("EMPTY", [])
    writer.add_beam_section(target, "MAT", shape, (.05,))
    assert_rejected(writer, tmp_path, f"{shape}.*{target}.*nonempty")


@pytest.mark.parametrize("shape", ["CIRC", "PIPE"])
@pytest.mark.parametrize("invalid", [
    -1, 5, True, False, np.bool_(True), 1.5, 1.0, "1", None,
])
def test_invalid_membership_ids_rejected_before_set_deduplication(tmp_path, shape, invalid):
    writer = mixed_writer()
    # True and 1.0 compare equal to valid ID 1; merging into a set hides them.
    writer.add_element_set("TARGET", [1, invalid])
    writer.add_beam_section("TARGET", "MAT", shape, (.05,))
    assert_rejected(writer, tmp_path, f"{shape}.*TARGET.*exported.*ID")


@pytest.mark.parametrize("shape", ["CIRC", "PIPE"])
@pytest.mark.parametrize("ids, exported", [
    ([0], "C3D4"), ([4], "S4"), ([1, 0], "C3D4"),
    ([1, 4], "S4"), ([1, 3], "B31"),
])
def test_nonbeam_and_mixed_memberships_rejected(tmp_path, shape, ids, exported):
    writer = mixed_writer()
    writer.add_element_set("TARGET", ids)
    writer.add_beam_section("TARGET", "MAT", shape, (.05,))
    assert_rejected(writer, tmp_path, f"{shape}.*TARGET.*{exported}")


@pytest.mark.parametrize("shape", ["CIRC", "PIPE"])
@pytest.mark.parametrize("generated", [False, True])
def test_same_named_sets_are_unions(tmp_path, shape, generated):
    writer = mixed_writer()
    target = "EBEAM_B32" if generated else "TARGET"
    # Later definitions cannot replace generated or earlier explicit members.
    writer.add_element_set(target, [3])
    writer.add_element_set(target, [1])
    writer.add_beam_section(target, "MAT", shape, (.05,))
    assert_rejected(writer, tmp_path, f"{shape}.*{target}.*B31")


@pytest.mark.parametrize("shape", ["CIRC", "PIPE"])
def test_generated_solid_group_cannot_be_replaced_by_beams(tmp_path, shape):
    writer = mixed_writer()
    writer.add_element_set("EALL", [1])
    writer.add_beam_section("EALL", "MAT", shape, (.05,))
    assert_rejected(writer, tmp_path, f"{shape}.*EALL.*C3D4")


@pytest.mark.parametrize("shape", ["CIRC", "PIPE"])
def test_skipped_groups_cannot_supply_a_beam_target(tmp_path, shape):
    writer = writer_for({"Triangle 3": {"connectivity": np.array([[0, 1, 2]])}})
    writer.add_element_set("TARGET", [0])
    writer.add_beam_section("TARGET", "MAT", shape, (.05,))
    assert_rejected(writer, tmp_path, f"{shape}.*TARGET.*exported.*ID")


@pytest.mark.parametrize("shape", ["CIRC", "circ"])
@pytest.mark.parametrize("target", ["EBEAM_B32", "CUSTOM"])
def test_circ_b32_keeps_dimensions_direction_and_connectivity(tmp_path, shape, target):
    writer = mixed_writer()
    writer.add_element_set("EBEAM_B32", [np.int64(1), 2, 1])
    writer.add_element_set("CUSTOM", [np.int64(1)])
    writer.add_element_set("CUSTOM", [2])
    writer.add_beam_section(target, "MAT", shape, (.05,), direction=(0., 1., 0.))
    original = writer.elements["Line 3"]["connectivity"].copy()
    text = writer.write(tmp_path / "deck.inp").read_text()
    assert ("*ELEMENT, TYPE=B32, ELSET=EBEAM_B32\n"
            "2, 2, 6, 4\n3, 4, 7, 8\n") in text
    assert (f"*BEAM SECTION, ELSET={target}, MATERIAL=MAT, SECTION=CIRC\n"
            "0.05\n0.0, 1.0, 0.0\n") in text
    np.testing.assert_array_equal(writer.elements["Line 3"]["connectivity"], original)


def test_rect_mixed_solid_behavior_is_preserved(tmp_path):
    writer = mixed_writer()
    writer.add_element_set("MIXED", [0, 3])
    writer.add_beam_section("MIXED", "MAT", "rect", (.1, .2))
    text = writer.write(tmp_path / "deck.inp").read_text()
    assert "*SOLID SECTION, ELSET=EALL, MATERIAL=MAT" in text
    assert "*BEAM SECTION, ELSET=MIXED, MATERIAL=MAT, SECTION=RECT\n0.1, 0.2" in text


def test_pipe_names_the_b32r_option_and_circ_policy_is_versioned(tmp_path):
    writer = mixed_writer()
    writer.add_beam_section("EBEAM_B32", "MAT", "PIPE", (.08, .01))
    assert_rejected(writer, tmp_path, r"PIPE.*EBEAM_B32.*requires B32R; found.*B32\..*quadratic_beam_type='B32R'")
    writer = mixed_writer()
    writer.add_beam_section("EBEAM_B31", "MAT", "CIRC", (.05,))
    assert_rejected(writer, tmp_path, r"CIRC.*EBEAM_B31.*B31.*v2\.21")


@pytest.mark.parametrize("existing", [False, True])
@pytest.mark.parametrize("groups, target, exported", [
    ([("ebeam_b31", [1])], "ebeam_b31", "B31"),
    ([("EbEaM_b31", [1])], "EbEaM_b31", "B31"),
    ([("ebeam_b32", [3])], "EBEAM_B32", "B31"),
    ([("target", [3]), ("TARGET", [1])], "TARGET", "B31"),
    ([("TARGET", [3]), ("target", [1])], "target", "B31"),
    ([("eall", [1])], "eall", "C3D4"),
    ([("eshell_s4", [1])], "eshell_s4", "S4"),
])
def test_case_variant_sets_cannot_hide_incompatible_members(
    tmp_path, existing, groups, target, exported,
):
    writer = mixed_writer()
    for name, ids in groups:
        writer.add_element_set(name, ids)
    writer.add_beam_section(target, "MAT", "CIRC", (.05,))
    assert_rejected(writer, tmp_path, f"CIRC.*{target}.*{exported}", existing)


@pytest.mark.parametrize("invalid", [True, 1.0, -1, 5])
def test_case_variant_members_are_validated_before_deduplication(tmp_path, invalid):
    writer = mixed_writer()
    writer.add_element_set("ebeam_b32", [invalid])
    writer.add_beam_section("EBEAM_B32", "MAT", "CIRC", (.05,))
    assert_rejected(writer, tmp_path, "CIRC.*EBEAM_B32.*exported.*ID")


@pytest.mark.parametrize("set_name, target", [
    (None, "ebeam_b32"), (None, "EbEaM_b32"),
    ("CUSTOM", "custom"), ("custom", "CUSTOM"), ("custom", "CuStOm"),
])
def test_circ_b32_accepts_case_variant_references_without_changing_output(
    tmp_path, set_name, target,
):
    writer = mixed_writer()
    if set_name is not None:
        writer.add_element_set(set_name, [1, 2])
    writer.add_beam_section(target, "MAT", "CIRC", (.05,))
    text = writer.write(tmp_path / "deck.inp").read_text()
    assert (f"*BEAM SECTION, ELSET={target}, MATERIAL=MAT, SECTION=CIRC\n"
            "0.05\n0.0, 0.0, 1.0\n") in text
    assert "*ELEMENT, TYPE=B32, ELSET=EBEAM_B32\n2, 2, 6, 4\n3, 4, 7, 8\n" in text
    if set_name is not None:
        assert f"*ELSET, ELSET={set_name}\n2, 3\n" in text


@pytest.mark.parametrize("shape,target,dims", [
    ("circ ", "EBEAM_B31", (.05,)),
    ("pi\tpe ", "EBEAM_B32", (.08, .01)),
])
def test_section_blanks_preserve_existing_deck(tmp_path, shape, target, dims):
    writer = mixed_writer()
    writer.add_beam_section(target, "MAT", shape, dims)
    assert_rejected(writer, tmp_path, f"{target}.*requires B32")


@pytest.mark.parametrize("shape", [
    "", " ", " \t ", "\n", None, 1, np.int32(1), True, b"CIRC", float("nan"),
    "CI,RC", "CIRC\n*STEP", "RECT2", "CIR", "NaN", " c i r ", "CıRC",
])
def test_empty_or_malformed_shape_rejected_before_section_is_stored(tmp_path, shape):
    # CalculiX 2.24, §7.3, p. 411 enumerates the five SECTION names.
    writer = mixed_writer()
    destination = tmp_path / "deck.inp"
    destination.write_bytes(b"original deck")
    state = pickle.dumps(vars(writer))
    with pytest.raises(ValueError, match="section shape"):
        writer.add_beam_section("EBEAM_B32", "MAT", shape, (.05,))
    assert pickle.dumps(vars(writer)) == state
    assert destination.read_bytes() == b"original deck"


@pytest.mark.parametrize("field", ["elset", "material", "dimensions", "direction"])
@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1+2j, "bad,*STEP",
])
def test_bad_beam_field_leaves_writer_unchanged(field, value):
    writer = mixed_writer()
    state = pickle.dumps(vars(writer))
    fields = dict(elset="EBEAM_B32", material="MAT", section_type="CIRC", dimensions=(.05,))
    if field == "direction":
        value = (0, value, 1)
    elif field == "dimensions":
        value = (value,)
    fields[field] = value
    with pytest.raises((TypeError, ValueError)):
        writer.add_beam_section(**fields)
    assert pickle.dumps(vars(writer)) == state


@pytest.mark.parametrize("invalid", [
    {"dimensions": ()}, {"dimensions": (-1,)}, {"dimensions": (0,)},
    {"dimensions": np.ma.masked_all((2, 1))},
    {"direction": (0, 0)}, {"direction": (0, 0, 0)},
    {"direction": np.ma.masked_all(3)},
])
def test_invalid_beam_arrays_are_rejected(invalid):
    fields = dict(elset="EBEAM_B32", material="MAT", section_type="CIRC", dimensions=(.05,))
    with pytest.raises(ValueError):
        mixed_writer().add_beam_section(**(fields | invalid))


def test_normalized_beam_uses_validated_values(tmp_path):
    writer = mixed_writer()
    diameter = np.array([2], dtype=np.int32)
    direction = np.array([0, -1, 0], dtype=np.int32)
    writer.add_beam_section("EBEAM_B32", "MAT", " cI\trc ", diameter, direction)
    diameter[0] = 0
    direction[1] = 0
    text = writer.write(tmp_path / "deck.inp").read_text()
    assert "SECTION=CIRC\n2.0\n0.0, -1.0, 0.0\n" in text


def test_open_box_keeps_registered_user_material():
    writer = mixed_writer()
    writer.add_user_material("@LIB_MAT", (1,))
    dimensions = (1, 2, .1, .1, .1, np.int32(0))
    writer.add_beam_section("GROUP", "@LIB_MAT", "box", dimensions)
    section = writer._beam_sections[-1]
    assert section["section_type"] == "BOX"
    assert section["material"] == "@LIB_MAT"
    assert section["dimensions"] == dimensions


@pytest.mark.parametrize("target, kind", [
    ("EBEAM_B31", "B31"), ("EBEAM_B32", "B32"), ("custom", "B32"),
])
@pytest.mark.parametrize("last_wall", [.005, 0.])
def test_box_requires_b32r_before_writing(tmp_path, target, kind, last_wall):
    writer = mixed_writer()
    writer.add_element_set("CUSTOM", [np.int32(1)])
    writer.add_beam_section(target, "MAT", " b ox ", (.1, .2, .005, .005, .005, last_wall))
    assert_rejected(writer, tmp_path, f"BOX.*{target}.*requires B32R.*{kind}")


@pytest.mark.parametrize("ids, reason", [
    ([], "nonempty"), ([np.int32(1), 0], "beam-only.*C3D4"),
    ([1, 3], "requires B32R.*B31"), ([1, 5], "exported.*ID"),
    ([1, np.timedelta64(1, "s")], "exported.*ID"), ([np.nan], "exported.*ID"),
    (np.ma.masked_all(2, dtype=np.int32), "exported.*ID"),
])
def test_box_checks_resolved_members_before_writing(tmp_path, ids, reason):
    writer = mixed_writer()
    writer.add_element_set("custom", ids)
    writer.add_beam_section("CUSTOM", "MAT", "BOX", (.1, .2, .005, .005, .005, 0.))
    assert_rejected(writer, tmp_path, f"BOX.*CUSTOM.*{reason}")


@pytest.mark.parametrize("open_wall", [None, 0, 1, 2, 3])
def test_box_serializes_closed_or_one_open_wall(tmp_path, open_wall):
    # CalculiX 2.24 §6.3.2 permits a U or C profile.
    walls = [.005] * 4
    if open_wall is not None:
        walls[open_wall] = 0.
    dimensions = (.1, .2, *walls)
    deck, _ = build_cantilever(tmp_path, "B32R", 1, section="BOX", dimensions=dimensions)
    line = ", ".join(map(str, dimensions))
    assert f"SECTION=BOX\n{line}\n" in deck.read_text(encoding="utf-8")


@pytest.mark.parametrize("dimensions", [
    (0, 2, .1, .1, .1, .1), (1, 0, .1, .1, .1, .1),
    (1, 2, 0, .1, .1, 0), (1, 2, .1, .1, .1, -.1),
    (1, 2, .1, .1, .1), (1, 2, .1, .1, .1, .1, .1),
    (1, 2, .1, .1, .1, np.nan), (1, 2, .1, .1, .1, np.timedelta64(0, "s")),
    (1, 2, .1, .1, .1, np.bool_(False)), np.ma.masked_all((6, 1)),
])
def test_invalid_box_rejected_before_storage(dimensions):
    writer = mixed_writer()
    with pytest.raises(ValueError):
        writer.add_beam_section("EBEAM_B32", "MAT", "BOX", dimensions)
    assert not writer._beam_sections


@pytest.mark.parametrize("i12", [-1, 0, 1])
@pytest.mark.parametrize("kind", ["B31", "B32", "B32R"])
def test_general_requires_unsupported_u1(tmp_path, kind, i12):
    # Even I12 = 0 requires U1, which this writer cannot emit (§§6.3.3, 7.3).
    destination = tmp_path / f"cantilever_{kind}_GENERAL_1.inp"
    destination.write_bytes(b"original deck")
    with pytest.raises(ValueError, match="GENERAL.*U1.*I12"):
        build_cantilever(tmp_path, kind, 1, section="GENERAL", dimensions=(1, 2, i12, 3, .8))
    assert destination.read_bytes() == b"original deck"
