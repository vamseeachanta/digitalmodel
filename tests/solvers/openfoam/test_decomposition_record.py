# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Fixed, recorded decomposition (#4832) on a hand-written 4-cell ASCII mesh.

The fixture mesh is a row of four hexahedra (``fixtures/decomposition/case``):
20 points, 21 faces, 3 internal faces, owner note ``nCells:4``. Partition A is
``(0 0 1 1)``; partition B, ``(0 1 1 0)``, has the same cells per part
``[2, 2]`` but a different cell-to-rank map, which is the case the issue
describes: equal rank count and balance, different partition.
"""

from __future__ import annotations

import gzip
import hashlib
import json
from pathlib import Path
import shutil

import pytest

from digitalmodel.solvers.openfoam.decomposition_record import (
    RECORD_NAME,
    DecompositionError,
    DecompositionSpec,
    cell_decomposition_from_processors,
    compare_records,
    main,
    mesh_cell_count,
    mesh_sha256,
    partition_sha256,
    pin_partition,
    read_decompose_par_dict,
    read_label_list,
    record_decomposition,
    solver_version_from_log,
    store_cell_decomposition,
    write_decompose_par_dict,
    write_label_list,
)

FIX = Path(__file__).parent / "fixtures" / "decomposition"
VERSION = "v2606 build _fixture-20260626 OPENFOAM=2606 version=v2606"


@pytest.fixture
def case(tmp_path):
    dst = tmp_path / "case"
    shutil.copytree(FIX / "case", dst)
    return dst


def test_partition_hash_is_the_documented_text_digest():
    expected = hashlib.sha256(b"4\n0\n0\n1\n1\n").hexdigest()
    assert partition_sha256([0, 0, 1, 1]) == expected
    assert read_label_list(FIX / "case/constant/cellDecomposition") == [0, 0, 1, 1]


def test_label_list_forms(tmp_path):
    f = tmp_path / "l"
    f.write_text("FoamFile { format ascii; class labelList; }\n3{2}\n")
    assert read_label_list(f) == [2, 2, 2]
    f.write_text("FoamFile { format ascii; class labelList; }\n// c\n4(0 1\n 1 0)\n")
    assert read_label_list(f) == [0, 1, 1, 0]
    f.write_text("FoamFile { format ascii; }\n3(0 1)\n")
    with pytest.raises(DecompositionError, match="header says 3"):
        read_label_list(f)
    f.write_text("FoamFile { format binary; }\n2(..)\n")
    with pytest.raises(DecompositionError, match="binary"):
        read_label_list(f)


def test_mesh_cells_and_hash(case, tmp_path):
    assert mesh_cell_count(case) == 4
    h = mesh_sha256(case)
    # The banner before FoamFile is not mesh data: another writer version hashes the same.
    pts = case / "constant/polyMesh/points"
    pts.write_text(pts.read_text().replace("Version:  v2606", "Version:  v2612"))
    assert mesh_sha256(case) == h
    # A compressed copy hashes as its content.
    gz = case / "constant/polyMesh/points.gz"
    gz.write_bytes(gzip.compress(pts.read_bytes()))
    pts.unlink()
    assert mesh_sha256(case) == h
    # One moved point changes it.
    gz.write_bytes(gzip.compress(gzip.decompress(gz.read_bytes()).replace(b"(1 0 0)", b"(1.01 0 0)")))
    assert mesh_sha256(case) != h


def test_owner_without_note_counts_cells_from_labels(case):
    own = case / "constant/polyMesh/owner"
    own.write_text(own.read_text().replace('    note        "nPoints:20  nCells:4  nFaces:21  nInternalFaces:3";\n', ""))
    assert mesh_cell_count(case) == 4


def test_tutorial_dictionary_reads_only_the_live_method(case):
    spec = read_decompose_par_dict(case / "system/decomposeParDict")
    assert spec == DecompositionSpec("scotch", 2)


@pytest.mark.parametrize("spec", [
    DecompositionSpec("hierarchical", 4, n=(2, 2, 1), order="zyx"),
    DecompositionSpec("simple", 2, n=(2, 1, 1)),
    DecompositionSpec("scotch", 3, strategy="b"),
    DecompositionSpec("manual", 2, data_file="cellDecomposition"),
])
def test_written_dictionary_round_trips(case, spec):
    path = write_decompose_par_dict(case, spec, overwrite=True)
    assert read_decompose_par_dict(path) == spec


@pytest.mark.parametrize("kwargs, match", [
    (dict(method="metis", number_of_subdomains=2), "method"),
    (dict(method="hierarchical", number_of_subdomains=4, n=(2, 2, 1)), "order"),
    (dict(method="hierarchical", number_of_subdomains=4, n=(2, 1, 1), order="xyz"), "product"),
    (dict(method="simple", number_of_subdomains=2, n=(2, 1, 1), order="xyz"), "takes no"),
    (dict(method="manual", number_of_subdomains=2), "data_file"),
    (dict(method="scotch", number_of_subdomains=0), "positive"),
    (dict(method="hierarchical", number_of_subdomains=2, n=(2, 1, 1), order="xxz"), "permutation"),
])
def test_spec_refuses_incomplete_or_wrong_entries(kwargs, match):
    with pytest.raises(DecompositionError, match=match):
        DecompositionSpec(**kwargs)


def test_existing_different_dictionary_is_not_overwritten(case):
    with pytest.raises(DecompositionError, match="overwrite"):
        write_decompose_par_dict(case, DecompositionSpec("simple", 2, n=(2, 1, 1)))


def test_record_fields(case):
    rec = record_decomposition(case, VERSION)
    assert rec["method"] == "scotch" and rec["number_of_subdomains"] == 2
    assert rec["cells_per_part"] == [2, 2]
    assert rec["n_cells"] == 4
    assert rec["partition_sha256"] == partition_sha256([0, 0, 1, 1])
    assert rec["mesh_sha256"] == mesh_sha256(case)
    assert json.loads((case / RECORD_NAME).read_text()) == rec


def test_two_runs_same_partition_are_comparable(case, tmp_path):
    a = record_decomposition(case, VERSION)
    other = tmp_path / "rerun"
    shutil.copytree(case, other)
    b = record_decomposition(other, VERSION)
    result = compare_records(a, b)
    assert result.comparable and result.first_difference is None


def test_same_balance_different_partition_is_named(case):
    a = record_decomposition(case, VERSION)
    b = record_decomposition(case, VERSION, cell_decomposition=FIX / "cellDecomposition.other")
    assert a["cells_per_part"] == b["cells_per_part"] == [2, 2]
    result = compare_records(a, b)
    assert not result.comparable
    assert result.first_difference == "partition_sha256"
    assert "partition_sha256 differs" in result.message()


@pytest.mark.parametrize("field, value, first", [
    ("mesh_sha256", "0" * 64, "mesh_sha256"),
    ("solver_version", "v2612", "solver_version"),
    ("method", "manual", "method"),
    ("number_of_subdomains", 4, "number_of_subdomains"),
    ("partition_sha256", None, "partition_sha256 not recorded"),
    ("solver_version", None, "solver_version not recorded"),
])
def test_first_difference_in_documented_order(case, field, value, first):
    a = record_decomposition(case, VERSION)
    b = dict(a, **{field: value})
    b["partition_sha256"] = None if field == "partition_sha256" else partition_sha256([0, 1, 1, 0])
    result = compare_records(a, b)
    assert not result.comparable and result.first_difference == first


def test_record_without_partition_map_is_not_comparable(case):
    (case / "constant/cellDecomposition").unlink()
    rec = record_decomposition(case, VERSION)
    assert rec["partition_sha256"] is None and rec["cells_per_part"] is None
    assert compare_records(rec, rec).first_difference == "partition_sha256 not recorded"


def test_record_refuses_inconsistent_partition(case, tmp_path):
    bad = tmp_path / "bad"
    bad.write_text("FoamFile { format ascii; }\n3(0 0 1)\n")
    with pytest.raises(DecompositionError, match="3 cells, mesh has 4"):
        record_decomposition(case, VERSION, cell_decomposition=bad)
    bad.write_text("FoamFile { format ascii; }\n4(0 0 2 2)\n")
    with pytest.raises(DecompositionError, match="0..1"):
        record_decomposition(case, VERSION, cell_decomposition=bad)
    with pytest.raises(DecompositionError, match="solver_version"):
        record_decomposition(case, " ")


def test_pin_partition_switches_to_manual_and_keeps_the_first_map(case):
    dict_path = pin_partition(case, case / "constant/cellDecomposition")
    assert read_decompose_par_dict(dict_path) == DecompositionSpec(
        "manual", 2, data_file="cellDecomposition")
    rec = record_decomposition(case, VERSION)
    assert rec["method"] == "manual" and rec["partition_sha256"] == partition_sha256([0, 0, 1, 1])
    with pytest.raises(DecompositionError, match="another partition"):
        pin_partition(case, FIX / "cellDecomposition.other")


def test_pin_partition_refuses_a_map_with_an_empty_rank(case, tmp_path):
    bad = tmp_path / "bad"
    bad.write_text("FoamFile { format ascii; }\n4(0 0 2 2)\n")
    with pytest.raises(DecompositionError, match="rank 1 receives no cell"):
        pin_partition(case, bad)


def test_solver_version_from_log():
    assert solver_version_from_log(FIX / "case/log.simpleFoam") == VERSION


def test_region_name_is_a_plain_directory(case):
    with pytest.raises(DecompositionError, match="region"):
        mesh_sha256(case, region="../x")


def test_cli_record_and_compare(case, tmp_path, capsys):
    assert main(["record", str(case), "--log", str(case / "log.simpleFoam")]) == 0
    a = tmp_path / "a.json"
    shutil.copyfile(case / RECORD_NAME, a)
    record_decomposition(case, VERSION, cell_decomposition=FIX / "cellDecomposition.other")
    assert main(["compare", str(a), str(a)]) == 0
    assert main(["compare", str(a), str(case / RECORD_NAME)]) == 1
    assert "partition_sha256 differs" in capsys.readouterr().out
    assert main(["record", str(case)]) == 2


# ---------------------------------------------------------------- live-run forms (#4832)
#
# Checked against OpenFOAM v2606 on the cavity tutorial (400 cells, 4 ranks):
# the map rebuilt from processor*/cellProcAddressing equals the map
# decomposePar -cellDist writes, and the tutorial dictionary pairs
# ``method scotch`` with a generic ``coeffs { n (3 3 1); }``.


def _dict(case, body):
    (case / "system/decomposeParDict").write_text(
        "FoamFile { version 2.0; format ascii; class dictionary; object decomposeParDict; }\n"
        + body)


def test_generic_coeffs_entries_the_method_does_not_take_are_ignored(case):
    _dict(case, "numberOfSubdomains 4;\nmethod scotch;\ncoeffs\n{\n    n (3 3 1);\n}\n")
    assert read_decompose_par_dict(case / "system/decomposeParDict") == DecompositionSpec("scotch", 4)


def test_named_coeffs_block_is_read_before_the_generic_one(case):
    # OpenFOAM order: <method>Coeffs, else coeffs (decompositionMethod.C).
    _dict(case, 'numberOfSubdomains 2;\nmethod manual;\ncoeffs\n{\n    n (2 1 1);\n}\n'
                'manualCoeffs\n{\n    dataFile "cellDecomposition";\n}\n')
    assert read_decompose_par_dict(case / "system/decomposeParDict") == DecompositionSpec(
        "manual", 2, data_file="cellDecomposition")


def _processors(case, held):
    for rank, cells in enumerate(held):
        poly = case / f"processor{rank}/constant/polyMesh"
        poly.mkdir(parents=True)
        write_label_list(poly / "cellProcAddressing", cells, "cellProcAddressing",
                         "constant/polyMesh")


def test_partition_from_processor_directories(case):
    (case / "constant/cellDecomposition").unlink()
    _processors(case, [[0, 3], [1, 2]])
    assert cell_decomposition_from_processors(case) == [0, 1, 1, 0]
    path = store_cell_decomposition(case)
    assert read_label_list(path) == [0, 1, 1, 0]
    rec = record_decomposition(case, VERSION)
    assert rec["partition_sha256"] == partition_sha256([0, 1, 1, 0])
    assert rec["cells_per_part"] == [2, 2]


def test_processor_map_equal_to_cell_dist_map_is_kept(case):
    _processors(case, [[0, 1], [2, 3]])
    before = (case / "constant/cellDecomposition").read_bytes()
    store_cell_decomposition(case)
    assert (case / "constant/cellDecomposition").read_bytes() == before


def test_processor_map_unlike_the_stored_map_is_refused(case):
    _processors(case, [[0, 3], [1, 2]])
    with pytest.raises(DecompositionError, match="another partition"):
        store_cell_decomposition(case)


@pytest.mark.parametrize("held, match", [
    ([[0, 1]], r"processor0..processor1 for 2 ranks, found \[0\]"),
    ([[0, 1], [1, 2, 3]], "cell 1 is held by processor0 and processor1"),
    ([[0], [2, 3]], "cell 1 is held by no processor"),
    ([[0, 1], [2, 7]], "holds cell 7; mesh has 4"),
])
def test_processor_maps_that_do_not_cover_the_mesh_once_are_refused(case, held, match):
    (case / "constant/cellDecomposition").unlink()
    _processors(case, held)
    with pytest.raises(DecompositionError, match=match):
        cell_decomposition_from_processors(case)


def test_collated_processor_output_is_refused(case):
    (case / "processors2").mkdir()
    with pytest.raises(DecompositionError, match="collated"):
        cell_decomposition_from_processors(case)


def test_cli_from_processors(case, capsys):
    (case / "constant/cellDecomposition").unlink()
    _processors(case, [[0, 3], [1, 2]])
    assert main(["from-processors", str(case)]) == 0
    assert read_label_list(case / "constant/cellDecomposition") == [0, 1, 1, 0]
    (case / "processor1").rename(case / "processor5")
    assert main(["from-processors", str(case)]) == 2
    assert "refused" in capsys.readouterr().err
