"""Suffix-aware simulation output paths for OrcaFlex inputs (#2315).

The base name was derived by replacing ``"." + text_after_last_dot``. That
also matched dots in directory names and repeated suffixes, so distinct
inputs could share one ``.sim`` path or land outside their own directory.
"""

from __future__ import annotations

from types import SimpleNamespace

import pytest

from digitalmodel.solvers.orcaflex.orcaflex_analysis_components import OrcaFlexAnalysis
from digitalmodel.solvers.orcaflex.orcaflex_custom_analysis import OrcaFlexCustomAnalysis
from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities


@pytest.mark.parametrize(
    ("filename", "expected"),
    [
        ("runs/case.yml", "runs/case"),
        ("runs.yml/case.yml", "runs.yml/case"),  # directory name holds the suffix
        ("case.yml.yml", "case.yml"),  # repeated suffix
        ("a.yml_b.yml", "a.yml_b"),  # suffix text inside the stem
        ("run.v2/case", "run.v2/case"),  # extensionless file, dotted directory
    ],
)
def test_simulation_base_name_strips_only_the_final_suffix(filename, expected):
    assert OrcaFlexAnalysis.get_filename_without_extension(None, filename) == expected
    assert OrcaFlexAnalysis.get_SimulationFileName(
        SimpleNamespace(get_filename_without_extension=lambda f: OrcaFlexAnalysis.get_filename_without_extension(None, f)),
        filename,
    ) == expected + ".sim"


def test_extensionless_inputs_in_a_dotted_directory_keep_distinct_names(tmp_path):
    folder = tmp_path / "run.v2"
    folder.mkdir()
    for stem in ("caseA", "caseB"):
        (folder / f"{stem}.yml").write_text("General: {}\n")
    host = SimpleNamespace(
        simulation_filenames=[str(folder / "caseA"), str(folder / "caseB")],
        cfg={
            "Analysis": {"analysis_root_folder": str(tmp_path)},
            "orcaflex": {"analysis": {"simulation": False, "static": False}},
        },
    )
    with_ext, without_ext = [], []
    for index in range(2):
        OrcaFlexCustomAnalysis.get_files_for_analysis(host, [], index, with_ext, without_ext)
    assert without_ext == [str(folder / "caseA"), str(folder / "caseB")]
    assert with_ext == [str(folder / "caseA.yml"), str(folder / "caseB.yml")]


def test_postprocess_split_keeps_dotted_directory(tmp_path):
    folder = tmp_path / "set.sim"
    host = SimpleNamespace(
        simulation_filenames=[str(folder / "case.sim")],
        cfg={"orcaflex": {"analysis": {"simulation": True, "static": False}}},
    )
    analysis_type, with_ext, without_ext = [], [], []
    OrcaflexUtilities.get_files_for_postprocess(host, analysis_type, 0, with_ext, without_ext)
    assert without_ext == [str(folder / "case")]
    assert with_ext == [str(folder / "case.sim")]
    assert analysis_type == ["simulation"]


def test_postprocess_extensionless_input_returns_the_sim_found(tmp_path):
    # Review round 2, point 5: only set.sim/case.sim exists; the extensionless
    # branch returned set.sim/case.yml, a file that was never there.
    folder = tmp_path / "set.sim"
    folder.mkdir()
    (folder / "case.sim").write_bytes(b"")
    host = SimpleNamespace(
        simulation_filenames=[str(folder / "case")],
        cfg={"orcaflex": {"analysis": {"simulation": True, "static": False}}},
    )
    analysis_type, with_ext, without_ext = [], [], []
    OrcaflexUtilities.get_files_for_postprocess(host, analysis_type, 0, with_ext, without_ext)
    assert without_ext == [str(folder / "case")]
    assert with_ext == [str(folder / "case.sim")]
    assert (folder / "case.sim").is_file()
    assert analysis_type == ["simulation"]
