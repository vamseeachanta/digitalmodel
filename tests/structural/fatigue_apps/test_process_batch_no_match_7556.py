"""process_batch refuses an empty batch with a clear error (#7556).

Lookup rows (0, 0) and (100, 40): 0.4 MPa per kN. Before the fix an
input directory with no file matching the pattern reached _generate_report
with an empty summary frame and raised KeyError 'max_stress_mpa'.
"""
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.structural.fatigue_apps.tension_stress_conversion import (
    TensionStressConverter,
)

LOOKUP = "Tension (kN),Stress (MPa)\n0,0\n100,40\n"


def _make(tmp_path):
    (tmp_path / "t.csv").write_text(LOOKUP, encoding="utf-8")
    return TensionStressConverter(lookup_table_path=str(tmp_path / "t.csv"),
                                  output_dir=str(tmp_path / "out"))


def test_empty_directory_names_directory_and_pattern(tmp_path):
    conv = _make(tmp_path)
    empty = tmp_path / "in"
    empty.mkdir()
    with pytest.raises(FileNotFoundError, match=r"no file matching '\*_cycles\.csv'") as err:
        conv.process_batch(empty, "*_cycles.csv")
    assert str(empty) in str(err.value)
    # Nothing is written for a refused batch.
    assert not (tmp_path / "out" / "stress_conversion_summary.csv").exists()
    assert not (tmp_path / "out" / "stress_conversion_report.txt").exists()


def test_files_present_but_none_match(tmp_path):
    conv = _make(tmp_path)
    d = tmp_path / "in"
    d.mkdir()
    (d / "strut1_other.csv").write_text("range,count\n50,1\n", encoding="utf-8")
    with pytest.raises(FileNotFoundError, match="no file matching"):
        conv.process_batch(str(d), "*_cycles.csv")


def test_missing_directory_is_refused(tmp_path):
    conv = _make(tmp_path)
    with pytest.raises(FileNotFoundError, match="input directory not found"):
        conv.process_batch(tmp_path / "absent")


def test_file_given_as_directory_is_refused(tmp_path):
    conv = _make(tmp_path)
    with pytest.raises(NotADirectoryError):
        conv.process_batch(tmp_path / "t.csv")


@pytest.mark.parametrize("bad", [True, np.bool_(False), None, 3, np.int32(3),
                                 float("nan"), 1j])
def test_input_dir_must_be_path_or_text(tmp_path, bad):
    conv = _make(tmp_path)
    with pytest.raises(TypeError, match="input_dir"):
        conv.process_batch(bad)


@pytest.mark.parametrize("bad", ["", "   ", None, True, np.bool_(True), 5,
                                 np.int32(5), float("nan"), Path("*.csv")])
def test_pattern_must_be_non_empty_text(tmp_path, bad):
    conv = _make(tmp_path)
    (tmp_path / "in").mkdir()
    with pytest.raises((TypeError, ValueError), match="pattern"):
        conv.process_batch(tmp_path / "in", bad)


def test_locations_must_be_a_dict(tmp_path):
    conv = _make(tmp_path)
    (tmp_path / "in").mkdir()
    with pytest.raises(TypeError, match="locations"):
        conv.process_batch(tmp_path / "in", "*_cycles.csv", ["Strut1"])


def test_directory_matching_pattern_is_not_a_file(tmp_path):
    conv = _make(tmp_path)
    d = tmp_path / "in"
    (d / "x_cycles.csv").mkdir(parents=True)
    with pytest.raises(FileNotFoundError, match="no file matching"):
        conv.process_batch(d, "*_cycles.csv")


def test_one_matching_file_is_processed(tmp_path):
    # 50 kN on the 0.4 MPa/kN table: 0.4 * 50 = 20 MPa
    conv = _make(tmp_path)
    d = tmp_path / "in"
    d.mkdir()
    (d / "a_cycles.csv").write_text("range,cycles\n50,1\n", encoding="utf-8")
    summary = conv.process_batch(d, "*_cycles.csv")
    assert len(summary) == 1
    assert summary["max_stress_mpa"].iloc[0] == pytest.approx(20.0, rel=1e-9)
    assert (tmp_path / "out" / "stress_conversion_report.txt").exists()


def test_unreachable_matching_entry_is_not_skipped(tmp_path):
    # A matching entry that is not a directory but cannot be opened (here a
    # dangling symlink) must fail the batch, not be dropped silently: it can
    # be the governing load case.
    conv = _make(tmp_path)
    d = tmp_path / "in"
    d.mkdir()
    (d / "A_cycles.csv").write_text("range,cycles\n10,1\n", encoding="utf-8")
    try:
        (d / "B_cycles.csv").symlink_to(d / "missing_target.csv")
    except (OSError, NotImplementedError):
        pytest.skip("cannot create a symlink here")
    with pytest.raises(FileNotFoundError, match="B_cycles"):
        conv.process_batch(d, "*_cycles.csv")
    assert not (tmp_path / "out" / "stress_conversion_summary.csv").exists()
