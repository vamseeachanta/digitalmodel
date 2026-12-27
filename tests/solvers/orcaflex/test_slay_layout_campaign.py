"""S-lay campaign schematic writer and CLI: case order, bytes and refusals (#2431)."""

import datetime
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.slay_layout_campaign import (
    case_ids,
    main,
    write_campaign_schematics,
)
from digitalmodel.solvers.orcaflex.slay_layout_reader import read_layout
from digitalmodel.solvers.orcaflex.slay_layout_svg import render_svg

ROOT = Path(__file__).resolve().parents[3]
CAMPAIGN = ROOT / "docs/domains/pipeline-installation/slay-campaign"
CASES = ["d0-t0", "d0-t1", "d0-t2", "d1-t0", "d1-t1", "d1-t2"]  # case-table.yml cases


def test_case_ids_follow_the_case_table_order():
    assert case_ids(CAMPAIGN) == CASES


def test_writer_emits_one_lf_svg_per_case_equal_to_render_svg(tmp_path):
    written = write_campaign_schematics(CAMPAIGN, tmp_path / "out")
    assert written == [tmp_path / "out" / f"{case}.svg" for case in CASES]
    for path, case in zip(written, CASES):
        data = path.read_bytes()
        assert b"\r" not in data
        assert data == render_svg(read_layout(CAMPAIGN / "models" / case / "master.yml")).encode(
            "utf-8")


def test_writer_is_byte_stable_across_runs(tmp_path):
    first = [p.read_bytes() for p in write_campaign_schematics(CAMPAIGN, tmp_path / "a")]
    second = [p.read_bytes() for p in write_campaign_schematics(CAMPAIGN, tmp_path / "b")]
    assert first == second


def test_cli_writes_the_six_files_and_returns_zero(tmp_path, capsys):
    assert main(["--campaign", str(CAMPAIGN), "--output", str(tmp_path)]) == 0
    assert sorted(p.name for p in tmp_path.iterdir()) == [f"{c}.svg" for c in CASES]
    assert capsys.readouterr().out.count(".svg") == 6


def _campaign(tmp_path, cases_yaml):
    tmp_path.mkdir(exist_ok=True)
    (tmp_path / "case-table.yml").write_text(cases_yaml, encoding="utf-8")
    return tmp_path


@pytest.mark.parametrize("cases_yaml, message", [
    ("cases: []\n", "cases"),
    ("other: 1\n", "cases"),
    ("- 1\n", "mapping"),
    ("cases:\n- {depth_m: 40}\n", "id"),
    ("cases:\n- {id: d0}\n- {id: d0}\n", "duplicate"),
    ("cases:\n- {id: ../escape}\n", "id"),
    ("cases:\n- {id: 'a b'}\n", "id"),
    ("cases:\n- {id: true}\n", "id"),
    ("cases:\n- {id: 7}\n", "id"),
    ("cases:\n- {id: .nan}\n", "id"),
    ("cases:\n- {id: null}\n", "id"),
    ("cases:\n- {id: 2026-01-01}\n", "id"),
    ("cases: [unclosed\n", "case-table"),
])
def test_malformed_case_table_is_refused(tmp_path, cases_yaml, message):
    with pytest.raises(ValueError, match=message):
        case_ids(_campaign(tmp_path, cases_yaml))


def test_missing_case_table_is_refused(tmp_path):
    with pytest.raises(ValueError, match="case-table"):
        case_ids(tmp_path)


def test_missing_case_model_is_refused_before_any_file_is_written(tmp_path):
    campaign = _campaign(tmp_path / "c", "cases:\n- {id: absent}\n")
    with pytest.raises(ValueError, match="absent"):
        write_campaign_schematics(campaign, tmp_path / "out")
    assert not (tmp_path / "out").exists()


class _FsPath:
    """An os.PathLike whose file-system path is ``text`` (its str() is the repr)."""

    def __init__(self, text):
        self.text = text

    def __fspath__(self):
        return self.text


@pytest.mark.parametrize("bad", [None, True, np.bool_(True), 1, np.int32(1), float("nan"),
                                 np.float64("nan"), 1j, b"x", "", _FsPath(""), _FsPath(b"x"),
                                 _FsPath(b""), datetime.timedelta(1), datetime.date(2026, 1, 1),
                                 datetime.datetime(2026, 1, 1), np.ma.masked])
@pytest.mark.parametrize("argument", ["campaign", "output"])
def test_non_path_arguments_are_refused(tmp_path, monkeypatch, bad, argument):
    monkeypatch.chdir(tmp_path)  # an empty path must not fall back to the cwd
    kwargs = {"campaign": CAMPAIGN, "output": tmp_path}
    kwargs[argument] = bad
    with pytest.raises(TypeError, match=argument):
        write_campaign_schematics(**kwargs)
    assert list(tmp_path.iterdir()) == []


def test_cli_requires_both_options():
    with pytest.raises(SystemExit):
        main(["--campaign", str(CAMPAIGN)])


def test_campaign_case_names_must_be_distinct_on_windows(tmp_path):
    (tmp_path / "case-table.yml").write_text("cases: [{id: Lay}, {id: lay}]")
    with pytest.raises(ValueError, match="duplicate"):
        case_ids(tmp_path)
