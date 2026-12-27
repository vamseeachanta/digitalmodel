# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fix F1 of the rao_tabulation module report (#8003).

Booleans are not periods, frequencies or headings. Before the fix a query
``heading_deg: True`` was read as 1 deg and ``frequency_rad_s: True`` as
1 rad/s, and a heading axis ``[False, True]`` as 0 and 1 deg, all without
an error.
"""
import numpy as np
import pytest

from digitalmodel.hydrodynamics.rao_tabulation import workflow

DATABASE = {
    "frequencies_rad_s": [0.5, 1.0],
    "headings_deg": [0.0, 90.0],
    "amplitudes": [[[0, 0, 1.0, 0, 0, 0], [0, 0, 2.0, 0, 0, 0]],
                   [[0, 0, 3.0, 0, 0, 0], [0, 0, 4.0, 0, 0, 0]]],
    "phases_deg": [[[0.0] * 6, [0.0] * 6], [[0.0] * 6, [0.0] * 6]],
}


@pytest.mark.parametrize("query", [
    {"frequency_rad_s": 0.75, "heading_deg": True},
    {"frequency_rad_s": True, "heading_deg": 45.0},
    {"period_s": True, "heading_deg": 45.0},
    {"frequency_rad_s": float("nan"), "heading_deg": 45.0},
    {"period_s": float("nan"), "heading_deg": 45.0},
])
def test_query_refuses_booleans_and_nan(query):
    with pytest.raises(ValueError, match=r"query_points\[0\]"):
        workflow._query_points({"query_points": [query]})


@pytest.mark.parametrize("axis", ["headings_deg", "frequencies_rad_s"])
def test_axis_refuses_booleans(axis):
    database = dict(DATABASE, **{axis: [False, True] if axis == "headings_deg" else [True, 2.0]})
    with pytest.raises(ValueError, match="must be numbers, not booleans"):
        workflow._rao_data({"rao_database": database})


def test_numeric_query_still_interpolates_bilinearly():
    # Bilinear mid-cell value: (1 + 2 + 3 + 4) / 4 = 2.5.
    rao = workflow._rao_data({"rao_database": DATABASE})
    queries = workflow._query_points({"query_points": [{"frequency_rad_s": 0.75, "heading_deg": 45.0}]})
    row = workflow._interpolated_rows(rao, queries, "linear")[0]
    assert row["heave"] == pytest.approx(2.5, rel=1e-12)


@pytest.mark.parametrize("frequency, headings, heading, field", [
    (np.array(True), [0, 90], 45, r"query_points\[0\]\.frequency_rad_s"),
    (0.75, [np.array(False), np.array(True)], 0.5, "headings_deg"),
])
def test_array_booleans_rejected_before_csv(tmp_path, frequency, headings, heading, field):
    settings = {"output_dir": tmp_path, "rao_database": dict(DATABASE, headings_deg=headings),
                "query_points": [{"frequency_rad_s": frequency, "heading_deg": heading}]}
    with pytest.raises(ValueError, match=field + ".*boolean"):
        workflow.router({"rao_tabulation": settings})
    assert not list(tmp_path.glob("*.csv"))


def test_existing_csv_requires_explicit_overwrite(tmp_path):
    path = tmp_path / "case_rao.csv"
    path.write_bytes(b"previous results")
    settings = {"output_dir": tmp_path, "rao_database": DATABASE,
                "query_points": [{"frequency_rad_s": 0.75, "heading_deg": 45}]}
    cfg = {"basename": "case", "rao_tabulation": settings}
    with pytest.raises(FileExistsError):
        workflow.router(cfg)
    assert path.read_bytes() == b"previous results"
    cfg["default"] = {"config": {"overwrite": {"output": True}}}
    workflow.router(cfg)
    assert path.read_bytes().startswith(b"period_s,heading_deg,")


@pytest.mark.parametrize("setting, replaced", [(None, False), (False, False), (True, True)])
def test_file_based_engine_keeps_existing_csv_unless_overwrite_true(tmp_path, setting, replaced):
    """The packaged default must not replace a prior CSV when the caller omits overwrite."""
    import yaml

    from digitalmodel.engine import engine

    case = {"basename": "rao_tabulation",
            "rao_tabulation": {"query_points": [{"period_s": 10, "heading_deg": 45}]}}
    if setting is not None:
        case["default"] = {"config": {"overwrite": {"output": setting}}}
    input_path = tmp_path / "case.yml"
    input_path.write_text(yaml.safe_dump(case), encoding="utf-8")
    prior = tmp_path / "results" / "case_rao.csv"
    prior.parent.mkdir()
    prior.write_bytes(b"prior work")
    if replaced:
        engine(inputfile=str(input_path))
        assert prior.read_bytes().startswith(b"period_s,heading_deg,")
    else:
        with pytest.raises(FileExistsError):
            engine(inputfile=str(input_path))
        assert prior.read_bytes() == b"prior work"
