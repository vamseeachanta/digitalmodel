"""Atlas catalog (#835)."""

from __future__ import annotations

import json

import numpy as np
import pytest

from digitalmodel.parametric.catalog import build_catalog, render_markdown


def test_catalog_lists_every_committed_atlas():
    rows = build_catalog()
    names = {r["atlas"] for r in rows}
    # the computed fan-out + the licensed library
    assert {"mooring_fatigue", "code_check", "rao_tabulation",
            "diffraction_library"} <= names
    assert len(rows) >= 11
    for r in rows:
        assert r["cells"] > 0
        assert r["response"]


def test_library_is_flagged_distinctly():
    by_name = {r["atlas"]: r for r in build_catalog()}
    lib = by_name["diffraction_library"]
    assert lib["kind"] == "library"
    assert lib["max_err"] == "unavailable"
    assert "STUB" in lib["provenance"]


def test_computed_atlas_shows_error_and_standard():
    by_name = {r["atlas"]: r for r in build_catalog()}
    mooring = by_name["mooring_fatigue"]
    assert mooring["kind"] == "computed"
    float(mooring["max_err"])  # parses as a number
    assert "DNV-RP-C203" in mooring["provenance"]


def _computed_atlas(validation):
    import pandas as pd

    from digitalmodel.parametric.atlas import Atlas, Axis

    return Atlas(
        basename="synthetic",
        atlas_id="000000000000",
        physics="linear",
        response="y",
        axes=[Axis(name="x", grid=[1.0, 2.0])],
        grid=pd.DataFrame({"x": [1.0, 2.0], "y": [1.0, 2.0]}),
        validation=validation,
    )


def test_bare_zero_error_is_reported_unavailable_not_measured():
    """#2118: a bridge-style zero without holdout evidence is not 0.000."""
    from digitalmodel.parametric.catalog import _summarize

    row = _summarize(_computed_atlas({"max_rel_error": 0.0}))
    assert row["max_err"] == "unavailable"
    row = _summarize(_computed_atlas({}))
    assert row["max_err"] == "unavailable"


def test_measured_zero_error_is_reported_as_number():
    from digitalmodel.parametric.catalog import _summarize

    row = _summarize(_computed_atlas(
        {"metric": "max_rel_error", "max_rel_error": 0.0, "n_holdout": 3}))
    assert row["max_err"] == "0.000"


@pytest.mark.parametrize("validation", [None, ["unavailable"], "unavailable",
                                       {"metric": "max_rel_error",
                                        "max_rel_error": 10**309,
                                        "n_holdout": 3}])
def test_bad_validation_row_does_not_abort_catalog(tmp_path, validation):
    for name in ("bad", "healthy"):
        atlas = _computed_atlas({"metric": "max_rel_error",
                                 "max_rel_error": 0.0, "n_holdout": 3})
        atlas.basename = name
        artifact = atlas.save(tmp_path)
        if name == "bad":
            (artifact / "validation.json").write_text(
                json.dumps(validation), encoding="utf-8")

    rows = build_catalog(tmp_path)
    by_name = {row["atlas"]: row for row in rows}
    assert by_name["bad"]["max_err"] == "unavailable"
    assert by_name["healthy"]["max_err"] == "0.000"
    markdown = render_markdown(rows)
    assert "2 atlases." in markdown
    assert "| bad |" in markdown
    assert "| healthy |" in markdown


@pytest.mark.parametrize("field", ["n_holdout", "max_rel_error"])
def test_duration_evidence_is_reported_unavailable(field):
    from digitalmodel.parametric.catalog import _summarize

    validation = {"metric": "max_rel_error", "max_rel_error": 0.0,
                  "n_holdout": 3, field: np.timedelta64(1, "D")}
    assert _summarize(_computed_atlas(validation))["max_err"] == "unavailable"


@pytest.mark.parametrize("measured", [False, True])
def test_library_error_uses_evidence_independently_of_kind(measured):
    from digitalmodel.parametric.catalog import _summarize

    validation = ({"metric": "max_rel_error", "max_rel_error": 0.0,
                   "n_holdout": 3} if measured else {})
    atlas = _computed_atlas(validation)
    atlas.provenance = {"kind": "library", "solver": {"licensed": False}}
    row = _summarize(atlas)
    assert row["kind"] == "library"
    assert row["max_err"] == ("0.000" if measured else "unavailable")
    assert "STUB" in row["provenance"]


def test_render_markdown_table():
    md = render_markdown(build_catalog())
    assert md.startswith("# Parametric atlas catalog")
    assert "| Atlas |" in md
    assert "mooring_fatigue" in md
