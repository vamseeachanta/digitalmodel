"""Follow-up to #7432 (after-merge read) for the subsea lift-structure catalogue.

1. The F01 lowered cone's attached 'Slam Buoy' gives LumpedBuoySlamArea 78.54,
   LumpedBuoySlamForceDataEntry 5 and LumpedBuoySlamForceDataExit 2.5
   (docs/domains/orcaflex/examples/modular/F01/F01 Lowered cone/includes/08_buoys.yml);
   the row carries them, and no longer calls them "not established".
2. g = 9.80665 m/s2 is the CGPM 1901 value; that OrcaFlex SI uses exactly it is
   marked assumed.
4. Two different lowering depths never share a case_id, and -0.0 is tagged d0.
Inputs of ``expand_cases`` and the slam inputs of ``extract_row`` are checked
with ``digitalmodel.common.validate``.
"""

from __future__ import annotations

import datetime
import inspect
import json
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.marine_ops.installation import lift_structure_cases as lsc
from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    STANDARD_GRAVITY,
    expand_cases,
    extract_row,
    load_lift_structures,
    submerged_weight_n,
)

ROOT = Path(__file__).resolve().parents[3]
CONE_DIR = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Lowered cone"


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_lift_structures(DATABASE_DIR)}


def _ids(row, depths, sea_state=None):
    return [c["case_id"] for c in expand_cases(
        [row], sea_states=[sea_state or {"name": "source"}], lowering_depths_m=depths)]


# --- point 1: slam coefficients are given in the source --------------------------------

def test_cone_row_carries_the_slam_buoy_coefficients(rows):
    cone = rows["orcina-f01-lowered-cone"]
    assert cone["slam_coefficient_entry"] == 5.0
    assert cone["slam_coefficient_exit"] == 2.5
    assert not any("slam force coefficients" in gap for gap in cone["gaps"])


def test_extract_row_reads_the_slam_coefficients():
    row = extract_row(CONE_DIR, "Lumped Cone", "Slam Buoy")
    assert (row["slam_area_m2"], row["slam_coefficient_entry"],
            row["slam_coefficient_exit"]) == (78.54, 5.0, 2.5)


def test_every_slam_field_of_each_slam_buoy_equals_the_catalogue(rows):
    """A value the source gives can not sit in the catalogue as 'not established'."""
    keys = {"slam_area_m2": "LumpedBuoySlamArea",
            "slam_coefficient_entry": "LumpedBuoySlamForceDataEntry",
            "slam_coefficient_exit": "LumpedBuoySlamForceDataExit"}
    checked = 0
    for row in rows.values():
        if row["slam_buoy_name"] is None:
            assert row["slam_coefficient_entry"] is None and row["slam_coefficient_exit"] is None
            continue
        text = (ROOT / row["source_dir"] / "includes" / "08_buoys.yml").read_text(encoding="utf-8")
        buoy = next(b for b in yaml.safe_load(text)["6DBuoys"] if b["Name"] == row["slam_buoy_name"])
        for field, key in keys.items():
            assert row[field] == float(buoy[key]), field
            checked += 1
    assert checked == 3


def test_cone_case_carries_the_coefficients_and_pile_case_says_not_established(rows):
    cone = expand_cases([rows["orcina-f01-lowered-cone"]], sea_states=[{"name": "source"}],
                        lowering_depths_m=[20.0])[0]["hydrodynamics"]
    assert (cone["slam_coefficient_entry"], cone["slam_coefficient_exit"]) == (5.0, 2.5)
    pile = expand_cases([rows["orcina-f01-trapped-water-pile"]], sea_states=[{"name": "source"}],
                        lowering_depths_m=[20.0])[0]["hydrodynamics"]
    assert pile["slam_coefficient_entry"].startswith("not established")
    assert pile["slam_coefficient_exit"].startswith("not established")


def test_docstring_no_longer_says_the_coefficients_are_zero():
    doc = " ".join(lsc.__doc__.split())
    assert "are 0 in the cone example" not in doc
    assert "entry (5) and exit (2.5)" in doc


def test_catalogue_row_without_the_slam_coefficient_column_is_refused(tmp_path):
    shutil.copytree(DATABASE_DIR, tmp_path / "db")
    path = tmp_path / "db" / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    for record in data["records"]:
        del record["slam_coefficient_exit"]
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_lift_structures(tmp_path / "db")


def _cone_copy(tmp_path, old, new):
    target = tmp_path / "cone"
    shutil.copytree(CONE_DIR, target)
    path = target / "includes" / "08_buoys.yml"
    lines = path.read_text(encoding="utf-8").splitlines(keepends=True)
    # The Slam Buoy block starts at line 886; edit its own key only.
    start = next(i for i, line in enumerate(lines) if line.strip() == "- Name: Slam Buoy")
    index = next(i for i in range(start, len(lines)) if lines[i].strip().startswith(old + ":"))
    indent = lines[index][: len(lines[index]) - len(lines[index].lstrip())]
    if new is None:
        del lines[index]
    else:
        lines[index] = f"{indent}{old}: {new}\n"
    path.write_text("".join(lines), encoding="utf-8")
    return target


@pytest.mark.parametrize("value", [".nan", ".inf", "-1", "true", "null", "Slam table 1", "2026-12-26"])
def test_malformed_slam_coefficient_in_the_source_is_refused(tmp_path, value):
    source = _cone_copy(tmp_path, "LumpedBuoySlamForceDataEntry", value)
    with pytest.raises((TypeError, ValueError)):
        extract_row(source, "Lumped Cone", "Slam Buoy")


def test_exponent_text_slam_coefficient_is_read_as_a_number(tmp_path):
    source = _cone_copy(tmp_path, "LumpedBuoySlamForceDataExit", "25e-1")
    assert extract_row(source, "Lumped Cone", "Slam Buoy")["slam_coefficient_exit"] == 2.5


def test_missing_slam_coefficient_key_is_refused(tmp_path):
    source = _cone_copy(tmp_path, "LumpedBuoySlamForceDataExit", None)
    with pytest.raises(KeyError):
        extract_row(source, "Lumped Cone", "Slam Buoy")


def test_unknown_buoy_name_raises_value_error():
    with pytest.raises(ValueError, match="no buoy named 'No such buoy'"):
        extract_row(CONE_DIR, "No such buoy")
    with pytest.raises(ValueError, match="no buoy named"):
        extract_row(CONE_DIR, "Lumped Cone", "No such buoy")


# --- point 2: g is marked assumed for OrcaFlex SI --------------------------------------

def test_gravity_value_and_its_basis():
    assert STANDARD_GRAVITY == 9.80665
    source = inspect.getsource(lsc).split("STANDARD_GRAVITY = 9.80665")[0].rsplit("\n\n", 1)[-1]
    assert "assumed" in source and "Declaration 2" in source
    assert "the OrcaFlex default applies" not in source


def test_cone_submerged_weight_hand_value(rows):
    # (300,000 - 1025 x 281.762) x 9.80665 = 11,193.95 x 9.80665 = 109,775.1498 N.
    assert submerged_weight_n(rows["orcina-f01-lowered-cone"]) == pytest.approx(109_775.1498, abs=1e-4)


# --- point 4: case ids are unique and reversible ---------------------------------------

def test_depths_closer_than_six_figures_get_different_case_ids(rows):
    ids = _ids(rows["orcina-f01-lowered-cone"], [1.0000001, 1.0000002])
    assert ids == ["orcina-f01-lowered-cone_source_d1p0000001",
                   "orcina-f01-lowered-cone_source_d1p0000002"]


def test_negative_zero_depth_is_tagged_d0(rows):
    assert _ids(rows["orcina-f01-lowered-cone"], [-0.0]) == ["orcina-f01-lowered-cone_source_d0"]
    case = expand_cases([rows["orcina-f01-lowered-cone"]], sea_states=[{"name": "source"}],
                        lowering_depths_m=[-0.0])[0]
    assert str(case["load_case"]["depth_m"]) == "0.0"


def test_zero_and_negative_zero_together_are_duplicates(rows):
    with pytest.raises(ValueError, match="unique"):
        _ids(rows["orcina-f01-lowered-cone"], [0.0, -0.0])


def test_short_tags_are_unchanged(rows):
    assert _ids(rows["orcina-f01-lowered-cone"], [0, 20.0, 1.5, 1e-07]) == [
        "orcina-f01-lowered-cone_source_d0", "orcina-f01-lowered-cone_source_d20",
        "orcina-f01-lowered-cone_source_d1p5", "orcina-f01-lowered-cone_source_d1em07"]


def test_every_tag_reads_back_to_its_depth():
    for depth in (0.0, 1.0, 20.0, 1.0000001, 99.99999999999999, 1e-07, 0.1 + 0.2, 100.0):
        text = lsc._tag(depth).replace("p", ".").replace("m", "-")
        assert float(text) == depth


@pytest.mark.parametrize("depth", [np.int64(20), np.int32(20), np.uint8(20), np.float32(20.0),
                                   np.float64(20.0), np.array(20.0)])
def test_numpy_real_depths_are_accepted(rows, depth):
    assert _ids(rows["orcina-f01-lowered-cone"], [depth]) == ["orcina-f01-lowered-cone_source_d20"]


BAD_VALUES = [True, False, np.bool_(True), np.nan, float("inf"), -1.0, None, 1 + 0j,
              np.complex128(1.0), datetime.timedelta(seconds=20), datetime.datetime(2026, 12, 26),
              np.timedelta64(20, "s"), np.datetime64("2026-12-26"), "20", b"20",
              np.ma.masked, np.ma.masked_array([20.0], mask=[True])[0]]


@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_bad_depth_is_refused(rows, bad):
    with pytest.raises((TypeError, ValueError)):
        _ids(rows["orcina-f01-lowered-cone"], [10.0, bad])


@pytest.mark.parametrize("depths", ["20", b"20", [], 20.0])
def test_malformed_depth_list_is_refused(rows, depths):
    with pytest.raises((TypeError, ValueError)):
        _ids(rows["orcina-f01-lowered-cone"], depths)


def test_numpy_integer_hs_and_tp_are_accepted(rows):
    case = expand_cases([rows["orcina-f01-lowered-cone"]],
                        sea_states=[{"name": "j", "type": "jonswap",
                                     "hs_m": np.int64(2), "tp_s": np.int32(9)}],
                        lowering_depths_m=[20.0])[0]
    sea = case["environment"]["sea_state"]
    assert (sea["hs_m"], sea["tp_s"]) == (2.0, 9.0)
    assert type(sea["hs_m"]) is float and type(sea["tp_s"]) is float


@pytest.mark.parametrize("key", ["hs_m", "tp_s"])
@pytest.mark.parametrize("bad", BAD_VALUES + [0.0], ids=repr)
def test_bad_hs_or_tp_is_refused(rows, key, bad):
    sea_state = {"name": "j", "type": "jonswap", "hs_m": 2.0, "tp_s": 9.0, key: bad}
    with pytest.raises((TypeError, ValueError)):
        expand_cases([rows["orcina-f01-lowered-cone"]], sea_states=[sea_state],
                     lowering_depths_m=[20.0])


def test_missing_hs_column_is_refused(rows):
    with pytest.raises((TypeError, ValueError)):
        expand_cases([rows["orcina-f01-lowered-cone"]],
                     sea_states=[{"name": "j", "type": "jonswap", "tp_s": 9.0}],
                     lowering_depths_m=[20.0])


@pytest.mark.parametrize("bad", [np.nan, None, True, 0.0, -100.0, "100", np.timedelta64(100, "s")],
                         ids=repr)
def test_bad_row_water_depth_is_refused(rows, bad):
    row = {**rows["orcina-f01-lowered-cone"], "water_depth_m": bad}
    with pytest.raises((TypeError, ValueError)):
        expand_cases([row], sea_states=[{"name": "source"}], lowering_depths_m=[20.0])


# --- round 2, point 1: YAML 1.1 base-60 (time-form) scalars are not numbers -------------

SLAM_KEYS = ["LumpedBuoySlamArea", "LumpedBuoySlamForceDataEntry", "LumpedBuoySlamForceDataExit"]


@pytest.mark.parametrize("key", SLAM_KEYS)
@pytest.mark.parametrize("value", ["1:30", "12:30:00", "-1:30", "1:30.5"])
def test_time_form_slam_value_is_refused(tmp_path, key, value):
    # yaml.safe_load reads 1:30 as 90 and 12:30:00 as 45000; neither is a coefficient.
    source = _cone_copy(tmp_path, key, value)
    with pytest.raises((TypeError, ValueError)):
        extract_row(source, "Lumped Cone", "Slam Buoy")


def test_time_form_scalar_stays_text_in_source_reads(tmp_path):
    source = _cone_copy(tmp_path, "LumpedBuoySlamForceDataEntry", "1:30")
    slam = next(b for b in lsc._include(source, "08_buoys.yml")["6DBuoys"] if b["Name"] == "Slam Buoy")
    assert slam["LumpedBuoySlamForceDataEntry"] == "1:30"
    assert slam["LumpedBuoySlamForceDataExit"] == 2.5 and slam["LumpedBuoySlamArea"] == 78.54


def test_quoted_and_plain_numbers_still_read_the_same():
    plain = yaml.safe_load((CONE_DIR / "includes" / "08_buoys.yml").read_text(encoding="utf-8"))
    assert lsc._include(CONE_DIR, "08_buoys.yml") == plain


# --- round 2, point 2: slam buoy name and slam fields agree ------------------------------

def _catalogue_with(tmp_path, edit):
    shutil.copytree(DATABASE_DIR, tmp_path / "db")
    path = tmp_path / "db" / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    edit({r["id"]: r for r in data["records"]})
    path.write_text(json.dumps(data), encoding="utf-8")
    return tmp_path / "db"


@pytest.mark.parametrize("field", ["slam_area_m2", "slam_coefficient_entry", "slam_coefficient_exit"])
def test_slam_value_without_a_slam_buoy_is_refused(tmp_path, field):
    db = _catalogue_with(tmp_path, lambda r: r["orcina-f01-trapped-water-pile"].update({field: 5.0}))
    with pytest.raises(CatalogueValidationError, match=field):
        load_lift_structures(db)


@pytest.mark.parametrize("field", ["slam_area_m2", "slam_coefficient_entry", "slam_coefficient_exit"])
def test_null_slam_column_with_a_named_slam_buoy_is_refused(tmp_path, field):
    def null_column(rows):
        for row in rows.values():
            row[field] = None
    with pytest.raises(CatalogueValidationError, match=field):
        load_lift_structures(_catalogue_with(tmp_path, null_column))


def test_slam_numbers_without_the_slam_buoy_name_are_refused(tmp_path):
    db = _catalogue_with(tmp_path, lambda r: r["orcina-f01-lowered-cone"].update({"slam_buoy_name": None}))
    with pytest.raises(CatalogueValidationError):
        load_lift_structures(db)


def test_pile_case_says_why_the_coefficients_are_absent(rows):
    pile = expand_cases([rows["orcina-f01-trapped-water-pile"]], sea_states=[{"name": "source"}],
                        lowering_depths_m=[20.0])[0]["hydrodynamics"]
    for end in ("entry", "exit"):
        assert pile[f"slam_coefficient_{end}"] == (
            "not established: the source attaches no separate slam buoy to the structure")
