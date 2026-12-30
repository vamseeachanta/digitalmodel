"""Value checks for the mooring component schema loader (#2671, PRO-82).

``digitalmodel.data`` holds no engineering calculation; its Python module
loads and validates curated mooring component tables. These checks assert
the numbers that leave the loader: text fields converted to floats, values
read back from a synthetic CSV, and the family monotonicity rule applied to
hand-chosen values. All rows are synthetic; no manufacturer data is used.
"""

from __future__ import annotations

import pytest

# The content-store workflow runs this folder without pandas.
pd = pytest.importorskip("pandas")

from digitalmodel.data import mooring_component_schema as schema  # noqa: E402


def _wire_table(mbl_large_kn: str) -> pd.DataFrame:
    """Two diameters of one wire family; numbers given as text, as a CSV reader may."""
    return pd.DataFrame(
        {
            "diameter": ["76", "84"],
            "construction": ["6x36", "6x36"],
            "grade": ["1960", "1960"],
            "mbl": ["4000", mbl_large_kn],
            "stiffness": ["450000", "550000"],
            "weight_air": ["24.5", "29.9"],
            "weight_water": ["21.3", "26.0"],
        }
    )


def test_validated_values_are_the_supplied_numbers_as_floats():
    table = _wire_table("4890")
    schema.validate_table("wire", table)
    assert table["mbl"].tolist() == [4000.0, 4890.0]
    assert table["weight_air"].tolist() == [24.5, 29.9]
    assert table["weight_water"].tolist() == [21.3, 26.0]
    # Hand check of the converted data: the submerged-to-air weight ratio of
    # the 76 mm row is 21.3 / 24.5 = 0.869387755..., unchanged by validation.
    assert table["weight_water"][0] / table["weight_air"][0] == pytest.approx(
        21.3 / 24.5, rel=1e-15
    )


def test_mbl_that_falls_with_diameter_is_refused():
    # 84 mm at 3990 kN is below 76 mm at 4000 kN: a 10 kN fall within the family.
    with pytest.raises(ValueError, match="mbl must increase with diameter"):
        schema.validate_table("wire", _wire_table("3990"))


def test_legacy_csv_round_trips_its_numbers(tmp_path):
    rows = pd.DataFrame(
        {
            "diameter": [76.0, 84.0],
            "construction": ["6x36"] * 2,
            "grade": [1960] * 2,
            "mbl": [4000.0, 4890.0],
            "stiffness": [450000.0, 550000.0],
            "weight_air": [24.5, 29.9],
            "weight_water": [21.3, 26.0],
        }
    )
    rows.to_csv(tmp_path / "wire_properties.csv", index=False)
    tables, provenance = schema.load_tables(tmp_path)
    assert provenance is None  # no sidecar: an explicitly unverified legacy library
    assert tables["wire"]["mbl"].tolist() == [4000.0, 4890.0]
    assert tables["wire"]["weight_water"].sum() == pytest.approx(
        47.3, rel=1e-15
    )  # 21.3 + 26.0
    assert tables["chain"].empty and tables["line"].empty


@pytest.mark.parametrize("invalid", [True, pd.Timestamp("2026-01-01"), pd.Timedelta(days=1)])
def test_audit_numeric_types(invalid):
    row = _wire_table("4890").iloc[:1].copy()
    row["mbl"] = invalid
    with pytest.raises(ValueError, match="mbl"):
        schema.validate_table("wire", row)


@pytest.mark.parametrize("grade", [None, float("nan"), "1960 "])
def test_audit_grade_cannot_hide_falling_mbl(grade):
    rows = _wire_table("3000")
    rows.loc[1, "grade"] = grade
    with pytest.raises(ValueError, match="grade|mbl"):
        schema.validate_table("wire", rows)


def test_audit_submerged_mass():
    rows = _wire_table("4890")
    rows.loc[0, "weight_water"] = "25"
    with pytest.raises(ValueError, match="weight_water"):
        schema.validate_table("wire", rows)
