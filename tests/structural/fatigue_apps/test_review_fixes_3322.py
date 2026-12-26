# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review fix F1 of the fatigue_apps module report (#3322).

TensionStressConverter replaced a missing or unreadable lookup table with an
invented Stress = Tension / 4 relation and wrote it to disk, so every stress
range came from an assumed cross-section. It now refuses such a table.
"""
import pytest

from digitalmodel.structural.fatigue_apps.tension_stress_conversion import (
    TensionStressConverter,
)


def _converter(tmp_path, name):
    return TensionStressConverter(lookup_table_path=str(tmp_path / name),
                                  output_dir=str(tmp_path / "out"))


def test_missing_lookup_table_is_refused_and_not_written(tmp_path):
    with pytest.raises(FileNotFoundError, match="lookup table not found"):
        _converter(tmp_path, "absent.csv")
    assert not (tmp_path / "absent.csv").exists()


def test_table_without_tension_and_stress_columns_is_refused(tmp_path):
    (tmp_path / "t.csv").write_text("load,response\n0,0\n100,40\n", encoding="utf-8")
    with pytest.raises(ValueError, match="tension and stress columns"):
        _converter(tmp_path, "t.csv")


@pytest.mark.parametrize("body", ["tension_kn,stress_mpa\n100,40\n",
                                  "tension_kn,stress_mpa\n0,0\n100,nan\n"])
def test_single_row_or_nonfinite_table_is_refused(tmp_path, body):
    (tmp_path / "t.csv").write_text(body, encoding="utf-8")
    with pytest.raises(ValueError, match="two finite rows"):
        _converter(tmp_path, "t.csv")


def test_alternative_column_names_still_load(tmp_path):
    # Uniform bar of 2500 mm^2: 100 kN -> 1e5 N / 2.5e-3 m^2 = 40 MPa.
    (tmp_path / "t.csv").write_text("Tension (kN),Stress (MPa)\n0,0\n100,40\n", encoding="utf-8")
    assert float(_converter(tmp_path, "t.csv").convert_tension_to_stress(50.0)) == pytest.approx(20.0)
