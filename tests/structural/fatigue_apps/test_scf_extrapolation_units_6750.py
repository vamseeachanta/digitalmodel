"""TensionStressConverter records SCF and extrapolation, and checks header units (#6750).

Lookup rows (0, 0), (100, 40), (250, 100) are a uniform bar of 2500 mm^2:
sigma = T * 1000 N/kN / 2.5e-3 m^2 / 1e6 Pa/MPa = 0.4 * T_kN.
So 100 kN -> 40 MPa, 500 kN -> 200 MPa (by linear extrapolation of the
last segment, slope 60/150 = 0.4) and 100 kN with SCF 1.5 -> 60 MPa.
"""
import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps.tension_stress_conversion import (
    TensionStressConverter,
)

LOOKUP = "Tension (kN),Stress (MPa)\n0,0\n100,40\n250,100\n"


def _make(tmp_path, lookup=LOOKUP, scf=None):
    (tmp_path / "t.csv").write_text(lookup, encoding="utf-8")
    scf_path = None
    if scf is not None:
        scf_path = tmp_path / "scf.csv"
        scf_path.write_text(scf, encoding="utf-8")
    return TensionStressConverter(lookup_table_path=str(tmp_path / "t.csv"),
                                  scf_path=None if scf_path is None else str(scf_path),
                                  output_dir=str(tmp_path / "out"))


# Item 1: SCF lookup
def test_unknown_location_is_refused(tmp_path):
    conv = _make(tmp_path, scf="location,scf\nStrut1,1.5\n")
    with pytest.raises(KeyError, match="Strut9"):
        conv.convert_tension_to_stress([100.0], "Strut9")


@pytest.mark.parametrize("header", ["location,scf", "Location,SCF", " LOCATION , Scf "])
def test_scf_headers_match_without_case(tmp_path, header):
    conv = _make(tmp_path, scf=f"{header}\nStrut1,1.5\n")
    assert float(conv.convert_tension_to_stress(100.0, "Strut1")) == pytest.approx(60.0)


def test_scf_file_without_location_and_scf_columns_is_refused(tmp_path):
    with pytest.raises(ValueError, match="location and scf columns"):
        _make(tmp_path, scf="place,factor\nStrut1,1.5\n")


def test_missing_scf_file_is_refused(tmp_path):
    (tmp_path / "t.csv").write_text(LOOKUP, encoding="utf-8")
    with pytest.raises(FileNotFoundError, match="SCF file not found"):
        TensionStressConverter(lookup_table_path=str(tmp_path / "t.csv"),
                               scf_path=str(tmp_path / "absent.csv"),
                               output_dir=str(tmp_path / "out"))


@pytest.mark.parametrize("value", ["0", "-1.2", "nan", "inf", "abc", ""])
def test_non_positive_or_non_numeric_scf_is_refused(tmp_path, value):
    with pytest.raises((TypeError, ValueError)):
        _make(tmp_path, scf=f"location,scf\nStrut1,{value}\n")


@pytest.mark.parametrize("location", [True, np.bool_(True), 1.5, b"Strut1", ["Strut1"]])
def test_non_text_location_is_refused(tmp_path, location):
    conv = _make(tmp_path, scf="location,scf\nStrut1,1.5\n")
    with pytest.raises(TypeError, match="location"):
        conv.convert_tension_to_stress(100.0, location)


# Item 2: extrapolation flag and SCF in the output record
def _cycles(tmp_path, ranges):
    path = tmp_path / "Strut1_cycles.csv"
    pd.DataFrame({"range": ranges, "cycles": np.ones(len(ranges), dtype=np.int32)}).to_csv(
        path, index=False)
    return path


def test_record_carries_scf_and_extrapolation(tmp_path):
    conv = _make(tmp_path, scf="location,scf\nStrut1,1.5\n")
    result = conv.process_rainflow_results(_cycles(tmp_path, [100.0, 500.0]), "Strut1")
    np.testing.assert_allclose(result["stress_ranges"], [60.0, 300.0])
    assert result["scf"] == 1.5
    np.testing.assert_array_equal(result["extrapolated"], [False, True])
    assert result["statistics"]["num_extrapolated"] == 1
    out = tmp_path / "s.csv"
    conv.save_stress_data(result, out)
    text = out.read_text(encoding="utf-8")
    assert "# SCF: 1.5" in text
    assert "# Extrapolated ranges: 1 of 2" in text


def test_default_scf_is_recorded(tmp_path):
    result = _make(tmp_path).process_rainflow_results(_cycles(tmp_path, [100.0]), None)
    assert result["scf"] == 1.0
    np.testing.assert_array_equal(result["extrapolated"], [False])


def test_extrapolated_mask_and_warning(tmp_path, caplog):
    conv = _make(tmp_path)
    np.testing.assert_array_equal(conv.extrapolated(np.array([0, 250, 500], dtype=np.int32)),
                                  [False, False, True])
    with caplog.at_level("WARNING"):
        assert float(conv.convert_tension_to_stress(500.0)) == pytest.approx(200.0)
    assert "outside the lookup table" in caplog.text


@pytest.mark.parametrize("bad", [np.nan, [1.0, np.inf], -5.0, True, [1.0, False], None,
                                 1 + 2j, np.timedelta64(1, "s"), "100",
                                 np.ma.masked_array([1.0, 2.0], mask=[False, True])])
def test_bad_tension_ranges_are_refused(tmp_path, bad):
    with pytest.raises((TypeError, ValueError)):
        _make(tmp_path).convert_tension_to_stress(bad)


def test_int32_tension_ranges_are_accepted(tmp_path):
    np.testing.assert_allclose(
        _make(tmp_path).convert_tension_to_stress(np.array([100, 250], dtype=np.int32)),
        [40.0, 100.0])


# Item 3: header units
@pytest.mark.parametrize("header", ["Tension (N),Stress (MPa)", "tension_n,stress_mpa",
                                    "Tension (kN),Stress (psi)", "Tension [lbf],Stress [MPa]",
                                    "Tension (kN),Stress (kPa)", "lbf_tension,stress_mpa",
                                    "N tension,Stress (MPa)", "MN Tension (kN),Stress (MPa)",
                                    "Tension (kN),psi stress", "Pretension (kN),Stress (MPa)"])
def test_conflicting_header_units_are_refused(tmp_path, header):
    with pytest.raises(ValueError, match="unit"):
        _make(tmp_path, lookup=f"{header}\n0,0\n100000,40\n")


@pytest.mark.parametrize("header", ["Tension (kN),Stress (MPa)", "tension,stress",
                                    "Tension Range [kN],Stress Range (N/mm2)",
                                    "TENSION_KN,STRESS_MPA",
                                    "Effective Tension (kN),Hot-spot stress (MPa)",
                                    "kN tension,MPa stress"])
def test_matching_header_units_load(tmp_path, header):
    conv = _make(tmp_path, lookup=f"{header}\n0,0\n100,40\n")
    assert float(conv.convert_tension_to_stress(50.0)) == pytest.approx(20.0)


def test_two_tension_columns_are_refused(tmp_path):
    with pytest.raises(ValueError, match="one tension"):
        _make(tmp_path, lookup="tension (kN),tension max (kN),stress (MPa)\n0,0,0\n100,1,40\n")


def test_missing_stress_column_is_refused(tmp_path):
    with pytest.raises(ValueError, match="tension and stress columns"):
        _make(tmp_path, lookup="tension (kN),load\n0,0\n100,40\n")


# Round 3: SCF keys and the location argument use one normalisation with main's
# file-name tokens (#6669), so numeric ids keep their SCF.
@pytest.mark.parametrize("location", [3, np.int64(3), np.int32(3), 3.0, np.float64(3.0), "3", " 3 "])
def test_numeric_location_finds_its_scf(tmp_path, location):
    # pandas writes the ids 1, 2, 3, NaN as 1.0, 2.0, 3.0, '' ; 100 kN x 0.4 x 1.3 = 52.0 MPa
    conv = _make(tmp_path, scf="location,scf\n1.0,2.0\n2.0,1.1\n3.0,1.3\n,9.9\n")
    assert sorted(conv.scf_dict) == ["1", "2", "3"]
    assert float(conv.convert_tension_to_stress(100.0, location)) == pytest.approx(52.0)


@pytest.mark.parametrize("location", [0, np.int64(0), 0.0, "0"])
def test_location_zero_finds_its_scf(tmp_path, location):
    # 250 kN x 0.4 x 2.0 = 200.0 MPa
    conv = _make(tmp_path, scf="location,scf\n0,2.0\n1,1.5\n")
    assert float(conv.convert_tension_to_stress(250.0, location)) == pytest.approx(200.0)


@pytest.mark.parametrize("location", [np.nan, np.inf, 2.5])
def test_nan_or_fractional_location_is_refused(tmp_path, location):
    conv = _make(tmp_path, scf="location,scf\n2,1.5\n")
    with pytest.raises(TypeError, match="location"):
        conv.scf_for(location)


def test_unlisted_numeric_location_is_refused(tmp_path):
    conv = _make(tmp_path, scf="location,scf\n1.0,2.0\n")
    with pytest.raises(KeyError, match="9"):
        conv.scf_for(np.int64(9))


def test_blank_location_row_is_skipped_with_a_warning(tmp_path, caplog):
    with caplog.at_level("WARNING"):
        conv = _make(tmp_path, scf="location,scf\nStrut1,1.5\n ,9.9\n")
    assert conv.scf_dict == {"Strut1": 1.5}
    assert "blank location is skipped" in caplog.text
    with pytest.raises(KeyError):
        conv.scf_for("")


@pytest.mark.parametrize("scf", ["location,scf,SCF\nStrut1,1.5,2.0\n",
                                 "location,Location,scf\nStrut1,Strut2,1.5\n"])
def test_two_scf_or_location_columns_are_refused(tmp_path, scf):
    with pytest.raises(ValueError, match="needs one"):
        _make(tmp_path, scf=scf)


@pytest.mark.parametrize("rows", ["Strut1,1.5\nStrut1,2.0\n", "3,1.5\n3.0,2.0\n"])
def test_duplicate_location_rows_are_refused(tmp_path, rows):
    with pytest.raises(ValueError, match="twice"):
        _make(tmp_path, scf="location,scf\n" + rows)
