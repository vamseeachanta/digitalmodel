"""PRO-83 (#2134): a CalculiX FRD file without a field is not a zero result."""

import math

import pytest

from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser

STRESS = (
    " -4  STRESS      6    1\n"
    " -5  SXX         1    4    1    1\n"
    " -1         2 3.00000E+02 5.00000E+01 0.00000E+00 2.50000E+01 0.00000E+00 0.00000E+00\n"
    " -3\n"
)
DISP = (
    " -4  DISP        4    1\n"
    " -1         2 3.00000E-03 4.00000E-03 0.00000E+00\n"
    " -3\n"
)


def _parser(tmp_path, text):
    (tmp_path / "job.frd").write_text(text + "9999\n")
    return CalculiXResultParser("job", tmp_path)


def test_von_mises_hand_case(tmp_path):
    # sxx 300, syy 50, sxy 25: 0.5 * (250**2 + 50**2 + 300**2 + 6 * 25**2) = 79375.
    parser = _parser(tmp_path, STRESS + DISP)
    assert parser.get_max_von_mises() == pytest.approx(math.sqrt(79375.0))
    # (3e-3, 4e-3, 0): magnitude 5e-3.
    assert parser.get_max_displacement() == pytest.approx(5.0e-3)


def test_missing_stress_field_is_refused(tmp_path):
    # main returned 0.0 MPa for a file with displacements only.
    parser = _parser(tmp_path, DISP)
    with pytest.raises(ValueError, match="no STRESS field"):
        parser.get_max_von_mises()
    with pytest.raises(ValueError, match="no STRESS field"):
        parser.get_max_stress_component("sxx")


def test_missing_displacement_field_is_refused(tmp_path):
    # main returned 0.0 for a file with stresses only.
    with pytest.raises(ValueError, match="no DISP field"):
        _parser(tmp_path, STRESS).get_max_displacement()


def test_frd_count_detects_missing_peak(tmp_path):
    # CalculiX frdheader.c places noutloc in columns 25 through 36.
    header = "  100CL  101 1.00000E+00           2\n"
    low = " -1         1" + " 2.00000E+01" + " 0.00000E+00" * 5 + "\n"
    high = " -1         2" + " 3.00000E+02" + " 0.00000E+00" * 5 + "\n"
    field = header + " -4  STRESS      6    1\n" + low + high + " -3\n"
    assert _parser(tmp_path, field).get_max_von_mises() == 300
    with pytest.raises(ValueError, match="count"):
        _parser(tmp_path, field.replace(high, "")).get_max_von_mises()
