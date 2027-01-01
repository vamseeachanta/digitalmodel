"""Synthetic global *EL PRINT, S in MPa. Native qualification is not established.

CalculiX 2.22 source (Dhondtguido/CalculiX, cff1bb12), printout.f format
106, printoutint.f and writesta.f. Run with Python 3.12 from the repo root
using python -m pytest tests/solvers/calculix/test_dat_stresses.py.
"""

import pytest

from digitalmodel.solvers.calculix import CalculiXResultParser
from digitalmodel.solvers.calculix.stress_linearization import equivalent


HEADER = (
    " stresses (elem, integ.pnt.,sxx,syy,szz,sxy,sxz,syz) for set PATCH"
    " and time  0.1500000E+01\n\n"
)
TENSION = (
    "         7   1  1.000000E+02  0.000000E+00  0.000000E+00"
    "  0.000000E+00  0.000000E+00  0.000000E+00\n"
)
HYDROSTATIC = (
    "         7   2  1.000000E+02  1.000000E+02  1.000000E+02"
    "  0.000000E+00  0.000000E+00  0.000000E+00\n"
)
DAT = HEADER + TENSION + HYDROSTATIC
STA = """ STEP INC ATT ITRS TOT TIME STEP TIME INC TIME
 1 1 1 2 0.100000E+01 0.100000E+01 0.100000E+01
 2 1 1 3 0.150000E+01 0.500000E+00 0.500000E+00
 2 2 1 3 0.200000E+01 0.100000E+01 0.500000E+00
"""


def parser_for(tmp_path, dat=DAT, sta=STA):
    (tmp_path / "patch.dat").write_text(dat)
    (tmp_path / "patch.sta").write_text(sta)
    return CalculiXResultParser("patch", tmp_path)


def read(parser):
    return parser.parse_dat_stresses(solver_version="2.22", expected_points={(7, 1), (7, 2)})


def test_hand_tensors_and_frame_independent_of_frd(tmp_path):
    # Deliberately different nodal display stress at the same numeric ID.
    (tmp_path / "patch.frd").write_text(
        " -4  STRESS\n -1         7 2.00000E+01 0.00000E+00 0.00000E+00"
        " 0.00000E+00 0.00000E+00 0.00000E+00\n -3\n"
    )
    parser = parser_for(tmp_path, DAT + "\n total force (fx,fy,fz) for set END and time 1.5\n\n 1 2 3\n")
    assert parser.get_max_von_mises() == 20
    frame = read(parser)
    assert (frame.solver_version, frame.element_set) == ("2.22", "PATCH")
    assert (frame.step, frame.increment, frame.total_time) == (2, 1, 1.5)
    assert frame.stresses == {(7, 1): (100, 0, 0, 0, 0, 0), (7, 2): (100, 100, 100, 0, 0, 0)}
    # sqrt((100² + 0² + 100²)/2) = 100 MPa. Equal principal stresses give zero.
    assert equivalent(frame.stresses[7, 1])[0] == 100
    assert equivalent(frame.stresses[7, 2])[0] == 0
    assert parser.get_max_von_mises() == 20
    assert parser.parse_dat_file()["reactions"] == [{"set": "END", "fx": 1, "fy": 2, "fz": 3}]


def test_signed_shears_reordered_and_points_unique_per_element(tmp_path):
    shear = (
        "         8   1  0.000000D+00  0.000000D+00  0.000000D+00"
        " -3.000000D+00  4.000000D+00 -5.000000D+00\n"
    )
    frame = parser_for(tmp_path, HEADER + TENSION + shear).parse_dat_stresses(
        solver_version="2.22", expected_points={(7, 1), (8, 1)}
    )
    assert frame.stresses[8, 1] == (0, 0, 0, -3, -5, 4)


@pytest.mark.parametrize("dat, error", [
    ("", "Missing"),
    (DAT.replace("sxz,syz", "syz,sxz"), "header"),
    (HEADER, "coverage"),
    (HEADER + TENSION, "coverage"),
    (DAT.replace("7   2", "8   2"), "coverage"),
    (DAT + TENSION, "Duplicate"),
    (DAT + "\n" + TENSION, "Duplicate"),
    (DAT.rsplit(" ", 1)[0], "Truncated"),
    (DAT[:-2], "Truncated"),  # partial exponent still looks numeric to float()
    (DAT.replace("1.000000E+02", "NaN"), "unsupported"),
    (DAT.replace("7   1", "7   0"), "Invalid"),
    (DAT.rstrip() + " LOCAL\n", "unsupported"),
    (DAT + "\n" + DAT, "duplicate"),
    (HEADER + TENSION + "\n" + HEADER.replace("1500000", "2000000") + HYDROSTATIC,
     "mixed increments"),
])
def test_invalid_dat_never_returns_partial_tensors(tmp_path, dat, error):
    with pytest.raises(ValueError, match=error):
        read(parser_for(tmp_path, dat))


@pytest.mark.parametrize("sta", [
    STA.replace("0.150000", "0.160000"),
    STA.replace("2 1 1 3", "2 1 1U 3"),
    STA.replace("0.200000", "0.150000"),
])
def test_unmatched_failed_or_ambiguous_increment(tmp_path, sta):
    with pytest.raises(ValueError, match="unique converged"):
        read(parser_for(tmp_path, sta=sta))


def test_dat_has_one_more_significant_digit_than_sta(tmp_path):
    frame = read(parser_for(tmp_path, DAT.replace("1500000", "1500004")))
    assert (frame.step, frame.increment, frame.total_time) == (2, 1, 1.500004)


def test_221_global_stress_keeps_version_and_checks_coverage(tmp_path):
    # 2.21 writes the step and increment before the same global S columns.
    parser = parser_for(tmp_path, "  S T E P  2\n\n  INCREMENT  1\n\n" + DAT)
    frame = parser.parse_dat_stresses(solver_version="2.21", expected_points={(7, 1), (7, 2)})
    assert (frame.solver_version, frame.step, frame.increment) == ("2.21", 2, 1)
    assert frame.stresses[7, 1] == (100, 0, 0, 0, 0, 0)
    with pytest.raises(ValueError, match="coverage"):
        parser.parse_dat_stresses(solver_version="2.21", expected_points={(7, 1)})


def test_223_global_stress_keeps_version(tmp_path):
    # ccx_2.23.src.tar.bz2 (dhondt.de, SHA-256 9c88385c...) against 2.22
    # (3a94dcc7...): printout.f format 106, the printoutint.f S rows,
    # writesta.f, calinput.f format 100 and resultsprint.f format 100 are
    # unchanged, so the 2.22 layout and the optional step labels both apply.
    frame = parser_for(tmp_path).parse_dat_stresses(
        solver_version="2.23", expected_points={(7, 1), (7, 2)}
    )
    assert (frame.solver_version, frame.step, frame.increment) == ("2.23", 2, 1)
    assert frame.stresses[7, 2] == (100, 100, 100, 0, 0, 0)
    labelled = parser_for(tmp_path, "  S T E P  2\n\n  INCREMENT  1\n\n" + DAT)
    assert labelled.parse_dat_stresses(
        solver_version="2.23", expected_points={(7, 1), (7, 2)}
    ).stresses == frame.stresses


@pytest.mark.parametrize("version", ["2.24", "2.230", "2.23-beta", "2.22.1"])
def test_reject_unpinned_release(tmp_path, version):
    with pytest.raises(ValueError, match="2.23"):
        parser_for(tmp_path).parse_dat_stresses(solver_version=version, expected_points={(7, 1)})


def test_dat_time_at_decade_boundary_does_not_match_previous_increment(tmp_path):
    # 0.999999 and 1.00000 are distinct at STA precision.
    sta = STA.replace("0.100000E+01", "0.999999E+00")
    with pytest.raises(ValueError, match="unique converged"):
        read(parser_for(tmp_path, DAT.replace("1500000", "1000000"), sta))


def test_rounding_tie_cannot_choose_between_adjacent_increments(tmp_path):
    sta = STA.replace("0.200000E+01", "0.150001E+01")
    with pytest.raises(ValueError, match="unique converged"):
        read(parser_for(tmp_path, DAT.replace("1500000", "1500005"), sta))


def test_invalid_sta_identity(tmp_path):
    with pytest.raises(ValueError, match="Invalid STA"):
        read(parser_for(tmp_path, sta=STA.replace("2 1 1 3", "2 0 1 3")))


@pytest.mark.parametrize("labels", [
    " S T E P  1\n INCREMENT  1\n",  # time matches step 2, not step 1
    " S T E P  2\n INCREMENT  2\n",  # time matches increment 1
    " S T E P  2\n",  # incomplete explicit identity
    " INCREMENT  1\n",
    " S T E P  2\n INCREMENT  0\n",
    " S T E P  2\n INCREMENT  1\n S T E P  3\n",
])
def test_explicit_dat_identity_cannot_contradict_sta(tmp_path, labels):
    # The hand tensors stay unchanged: VM = 100 and 0 MPa. They cannot
    # establish evidence at a different or incomplete load frame.
    with pytest.raises(ValueError, match="DAT.*identity"):
        read(parser_for(tmp_path, labels + DAT))


def test_explicit_dat_identity_uses_current_step_and_increment(tmp_path):
    labels = (
        " S T E P  1\n INCREMENT  1\n"
        " S T E P  2\n INCREMENT  1\n"
    )
    frame = read(parser_for(tmp_path, labels + DAT))
    assert (frame.step, frame.increment) == (2, 1)
    assert equivalent(frame.stresses[7, 1])[0] == 100
    assert equivalent(frame.stresses[7, 2])[0] == 0
