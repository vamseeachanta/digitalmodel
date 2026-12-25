"""#6564 item 2: the combined member check is a simplified screen, not EN 1993-1-1.

check_combined_loading takes chi = min(N_cr / N_Rk, 1) and sums the three
ratios linearly. EN 1993-1-1 (2005) uses the buckling curves of 6.3.1.2 and
the interaction factors of 6.3.3, so the result must not carry the bare
EN 1993-1-1 label. The tension check is unchanged and keeps it.
"""

import math

import pytest

from digitalmodel import codes
from digitalmodel.structural.structural_analysis.capacity import (
    COMBINED_SCREEN_REFERENCE,
    MemberCapacityChecker,
)
from digitalmodel.structural.structural_analysis.models import STEEL_S355

# Synthetic S355 member: N_Rk = 6000 mm2 x 355 MPa = 2.13 MN.
AREA = 6000.0
N_RK = AREA * 355.0
LAMBDA_BAR = 1.8134  # relative slenderness used in #6564
N_CR = N_RK / LAMBDA_BAR**2


def _combined(n_cr=N_CR):
    return MemberCapacityChecker(STEEL_S355).check_combined_loading(
        N=2.0e5, M_y=0.0, M_z=0.0, area=AREA, W_pl_y=5.0e5, W_pl_z=5.0e5,
        N_cr_y=n_cr, N_cr_z=n_cr)


def test_combined_result_is_labelled_a_simplified_screen():
    r = _combined()
    assert r.code_reference == COMBINED_SCREEN_REFERENCE
    assert r.code_reference != codes.EUROCODE_3.label
    assert r.code_reference.startswith("Simplified screen")
    assert "6.3.1.2" in r.code_reference and "6.3.3" in r.code_reference


def test_screen_chi_is_euler_ratio_not_curve_b():
    # Hand values at lambda_bar = 1.8134: Euler 1/lambda^2 = 0.304097;
    # EN 1993-1-1 curve b (alpha 0.34) gives 0.248837. The screen uses the first.
    chi = _combined().details["chi"]
    assert chi == pytest.approx(1.0 / LAMBDA_BAR**2, rel=1e-12)
    assert chi == pytest.approx(0.304097449, rel=1e-8)
    phi = 0.5 * (1 + 0.34 * (LAMBDA_BAR - 0.2) + LAMBDA_BAR**2)
    chi_b = 1.0 / (phi + math.sqrt(phi**2 - LAMBDA_BAR**2))
    assert chi_b == pytest.approx(0.248836990, rel=1e-8)
    assert chi > chi_b  # the screen is not conservative against curve b here


def test_tension_check_keeps_the_ec3_label():
    r = MemberCapacityChecker(STEEL_S355).check_tension_member(
        axial_force=1.0e5, area_gross=5000.0, area_net=4500.0)
    assert r.code_reference == codes.EUROCODE_3.label


# PR #6688 review round 2: the screen must refuse inputs it cannot check
# instead of dropping a term and passing. H5 member from the review probe.
H5 = dict(N=5.0e5, M_y=-1.0e8, M_z=0.0, area=AREA, W_pl_y=5.0e5,
          W_pl_z=2.0e5, N_cr_y=5.0e6, N_cr_z=4.0e6, gamma_m1=1.0)


def _h5(**change):
    return MemberCapacityChecker(STEEL_S355).check_combined_loading(**{**H5, **change})


def test_h5_member_value_unchanged():
    # 5e5/2.13e6 + 1e8/(5e5*355) = 0.234742 + 0.563380 = 0.798122
    r = _h5()
    assert r.utilization == pytest.approx(0.7981220657, rel=1e-9)
    assert r.passes is True


@pytest.mark.parametrize("name, value", [
    ("N", math.nan), ("M_y", math.nan), ("M_z", math.nan),
    ("N", math.inf), ("M_y", -math.inf), ("M_z", math.inf),
    ("area", math.nan), ("area", 0.0), ("area", -6000.0), ("area", math.inf),
    ("W_pl_y", math.nan), ("W_pl_y", 0.0), ("W_pl_y", -5.0e5),
    ("W_pl_z", math.nan), ("W_pl_z", 0.0), ("W_pl_z", math.inf),
    ("N_cr_y", math.nan), ("N_cr_y", 0.0), ("N_cr_y", -1.0e6),
    ("N_cr_z", math.nan), ("N_cr_z", 0.0), ("N_cr_z", -1.0e6),
    ("gamma_m1", math.nan), ("gamma_m1", 0.0), ("gamma_m1", -1.0),
    ("gamma_m1", math.inf),
])
def test_screen_refuses_non_finite_or_non_positive_input(name, value):
    with pytest.raises(ValueError, match=name):
        _h5(**{name: value})


@pytest.mark.parametrize("name", ["N", "area", "gamma_m1"])
def test_screen_refuses_bool(name):
    with pytest.raises(TypeError, match=name):
        _h5(**{name: True})


@pytest.mark.parametrize("name", list(H5))
def test_screen_refuses_missing_value(name):
    with pytest.raises(TypeError):
        _h5(**{name: None})


def test_screen_accepts_numpy_scalars():
    np = pytest.importorskip("numpy")
    r = _h5(N=np.int32(500_000), M_y=np.float32(-1.0e8), M_z=np.int64(0),
            area=np.int32(6000), W_pl_y=np.float64(5.0e5))
    assert r.utilization == pytest.approx(0.7981220657, rel=1e-9)


def test_screen_zero_axial_is_pure_bending():
    # N = 0 (and -0.0) leaves util_N = 0: 1e8/(5e5*355) = 0.563380.
    for n in (0.0, -0.0, 0):
        r = _h5(N=n)
        assert r.details["util_N"] == 0
        assert r.utilization == pytest.approx(0.5633802817, rel=1e-9)
        assert r.passes is True


# PR #6688 review s2: main (#6927, closes #6926) refuses tension. The screen
# must not return a value for N < 0, and the docs must say it is refused.
REPO = __import__("pathlib").Path(__file__).resolve().parents[3]


def _tension_values():
    np = pytest.importorskip("numpy")
    return [-1.0e9, -2.0e6, -5.0e5, -5e-324, np.int32(-2_000_000),
            np.float32(-1.0), __import__("decimal").Decimal("-1")]


@pytest.mark.parametrize("idx", range(7))
def test_tension_is_refused(idx):
    n = _tension_values()[idx]
    with pytest.raises(ValueError, match="check_tension_member"):
        _h5(N=n)


def test_compression_value_pinned():
    # 2e6/2.13e6 + 1e8/1.775e8 = 0.938967 + 0.563380 = 1.502347, fail.
    r = _h5(N=2.0e6)
    assert r.utilization == pytest.approx(1.502347418, rel=1e-9)
    assert r.passes is False


def test_tension_refusal_is_stated_in_docs():
    doc = " ".join(MemberCapacityChecker.check_combined_loading.__doc__.split())
    readme = (REPO / "src/digitalmodel/structural/structural_analysis/README.md").read_text(encoding="utf-8")
    impl = (REPO / "docs/domains/structural/STRUCTURAL_ANALYSIS_IMPLEMENTATION.md").read_text(encoding="utf-8")
    report = (REPO / "docs/reports/modules/structural_analysis_buckling/index.html").read_text(encoding="utf-8")
    assert "Tension (N < 0) is refused" in doc
    assert "N = 0 is pure bending" in doc
    assert "tension (N < 0) is refused" in readme
    assert "N < 0 (tension) raises ValueError" in impl
    assert "N &lt; 0 raises" in report or "N < 0 raises" in report
    for text in (doc, readme, impl, report):
        assert "drops the axial term" not in text
        assert "utilization 0 and PASS" not in text
