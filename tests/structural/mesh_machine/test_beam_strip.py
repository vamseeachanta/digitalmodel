"""PR #5585, step 7. Hand solutions and independent Euler-Bernoulli checks."""

import pytest

from digitalmodel.fea.mesh_machine.beam_strip import solve_strip
from digitalmodel.fea.mesh_machine.schema import PlateCase


def strip(support, *, pressure=0.001, width=1, nu=0):
    return PlateCase(
        length={"value": 1000, "unit": "mm"},
        width={"value": width, "unit": "mm"},
        design_thickness={"value": 10.000, "unit": "mm"},
        youngs_modulus={"value": 200000, "unit": "MPa"},
        poissons_ratio=nu,
        pressure={"value": pressure, "unit": "MPa"},
        support=support,
    )


# qL^4/(384EI) = 0.15625 mm. Simple supports multiply this by 5.
# qL^2 = 1000 N mm/mm. Symmetry gives a rise of qL^2/8 from end to
# center. Clamping adds -qL^2/12 throughout to give zero end slopes.
@pytest.mark.parametrize(
    "support, w, mid, end",
    [
        ("simply_supported", 0.78125, 125, 0),
        ("clamped", 0.15625, 1000 / 24, -1000 / 12),
    ],
)
def test_strip_and_rigid_center_support(support, w, mid, end):
    case = strip(support)
    full = solve_strip(case)
    split = solve_strip(case, center_support=True)
    assert full.inertia_per_width_mm3 == pytest.approx(83.3333333333)
    assert full.rigidity_per_width_n_mm == pytest.approx(16_666_666.667)
    assert [b.start_mm for b in full.bays] == [0]
    assert [b.start_mm for b in split.bays] == [0, 500]
    for result, n in ((full, 1), (split, 2)):
        assert result.finite_stiffener_validity == "not established"
        for bay in result.bays:
            assert bay.span_mm == 1000 / n
            assert bay.midspan_w_mm == pytest.approx(w / n**4, rel=0.02)
            assert bay.midspan_moment_n_mm_per_mm == pytest.approx(mid / n**2, rel=0.05)
            assert bay.end_moments_n_mm_per_mm == pytest.approx(
                (end / n**2,) * 2, rel=0.05, abs=1e-12
            )
            assert bay.reactions_n == pytest.approx((-0.5 / n,) * 2)
            assert bay.midspan_w_mm * n**4 == pytest.approx(full.bays[0].midspan_w_mm)
            assert bay.midspan_moment_n_mm_per_mm * n**2 == pytest.approx(
                full.bays[0].midspan_moment_n_mm_per_mm
            )

    # Simple end slope qL^3/(24EI) = 0.0025 rad, divided by 8 per bay.
    # A shared rotation would force these opposite slopes to zero.
    left, right = split.bays
    slopes = left.end_rotations_rad[1], right.end_rotations_rad[0]
    if support == "simply_supported":
        assert slopes == pytest.approx((-0.0003125, 0.0003125))
    else:
        assert slopes == (0, 0)


def test_reversed_pressure_and_tributary_width():
    bay = solve_strip(strip("simply_supported", pressure=-0.001, width=4)).bays[0]
    assert bay.midspan_w_mm == pytest.approx(-0.78125)
    assert bay.midspan_moment_n_mm_per_mm == pytest.approx(-125)
    assert bay.reactions_n == pytest.approx((2, 2))


def test_strip_scope():
    with pytest.raises(ValueError, match="zero Poisson"):
        solve_strip(strip("clamped", nu=0.3))
    with pytest.raises(ValueError, match="boolean"):
        solve_strip(strip("clamped"), center_support="continuous")
