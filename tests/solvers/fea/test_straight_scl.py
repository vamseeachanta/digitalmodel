"""Hand checks for the straight, constant-width SCL in mesh plan #5585, step 4."""

from dataclasses import replace
from math import sqrt

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.interpret import (
    Recovery,
    ReviewedCategory,
    interpret_scl,
)
from digitalmodel.fea.mesh_machine.paths import StraightSCL
from digitalmodel.solvers.calculix.stress_linearization import equivalent

WALL = StraightSCL(
    inner_mm=(0, 0, -5),
    outer_mm=(0, 0, 5),
    axes=((1, 0, 0), (0, 1, 0), (0, 0, 1)),
    material="synthetic strip",
    side="midspan",
    load_case="end traction",
)
POINTS = [(0, 0, -5), (0, 0, 0), (0, 0, 5)]
TENSION = [(40, 0, 0, 0, 0, 0), (100, 0, 0, 0, 0, 0), (160, 0, 0, 0, 0, 0)]


def strip(path=WALL, points=POINTS, stress=TENSION, **kwargs):
    return interpret_scl(
        path,
        points,
        stress,
        recovery=Recovery.ANALYTICAL,
        source="synthetic through-wall field",
        **kwargs,
    )


def test_combined_tension_and_bending():
    # t = 10.000 mm. Integral of 100 + 12z on [-5, 5] is 100*10.
    # First moment is 12 * [z^3/3] from -5 to 5 = 1000 N mm/mm.
    evidence = strip()
    assert evidence.path == WALL
    assert evidence.coverage_fraction == 1
    assert evidence.recovery == Recovery.ANALYTICAL
    np.testing.assert_allclose(evidence.line.membrane, [100, 0, 0, 0, 0, 0])
    np.testing.assert_allclose(evidence.line.bending[:, 0], [-60, 0, 60])
    np.testing.assert_allclose(evidence.force_n_per_mm, [1000, 0, 0, 0, 0, 0])
    np.testing.assert_allclose(evidence.moment_n_mm_per_mm, [1000, 0, 0, 0, 0, 0])
    np.testing.assert_allclose(evidence.total_mpa, TENSION)
    np.testing.assert_allclose(evidence.line.membrane_bending, TENSION)
    np.testing.assert_allclose(evidence.line.peak, 0, atol=1e-12)
    np.testing.assert_allclose(evidence.total_faces.von_mises_mpa, [40, 160])
    np.testing.assert_allclose(evidence.linearized_faces.tresca_mpa, [40, 160])
    assert evidence.categories == ()
    assert evidence.classification_status == "CLASSIFICATION_REVIEW_REQUIRED"


def test_pure_bending_cancels_before_taking_invariants():
    evidence = strip(stress=[(s, 0, 0, 0, 0, 0) for s in (-60, 0, 60)])
    np.testing.assert_allclose(evidence.line.membrane, 0, atol=1e-12)
    assert equivalent(evidence.line.membrane)[0] == pytest.approx(0)
    # Two triangles under |12z| have area 2 * 5 * 60 / 2, mean 30 MPa.
    inner, middle, outer = equivalent(evidence.total_mpa)[0]
    assert (inner + 2 * middle + outer) / 4 == pytest.approx(30)
    assert evidence.classification_status == "CLASSIFICATION_REVIEW_REQUIRED"


def test_quarter_turn_preserves_invariants_and_signed_shears():
    # Local (x, y, z) = (Y, -X, Z). The shear entries become -XY, -ZX, YZ.
    turned = replace(WALL, axes=((0, 1, 0), (-1, 0, 0), (0, 0, 1)))
    evidence = strip(turned)
    np.testing.assert_allclose(evidence.line.membrane, [0, 100, 0, 0, 0, 0])
    np.testing.assert_allclose(evidence.line.bending[:, 1], [-60, 0, 60])
    np.testing.assert_allclose(evidence.linearized_faces.von_mises_mpa, [40, 160])
    # From the hand matrix in test_strain_rotation_oracles, before scaling.
    # Principal values 45, 9, -18 give spread 63 and Mises² =
    # (36² + 27² + 63²) / 2 = 2997 MPa².
    mixed = [(1, 13, 22, 20, -22, -2)] * 3
    rotated = strip(turned, stress=mixed)
    np.testing.assert_allclose(rotated.line.membrane, [13, 1, 22, -20, 2, -22])
    assert equivalent(rotated.line.membrane) == pytest.approx((sqrt(2997), 63))


def test_inclined_translated_wall_with_uneven_spacing():
    # The wall chord (6, 0, 8) is 10.000 mm long. Global X resolves into
    # local (4/5, 0, 3/5), giving normal factors 16/25, 9/25 and shear 12/25.
    path = replace(
        WALL,
        inner_mm=(2, 3, 4),
        outer_mm=(8, 3, 12),
        axes=((0.8, 0, -0.6), (0, 1, 0), (0.6, 0, 0.8)),
    )
    evidence = strip(
        path,
        [path.inner_mm, (3.5, 3, 6), path.outer_mm],
        [(s, 0, 0, 0, 0, 0) for s in (40, 70, 160)],
    )
    np.testing.assert_allclose(evidence.line.distance, [0, 2.5, 10])
    np.testing.assert_allclose(evidence.line.membrane, [64, 0, 36, 0, 0, 48])
    np.testing.assert_allclose(evidence.moment_n_mm_per_mm, [640, 0, 360, 0, 0, 480])
    np.testing.assert_allclose(evidence.linearized_faces.von_mises_mpa, [40, 160])


def test_residual_retained_separately_from_signed_face_sums():
    # Triangle (0, 12, 0) has mean 6, first moment zero by symmetry.
    evidence = strip(stress=[(s, 0, 0, 0, 0, 0) for s in (0, 12, 0)])
    np.testing.assert_allclose(evidence.line.peak[:, 0], [-6, 6, -6])
    np.testing.assert_allclose(evidence.total_faces.von_mises_mpa, [0, 0])
    np.testing.assert_allclose(evidence.linearized_faces.von_mises_mpa, [6, 6])


@pytest.mark.parametrize("keep", [slice(1, None), slice(None, -1)])
def test_missing_wall_endpoint_is_not_a_shorter_wall(keep):
    with pytest.raises(ValueError, match="endpoint"):
        strip(points=POINTS[keep], stress=TENSION[keep])


@pytest.mark.parametrize(
    "axes",
    [
        ((2, 0, 0), (0, 1, 0), (0, 0, 1)),  # scaled
        ((1, 0, 0), (1, 0, 0), (0, 0, 1)),  # parallel
        ((1, 0, 0), (0, -1, 0), (0, 0, 1)),  # reflection
        ((1, 0, 0), (0, -1, 0), (0, 0, -1)),  # inward normal
        ((1, 0, 0), (0, 1, 0), (0, 0, np.nan)),
        ((1, 0), (0, 1)),
    ],
)
def test_invalid_local_frame(axes):
    with pytest.raises(ValueError, match="axes"):
        replace(WALL, axes=axes)


def test_incomplete_or_off_line_sampling_fails():
    with pytest.raises(ValueError, match="thickness"):
        replace(WALL, outer_mm=WALL.inner_mm)
    with pytest.raises(ValueError, match="straight"):
        strip(points=[POINTS[0], (1, 0, 0), POINTS[-1]])
    with pytest.raises(ValueError, match="increasing"):
        strip(points=[POINTS[0], POINTS[0], POINTS[-1]])
    with pytest.raises(ValueError, match="six"):
        strip(stress=TENSION[:2])
    with pytest.raises(ValueError, match="finite"):
        strip(stress=np.full((3, 6), np.nan))


def test_review_and_recovery_are_explicit_evidence():
    review = ReviewedCategory(
        contribution="bending",
        category="Pb",
        load_origin="applied end couple",
        rationale="The section moment balances the applied couple.",
        review_ref="synthetic review",
    )
    evidence = interpret_scl(
        WALL,
        POINTS,
        TENSION,
        recovery=Recovery.ELEMENT_NODAL_UNAVERAGED,
        source="synthetic element A, frame B",
        categories=(review,),
    )
    assert evidence.categories == (review,)
    assert evidence.classification_status == "REVIEWED_CATEGORIES_SUPPLIED"
    assert evidence.recovery == Recovery.ELEMENT_NODAL_UNAVERAGED
    assert evidence.source == "synthetic element A, frame B"
    for name in ("load_origin", "rationale", "review_ref"):
        with pytest.raises(ValueError, match=name):
            replace(review, **{name: " "})
    with pytest.raises(ValueError, match="category"):
        replace(review, category="automatic")
    with pytest.raises(ValueError, match="review_ref"):
        replace(review, review_ref="not established")
    with pytest.raises(ValueError, match="reviewed"):
        strip(categories=("Q",))
    with pytest.raises(ValueError, match="recovery"):
        interpret_scl(WALL, POINTS, TENSION, recovery="", source="sample")
