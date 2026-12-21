"""Step 8, gross uniaxial tension and domain sensitivity."""

import pytest

from digitalmodel.fea.mesh_machine.components.plate_with_hole import (
    INFINITE_PLATE_KT,
    HoleStudy,
)
from digitalmodel.solvers.calculix import FEMChain


def test_kirsch_transverse_rim_and_domain_screen():
    # Kirsch at theta=90 degrees: 100*(1-2*(-1))=300 MPa.
    assert INFINITE_PLATE_KT == 300 / 100
    # Hand inputs to the screen, not solver stresses. Changes are
    # 100*0.1/3.1 and 100*0.1/3.0 before comparison to the infinite plate.
    study = HoleStudy((200, 400, 800), (3.2, 3.1, 3.0))
    assert study.changes_pct == pytest.approx((3.22580645, 3.33333333))
    assert study.reference_error_pct == 0
    assert study.status == "REFERENCE_MATCH"
    for sides, kt in [
        ((200,), (3.0,)),
        ((200, 400), (3.01, 3.0)),
        ((200, 400, 800), (4, 3.1, 3.0)),
    ]:
        study = HoleStudy(sides, kt)
        assert study.reference_error_pct is None
        assert study.status == "NOT_ESTABLISHED"
    # A difference of 0.15 on 3.0 is exactly the inclusive 5% boundary.
    assert HoleStudy((200, 400, 800), (3.1, 3.15, 3)).status == "REFERENCE_MATCH"
    assert HoleStudy((200, 400, 800), (3, 3.1, 3.15)).status == "REFERENCE_MATCH"
    stable = HoleStudy((200, 400, 800), (3.5, 3.4, 3.3))
    assert stable.reference_error_pct == pytest.approx(10)
    assert stable.status == "NOT_ESTABLISHED"


@pytest.mark.parametrize(
    "sides,kt",
    [
        ((200, 200), (3, 3)),
        ((20, 400), (3, 3)),
        ((200, 400), (3, float("nan"))),
        ((200, 400), (3,)),
    ],
)
def test_invalid_domains_and_missing_results(sides, kt):
    with pytest.raises(ValueError):
        HoleStudy(sides, kt)


def test_plate_requires_tension_and_a_ligament(tmp_path):
    chain = FEMChain(tmp_path)
    with pytest.raises(ValueError, match="side"):
        chain.run_plate_validation(side_mm=20)
    with pytest.raises(ValueError, match="tension"):
        chain.run_plate_validation(sigma_applied=0)
