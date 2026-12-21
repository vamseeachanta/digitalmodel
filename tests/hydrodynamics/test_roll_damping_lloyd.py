"""Generic barge comparison with an independent in-house calculation (#4671).

A. R. J. M. Lloyd (1998), Seakeeping: Ship Behaviour in Rough Weather,
sections 12.3 and 12.5.1. The reference uses sectional drag and zero-speed
appendage drag. Its skin-friction output is blank, so the nonzero friction
check uses S. Chakrabarti (2001), Ocean Engineering 28, eqs. 8-10.

Reference values below were evaluated separately at full chart precision.
All damping values are in N m s/rad unless stated otherwise. See REPORT.md
for the amplitude convention and the scope of the comparison.
"""

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics import roll_damping_components as rd
from digitalmodel.hydrodynamics.diffraction.roll_damping import CriticalDampingBasis

REL = 0.01
RHO = 1025.0
LENGTH, BEAM, DRAFT, KG = 80.0, 12.0, 4.0, 3.5
VOLUME = 3268.85503  # m^3, trapezoidal integral of the immersed areas
# US DoD (1986), DOD-STD-1399-301A, table II, note 3. Assume GM = 1.44 m.
PERIOD = 0.80 * BEAM / math.sqrt(1.44)
OMEGA = math.tau / PERIOD
PHI = math.radians(6.0)

# Count, root and tip chords (m), span (m), mid-span arm (m), Cd.
APPENDAGES = {
    "bilge keels": (2, 24, 24, 0.35, 6.8, 1.9),
    "rudder": (1, 2, 1.2, 2.4, 3.0, 1.2),
    "skeg": (1, 5, 3, 1, 3.9, 1.5),
    "fins": (2, 1.6, 0.8, 1.5, 6.9, 1.1),
}


def _appendage_drag(name):
    """Lloyd (1998), eq. 12.31, via the module's quadratic linearisation."""
    count, root, tip, span, arm, cd = APPENDAGES[name]
    area = count * span * (root + tip) / 2
    quadratic = 0.5 * RHO * cd * area * arm**3
    return rd.equivalent_linear_damping(0, quadratic, 0, OMEGA, PHI)


def _friction():
    cb = VOLUME / (LENGTH * BEAM * DRAFT)
    area = rd.ship_wetted_area(LENGTH, DRAFT, BEAM, cb)
    radius = rd.friction_radius(cb, area, LENGTH, DRAFT - KG)
    return rd.friction_damping_turbulent(RHO, 1.2e-6, area, radius, PHI, OMEGA)


def _section_drag():
    """Lloyd (1998), fig. 12.3 and eqs. 12.9-11, per metre of hull."""
    path = Path(__file__).with_name("fixtures") / "lloyd_z1_z2.json"
    tables = json.loads(path.read_text(encoding="utf-8"))
    z1 = np.interp(BEAM / KG, tables["beam_over_kg"], tables["z1"])
    # Parabolic U ends with 15 deg flare. The effective radius hits the
    # reference limit of one fifth of the distance from keel to roll axis.
    ratio = 0.2 * KG / DRAFT
    curves = [
        np.interp(ratio, tables["radius_over_draft"], row) for row in tables["z2"]
    ]
    z2 = np.interp(15, tables["flare_deg"], curves)
    u = 14.1 - 46.7 * PHI + 61.7 * PHI**2

    def strip(girth, arm, radius_ratio, correction):
        cd = z1 * correction * math.exp(-u * radius_ratio)
        return rd.drag_route_eddy_damping(cd, RHO, girth, arm, PHI, OMEGA)

    def rectangle(half_beam, radius):
        girth = 2 * (half_beam + DRAFT) + (math.pi - 4) * radius
        arm = math.hypot(half_beam, KG) - radius
        return strip(girth, arm, radius / DRAFT, 1.0)

    # Arc length of z = draft * (y / half_beam)^2 on both sides.
    slope = 1 / math.tan(math.radians(15))
    half_beam = 2 * DRAFT / slope
    girth = half_beam * (math.hypot(1, slope) + math.asinh(slope) / slope)
    return (
        strip(girth, KG, ratio, z2),
        rectangle(4.0, 0.25),
        rectangle(BEAM / 2, 0.4),
    )


def test_sectional_eddy_drag():
    # The in-house calculation has one extra factor of roll amplitude.
    # Check each section so the long parallel body cannot mask an end error.
    values = [PHI * value for value in _section_drag()]
    assert values == pytest.approx([77.79534, 1222.21407, 2267.82169], rel=REL)


@pytest.mark.parametrize(
    "name, reference",
    [
        ("bilge keels", 359104.50171),
        ("rudder", 4451.51113),
        ("skeg", 12734.33587),
        ("fins", 46545.06989),
    ],
)
def test_appendage_drag(name, reference):
    assert _appendage_drag(name) == pytest.approx(reference, rel=REL)


def test_skin_friction_from_published_regression():
    """Chakrabarti (2001), eqs. 8-10, with kinematic viscosity 1.2e-6 m^2/s."""
    assert _friction() == pytest.approx(53492.58, rel=REL)


def test_viscous_split_and_critical_basis():
    end, shoulder, body = _section_drag()
    # 21 stations at 4 m spacing, mirrored about midships. Trapezoidal
    # weights combine into 12 m of ends, 8 m of shoulders and 60 m of body.
    drag = 12 * end + 8 * shoulder + 60 * body
    eddy = PHI * drag
    appendages = sum(_appendage_drag(name) for name in APPENDAGES)
    friction = _friction()
    assert drag == pytest.approx(1401651.08, rel=REL)
    assert eddy == pytest.approx(146780.56, rel=REL)
    assert appendages == pytest.approx(422835.42, rel=REL)

    # Match the reference estimate 2 omega I with its draft-based radius
    # of gyration and no added inertia. Its output is a fraction of critical.
    inertia = RHO * VOLUME * (0.34 * DRAFT) ** 2
    basis = CriticalDampingBasis(OMEGA**2 * inertia, inertia, 0.0)
    subtotal = eddy + appendages
    assert subtotal == pytest.approx(569615.98, rel=REL)
    assert basis.percent_for(subtotal) == pytest.approx(5.851469, rel=REL)

    # Also check all three terms on the module's native drag basis.
    native = drag + appendages + friction
    assert native == pytest.approx(1877979.07, rel=REL)
    assert basis.percent_for(native) == pytest.approx(19.291835, rel=REL)

    # Augment the reference subtotal with the independent friction estimate.
    total = subtotal + friction
    assert total == pytest.approx(623108.55, rel=REL)
    assert basis.percent_for(total) == pytest.approx(6.400980, rel=REL)
    assert basis.damping_for(6.400980) == pytest.approx(623108.55, rel=REL)
