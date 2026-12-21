"""ABS (July 2024), Marine Vessel Rules 3-2-A4, generic panels in mm and MPa.

Plate and column targets use the equations of an independent in-house calculation.
Torsion and web targets were evaluated separately in the rule's cm/m units.
"""

from dataclasses import replace
from math import inf, nextafter

import pytest

from digitalmodel.structural.structural_analysis.abs_panel_buckling import (
    _half_waves,
    flange_complies,
    longitudinal_buckling,
    plate_buckling,
)
from digitalmodel.structural.structural_analysis.models import (
    STEEL_AH36,
    STEEL_EH40,
    STEEL_GRADE_A,
    PlateGeometry,
)
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
    StiffenerGeometry,
)


@pytest.mark.parametrize(
    "steel, panel, compression, psi, support, plate, transverse, column, torsion, web",
    [
        # Plate = m, kt, sigma_E, sigma_c, tau_E, tau_c.
        # Transverse alternative = m, sigma_E, sigma_c.
        # Column = A (mm2), Ia (mm4), sigma_E, sigma_c, sigma_c/beta.
        # Torsion = half waves, sigma_E, sigma_c. Web = sigma_E, sigma_c.
        pytest.param(
            STEEL_AH36,
            StiffenedPanelGeometry(
                3600, 6, StiffenerGeometry(100, 7, 0, 0, 900, "flatbar")
            ),
            60,
            1,
            "flatbar",
            (4, 5.59, 32.96, 32.96, 46.0616, 46.0616),
            (1.18535156, 9.76729688, 9.76729688),
            (6100, 2340192.35, 60.9795112, 60.9795112, 55.4359193),
            (1, 389.259585, 274.061081),
            (3835.72, 346.786092),
            id="slender-uniform-flatbar",
        ),
        pytest.param(
            STEEL_GRADE_A,
            StiffenedPanelGeometry(3000, 10, StiffenerGeometry(180, 9, 80, 12, 720)),
            100,
            0.5,
            "tee",
            (5.25, 5.5704, 187.760417, 161.468793, 199.219167, 112.576708),
            (1.77634602, 63.5290416, 63.5290416),
            (9780, 42457482.7, 993.665239, 221.105733, 201.005212),
            (2, 620.261412, 212.741240),
            (1957, 227.945197),
            id="gradient-tee",
        ),
        pytest.param(
            STEEL_EH40,
            StiffenedPanelGeometry(
                2560, 15, StiffenerGeometry(210, 8, 70, 10, 640, "angle")
            ),
            120,
            0,
            "deep_girder",
            (7.63636364, 5.59, 777.712180, 341.106591, 569.303833, 202.902571),
            (2.80174006, 285.338346, 256.737154),
            (11980, 52355793.3, 1373.71049, 362.319495, 329.381359),
            (2, 1231.20120, 359.115527),
            (1136.03628, 356.528358),
            id="stocky-triangular-angle",
        ),
    ],
)
def test_rule_worksheet(
    steel, panel, compression, psi, support, plate, transverse, column, torsion, web
):
    result = longitudinal_buckling(
        panel, steel, compression_mpa=compression, stress_ratio=psi
    )
    p = result.plate
    assert (
        p.m,
        p.kt,
        p.compression.elastic,
        p.compression.critical,
        p.shear.elastic,
        p.shear.critical,
    ) == pytest.approx(plate, rel=1e-7)
    cross = plate_buckling(
        PlateGeometry(
            panel.plate_length, panel.stiffener.spacing, panel.plate_thickness
        ),
        steel,
        stress_ratio=psi,
        transverse_support=support,
    )
    assert (
        cross.m,
        cross.compression.elastic,
        cross.compression.critical,
    ) == pytest.approx(transverse, rel=1e-7)
    assert cross.shear == p.shear
    assert (
        result.area_mm2,
        result.inertia_mm4,
        result.column.elastic,
        result.column.critical,
        result.column.allowable,
    ) == pytest.approx(column, rel=1e-7)
    assert (
        result.half_waves,
        result.torsion.elastic,
        result.torsion.critical,
    ) == pytest.approx(torsion, rel=1e-7)
    assert (result.web.elastic, result.web.critical) == pytest.approx(web, rel=1e-7)
    assert result.torsion.allowable == pytest.approx(torsion[2] / 1.1)
    for mode in (p.compression, p.shear, result.web):
        assert mode.allowable == mode.critical


def test_square_bulb_and_half_yield_transition():
    plate = PlateGeometry(600, 600, 10)
    steel = replace(STEEL_AH36, yield_strength=412)
    result = plate_buckling(plate, steel)
    assert result.compression.elastic == pytest.approx(206)
    assert result.compression.critical == pytest.approx(206)
    assert result.kt == pytest.approx(9.34)
    assert plate_buckling(plate, steel, transverse_support="bulb").m == pytest.approx(
        4.4
    )


@pytest.mark.parametrize("ratio", [-0.001, 1.001, float("nan")])
def test_invalid_gradient(ratio):
    with pytest.raises(ValueError, match="stress_ratio"):
        plate_buckling(PlateGeometry(800, 600, 10), STEEL_AH36, stress_ratio=ratio)


def test_reject_invalid_inputs():
    # A zero thickness is refused when the plate is built (#5364).
    for dims in ((500, 600, 10), (600, 500, 0)):
        with pytest.raises(ValueError):
            plate_buckling(PlateGeometry(*dims), STEEL_AH36)
    with pytest.raises(ValueError, match="support"):
        plate_buckling(
            PlateGeometry(600, 500, 10), STEEL_AH36, transverse_support="other"
        )
    stiffener = StiffenerGeometry(180, 9, 80, 12, 720)
    panel = StiffenedPanelGeometry(3000, 10, stiffener)
    with pytest.raises(ValueError, match="compression"):
        longitudinal_buckling(panel, STEEL_AH36, compression_mpa=-1)
    with pytest.raises(ValueError, match="yield"):
        plate_buckling(
            PlateGeometry(800, 600, 10),
            replace(STEEL_AH36, yield_strength=float("inf")),
        )
    with pytest.raises(ValueError, match="flange"):
        longitudinal_buckling(
            replace(panel, stiffener=replace(stiffener, flange_width=0)),
            STEEL_AH36,
            compression_mpa=90,
        )


def test_flange_limit_uses_as_built_thickness():
    tee = StiffenerGeometry(220, 10, 240, 7, 800)
    assert flange_complies(tee, as_built_thickness=8)
    assert not flange_complies(tee, as_built_thickness=7.9)
    assert not flange_complies(replace(tee, section_type="angle"), as_built_thickness=8)


@pytest.mark.parametrize("k, lower", [(4, 1), (36, 2), (144, 3), (400, 4), (900, 5)])
def test_table_2_half_wave_change(k, lower):
    assert _half_waves(k) == lower
    assert _half_waves(nextafter(k, inf)) == lower + 1


def test_flanged_restraint_floor_and_bracing():
    panel = StiffenedPanelGeometry(3000, 10, StiffenerGeometry(180, 9, 80, 12, 720))

    def solve(p, stress):
        return longitudinal_buckling(p, STEEL_GRADE_A, compression_mpa=stress)

    unloaded = solve(panel, 0)
    elastic = unloaded.plate.compression.elastic
    at_floor = solve(panel, 0.9 * elastic)
    above = solve(panel, 1.5 * elastic)
    assert above.torsion.elastic == pytest.approx(at_floor.torsion.elastic)
    assert unloaded.torsion.elastic > above.torsion.elastic
    braced = solve(replace(panel, torsional_restraint_spacing=1000), 0)
    assert braced.torsion.elastic > unloaded.torsion.elastic
    assert braced.column == unloaded.column
