"""Hand calculations for static, liquid-filled well columns."""

import math

import numpy as np
import pytest

from digitalmodel.well import hydrostatics
from digitalmodel.citations import CitationResolutionError
from digitalmodel.well.hydrostatics import (
    PA_PER_PSI,
    FluidLayer,
    UTube,
    stack_pressure_pa,
)


def displaced_stack():
    # Seawater, spacer, then mud. Vertical lengths sum to 200 m.
    return (FluidLayer(1025, 100), FluidLayer(1200, 20), FluidLayer(1500, 80))


def test_si_stack():
    # (102500 + 24000 + 120000) kg/m2 times 9.80665 m/s2
    assert stack_pressure_pa(displaced_stack()) == pytest.approx(2417339.225)


def test_zero_height():
    assert stack_pressure_pa([FluidLayer(1025, 0)]) == 0
    assert stack_pressure_pa([]) == 0


def test_field_units_and_stack():
    layer = FluidLayer.from_oilfield(10, 100)
    assert layer.density_kg_m3 == pytest.approx(1198.26427317)
    assert layer.vertical_length_m == pytest.approx(30.48)
    assert PA_PER_PSI == pytest.approx(6894.75729317, rel=1e-10)
    # At standard gravity, 1 ppg over 1 ft gives 12/231 psi.
    stack = [
        FluidLayer.from_oilfield(d, h) for d, h in [(8, 500), (10, 100), (12, 400)]
    ]
    assert stack_pressure_pa(stack) / PA_PER_PSI == pytest.approx(9800 * 12 / 231)


def test_field_u_tube_and_negative_test():
    # A 10 ppg x 770 ft column gives 400 psi, and 9 ppg gives 360 psi.
    tube = UTube(
        [FluidLayer.from_oilfield(10, 770)], [FluidLayer.from_oilfield(9, 770)]
    )
    result = tube.negative_pressure_test(formation_pressure_pa=500 * PA_PER_PSI)
    assert result.sound.drill_pipe_pa == 0
    assert result.sound.kill_line_pa / PA_PER_PSI == pytest.approx(40)
    assert result.leaking.drill_pipe_pa / PA_PER_PSI == pytest.approx(100)
    assert result.leaking.kill_line_pa / PA_PER_PSI == pytest.approx(140)
    assert result.pressure_buildup_pa / PA_PER_PSI == pytest.approx(100)


def test_displaced_stack_and_nonzero_bleed_pressure():
    # The common bottom 80 m of mud appears once in each full gauge path.
    # The upper 120 m of the return line contains seawater: head difference
    # = (1200 - 1025) * 20 * 9.80665 = 34323.275 Pa.
    tube = UTube(displaced_stack(), [FluidLayer(1025, 120), FluidLayer(1500, 80)])
    result = tube.negative_pressure_test(
        formation_pressure_pa=2617339.225, initial_drill_pipe_pa=50000
    )
    assert result.sound.drill_pipe_pa == 50000
    assert result.sound.kill_line_pa == pytest.approx(84323.275)
    assert result.pressure_buildup_pa == pytest.approx(150000)
    assert result.leaking.drill_pipe_pa == pytest.approx(200000)
    assert result.leaking.kill_line_pa == pytest.approx(234323.275)
    for state in (result.sound, result.leaking):
        assert tube.lines_agree(state.drill_pipe_pa, state.kill_line_pa, tolerance_pa=1)
    assert not tube.lines_agree(50000, 50000, tolerance_pa=1)


def test_equal_heads_give_equal_readings_in_both_states():
    tube = UTube(displaced_stack(), displaced_stack())
    result = tube.negative_pressure_test(formation_pressure_pa=2517339.225)
    assert result.sound.drill_pipe_pa == result.sound.kill_line_pa == 0
    assert result.leaking.drill_pipe_pa == result.leaking.kill_line_pa
    assert result.leaking.kill_line_pa == pytest.approx(100000)


def test_balance_sign_and_inclusive_absolute_tolerance():
    tube = UTube([FluidLayer(1000, 100)], [FluidLayer(1010, 100)])
    # The heavier return column needs 9806.65 Pa less surface pressure.
    assert tube.return_pressure_pa(12000) == pytest.approx(2193.35)
    equal_heads = UTube([FluidLayer(1000, 100)], [FluidLayer(1000, 100)])
    assert equal_heads.lines_agree(12000, 12000, tolerance_pa=2)
    assert equal_heads.lines_agree(12000, 12002, tolerance_pa=2)
    assert not equal_heads.lines_agree(12000, 12003, tolerance_pa=2)


@pytest.mark.parametrize(
    "density,height", [(0, 1), (-1, 1), (1, -1), (math.nan, 1), (1, math.inf)]
)
def test_invalid_layer(density, height):
    with pytest.raises(ValueError):
        FluidLayer(density, height)


@pytest.mark.parametrize("formation_pa", [0, -1, math.nan, math.inf])
def test_requires_finite_positive_underbalance(formation_pa):
    tube = UTube([], [])
    with pytest.raises(ValueError):
        tube.negative_pressure_test(formation_pressure_pa=formation_pa)


@pytest.mark.parametrize(
    "dp,kill,tol", [(math.inf, 0, 1), (0, math.nan, 1), (0, 0, -1), (0, 0, math.inf)]
)
def test_invalid_gauge_comparison(dp, kill, tol):
    with pytest.raises(ValueError):
        UTube([], []).lines_agree(dp, kill, tolerance_pa=tol)


def test_same_layer_iterator_for_both_lines():
    layers = iter(displaced_stack())
    assert UTube(layers, layers).return_pressure_pa(0) == 0


@pytest.mark.parametrize("initial_psi", [0, -14.7])
def test_infeasible_absolute_endpoint_is_rejected(initial_psi):
    # The heavier return column needs a -40 psi sound gauge at zero bleed.
    tube = UTube(
        [FluidLayer.from_oilfield(9, 770)], [FluidLayer.from_oilfield(10, 770)]
    )
    with pytest.raises(ValueError, match="absolute pressure"):
        tube.negative_pressure_test(
            formation_pressure_pa=500 * PA_PER_PSI,
            initial_drill_pipe_pa=initial_psi * PA_PER_PSI,
            reference_absolute_pa=14.7 * PA_PER_PSI,
        )


def test_feasible_subatmospheric_endpoints_and_reference():
    tube = UTube(
        [FluidLayer.from_oilfield(9.75, 770)],
        [FluidLayer.from_oilfield(10, 770)],
    )
    result = tube.negative_pressure_test(
        formation_pressure_pa=395 * PA_PER_PSI,
        reference_absolute_pa=14.7 * PA_PER_PSI,
    )
    assert result.sound.kill_line_pa / PA_PER_PSI == pytest.approx(-10)
    assert result.leaking.kill_line_pa / PA_PER_PSI == pytest.approx(-5)
    assert result.pressure_buildup_pa / PA_PER_PSI == pytest.approx(5)
    # The same gauge endpoints are infeasible with only 8 psi absolute reference.
    with pytest.raises(ValueError, match="absolute pressure"):
        tube.negative_pressure_test(
            formation_pressure_pa=395 * PA_PER_PSI,
            reference_absolute_pa=8 * PA_PER_PSI,
        )


def test_default_reference_rejects_impossible_endpoint():
    tube = UTube(
        [FluidLayer.from_oilfield(9, 770)], [FluidLayer.from_oilfield(10, 770)]
    )
    with pytest.raises(ValueError, match="absolute pressure"):
        tube.negative_pressure_test(formation_pressure_pa=500 * PA_PER_PSI)


@pytest.mark.parametrize("reference", [0, -1, math.nan, math.inf])
def test_invalid_absolute_reference(reference):
    with pytest.raises(ValueError, match="reference_absolute_pa"):
        UTube([], []).negative_pressure_test(
            formation_pressure_pa=1, reference_absolute_pa=reference
        )


def test_zero_absolute_endpoint_is_rejected():
    with pytest.raises(ValueError, match="absolute pressure"):
        UTube([], []).negative_pressure_test(
            formation_pressure_pa=10,
            initial_drill_pipe_pa=-100,
            reference_absolute_pa=100,
        )


def test_nonempty_return_line_vacuum_boundary():
    tube = UTube([FluidLayer(1000, 100)], [FluidLayer(1100, 100)])
    # 101325 - 3258.5 + (1000 - 1100) * 100 * 9.80665 = 0 Pa absolute.
    with pytest.raises(ValueError, match="sound endpoint requires positive absolute"):
        tube.negative_pressure_test(
            formation_pressure_pa=1100000, initial_drill_pipe_pa=-3258.5
        )
    result = tube.negative_pressure_test(
        formation_pressure_pa=1100000, initial_drill_pipe_pa=-3257.5
    )
    assert 101325 + result.sound.kill_line_pa == pytest.approx(1)


def test_unsigned_bleed_pressure_rejects_overbalance():
    tube = UTube([FluidLayer(1000, 100)], [FluidLayer(1000, 100)])
    with pytest.raises(ValueError, match="positive initial underbalance"):
        tube.negative_pressure_test(
            formation_pressure_pa=1_000_000, initial_drill_pipe_pa=np.uint32(50_000)
        )


def test_nonzero_bleed_underbalance_boundary():
    tube = UTube([FluidLayer(1000, 100)], [FluidLayer(1000, 100)])
    # Initial datum gauge pressure = 50000 + 1000 * 100 * 9.80665 Pa.
    for formation in (1030664, 1030665):
        with pytest.raises(ValueError, match="underbalance"):
            tube.negative_pressure_test(
                formation_pressure_pa=formation, initial_drill_pipe_pa=50000
            )
    result = tube.negative_pressure_test(
        formation_pressure_pa=1030666, initial_drill_pipe_pa=50000
    )
    assert result.pressure_buildup_pa == pytest.approx(1)


@pytest.mark.parametrize("scale", [1e-6, 1, 1e6])
@pytest.mark.parametrize("excess_psi", [-1, 0, 1e-6])
def test_nonempty_column_underbalance_roundoff(scale, excess_psi):
    tube = UTube(
        [FluidLayer.from_oilfield(10, 770 * scale)],
        [FluidLayer.from_oilfield(10, 770 * scale)],
    )
    formation = (400 + excess_psi) * scale * PA_PER_PSI
    if excess_psi <= 0:
        with pytest.raises(ValueError, match="underbalance"):
            tube.negative_pressure_test(formation_pressure_pa=formation)
    else:
        result = tube.negative_pressure_test(formation_pressure_pa=formation)
        assert result.pressure_buildup_pa == pytest.approx(
            excess_psi * scale * 6894.75729317, rel=1e-6
        )


def test_unit_conversion_citation_sidecar():
    sidecar = hydrostatics.unit_conversion_sidecar()
    assert set(sidecar) == {
        "STANDARD_GRAVITY_M_S2", "KG_PER_LB", "FT_TO_M", "M_PER_INCH",
        "CUBIC_INCHES_PER_US_GALLON", "KG_M3_PER_PPG", "PA_PER_PSI",
    }
    for name, cited in sidecar.items():
        assert cited.value == getattr(hydrostatics, name)
        assert cited.units
        assert cited.citation.publisher == "NIST"
        assert cited.citation.source_sibling == "generic"
        if name == "CUBIC_INCHES_PER_US_GALLON":
            assert (cited.citation.code_id, cited.citation.revision) == ("NIST-HB-44", "2026")
        else:
            assert (cited.citation.code_id, cited.citation.revision) == ("NIST-SP-811", "2008")
    gallon = sidecar["CUBIC_INCHES_PER_US_GALLON"].citation
    assert sidecar["KG_M3_PER_PPG"].supporting_citations == (gallon,)
    result = UTube([], []).negative_pressure_test(formation_pressure_pa=1)
    assert result.citations == (sidecar["PA_PER_PSI"].citation,)


@pytest.mark.parametrize("operation", ["field", "stack", "prediction"])
@pytest.mark.parametrize("defect", ["missing", "mismatch"])
def test_unit_citation_fails_closed(tmp_path, monkeypatch, operation, defect):
    tube = UTube([], [])
    citation_path = tmp_path / "wikis/engineering-standards/wiki/standards/nist-sp-811.md"
    if defect == "mismatch":
        citation_path.parent.mkdir(parents=True)
        citation_path.write_text(
            '---\ncode_id: NIST-SP-811\npublisher: NIST\nrevision: "invalid"\n---\n',
            encoding="utf-8",
        )
    monkeypatch.setattr(hydrostatics, "PACKAGED_CITATION_ROOT", tmp_path)
    with pytest.raises(CitationResolutionError, match="NIST-SP-811"):
        if operation == "field":
            FluidLayer.from_oilfield(10, 770)
        elif operation == "stack":
            stack_pressure_pa([FluidLayer(1000, 100)])
        else:
            tube.negative_pressure_test(formation_pressure_pa=1)


@pytest.mark.parametrize("defect", ["missing", "mismatch"])
def test_field_conversion_requires_handbook_44(tmp_path, monkeypatch, defect):
    pages = tmp_path / "wikis/engineering-standards/wiki/standards"
    pages.mkdir(parents=True)
    (pages / "nist-sp-811.md").write_text(
        '---\ncode_id: NIST-SP-811\npublisher: NIST\nrevision: "2008"\n---\n',
        encoding="utf-8",
    )
    if defect == "mismatch":
        (pages / "nist-hb-44.md").write_text(
            '---\ncode_id: NIST-HB-44\npublisher: NIST\nrevision: "invalid"\n---\n',
            encoding="utf-8",
        )
    monkeypatch.setattr(hydrostatics, "PACKAGED_CITATION_ROOT", tmp_path)
    with pytest.raises(CitationResolutionError, match="NIST-HB-44"):
        FluidLayer.from_oilfield(10, 770)


def test_equal_heads_still_require_two_gauge_readings():
    column = [FluidLayer(1000, 100)]
    assert stack_pressure_pa(column) == pytest.approx(980665)
    tube = UTube(column, column)
    for readings in [(False, 0), (0, False)]:
        with pytest.raises((TypeError, ValueError)):
            tube.lines_agree(*readings, tolerance_pa=100)
