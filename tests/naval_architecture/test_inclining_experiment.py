"""Published inclining reductions, plus independent sign and error checks.

Series 60 data from OpenNAOE, Hydrostatics and Stability, ch. 10,
Table 10.1 and Examples 10.3-10.5.
https://opennaoe.org/books/hydrostatics-stability/ch10/
"""

from dataclasses import replace
from math import inf, nan, radians, tan

import pytest

from digitalmodel.naval_architecture.inclining_experiment import (
    DraftPair,
    DraftSurvey,
    Observation,
    Pendulum,
    Relocation,
    Shift,
    TrimmedHydrostatics,
    UTube,
    fit_inclining,
    plot_inclining,
    reduce_inclining,
)
from digitalmodel.naval_architecture.vessel_stability_screening import (
    HydroRow,
    HydrostaticTable,
    WeightItem,
)


def pendulums(lengths_m, readings_mm):
    return tuple(
        Pendulum(length, mm / 1000)
        for length, mm in zip(lengths_m, readings_mm, strict=True)
    )


def test_module_lookup():
    from digitalmodel.naval_architecture.knowledge import find_module

    assert find_module("inclining experiment") == "inclining_experiment"
    assert find_module("ASTM F1321") == "inclining_experiment"


def test_uscg_ordinary_least_squares():
    """USCG MSC, SS El Faro Stability and Structures (2017), pp. 112-113.

    Tables A-1 and A-2, ordinary fit. The printed movements and lengths
    are rounded to 0.01 inch. Preserve every instrument in the regression.
    https://www.dco.uscg.mil/Portals/9/DCO%20Documents/5p/CG-5PC/INV/docs/boards/ELFAROROIfinal.pdf
    """
    lt_t, ft_m = 1.0160469088, 0.3048
    lengths = [inches * 0.0254 for inches in (199.38, 203.13, 331.50)]
    trials = [
        ([(18.571, 88), (18.772, 88)], (1.52, 1.62, 2.56)),
        ([(18.839, 97), (18.839, 97), (18.603, 88)], (4.06, 4.11, 6.63)),
        ([(18.772, -88), (18.839, -97)], (2.53, 2.44, 4.01)),
        ([(18.571, -88), (18.839, -97), (18.603, -88)], (-0.04, 0, -0.04)),
        ([(18.683, -96), (18.504, -88), (18.348, -97)], (-2.40, -2.44, -3.99)),
        ([(18.884, -88), (18.929, -88)], (-3.97, -3.99, -6.62)),
        ([(18.683, 96), (18.884, 88), (18.348, 97)], (-1.55, -1.56, -2.54)),
    ]
    fit = fit_inclining(
        [
            Observation(
                tuple(Shift(w * lt_t, d * ft_m) for w, d in moves),
                pendulums(lengths, [v * 25.4 for v in readings]),
            )
            for moves, readings in trials
        ],
        max_heel_deg=3,
    )
    assert len(fit.residuals) == 21
    assert fit.slope_per_t_m * lt_t * ft_m == pytest.approx(2.3460e-6, rel=5e-5)
    assert fit.slope_stderr_per_t_m * lt_t * ft_m == pytest.approx(7.98e-9, rel=0.002)


DRAFTS = DraftSurvey(
    lbp_m=121.92,
    aft=DraftPair(3.109, 3.106),
    forward=DraftPair(2.394, 2.396),
    midship=DraftPair(2.753, 2.750),
    water_density_t_m3=1.020,
)
TRIMMED = TrimmedHydrostatics(
    volume_m3=2917.8 / 1.020,
    km_m=8.024,
    lcb_m=58.573,
    kb_m=1.488,
)


@pytest.fixture
def movements():
    """OpenNAOE Table 10.1. Signed increments for four 5 t weights."""
    rows = [
        (0, (0, 0, 0)),
        (12.02, (83, 91, 79)),
        (11.98, (166, 182, 158)),
        (-12.02, (82, 91, 80)),
        (-11.98, (0, -1, 1)),
        (-12.04, (-82, -91, -80)),
        (-11.96, (-165, -181, -159)),
        (12.04, (-82, -91, -79)),
        (11.96, (0, -1, 0)),
    ]
    return [
        Observation((Shift(5, d),) if d else (), pendulums((5, 5.5, 4.8), mm))
        for d, mm in rows
    ]


def test_series_60_trimmed_lightship(movements):
    """Examples 10.4 and 10.5 round GM and KG to mm and LCG to cm."""
    result = reduce_inclining(
        DRAFTS,
        TRIMMED,
        movements,
        max_heel_deg=3,
        deduct=(
            WeightItem("weights", 20, 10.15, 60),
            WeightItem("gear", 7.40, 8.60, 48),
            WeightItem("people", 1.05, 11, 55),
            WeightItem("oil", 19, 0.25, 35.03, fsm_t_m=116.1),
            WeightItem("ballast", 60.33, 4.49, 116.59),
        ),
        add=(
            WeightItem("outfit", 12.60, 12.40, 37),
            WeightItem("covers", 14.20, 10.60, 105.50),
            WeightItem("boat", 7.80, 15.20, 33),
            WeightItem("propeller", 5.40, 1.80, 30),
        ),
        relocate=(
            Relocation(
                WeightItem("anchors", 8.40, 10.25, 112), to_vcg_m=8.40, to_lcg_m=116.50
            ),
        ),
    )
    assert result.fit.passed
    assert result.fit.slope_per_t_m == pytest.approx(2.7533e-4, rel=3e-5)
    assert result.fit.intercept == pytest.approx(0.000008, abs=1e-6)
    assert result.gm_fluid_m == pytest.approx(1.2448, abs=0.0001)
    assert result.fsc_m == pytest.approx(0.040, abs=0.0005)
    assert result.as_inclined.vcg_m == pytest.approx(6.739, abs=0.001)
    assert result.as_inclined.lcg_m == pytest.approx(58.60, abs=0.005)
    assert result.lightship.displacement_t == pytest.approx(2850.02)
    assert result.lightship.vcg_m == pytest.approx(6.852, abs=0.001)
    assert result.lightship.lcg_m == pytest.approx(57.58, abs=0.005)


def test_series_60_even_keel_table(movements):
    """Example 10.3 uses rounded mean drafts of 3.108 and 2.395 m."""
    table = HydrostaticTable(
        (
            HydroRow(2.75, 2923.8, 8.007, 60.08, 60.11, 61.88),
            HydroRow(2.80, 2985.5, 7.932, 60.08, 60.09, 62.13),
        )
    )
    drafts = replace(DRAFTS, aft=DraftPair(3.108, 3.108))
    result = reduce_inclining(
        drafts, table, movements, max_heel_deg=3, table_density_t_m3=1.025
    )
    assert drafts.trim_m == pytest.approx(0.713)
    assert drafts.midship_deviation_m == pytest.approx(0)
    assert result.as_inclined.displacement_t == pytest.approx(2917.5, abs=0.1)
    assert result.as_inclined.lcg_m == pytest.approx(58.57, abs=0.005)
    assert result.km_m == pytest.approx(7.997, abs=0.0005)
    assert result.lightship == result.as_inclined


def tube_run(middle=0.02):
    return [
        Observation((Shift(2, d),), (UTube(10, level),))
        for d, level in [(-2, -0.18), (2, middle), (2, 0.22)]
    ]


def test_u_tube_intercept_and_plot(tmp_path):
    fit = fit_inclining(tube_run(), max_heel_deg=3)
    assert fit.slope_per_t_m == pytest.approx(0.005)
    assert fit.intercept == pytest.approx(0.002)
    assert fit.r_squared == pytest.approx(1)
    figure = plot_inclining(fit)
    axis = figure.axes[0]
    assert list(axis.lines[0].get_xdata()) == [-4, 4]
    assert list(axis.lines[0].get_ydata()) == pytest.approx([-0.018, 0.022])
    residuals = figure.axes[1].collections[0].get_offsets()
    assert list(residuals[:, 0]) == [1, 2, 3]
    assert list(residuals[:, 1]) == pytest.approx(fit.residuals)
    figure.savefig(tmp_path / "fit.png")
    assert (tmp_path / "fit.png").stat().st_size > 0


def test_bad_return_to_zero_is_retained_and_flagged():
    fit = fit_inclining(tube_run(0.12), max_heel_deg=3, min_r_squared=0.99)
    assert not fit.passed
    assert fit.residuals[1] == pytest.approx(0.01 * 2 / 3)


@pytest.mark.parametrize(
    "run",
    [
        tube_run()[:2],
        [Observation((), (Pendulum(5, 0),))] * 3,
        [Observation((Shift(1, 1),), (Pendulum(5, v),)) for v in (0.1, 0, -0.1)],
        tube_run(nan),
        [Observation((), (UTube(0, 1),)), *tube_run()],
        [Observation((Shift(-1, 1),), (Pendulum(1, 0),)), *tube_run()],
    ],
)
def test_invalid_fit(run):
    with pytest.raises(ValueError):
        fit_inclining(run, max_heel_deg=3)


def test_fit_screen_checks_direction_and_small_angle_range():
    for distances, levels in [
        ((0, 1, 1), (0, 0.01, 0.02)),
        ((-1, 1, 1), (-0.08, 0, 0.08)),
    ]:
        fit = fit_inclining(
            [
                Observation((Shift(1, d),), (Pendulum(1, level),))
                for d, level in zip(distances, levels)
            ],
            max_heel_deg=3,
        )
        assert fit.r_squared == pytest.approx(1)
        assert not fit.passed


def test_bow_trim_and_retained_free_surface():
    drafts = DraftSurvey(100, DraftPair(2, 2), DraftPair(3, 3), 1.0)
    hydro = TrimmedHydrostatics(volume_m3=100, km_m=6, lcb_m=50, kb_m=1)
    result = reduce_inclining(
        drafts,
        hydro,
        tube_run(),
        max_heel_deg=3,
        retained_fsm_t_m=10,
        add=(WeightItem("absent tank", 5, 2, 40, fsm_t_m=50),),
    )
    assert result.as_inclined.displacement_t == 100
    assert result.gm_fluid_m == pytest.approx(2)
    assert result.fsc_m == pytest.approx(0.1)
    assert result.as_inclined.vcg_m == pytest.approx(3.9)
    assert result.as_inclined.lcg_m == pytest.approx(49.971)


def test_even_keel_table_needs_no_trim_data_and_never_extrapolates():
    table = HydrostaticTable(
        (
            HydroRow(2, 100, 6, lcb_m=40),
            HydroRow(3, 150, 5, lcb_m=45),
        )
    )
    drafts = DraftSurvey(100, DraftPair(2, 3), DraftPair(3, 2), 1.025)
    assert (
        reduce_inclining(drafts, table, tube_run(), max_heel_deg=3).lightship.lcg_m
        == 42.5
    )
    with pytest.raises(ValueError, match="LCF"):
        reduce_inclining(DRAFTS, table, tube_run(), max_heel_deg=3)
    with pytest.raises(ValueError, match="outside"):
        reduce_inclining(
            replace(drafts, aft=DraftPair(4, 4)), table, tube_run(), max_heel_deg=3
        )


def test_invalid_survey():
    with pytest.raises(ValueError):
        reduce_inclining(
            replace(DRAFTS, water_density_t_m3=0), TRIMMED, tube_run(), max_heel_deg=3
        )
    with pytest.raises(ValueError):
        reduce_inclining(
            DRAFTS, TRIMMED, tube_run(), max_heel_deg=3, retained_fsm_t_m=-1
        )
    with pytest.raises(ValueError):
        reduce_inclining(
            DRAFTS,
            TRIMMED,
            tube_run(),
            max_heel_deg=3,
            deduct=(WeightItem("too much", 3000, 1, 2),),
        )


def test_fit_requires_explicit_heel_limit():
    with pytest.raises(TypeError, match="max_heel_deg"):
        fit_inclining(tube_run())


def test_reduction_requires_explicit_heel_limit():
    with pytest.raises(TypeError, match="max_heel_deg"):
        reduce_inclining(DRAFTS, TRIMMED, tube_run())


@pytest.mark.parametrize("limit", [0, -1, nan, inf, -inf, 90, 180])
def test_invalid_heel_limit(limit):
    with pytest.raises(ValueError, match="max_heel_deg"):
        fit_inclining(tube_run(), max_heel_deg=limit)


@pytest.mark.parametrize("limit, passed", [(1, False), (2, True), (3, True)])
def test_caller_heel_limit_and_inclusive_boundary(limit, passed):
    # Synthetic angles exercise the diagnostic, independent of any standard.
    tangent = tan(radians(2))
    run = [
        Observation((Shift(1, d),), (Pendulum(1, level),))
        for d, level in [(-1, -tangent), (1, 0), (1, tangent)]
    ]
    fit = fit_inclining(run, max_heel_deg=limit)
    assert fit.max_heel_deg == limit
    assert fit.r_squared == pytest.approx(1)
    assert fit.passed is passed


def test_heel_limit_includes_negative_initial_list():
    run = [
        Observation((Shift(1, d),), (Pendulum(1, level),))
        for d, level in [(-1, -0.06), (1, -0.02), (1, 0.02)]
    ]
    fit = fit_inclining(run, max_heel_deg=2)
    assert fit.r_squared == pytest.approx(1)
    assert not fit.passed


def test_reduction_preserves_caller_heel_limit():
    strict = reduce_inclining(DRAFTS, TRIMMED, tube_run(), max_heel_deg=1)
    relaxed = reduce_inclining(DRAFTS, TRIMMED, tube_run(), max_heel_deg=2)
    assert strict.fit.max_heel_deg == 1
    assert relaxed.fit.max_heel_deg == 2
    assert not strict.fit.passed
    assert relaxed.fit.passed
    assert strict.as_inclined == relaxed.as_inclined
    assert strict.lightship == relaxed.lightship


def test_negative_slope_explains_starboard_sign_convention():
    run = [
        Observation((Shift(1, d),), (Pendulum(1, level),))
        for d, level in [(-1, 0.02), (1, 0), (1, -0.02)]
    ]
    with pytest.raises(
        ValueError,
        match="check that positive shifts and readings are both to starboard",
    ):
        fit_inclining(run, max_heel_deg=3)
