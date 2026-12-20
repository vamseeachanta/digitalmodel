"""Independent calculations for the mooring study, including criteria boundaries."""

from math import inf, nan, pi

import pytest

from digitalmodel.subsea.mooring_analysis import (
    AnchorProperties,
    ConditionType,
    LineType,
    MooringDesigner,
    MooringLine,
    MooringLineProperties,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.screening import (
    api_2sk_strength,
    api_studless_damage,
    dnv_e301_strength,
    dnv_studless_damage,
    harmonic_surge,
)

# Vryhof Manual (2018), p. 142, Figs C-1 to C-3. Choose F=100 tf,
# w=0.110 tf/m, z=100 m on the chart. Evaluate the equations directly:
# a=F/w-z, s=sqrt(2*z*F/w-z²), x=a*ln((F/w+s)/a), X=600-s+x.
REACH = 583.724697233383
ORIGIN = (0.0, 0.0, 0.0)


def spread(*anchors):
    chain = MooringLineProperties(LineType.CHAIN, 600, 76, 5000, 110, 500_000)
    lines = [
        MooringLine(
            str(i), [chain], AnchorProperties("pile", 4000, (x, y, -100)), ORIGIN
        )
        for i, (x, y) in enumerate(anchors)
    ]
    vessel = VesselParticulars("barge", 120, 30, 8, 20_000, 800)
    return MooringDesigner(MooringSystem(MooringType.SPREAD, 100, lines, vessel))


def test_vryhof_chain_geometry_and_force_at_prescribed_reach():
    model = spread((REACH, 0))
    result = model.analyzer.solve_catenary(model.system.lines[0].segments[0], 89 * 9.81)
    assert result.arc_length == pytest.approx(414.509567825)
    assert result.horizontal_distance == pytest.approx(398.234265058)
    assert result.grounded_length == pytest.approx(185.490432175)
    state = model.surge_restoring(ORIGIN)
    assert state.fairlead_tensions_kn == pytest.approx({"0": 981.0})
    assert state.force_kn == pytest.approx(873.09)
    assert state.stiffness_kn_m == pytest.approx(111.227426909)


def test_spread_surge_includes_transverse_geometric_stiffness():
    model = spread((REACH, 0), (-REACH, 0), (0, REACH), (0, -REACH))
    state = model.surge_restoring(ORIGIN)
    assert state.force_kn == pytest.approx(0.0, abs=1e-10)
    assert state.stiffness_kn_m == pytest.approx(2 * (111.227426909 + 873.09 / REACH))
    # Central difference also checks the restoring sign away from equilibrium.
    left = model.surge_restoring((-0.001, 0, 0))
    right = model.surge_restoring((0.001, 0, 0))
    assert (left.force_kn - right.force_kn) / 0.002 == pytest.approx(
        state.stiffness_kn_m
    )


def test_oblique_line_projects_force_and_tangent():
    state = spread((0.6 * REACH, -0.8 * REACH)).surge_restoring(ORIGIN)
    assert state.force_kn == pytest.approx(0.6 * 873.09)
    assert state.stiffness_kn_m == pytest.approx(
        0.36 * 111.227426909 + 0.64 * 873.09 / REACH
    )


def test_surge_refuses_incomplete_or_ambiguous_spread():
    with pytest.raises(ValueError, match="line"):
        spread().surge_restoring(ORIGIN)
    model = spread((REACH, 0), (-REACH, 0))
    model.system.lines[1].line_id = "0"
    with pytest.raises(ValueError, match="line"):
        model.surge_restoring(ORIGIN)
    with pytest.raises(ValueError, match="reach"):
        spread((REACH, 0)).surge_restoring((-15, 0, 0))


@pytest.mark.parametrize("omega, amplitude, lag", [(0, 2, 0), (1, 10, pi / 2)])
def test_forced_surge_static_and_resonant_limits(omega, amplitude, lag):
    # K=M=100 in kN/m and tonnes, omega_n=1 rad/s. At omega_n only
    # damping resists excitation and F/(2*zeta*K) = 200/20 = 10 m.
    response = harmonic_surge(
        stiffness_kn_m=100,
        effective_mass_t=100,
        damping_ratio=0.1,
        force_amplitude_kn=200,
        omega_rad_s=omega,
    )
    assert response.natural_period_s == pytest.approx(2 * pi)
    assert response.amplitude_m == pytest.approx(amplitude)
    assert response.lag_rad == pytest.approx(lag)


@pytest.mark.parametrize(
    "condition,method,limit",
    [
        (ConditionType.INTACT, "quasi-static", 500),
        (ConditionType.INTACT, "dynamic", 600),
        (ConditionType.DAMAGED, "quasi-static", 700),
        (ConditionType.DAMAGED, "dynamic", 800),
    ],
)
def test_api_2sk_2005_table_5_uses_percentages(condition, method, limit):
    result = api_2sk_strength(
        max_tension_kn=limit, mbs_kn=1000, condition=condition, analysis=method
    )
    assert result.required_capacity_kn == pytest.approx(1000)
    assert result.utilization == pytest.approx(1)
    assert result.passes
    assert not api_2sk_strength(
        max_tension_kn=limit + 0.01,
        mbs_kn=1000,
        condition=condition,
        analysis=method,
    ).passes


@pytest.mark.parametrize(
    "limit_state,cc,demand",
    [
        ("ULS", 1, 240 + 145),
        ("ULS", 2, 240 + 190),
        ("ALS", 1, 200 + 110),
        ("ALS", 2, 200 + 145),
    ],
)
def test_dnv_2021_permanent_time_domain_tables_1_and_2(limit_state, cc, demand):
    result = dnv_e301_strength(
        pretension_kn=200,
        environmental_tension_kn=100,
        capacity_kn=demand,
        consequence_class=cc,
        limit_state=limit_state,
    )
    assert result.required_capacity_kn == pytest.approx(demand)
    assert result.utilization == pytest.approx(1)
    assert not result.passes  # E301 requires u < 1.


def test_dnv_equal_totals_different_load_splits():
    result = dnv_e301_strength(
        pretension_kn=100,
        environmental_tension_kn=200,
        capacity_kn=500,
        consequence_class=1,
        limit_state="ULS",
    )
    assert result.utilization == pytest.approx(410 / 500)
    assert result.passes


def test_strength_boundaries_do_not_flip_from_binary_roundoff():
    # 60% of 4000.5 is exactly 2400.3. 1.2*101 + 1.45*1424 = 2186.
    api = api_2sk_strength(
        max_tension_kn=2400.3,
        mbs_kn=4000.5,
        condition=ConditionType.INTACT,
        analysis="dynamic",
    )
    dnv = dnv_e301_strength(
        pretension_kn=101,
        environmental_tension_kn=1424,
        capacity_kn=2186,
        consequence_class=1,
        limit_state="ULS",
    )
    assert api.utilization == dnv.utilization == 1
    assert api.passes
    assert not dnv.passes


def test_api_2sk_table_3_full_range_and_reference_strength():
    # At R=0.1 the studless T-N curve gives N=316000. Doubling the
    # range increases damage eightfold. Half cycles retain their weight.
    assert api_studless_damage(
        [(400, 3160), (800, 39.5)], orq_mbs_kn=4000
    ) == pytest.approx(0.011)


def test_dnv_table_4_stress_on_two_chain_legs():
    # d=80 mm gives A=3200*pi mm². 320*pi kN gives 100 MPa, N=60000.
    assert dnv_studless_damage(
        [(320 * pi, 600)], fatigue_diameter_mm=80
    ) == pytest.approx(0.01)


@pytest.mark.parametrize("bins", [[], [(nan, 1)], [(-1, 20)], [(100, -1)], [(10, inf)]])
def test_unusable_fatigue_bins_are_rejected(bins):
    with pytest.raises(ValueError):
        api_studless_damage(bins, orq_mbs_kn=4000)
    with pytest.raises(ValueError):
        dnv_studless_damage(bins, fatigue_diameter_mm=80)


def test_unsupported_analysis_and_invalid_loads_raise():
    with pytest.raises(ValueError):
        api_2sk_strength(
            max_tension_kn=10,
            mbs_kn=20,
            condition=ConditionType.TRANSIENT,
            analysis="dynamic",
        )
    with pytest.raises(ValueError):
        dnv_e301_strength(
            pretension_kn=10,
            environmental_tension_kn=20,
            capacity_kn=100,
            consequence_class=3,
            limit_state="ULS",
        )
    with pytest.raises(ValueError):
        dnv_e301_strength(
            pretension_kn=10,
            environmental_tension_kn=-1,
            capacity_kn=100,
            consequence_class=1,
            limit_state="ULS",
        )
    with pytest.raises(ValueError):
        harmonic_surge(
            stiffness_kn_m=100,
            effective_mass_t=100,
            damping_ratio=0,
            force_amplitude_kn=10,
            omega_rad_s=1,
        )


def test_worked_spread_and_plot(tmp_path, capsys):
    from examples.subsea.mooring_analysis.mooring_study import main

    output = tmp_path / "spread.png"
    main(output)
    report = capsys.readouterr().out
    # The four-line tangent gives Tn = 2*pi*sqrt(25000/225.4463).
    # Bisection on the Vryhof reach equation at X+5 gives H=1853.928 kN.
    assert "Natural period 66.165 s" in report
    assert "Surge amplitude at 80 s 1.189 m" in report
    assert "Maximum quasi-static tension 1961.838 kN" in report
    assert "Annual damage  API 0.012720, DNV 0.006737" in report
    assert output.read_bytes().startswith(b"\x89PNG\r\n\x1a\n")
