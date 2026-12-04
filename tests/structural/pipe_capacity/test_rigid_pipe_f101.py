"""Regressions for the legacy DNV-OS-F101 ``RigidPipe`` checks (#4277 items 21, 22, 23, 57).

Comparators are independent of the code under test: the closed-form plastic moment
of a fully yielded annulus (item 21), sign and pairing invariants of a load
combination (item 22), the check's own pass flag and demand/resistance pair
(item 23), and the scaling of the strain term with the configured coefficients
(item 57). Values come from the module's own ``DNV-OS-F101.ini``.
"""

import math

import pytest

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101 import RigidPipe as rp

OD = 12.0  # in
WALL = 0.5  # in


def make_pipe(**load_pressure):
    pipe = rp.DNVOSF101Pipe(OD, WALL)
    for key, value in load_pressure.items():
        setattr(pipe.Parameters.loadPressure, key, value)
    pipe.updateThicknessFabricationTolerance(0.0)
    pipe.updateCorrosionAllowance(0.0)
    pipe.updateOvality()
    pipe.temperatureDeratingValues()
    pipe.updateStrengthValues()
    pipe.DNVThickness()
    return pipe


def set_loads(pipe, moment=None, tension=None, strain=None):
    values = pipe.Parameters.load.values
    for name, components in (
        ("bendingMoment", moment),
        ("effectiveTension", tension),
        ("strain", strain),
    ):
        if components is not None:
            values[name] = {
                "functional": 0.0,
                "environmental": 0.0,
                "interference": 0.0,
                "accidental": 0.0,
                **components,
            }


def load_controlled(pipe):
    pipe.pressureContainmentResistance(WALL)
    pipe.localBucklingCombinedLoadingLoadControlled(WALL, "Seamless", "operation")
    return pipe.localBucklingCombinedLoadingLoadControlledCheckMargin


def test_default_configuration_loads_from_any_working_directory():
    pipe = rp.DNVOSF101Pipe(OD, WALL)

    assert pipe.Parameters.defaults.alphah == pytest.approx(0.92)
    assert pipe.Parameters.defaults.alphagw == pytest.approx(0.60)
    assert pipe.Parameters.other.safetyClass["high"] == pytest.approx(1.26)


# Item 21 -----------------------------------------------------------------------


@pytest.mark.parametrize("diameter, wall", [(OD, WALL), (300.0, 10.0)])
def test_plastic_moment_matches_fully_yielded_annulus(diameter, wall):
    pipe = rp.DNVOSF101Pipe(diameter, wall)
    pipe.updateOvality()
    pipe.temperatureDeratingValues()
    pipe.updateStrengthValues()
    pipe.Parameters.loadPressure.internal = pipe.Parameters.loadPressure.external
    pipe.pressureContainmentResistance(wall)
    pipe.localBucklingCombinedLoadingLoadControlled(wall, "Seamless", "operation")

    fy = pipe.Parameters.materialProperties.specifiedMinimumYieldStrength
    inner = diameter - 2 * wall
    annulus = fy * (diameter**3 - inner**3) / 6
    # The thin-wall form fy (D-t)^2 t differs from the annulus integral by exactly
    # t^2 / (3 (D-t)^2) of the thin-wall value; tolerance fixed before the run.
    thin_wall_gap = wall**2 / (3 * (diameter - wall) ** 2)
    assert pipe.plasticMomentCapacity == pytest.approx(annulus, rel=thin_wall_gap + 1e-12)
    assert pipe.plasticTensionCapacity == pytest.approx(
        fy * math.pi * (diameter - wall) * wall
    )


# Item 22 -----------------------------------------------------------------------


def test_reversing_bending_direction_does_not_change_the_load_controlled_result():
    tension = {"functional": 40.0}
    sagging = make_pipe()
    set_loads(sagging, moment={"functional": 100.0, "environmental": 600.0}, tension=tension)
    hogging = make_pipe()
    set_loads(hogging, moment={"functional": -100.0, "environmental": -600.0}, tension=tension)

    assert load_controlled(hogging) == pytest.approx(load_controlled(sagging))
    assert (
        hogging.localBucklingCombinedLoadingLoadControlledCheckPass
        == sagging.localBucklingCombinedLoadingLoadControlledCheckPass
    )


def test_moment_and_tension_are_taken_from_the_same_load_combination():
    pipe = make_pipe()
    moment = {"functional": 200.0, "environmental": 100.0}
    tension = {"functional": -300.0, "environmental": 500.0}
    set_loads(pipe, moment=moment, tension=tension)
    load_controlled(pipe)

    factors = pipe.Parameters.loadEffectFactors.values["ULS"]
    gamma_c = pipe.Parameters.conditionLoadEffectFactors.values["Other"]

    def combination(loads, functional_factor):
        return (
            loads["functional"] * functional_factor * gamma_c
            + loads["environmental"] * factors["environmental"]
        )

    first = (combination(moment, factors["functional"]), combination(tension, factors["functional"]))
    second = (
        combination(moment, 1 / factors["functional"]),
        combination(tension, 1 / factors["functional"]),
    )
    # The two combinations must disagree on which governs moment and tension,
    # otherwise the test cannot detect a mixed pair.
    assert (first[0] > second[0]) != (first[1] > second[1])

    governing = (pipe.Msd, pipe.Ssd)
    assert governing == pytest.approx(first) or governing == pytest.approx(second)


# Item 23 -----------------------------------------------------------------------


def test_incidental_and_test_pressure_margins_are_kept_separately():
    pipe = make_pipe()
    pipe.pressureContainment("operation")

    p = pipe.Parameters.loadPressure
    system = pipe.Parameters.pressureTestSafetyFactors.system["high"]
    mill = pipe.Parameters.pressureTestSafetyFactors.mill["high"]
    resistance = (
        pipe.pressureContainmentResistance
        / system
        / pipe.Parameters.materialResistanceFactors["ULS"]
    )
    incidental_capacity = min(
        resistance,
        p.plt / system - p.external,
        p.ph * pipe.Parameters.materialStrengthFactors.Normally / mill,
    )
    test_capacity = min(resistance, p.ph)
    incidental_demand = p.pli - p.external
    test_demand = p.plt - p.external

    assert pipe.incidentPressureburstcheckMargin == pytest.approx(
        (incidental_capacity - incidental_demand) / incidental_capacity
    )
    assert pipe.testPressureburstCheckMargin == pytest.approx(
        (test_capacity - test_demand) / test_capacity
    )
    # Each margin agrees in sign with its own pass flag.
    assert (pipe.incidentPressureburstcheckMargin >= 0) is pipe.incidentPressureburstCheckPass
    assert (pipe.testPressureburstCheckMargin >= 0) is pipe.testPressureburstCheckPass
    # The supplied configuration fails incidental and passes test pressure.
    assert pipe.incidentPressureburstCheckPass is False
    assert pipe.testPressureburstCheckPass is True


# Item 57 -----------------------------------------------------------------------


def external_overpressure_strain_term(alphah=None, alphagw=None):
    """Strain term of the external-overpressure branch with no pressure term."""
    pipe = make_pipe(internal=0.0, external=0.5, minimumInternal=0.5)
    set_loads(pipe, strain={"functional": 0.001})
    if alphah is not None:
        pipe.Parameters.defaults.alphah = alphah
    if alphagw is not None:
        pipe.Parameters.defaults.alphagw = alphagw
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    margin = pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin
    assert isinstance(pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass, bool)
    assert math.isfinite(margin)
    return margin + 1  # margin = (LHS - 1) / 1 with the pressure term at zero


def test_external_overpressure_branch_evaluates_with_configured_coefficients():
    configured = external_overpressure_strain_term()
    assert configured > 0


def test_external_overpressure_strain_capacity_scales_with_each_coefficient():
    base = external_overpressure_strain_term(alphah=0.92, alphagw=0.60)

    # ec is proportional to alphagw and to alphah**-1.5; the term is (esd/ec)**0.8.
    assert external_overpressure_strain_term(alphah=0.92, alphagw=0.30) == pytest.approx(
        base * 2**0.8
    )
    assert external_overpressure_strain_term(alphah=0.46, alphagw=0.60) == pytest.approx(
        base * 0.5 ** (1.5 * 0.8)
    )


@pytest.mark.parametrize("name, value", [("alphah", None), ("alphagw", 0.0), ("alphagw", "x")])
def test_external_overpressure_branch_rejects_unusable_coefficients(name, value):
    pipe = make_pipe(internal=0.0, external=0.5)
    set_loads(pipe, strain={"functional": 0.001})
    if value is None:
        del pipe.Parameters.defaults[name]
    else:
        pipe.Parameters.defaults[name] = value

    with pytest.raises(ValueError, match=name):
        pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
