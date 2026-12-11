"""Incident pressure limits for a 42 in pipe, DNV-OS-F101 (2013), Eq. (5.6)."""

import pytest

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe import (
    DNVOSF101Pipe,
)


def make_pipe(temperature, parameters=None):
    pipe = DNVOSF101Pipe(42.0, 0.625, Parameters=parameters)
    pipe.updateThicknessFabricationTolerance(0.1)
    pipe.updateCorrosionAllowance(0.0)
    pipe.DNVThickness()
    pipe.temperatureDeratingValues(temperature)
    pipe.updateStrengthValues()
    return pipe


@pytest.mark.parametrize(
    "safety_class, temperature, wall, system, mill, governing, margin, passes",
    [
        (
            "high",
            25,
            1.2126941373414406,
            1.2523809523809524,
            1.5347721822541966,
            "wall",
            -0.030762796248313788,
            False,
        ),
        (
            "high",
            150,
            1.0773968956193711,
            1.2523809523809524,
            1.5347721822541966,
            "wall",
            -0.16020382561191923,
            False,
        ),
        (
            "medium",
            150,
            1.2383437077944972,
            1.2523809523809524,
            1.764705882352941,
            "wall",
            -0.0094128085216848,
            False,
        ),
        (
            "low",
            25,
            1.5164473533868112,
            1.2864077669902914,
            1.92,
            "system_test",
            0.0283018867924529,
            True,
        ),
    ],
    ids=["high-25C", "high-150C", "medium-150C", "low-25C"],
)
def test_incident_limits(
    safety_class, temperature, wall, system, mill, governing, margin, passes
):
    pipe = make_pipe(temperature)
    pipe.Parameters.loadPressure.plt = 1.84
    pipe.Parameters.loadPressure.ph = 2.0
    pipe.pressureContainment("installation", safety_class)

    assert pipe.incidentPressureburstcheckMargin == pytest.approx(
        margin, rel=1e-12, abs=0.0
    )
    assert pipe.incidentPressureburstCheckPass is passes
    limits = pipe.incidentPressureContainmentLimits
    assert limits == pytest.approx(
        {"wall": wall, "system_test": system, "mill_test": mill}, rel=1e-12, abs=0.0
    )
    assert min(limits, key=limits.get) == governing


def test_default_example_is_mill_test_limited():
    pipe = make_pipe(25)
    pipe.pressureContainment("installation")

    assert pipe.incidentPressureburstcheckMargin == pytest.approx(
        -0.4808238636363635, rel=1e-12, abs=0.0
    )
    assert pipe.incidentPressureburstCheckPass is False
    limits = pipe.incidentPressureContainmentLimits
    assert limits == pytest.approx(
        {
            "wall": 1.2126941373414406,
            "system_test": 0.9285714285714286,
            "mill_test": 0.8441247002398082,
        },
        rel=1e-12,
        abs=0.0,
    )
    assert min(limits, key=limits.get) == "mill_test"


@pytest.mark.parametrize(
    "temperature, plt, ph, margin",
    [
        (25, 1.84, 2.0, 0.11297660286154275),
        (150, 1.84, 2.0, 0.001586065666073174),
        (25, 1.5, 1.1, 0.09090909090909098),
    ],
)
def test_separate_test_pressure_check(temperature, plt, ph, margin):
    pipe = make_pipe(temperature)
    pipe.Parameters.loadPressure.plt = plt
    pipe.Parameters.loadPressure.ph = ph
    pipe.pressureContainment("installation")

    assert pipe.testPressureburstCheckMargin == pytest.approx(
        margin, rel=1e-12, abs=0.0
    )
    assert pipe.testPressureburstCheckPass is True


def test_repeated_pressure_containment_matches_fresh_pipe():
    # Second call on one pipe (installation then operation) previously raised
    # TypeError: the first call replaced the resistance method with a float.
    pipe = make_pipe(25)
    pipe.corrosionAllowance = 0.2
    pipe.DNVThickness()
    pipe.pressureContainment("installation")
    pipe.pressureContainment("operation")

    fresh = make_pipe(25)
    fresh.corrosionAllowance = 0.2
    fresh.DNVThickness()
    fresh.pressureContainment("operation")
    # t1 = 0.625 - 0.1 - 0.2 = 0.325 in; eq. 5.8, 5.9 with fy = 62.4 ksi:
    # pb = 2 x 0.325 / 41.675 x 62.4 x 2 / sqrt(3) = 1.123807 ksi.
    assert pipe.pressureContainmentResistance == pytest.approx(1.123807, rel=1e-6)
    assert pipe.incidentPressureContainmentLimits == pytest.approx(
        fresh.incidentPressureContainmentLimits, rel=1e-12, abs=0.0
    )
    assert pipe.incidentPressureburstcheckMargin == pytest.approx(
        fresh.incidentPressureburstcheckMargin, rel=1e-12, abs=0.0
    )


def test_rejects_unknown_safety_class():
    pipe = make_pipe(25)
    with pytest.raises((KeyError, ValueError), match="safety class.*extreme"):
        pipe.pressureContainment("installation", "extreme")


def test_supplied_parsed_parameters_select_class_and_limit_state():
    parameters = DNVOSF101Pipe(42.0, 0.625).Parameters
    parameters.materialResistanceFactors["ALS"] = 1.2
    parameters.pressureContainment.safetyClass["medium"] = 1.25
    pipe = make_pipe(25, parameters)
    pipe.pressureContainment("installation", "medium", "ALS")

    assert pipe.incidentPressureContainmentLimits == pytest.approx(
        {
            "wall": 1.2160896809259967,
            "system_test": 0.9285714285714286,
            "mill_test": 0.9705882352941176,
        },
        rel=1e-12,
        abs=0.0,
    )
    assert pipe.testPressureburstCheckMargin == pytest.approx(
        0.09090909090909098, rel=1e-12, abs=0.0
    )
    assert pipe.testPressureburstCheckPass is True
