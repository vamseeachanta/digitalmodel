"""Incident and system-test containment limits for a 42 in pipe, DNV-OS-F101 (2013)."""

import pytest

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe import (
    DNVOSF101Pipe,
)


def make_pipe(temperature, parameters=None, corrosion=0.0):
    pipe = DNVOSF101Pipe(42.0, 0.625, Parameters=parameters)
    pipe.updateThicknessFabricationTolerance(0.1)
    pipe.updateCorrosionAllowance(corrosion)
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
    "temperature, plt, ph, limit, margin, passes",
    [
        (25, 1.5, 1.1, 1.5796326597779284, 0.36694142539406327, True),
        (150, 1.5, 1.1, 1.4033970079172022, 0.2874432577819789, True),
        (150, 1.84, 2.0, 1.4033970079172022, 0.04517396542785166, True),
        (25, 1.84, 2.0, 1.5796326597779284, 0.15170151002804472, True),
        (25, 2.2, 1.1, 1.5796326597779284, -0.07619957683009257, False),
        (150, 2.0, 1.1, 1.4033970079172022, -0.06883511332703167, False),
    ],
)
def test_system_pressure_test(temperature, plt, ph, limit, margin, passes):
    pipe = make_pipe(temperature)
    pipe.Parameters.loadPressure.plt = plt
    pipe.Parameters.loadPressure.ph = ph
    pipe.pressureContainment("installation")

    assert pipe.systemPressureTestLimit == pytest.approx(limit, rel=1e-12)
    assert pipe.systemPressureTestCheckMargin == pytest.approx(margin, rel=1e-12)
    assert pipe.systemPressureTestCheckPass is passes


@pytest.mark.parametrize("safety_class", ["low", "medium", "high"])
def test_system_test_uses_low_class_and_preoperation_wall(safety_class):
    pipe = make_pipe(25, corrosion=0.2)
    pipe.pressureContainment("operation", safety_class)
    assert pipe.systemPressureTestCheckMargin == pytest.approx(0.36694142539406327, rel=1e-12)


def test_system_test_uses_derated_tensile_strength_when_it_governs():
    pipe = make_pipe(150)
    pipe.updateStrengthValues(specifiedMinimumTensileStrength=65)
    pipe.Parameters.pressureContainment.safetyClass["low"] = 1.1
    pipe.Parameters.materialResistanceFactors["ALS"] = 1.2
    pipe.pressureContainment("operation", "high", "ALS")
    assert pipe.systemPressureTestLimit == pytest.approx(1.1120858108192375, rel=1e-12)


def test_system_test_passes_at_limit_on_repeat_check():
    pipe = make_pipe(25)
    pipe.pressureContainment("operation")
    pipe.Parameters.loadPressure.external = 0.0
    pipe.Parameters.loadPressure.plt = pipe.systemPressureTestLimit
    pipe.pressureContainment("operation")
    assert pipe.systemPressureTestCheckMargin == 0.0
    assert pipe.systemPressureTestCheckPass is True


def test_old_pressure_test_names_are_read_only_deprecated_aliases():
    pipe = make_pipe(25)
    pipe.pressureContainment("installation")
    for old, new in [
        ("testPressureburstCheckMargin", "systemPressureTestCheckMargin"),
        ("testPressureburstCheckPass", "systemPressureTestCheckPass"),
    ]:
        with pytest.warns(DeprecationWarning, match=new):
            value = getattr(pipe, old)
        assert value == getattr(pipe, new)
        with pytest.raises(AttributeError):
            setattr(pipe, old, value)


def test_resistance_can_be_called_again_after_strength_update():
    pipe = make_pipe(25)
    cold = pipe.pressureContainmentResistance()
    pipe.temperatureDeratingValues(150)
    pipe.updateStrengthValues()
    hot = pipe.pressureContainmentResistance()
    assert cold == pytest.approx(2.1768372687270485, rel=1e-12)
    assert hot == pytest.approx(1.933972997293988, rel=1e-12)
    assert pipe.pressureContainmentResistance(0.525) == pytest.approx(1.620620410390658, rel=1e-12)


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
    assert pipe.systemPressureTestCheckMargin == pytest.approx(
        0.33941713954163105, rel=1e-12, abs=0.0
    )
    assert pipe.systemPressureTestCheckPass is True
