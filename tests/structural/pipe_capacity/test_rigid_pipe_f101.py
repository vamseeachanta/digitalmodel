"""Regressions for the legacy DNV-OS-F101 ``RigidPipe`` checks (#4277 items 21, 22, 23, 57).

Comparators are independent of the code under test: the closed-form plastic moment
of a fully yielded annulus (item 21), sign and pairing invariants of a load
combination (item 22), the check's own pass flag and demand/resistance pair
(item 23), and the scaling of the strain term with the configured coefficients
(item 57). Values come from the module's own ``DNV-OS-F101.ini``.
"""

import ast
import math
import shutil
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile

import pytest

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101 import RigidPipe as rp

OD = 12.0  # in
WALL = 0.5  # in
KIP_TO_KN = 4.4482216152605
KIP_IN_TO_KNM = KIP_TO_KN * 0.0254


def pressure_config(monkeypatch, unit, **pressure_values):
    """Load a fresh copy of the shipped INI with overrides in the declared unit."""
    manager = rp.ConfigurationManager(rp.configuration_manager.fileName)
    defaults = manager.cf["defaults"]
    units = ast.literal_eval(defaults["units"])
    units["loadPressure"] = unit
    defaults["units"] = repr(units)
    for name, value in pressure_values.items():
        manager.cf["loadPressure"][name] = str(value)
    monkeypatch.setattr(rp, "configuration_manager", manager)


def make_pipe(**load_pressure):
    """Initialize the shipped case with optional post-load pressure overrides in ksi."""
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


def test_default_constructor_from_built_wheel(tmp_path):
    root = Path(__file__).resolve().parents[3]
    project = tmp_path / "project"
    shutil.copytree(root / "src", project / "src", ignore=shutil.ignore_patterns(
        "__pycache__", "*.egg-info"
    ))
    for name in ("pyproject.toml", "README.md", "LICENSE", "MANIFEST.in"):
        shutil.copy2(root / name, project / name)
    flags = getattr(subprocess, "CREATE_NO_WINDOW", 0)
    subprocess.run(
        [sys.executable, "-B", "-c",
         "from setuptools import setup; setup(script_args=['bdist_wheel'])"],
        cwd=project, check=True, creationflags=flags,
    )
    wheel, = (project / "dist").glob("*.whl")
    installed = tmp_path / "installed"
    with ZipFile(wheel) as archive:
        archive.extractall(installed)
    # Isolate imports from both the checkout and any editable installation.
    subprocess.run(
        [sys.executable, "-I", "-B", "-c",
         "import sys; from pathlib import Path; sys.path.insert(0, sys.argv[1]); "
         "from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101 import RigidPipe; "
         "assert Path(RigidPipe.__file__).is_relative_to(sys.argv[1]); "
         "assert RigidPipe.DNVOSF101Pipe(12, 0.5).Parameters.defaults.alphah == 0.92",
         str(installed)],
        cwd=tmp_path, check=True, creationflags=flags,
    )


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

    fy = 62.4  # Eq. 5.4, cold pipe: 65 ksi times 0.96.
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


@pytest.mark.parametrize("environmental_moment, tension, governing_pair, utilization", [
    (-100, {"functional": -300, "environmental": 500}, (170, -10), 0.24211542),
    (100, {"functional": -600, "environmental": 100}, (350, -530), 1.06786886),
])
def test_moment_and_tension_are_taken_from_the_same_load_combination(
    environmental_moment, tension, governing_pair, utilization
):
    pipe = make_pipe(internal=0.0, external=0.0)
    moment = {"functional": 200.0, "environmental": environmental_moment}
    set_loads(pipe, moment=moment, tension=tension)
    load_controlled(pipe)

    # Table 4-4 row a governs the first case, row b the second. In each,
    # the other row has greater axial demand. Eq. 5.19 uses the intact pair.
    assert (pipe.Msd, pipe.Ssd) == pytest.approx(governing_pair)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckMargin == pytest.approx(
        1 - utilization
    )


@pytest.mark.parametrize("moment_ratio, tension_ratio", [(0.8, 0), (-0.8, 0), (0, 0.2), (0, 0)])
@pytest.mark.parametrize("metric_loads", [True, False])
def test_load_interaction_at_zero_pressure(moment_ratio, tension_ratio, metric_loads):
    pipe = make_pipe(internal=0, external=0)
    alpha_c = 0.6 + 0.4 * 73.92 / 62.4
    moment = moment_ratio * alpha_c * 62.4 * 11.5**2 * WALL
    tension = tension_ratio * alpha_c * 62.4 * math.pi * 11.5 * WALL
    if metric_loads:
        moment *= KIP_IN_TO_KNM
        tension *= KIP_TO_KN
    else:
        pipe.Parameters.defaults.units = {"loadBendingMoment": "kip-in", "loadEffectiveTension": "kip"}
    set_loads(pipe, moment={"functional": moment / 1.2}, tension={"functional": tension / 1.2})
    interaction = (1.15 * 1.26 * abs(moment_ratio) + (1.15 * 1.26 * tension_ratio)**2)**2
    assert load_controlled(pipe) == pytest.approx(1 - interaction)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is (interaction <= 1)


@pytest.mark.parametrize("key", ["loadBendingMoment", "loadEffectiveTension"])
def test_unknown_load_unit_cannot_enter_interaction(key):
    pipe = make_pipe()
    pipe.Parameters.defaults.units = {"loadBendingMoment": "kNm", "loadEffectiveTension": "kN"}
    pipe.Parameters.defaults.units[key] = "unknown"
    with pytest.raises(ValueError, match=key):
        load_controlled(pipe)


@pytest.mark.parametrize("ratio", [0.0, 0.8])
def test_zero_mechanical_load_at_external_overpressure(ratio):
    pipe = make_pipe(internal=0, minimumInternal=0.0005)
    pipe.collapse(WALL, "Seamless")
    pressures = pipe.Parameters.loadPressure
    pressures.external = pressures.minimumInternal + ratio * pipe.collapsePressure
    set_loads(pipe, moment={}, tension={}, strain={})
    pressure_term = 1.15 * 1.26 * ratio
    assert load_controlled(pipe) == pytest.approx(1 - pressure_term**2)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is (pressure_term**2 <= 1)


@pytest.mark.parametrize("ratio, strain", [(0, 0), (0.8, 0), (0.2, 0.001)])
def test_external_displacement_interaction(ratio, strain):
    pipe = make_pipe(internal=0, minimumInternal=0.0005)
    pipe.collapse(WALL, "Seamless")
    pressures = pipe.Parameters.loadPressure
    pressures.external = pressures.minimumInternal + ratio * pipe.collapsePressure
    set_loads(pipe, strain={"functional": strain})
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    ec = 0.78 * (WALL / OD - 0.01) * 0.92**-1.5 * 0.60
    interaction = (1.2 * strain * 3.3 / ec)**0.8 + 1.15 * 1.26 * ratio
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        interaction - 1
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is (interaction <= 1)


@pytest.mark.parametrize("pressure_ksi, strain", [(0, 0), (1, 0.001)])
def test_internal_pressure_terms_with_zero_moment(pressure_ksi, strain):
    pipe = make_pipe(internal=pressure_ksi, minimumInternal=pressure_ksi, external=0)
    set_loads(pipe, moment={}, tension={}, strain={"functional": strain})
    pb = 2 * WALL / (OD - WALL) * 65 * 2 / math.sqrt(3)
    # Existing low-pressure alpha_p branch with beta=0.4. These are
    # configuration regressions, independent of the two review benchmarks.
    alpha_c = 0.6 + 0.4 * 73.92 / 62.4
    assert load_controlled(pipe) == pytest.approx(1 - (0.6 * pressure_ksi / (alpha_c * pb))**2)
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    ec = 0.78 * (WALL / OD - 0.01) * (1 + 5.75 * pressure_ksi / pb) * 0.92**-1.5 * 0.60
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        1.2 * strain * 3.3 / ec - 1
    )


def test_internal_design_strain_exceeds_high_class_limit():
    pipe = make_pipe(internal=0.001, minimumInternal=0, external=0)
    pipe.pressureContainmentResistance(WALL)
    set_loads(pipe, strain={"functional": 0.01})
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    # Eq. 5.29: 1.20% design strain exceeds the 0.509% high-class limit.
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is False
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        0.012 / 0.00509 - 1, abs=0.002
    )


def test_cold_design_moment_exceeds_characteristic_resistance():
    pipe = make_pipe(internal=0, external=0)
    set_loads(pipe, moment={"functional": 349 / 1.2}, tension={})
    assert 1 - load_controlled(pipe) == pytest.approx(1.02038, abs=0.00001)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is False


def test_environmental_moment_requires_local_uls_row():
    pipe = make_pipe(internal=0, external=0)
    set_loads(pipe, moment={"environmental": 300}, tension={})
    load_controlled(pipe)
    assert pipe.Msd == pytest.approx(390)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is False


def test_two_psi_external_pressure_at_zero_strain(monkeypatch):
    for unit, internal, external in [("psi", 10, 12), ("ksi", 0.010, 0.012)]:
        pressure_config(monkeypatch, unit, internal=internal, minimumInternal=internal,
                        external=external)
        pipe = make_pipe()
        set_loads(pipe, strain={})
        pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
        interaction = 1 + pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin
        assert interaction == pytest.approx(0.001167, abs=0.0000005)
        assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is True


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


def test_shipped_eq_5_19_pressure_term():
    pipe = make_pipe()
    set_loads(pipe, moment={}, tension={})
    # At zero moment and tension the interaction consists only of the pressure term.
    # Eq. 5.19: (0.6 / 1.07385 * (3 - 0.5) / 6.527)**2.
    assert 1 - load_controlled(pipe) == pytest.approx(0.0458, abs=0.00005)


@pytest.mark.parametrize("internal, external", [(3, 0.5), (0.5, 1)])
def test_all_five_checks_agree_for_psi_and_ksi(monkeypatch, internal, external):
    pressures = dict(internal=internal, external=external, minimumInternal=min(internal, 1),
                     designInternal=3, pbt1=1, plt=1.5, ph=1.1, pli=1.75)

    def results(unit, scale):
        pressure_config(monkeypatch, unit, **{k: v * scale for k, v in pressures.items()})
        pipe = make_pipe()
        pipe.pressureContainment("operation")
        pipe.localBucklingUnderExternalPressure(WALL, "Seamless")
        pipe.propagationBuckling(WALL, "Seamless")
        pipe.localBucklingCombinedLoadingLoadControlled(WALL, "Seamless", "operation")
        pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
        return (
            pipe.incidentPressureburstCheckPass, pipe.incidentPressureburstcheckMargin,
            pipe.testPressureburstCheckPass, pipe.testPressureburstCheckMargin,
            pipe.localBucklingExternalPressureCheckPass, pipe.localBucklingExternalPressureCheckMargin,
            pipe.propagationBucklingCheckPass, pipe.propagationBucklingCheckMargin,
            pipe.localBucklingCombinedLoadingLoadControlledCheckPass,
            pipe.localBucklingCombinedLoadingLoadControlledCheckMargin,
            pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass,
            pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin,
        )

    assert results("psi", 1000) == results("ksi", 1)


def test_pressure_inputs_are_loaded_once_in_ksi(monkeypatch):
    pressure_config(monkeypatch, "psi", internal=3000, external=500, minimumInternal=500,
                    designInternal=3000, pbt1=1000, plt=1500, ph=1100, pli=1750)
    expected = dict(internal=3, external=0.5, minimumInternal=0.5, designInternal=3,
                    pbt1=1, plt=1.5, ph=1.1, pli=1.75, fluidTemperature=25)
    for _ in range(2):
        parameters = make_pipe().Parameters
        assert parameters.loadPressure == expected
        assert ast.literal_eval(parameters.defaults.units)["loadPressure"] == "ksi"


def test_unknown_pressure_unit_rejected_on_load(monkeypatch):
    pressure_config(monkeypatch, "bar")
    with pytest.raises(ValueError, match=r"loadPressure.*bar"):
        make_pipe()


def test_environmental_strain_requires_local_uls_row():
    pipe = make_pipe(internal=3, external=0, minimumInternal=0)
    pipe.pressureContainmentResistance(WALL)
    set_loads(pipe, strain={"environmental": 0.006})
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        0.0078 / 0.005089 - 1, abs=0.0001
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is False
