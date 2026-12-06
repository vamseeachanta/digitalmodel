"""Regressions for the legacy DNV-OS-F101 ``RigidPipe`` checks (#4277 items 21, 22, 23, 57).

Comparators are independent of the code under test: the closed-form plastic moment
of a fully yielded annulus (item 21), sign and pairing invariants of a load
combination (item 22), the check's own pass flag and demand/resistance pair
(item 23), and the scaling of the strain term with the configured coefficients
(item 57). Values come from the module's own ``DNV-OS-F101.ini``.
"""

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
# Characteristic yield strength for cold pipe, DNV-OS-F101 (Oct 2013) eq. 5.4:
# (SMYS - fy,temp) x aU = (65 - 0) x 0.96 (Table 5-4) = 62.4 ksi.
FY = 65 * 0.96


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


@pytest.mark.integration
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

    fy = FY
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


@pytest.mark.parametrize("environmental_moment", [100.0, -600.0])
def test_moment_and_tension_are_taken_from_the_same_load_combination(environmental_moment):
    pipe = make_pipe(internal=0.0, external=0.0)
    moment = {"functional": 200.0, "environmental": environmental_moment}
    tension = {"functional": -300.0, "environmental": 500.0}
    set_loads(pipe, moment=moment, tension=tension)
    load_controlled(pipe)

    factors = pipe.Parameters.loadEffectFactors.values["ULS"]
    gamma_c = pipe.Parameters.conditionLoadEffectFactors.values["Other"]

    def combination(loads, functional_factor, factor_set=factors):
        return (
            loads["functional"] * functional_factor * gamma_c
            + loads["environmental"] * factor_set["environmental"]
        )

    first = (combination(moment, factors["functional"]), combination(tension, factors["functional"]))
    second = (
        combination(moment, 1 / factors["functional"]),
        combination(tension, 1 / factors["functional"]),
    )
    # The two combinations must disagree on which governs moment and tension,
    # otherwise the test cannot detect a mixed pair.
    assert (first[0] > second[0]) != (first[1] > second[1])

    # Cold 12-in pipe, high safety class, ULS and zero differential pressure.
    beta = (60 - OD / WALL) / 90
    alpha_c = 1 - beta + beta * 73.92 / FY
    mp = FY * (OD - WALL)**2 * WALL * KIP_IN_TO_KNM
    sp = FY * math.pi * (OD - WALL) * WALL * KIP_TO_KN

    def interaction(pair):
        m, s = pair
        return (1.15 * 1.26 * abs(m) / (alpha_c * mp)
                + (1.15 * 1.26 * s / (alpha_c * sp))**2)**2

    assert interaction(first) != pytest.approx(interaction(second))
    # Table 4-4 combination b (local check) is checked alongside a.
    # Independent explicit pairs for the configured system/local factors;
    # no production helper or reconstructed loop supplies the candidates.
    candidates = [
        (240 + 0.7 * environmental_moment, -10),
        (200 / 1.2 + 0.7 * environmental_moment, 100),
        (220 + 1.3 * environmental_moment, 320),
        (200 / 1.1 + 1.3 * environmental_moment, -300 / 1.1 + 650),
    ]
    expected = max(candidates, key=interaction)
    assert (pipe.Msd, pipe.Ssd) == pytest.approx(expected)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckMargin == pytest.approx(
        1 - interaction(expected)
    )


@pytest.mark.parametrize("moment_ratio, tension_ratio", [(0.8, 0), (-0.8, 0), (0, 0.2), (0, 0)])
@pytest.mark.parametrize("metric_loads", [True, False])
def test_load_interaction_at_zero_pressure(moment_ratio, tension_ratio, metric_loads):
    pipe = make_pipe(internal=0, external=0)
    alpha_c = 0.6 + 0.4 * 73.92 / FY
    moment = moment_ratio * alpha_c * FY * 11.5**2 * WALL
    tension = tension_ratio * alpha_c * FY * math.pi * 11.5 * WALL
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
    pipe = make_pipe(internal=0, minimumInternal=0.5)
    pipe.collapse(WALL, "Seamless")
    pipe.Parameters.loadPressure.external = 0.5 + ratio * pipe.collapsePressure
    set_loads(pipe, moment={}, tension={}, strain={})
    pressure_term = 1.15 * 1.26 * ratio
    assert load_controlled(pipe) == pytest.approx(1 - pressure_term**2)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is (pressure_term**2 <= 1)


@pytest.mark.parametrize("ratio, strain", [(0, 0), (0.8, 0), (0.2, 0.001)])
def test_external_displacement_interaction(ratio, strain):
    pipe = make_pipe(internal=0, minimumInternal=0.5)
    pipe.collapse(WALL, "Seamless")
    pipe.Parameters.loadPressure.external = 0.5 + ratio * pipe.collapsePressure
    set_loads(pipe, strain={"functional": strain})
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    ec = 0.78 * (WALL / OD - 0.01) * 0.92**-1.5 * 0.60
    interaction = (1.2 * strain * 3.3 / ec)**0.8 + 1.15 * 1.26 * ratio
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        1 - interaction
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is (interaction <= 1)


@pytest.mark.parametrize("pressure, strain", [(0, 0), (1, 0.001)])
def test_internal_pressure_terms_with_zero_moment(pressure, strain):
    pipe = make_pipe(internal=pressure, minimumInternal=pressure, external=0)
    set_loads(pipe, moment={}, tension={}, strain={"functional": strain})
    # Eq. 5.8, 5.9: fcb = min(FY, 73.92 / 1.15) = FY.
    pb = 2 * WALL / (OD - WALL) * FY * 2 / math.sqrt(3)
    # Existing low-pressure alpha_p branch with beta=0.4. These are
    # configuration regressions, independent of the two review benchmarks.
    alpha_c = 0.6 + 0.4 * 73.92 / FY
    assert load_controlled(pipe) == pytest.approx(1 - (0.6 * pressure / (alpha_c * pb))**2)
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    ec = 0.78 * (WALL / OD - 0.01) * (1 + 5.75 * pressure / pb) * 0.92**-1.5 * 0.60
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        1 - 1.2 * strain * 3.3 / ec
    )


# Internal overpressure displacement check, DNV-OS-F101 (Oct 2013) eq. 5.29:
# eps_Sd <= eps_c / gamma_eps. Hand calculation, OD 12 in, t 0.5 in, p 1 ksi:
# pb = 2 x 0.5 / 11.5 x 62.4 x 2 / sqrt(3) = 6.2655 ksi (eq. 5.8, 5.9 on
# characteristic strengths);
# eps_c = 0.78 x (0.5/12 - 0.01) x (1 + 5.75 / 6.2655) x 0.92^-1.5 x 0.60
#       = 0.032207; eps_Sd = 1.2 x strain (gamma_F x gamma_C, combination a
# governs a functional-only strain).
# Margin = 1 - eps_Sd x gamma_eps / eps_c.
@pytest.mark.parametrize("safety_class, strain, margin, passes", [
    ("high", 0.001, 0.877046, True),    # 1 - 0.0012 x 3.3 / 0.032207
    ("medium", 0.001, 0.906853, True),  # 1 - 0.0012 x 2.5 / 0.032207
    ("low", 0.001, 0.925482, True),     # 1 - 0.0012 x 2.0 / 0.032207
    ("high", 0.01, -0.229540, False),     # 1 - 0.012 x 3.3 / 0.032207; unfactored passes
])
def test_internal_overpressure_strain_resistance_factor(safety_class, strain, margin, passes):
    pipe = make_pipe(internal=1, minimumInternal=1, external=0)
    set_loads(pipe, moment={}, tension={}, strain={"functional": strain})
    pipe.pressureContainmentResistance(WALL)
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        WALL, "Seamless", "operation", safetyClass=safety_class
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        margin, rel=1e-5
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is passes


# Item 23 -----------------------------------------------------------------------


def test_incidental_and_test_pressure_margins_are_kept_separately():
    pipe = make_pipe()
    pipe.pressureContainment("operation")

    p = pipe.Parameters.loadPressure
    system = pipe.Parameters.pressureTestSafetyFactors.system["high"]
    mill = pipe.Parameters.pressureTestSafetyFactors.mill["high"]
    resistance = (
        pipe.pressureContainmentResistance(WALL)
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
    return 1 - margin  # margin = 1 - LHS with the pressure term at zero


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


# Follow-up P1s from the #4335 reviews -------------------------------------------
# DNV-OS-F101 (Oct 2013). Hand calculation for the cold 12 in x 0.5 in pipe,
# zero pressure difference, zero axial force, high class, ULS:
# fy = (SMYS - fy,temp) aU = (65 - 0) x 0.96 = 62.4 ksi (eq. 5.4, Table 5-4);
# fu = 73.92 ksi; beta = (60 - 24) / 90 = 0.4;
# alpha_c = 0.6 + 0.4 x 73.92 / 62.4 = 1.073846;
# Mp = 62.4 x 11.5^2 x 0.5 = 4126.2 kip-in = 466.198 kN.m;
# interaction = (gamma_m gamma_SC |Msd| / (alpha_c Mp))^2, gamma_m gamma_SC = 1.449.


def test_cold_bending_uses_characteristic_yield_strength():
    # Msd = 1.2 x 349 / 1.2 = 349 kN.m (combination a governs; b gives 319.9).
    # (1.449 x 349 / (1.073846 x 466.198))^2 = 1.020382: fails. At SMYS 65 ksi
    # the same load gave 0.974 and passed.
    pipe = make_pipe(internal=0, external=0)
    set_loads(pipe, moment={"functional": 349 / 1.2}, tension={})
    assert 1 - load_controlled(pipe) == pytest.approx(1.020382, rel=1e-6)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is False


def test_local_check_combination_b_is_always_checked():
    # Environmental moment 300 kN.m alone. Table 4-4 combination a (gamma_E 0.7)
    # gives Msd = 210 kN.m and 0.369446; combination b (gamma_E 1.3, "shall
    # always be checked") gives 390 kN.m and
    # (1.449 x 390 / (1.073846 x 466.198))^2 = 1.274210, which governs.
    pipe = make_pipe(internal=0, external=0)
    set_loads(pipe, moment={"environmental": 300.0}, tension={})
    assert 1 - load_controlled(pipe) == pytest.approx(1.274210, rel=1e-6)
    assert pipe.Msd == pytest.approx(390.0)
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is False


def test_combination_factors_come_from_the_f101_table():
    factors = make_pipe().Parameters.loadEffectFactors.values
    assert factors["ULS"]["functional"] == 1.2 and factors["ULS"]["environmental"] == 0.7
    assert factors["ULS_Local"]["functional"] == 1.1
    assert factors["ULS_Local"]["environmental"] == 1.3
    assert make_pipe().Parameters.materialStrengthFactors.Normally == 0.96


# Second follow-up from the #4400 review ------------------------------------------
# DNV-OS-F101 (Oct 2013), cold 12 in x 0.5 in pipe, fy = 62.4 ksi and
# fu = 77 x 0.96 = 73.92 ksi (eq. 5.4, 5.5, Table 5-4).


def test_pressure_containment_uses_characteristic_strengths():
    # Eq. 5.8, 5.9: fcb = min(fy, fu / 1.15) = min(62.4, 64.278) = 62.4 ksi;
    # pb = 2 x 0.5 / 11.5 x 62.4 x 2 / sqrt(3) = 6.265506 ksi (6.526568 on SMYS).
    pipe = make_pipe()
    assert pipe.pressureContainmentResistance(WALL) == pytest.approx(6.265506, rel=1e-6)


def test_cold_propagation_buckling_uses_characteristic_yield():
    # Eq. 5.16: ppr = 35 fy alpha_fab (t/D)^2.5 with alpha_fab(Seamless) = 0.96
    # Configuration regression only: #4406 corrects this fabrication factor
    # and will require this pin to change with it. From the INI: 35 x 62.4 x 0.96 x (0.5/12)^2.5 = 0.743012 ksi (0.773971 on SMYS).
    pipe = make_pipe(external=0.5, minimumInternal=0)
    pipe.propagationBuckling(WALL, "Seamless")
    assert pipe.propagationPressure == pytest.approx(0.743012, rel=1e-6)


def test_displacement_controlled_checks_combination_b():
    # Eq. 4.7 with Table 4-4: environmental strain 0.006 alone, no pressure,
    # high class. eps_c = 0.78 x (0.5/12 - 0.01) x 0.92^-1.5 x 0.60 = 0.016794.
    # Combination a: 0.7 x 0.006 = 0.0042, margin 1 - 0.0042 x 3.3 / 0.016794
    # = +0.174729 (pass). Combination b: 1.3 x 0.006 = 0.0078, margin
    # 1 - 0.0078 x 3.3 / 0.016794 = -0.532647, which governs and fails.
    pipe = make_pipe(internal=0, minimumInternal=0, external=0)
    set_loads(pipe, strain={"environmental": 0.006})
    pipe.pressureContainmentResistance(WALL)
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        -0.532647, rel=1e-5
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is False


@pytest.mark.parametrize("yield_strength, tensile_strength", [(None, 70), (60, None), (60, 70)])
def test_strength_overrides_are_independent(yield_strength, tensile_strength):
    pipe = make_pipe()
    pipe.updateStrengthValues(yield_strength, tensile_strength)
    fy = (65 if yield_strength is None else yield_strength) * 0.96
    fu = (77 if tensile_strength is None else tensile_strength) * 0.96
    assert pipe._characteristicStrengths() == pytest.approx((fy, fu))
    expected = 2 * WALL / (OD - WALL) * min(fy, fu / 1.15) * 2 / math.sqrt(3)
    assert pipe.pressureContainmentResistance(WALL) == pytest.approx(expected)


def test_burst_resistance_is_pure_repeatable_and_defaults_to_nominal_wall():
    pipe = make_pipe()
    before = vars(pipe).copy()
    expected = 2 * WALL / (OD - WALL) * FY * 2 / math.sqrt(3)
    assert pipe.pressureContainmentResistance() == pytest.approx(expected)
    assert pipe.pressureContainmentResistance(WALL) == pytest.approx(expected)
    assert vars(pipe) == before
    pipe.pressureContainment("operation")
    pipe.pressureContainment("operation")
    assert callable(pipe.pressureContainmentResistance)


@pytest.mark.parametrize("kind", ["Load", "Displacement"])
@pytest.mark.parametrize("change", ["temperature", "thickness", "strength"])
def test_combined_checks_recompute_burst_resistance(kind, change):
    reused = make_pipe(internal=3, minimumInternal=3, external=0)
    reused.pressureContainmentResistance(WALL)
    fresh = make_pipe(internal=3, minimumInternal=3, external=0)
    wall = 0.4 if change == "thickness" else WALL
    for pipe in (reused, fresh):
        set_loads(pipe, moment={"functional": 328 / 1.2}, tension={},
                  strain={"functional": 0.001})
        if change == "temperature":
            pipe.temperatureDeratingValues(150)
            pipe.updateStrengthValues()
        elif change == "strength":
            pipe.updateStrengthValues(65, 70)
    fresh.pressureContainmentResistance(wall)
    method = f"localBucklingCombinedLoading{kind}Controlled"
    for pipe in (reused, fresh):
        getattr(pipe, method)(wall, "Seamless", "operation", pipeCondition="Hot")
    assert getattr(reused, method + "CheckMargin") == pytest.approx(
        getattr(fresh, method + "CheckMargin"))
    assert getattr(reused, method + "CheckPass") == getattr(fresh, method + "CheckPass")


@pytest.mark.parametrize("sign", [-1, 1])
def test_axial_warning_checks_nongoverning_combination_by_magnitude(sign, caplog):
    pipe = make_pipe(internal=0, external=0)
    sp = FY * math.pi * (OD - WALL) * WALL * KIP_TO_KN
    set_loads(pipe, moment={"environmental": 300},
              tension={"functional": sign * 0.36 * sp})
    load_controlled(pipe)
    assert abs(pipe.Ssd) / sp < 0.4
    assert "Tension loading ratio outside" in caplog.text


@pytest.mark.parametrize("ratio, warns", [(0.399, False), (0.4, True)])
@pytest.mark.parametrize("sign", [-1, 1])
def test_axial_warning_boundary(ratio, warns, sign, caplog):
    pipe = make_pipe(internal=0, external=0)
    sp = FY * math.pi * (OD - WALL) * WALL * KIP_TO_KN
    set_loads(pipe, moment={}, tension={"functional": sign * ratio * sp / 1.2})
    load_controlled(pipe)
    assert ("Tension loading ratio outside" in caplog.text) is warns


@pytest.mark.parametrize("kind", ["Load", "Displacement"])
@pytest.mark.parametrize("ratio, warns", [(14, True), (15, False), (24, False),
                                        (45, False), (46, True)])
def test_combined_loading_diameter_wall_warning_interval(kind, ratio, warns, caplog):
    pipe = make_pipe(internal=0, external=0)
    wall = OD / ratio
    pipe.pressureContainmentResistance(wall)
    set_loads(pipe, moment={}, tension={}, strain={})
    getattr(pipe, f"localBucklingCombinedLoading{kind}Controlled")(
        wall, "Seamless", "operation")
    assert ("D/t ratio outside" in caplog.text) is warns


@pytest.mark.parametrize("condition", ["Cold", "Hot"])
def test_propagation_uses_current_characteristic_yield_at_temperature(condition):
    pipe = make_pipe()
    pipe.temperatureDeratingValues(150)
    pipe.updateStrengthValues()
    pipe.propagationBuckling(WALL, "Seamless", pipeCondition=condition)
    fy = (65 - (1.14 - 150 / 850)) * 0.96
    expected = 35 * fy * 0.96 * (WALL / OD)**2.5
    assert pipe.propagationPressure == pytest.approx(expected)


def test_burst_strength_fallback_without_strength_update():
    pipe = rp.DNVOSF101Pipe(OD, WALL)
    assert pipe._characteristicStrengths() == pytest.approx((65 * 0.96, 77 * 0.96))
    expected = 2 * WALL / (OD - WALL) * FY * 2 / math.sqrt(3)
    assert pipe.pressureContainmentResistance(WALL) == pytest.approx(expected)


@pytest.mark.parametrize("external", [0, 1])
@pytest.mark.parametrize("strain", [
    {"functional": -0.001},
    {"environmental": -0.001},
    {"functional": 0.001, "environmental": -0.001},
    {"functional": float("nan")},
    {"functional": float("inf")},
])
def test_displacement_rejects_each_invalid_design_strain(external, strain):
    pipe = make_pipe(internal=0, minimumInternal=0, external=external)
    pipe.pressureContainmentResistance(WALL)
    set_loads(pipe, strain=strain)
    with pytest.raises(ValueError, match="design strain.*finite.*nonnegative"):
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            WALL, "Seamless", "operation")


@pytest.mark.parametrize("condition, temperature", [("Cold", 25), ("Hot", 150)])
def test_alpha_c_uses_matching_specified_or_derated_tensile_basis(condition, temperature):
    pipe = make_pipe(internal=0, external=0)
    pipe.temperatureDeratingValues(temperature)
    pipe.updateStrengthValues(65, 70)
    fy = (65 * 0.96 if condition == "Cold" else pipe.minimumYieldStrength)
    fu = (70 * 0.96 if condition == "Cold" else pipe.minimumTensileStrength)
    alpha_c = 0.6 + 0.4 * fu / fy
    mp = fy * (OD - WALL)**2 * WALL * KIP_IN_TO_KNM
    set_loads(pipe, moment={"functional": 300 / 1.2}, tension={})
    pipe.pressureContainmentResistance(WALL)
    pipe.localBucklingCombinedLoadingLoadControlled(
        WALL, "Seamless", "operation", pipeCondition=condition)
    expected = 1 - (1.15 * 1.26 * 300 / (alpha_c * mp))**2
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckMargin == pytest.approx(expected)


def test_pressure_unit_label_matches_native_strength_units():
    units = make_pipe().Parameters.defaults.units
    if isinstance(units, str):
        import ast
        units = ast.literal_eval(units)
    assert units["loadPressure"] == "ksi"


def test_package_import_preserves_missing_dependency_error(tmp_path):
    source = Path(rp.__file__).resolve().parents[5]
    code = """
import sys
sys.path.insert(0, sys.argv[1])
import importlib.abc
class Block(importlib.abc.MetaPathFinder):
    def find_spec(self, fullname, path=None, target=None):
        if fullname == "numpy":
            raise ModuleNotFoundError("numpy unavailable", name="numpy")
sys.meta_path.insert(0, Block())
try:
    from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101 import RigidPipe
except ModuleNotFoundError as error:
    assert error.name == "numpy", error.name
else:
    raise AssertionError("dependency error was hidden")
"""
    subprocess.run([sys.executable, "-I", "-B", "-c", code, str(source)],
                   cwd=tmp_path, check=True,
                   creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0))


@pytest.mark.parametrize("internal, external, wall", [
    (3, 3, WALL), (0, 0, 0.12), (0, 1, 0.12), (0, 0, 0.1),
])
def test_displacement_rejects_nonpositive_strain_capacity(internal, external, wall):
    pipe = make_pipe(internal=internal, external=external, minimumInternal=0)
    set_loads(pipe, strain={})
    with pytest.raises(ValueError, match="strain capacity.*finite.*positive"):
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            wall, "Seamless", "operation")


@pytest.mark.parametrize("minimum_internal", [float("nan"), float("inf")])
def test_displacement_rejects_nonfinite_strain_capacity(minimum_internal):
    pipe = make_pipe(internal=3, external=0, minimumInternal=minimum_internal)
    set_loads(pipe, strain={})
    with pytest.raises(ValueError, match="strain capacity.*finite.*positive"):
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            WALL, "Seamless", "operation")
