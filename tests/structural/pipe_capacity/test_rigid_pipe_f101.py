"""Regressions for the legacy DNV-OS-F101 ``RigidPipe`` checks (#4277 items 21, 22, 23, 57).

Comparators are independent of the code under test: the closed-form plastic moment
of a fully yielded annulus (item 21), sign and pairing invariants of a load
combination (item 22), the check's own pass flag and demand/resistance pair
(item 23), and the scaling of the strain term with the configured coefficients
(item 57). Values come from the module's own ``DNV-OS-F101.ini``.
"""

import importlib.util
import logging
import math
import shutil
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile

import numpy as np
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
    pipe.localBucklingCombinedLoadingLoadControlled(WALL, "Seamless", "operation")
    return pipe.localBucklingCombinedLoadingLoadControlledCheckMargin


def test_default_configuration_loads_from_any_working_directory():
    pipe = rp.DNVOSF101Pipe(OD, WALL)

    assert pipe.Parameters.defaults.alphah == pytest.approx(0.92)
    assert pipe.Parameters.defaults.alphagw == pytest.approx(0.60)
    assert pipe.Parameters.other.safetyClass["high"] == pytest.approx(1.26)


def test_default_constructor_from_built_wheel(tmp_path):
    # The build backend comes from the "test" extra; environments installed
    # without it (e.g. "pip install -e ." plus pytest) cannot build the wheel.
    if importlib.util.find_spec("setuptools") is None:
        pytest.skip("wheel build needs the 'test' extra (setuptools)")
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
    local = pipe.Parameters.loadEffectFactors.values["ULS_Local"]
    gamma_c = pipe.Parameters.conditionLoadEffectFactors.values["Other"]

    def combination(loads, functional_factor, factor_set=factors):
        return (
            loads["functional"] * functional_factor * gamma_c
            + loads["environmental"] * factor_set["environmental"]
        )

    first = (combination(moment, factors["functional"]), combination(tension, factors["functional"]))
    # Favourable functional load: gamma_F = 1/1.1 (Table 4-4 footnote 1, #4636 item 2).
    second = (
        combination(moment, 1 / 1.1),
        combination(tension, 1 / 1.1),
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
    candidates = [first, second] + [
        (combination(moment, f, local), combination(tension, f, local))
        for f in (local["functional"], 1 / 1.1)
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


@pytest.mark.parametrize("pi, pmin, strain, criterion, margin, passes", [
    (3, 0, 0.00125, "D609", -0.053309437104982, False),     # overlap
    (0.3, 0, 0.0025, "D608", -0.807124325245094, False),    # overlap at pi = pe
    (3, 0.3, 0.00125, "D608", 0.474994789491199, True),     # pmin = pe
    (0, 0, 0.00125, "D609", -0.053309437104982, False),     # pi < pe
    (0, 0.4, 0.00125, "D609", 0.554816142134001, True),     # legacy pmin > pi
])
def test_displacement_governing_criterion(pi, pmin, strain, criterion, margin, passes):
    pipe = make_pipe(internal=pi, minimumInternal=pmin, external=0.3)
    set_loads(pipe, strain={"functional": strain})
    pipe.localBucklingCombinedLoadingDisplacementControlled(OD / 36, "Seamless", "operation")
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckApplicable is True
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is passes
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        margin, abs=1e-10
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCriterion == criterion


@pytest.mark.parametrize("pi, pmin", [(3, 0), (0, 0), (3, 0.3)])
def test_compressive_strain_entered_negative_matches_its_magnitude(pi, pmin):
    # A compressive strain written as -0.00125 previously fed a negative base to
    # eq. 5.31's 0.8 power (complex result, TypeError). The criterion uses the
    # strain magnitude: |gamma_F x gamma_C x eps| = 1.2 x 0.00125 either sign.
    results = []
    for strain in (0.00125, -0.00125):
        pipe = make_pipe(internal=pi, minimumInternal=pmin, external=0.3)
        set_loads(pipe, strain={"functional": strain})
        pipe.localBucklingCombinedLoadingDisplacementControlled(OD / 36, "Seamless", "operation")
        results.append((
            pipe.localBucklingCombinedLoadingDisplacementControlledCriterion,
            pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin,
            pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass,
        ))
    (crit_pos, margin_pos, pass_pos), (crit_neg, margin_neg, pass_neg) = results
    assert isinstance(margin_neg, float)
    assert crit_neg == crit_pos
    assert margin_neg == pytest.approx(margin_pos, abs=1e-12)
    assert pass_neg is pass_pos


def test_displacement_overlap_withholds_verdict_at_d_over_t_45():
    pipe = make_pipe(internal=3, minimumInternal=0, external=0.3)
    set_loads(pipe, strain={"functional": 0.00125})
    pipe.localBucklingCombinedLoadingDisplacementControlled(OD / 36, "Seamless", "operation")
    pipe.localBucklingCombinedLoadingDisplacementControlled(OD / 45, "Seamless", "operation")
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckApplicable is False
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is None
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin is None
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCriterion is None


# DNV-OS-F101 (October 2013) Sec. 5 D608 Eq. 5.30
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
        pipe.burstResistance
        / (pipe.Parameters.pressureContainment.safetyClass["high"]
           * pipe.Parameters.materialResistanceFactors["ULS"])
    )
    incidental_capacity = min(
        resistance,
        p.plt / system - p.external,
        p.ph * pipe.Parameters.materialStrengthFactors.Normally / mill,
    )
    # Low-class test limit at alpha_U = 1, t1 = 0.5 in and D = 12 in.
    test_capacity = 5.425694787932884
    incidental_demand = p.pli - p.external
    test_demand = p.plt - p.external

    assert pipe.incidentPressureburstcheckMargin == pytest.approx(
        (incidental_capacity - incidental_demand) / incidental_capacity
    )
    assert pipe.systemPressureTestCheckMargin == pytest.approx(
        (test_capacity - test_demand) / test_capacity
    )
    # Each margin agrees in sign with its own pass flag.
    assert (pipe.incidentPressureburstcheckMargin >= 0) is pipe.incidentPressureburstCheckPass
    assert (pipe.systemPressureTestCheckMargin >= 0) is pipe.systemPressureTestCheckPass
    # The supplied configuration fails incidental and passes test pressure.
    assert pipe.incidentPressureburstCheckPass is False
    assert pipe.systemPressureTestCheckPass is True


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
    return 1 - margin  # Recover the strain term with the pressure term at zero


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
    # Eq. 5.16: ppr = 35 fy alpha_fab (t/D)^2.5 with alpha_fab(Seamless) = 1.00
    # (Table 5-5): 35 x 62.4 x 1.00 x (0.5/12)^2.5 = 0.773971 ksi (0.806220 on SMYS).
    pipe = make_pipe(external=0.5, minimumInternal=0)
    pipe.propagationBuckling(WALL, "Seamless")
    assert pipe.propagationPressure == pytest.approx(0.773971, rel=1e-6)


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


# Third follow-up from the #4402 review --------------------------------------------


def test_fabrication_factors_match_table_5_5():
    # DNV-OS-F101 (Oct 2013) Table 5-5, maximum fabrication factor:
    # Seamless 1.00; UO, TRB and ERW 0.93; UOE 0.85.
    factors = make_pipe().Parameters.materialFabrication.factors
    assert factors == {"Seamless": 1.00, "UO": 0.93, "TRB": 0.93, "ERW": 0.93, "UOE": 0.85}


def test_uo_propagation_buckling_uses_table_5_5_factor():
    # Eq. 5.16: 35 x 62.4 x 0.93 x (0.5/12)^2.5 = 0.719793 ksi (0.773971 with
    # the former UO factor of 1.00).
    pipe = make_pipe(external=0.5, minimumInternal=0)
    pipe.propagationBuckling(WALL, "UO")
    assert pipe.propagationPressure == pytest.approx(0.719793, rel=1e-6)
    # Eq. 5.15 at these loads flips from pass to fail: RHS = 0.719793 / 1.26 /
    # 1.15 = 0.496751 ksi < 0.5 ksi; margin (0.496751 - 0.5) / 0.496751 = -0.006540.
    # With the former UO factor 1.00 the margin was +0.063918 (pass).
    assert pipe.propagationBucklingCheckMargin == pytest.approx(-0.006540, rel=1e-3)
    assert pipe.propagationBucklingCheckPass is False


@pytest.mark.parametrize("d_over_t", [14, 15, 45, 46])
def test_propagation_buckling_outside_eq_5_16_range(d_over_t):
    # Eq. 5.16 applies for 15 < D/t2 < 45; outside it no capacity is reported.
    pipe = make_pipe(external=0.5, minimumInternal=0)
    pipe.propagationBuckling(OD / d_over_t, "Seamless")
    assert pipe.propagationPressure is None
    assert pipe.propagationBucklingCheckMargin is None
    # No verdict outside the range: Pass is None, never a truthy string.
    assert pipe.propagationBucklingCheckPass is None
    assert "outside" in pipe.propagationBucklingCheckStatus


def test_propagation_buckling_status_inside_range():
    pipe = make_pipe(external=0.5, minimumInternal=0)
    pipe.propagationBuckling(WALL, "Seamless")
    assert pipe.propagationBucklingCheckPass is True
    assert pipe.propagationBucklingCheckStatus == "checked"


@pytest.mark.parametrize("pipe_condition", ["Cold", "Hot"])
def test_pipe_condition_is_ignored(pipe_condition):
    # pipeCondition is deprecated and ignored: both values give the 150 C
    # result. Figure 2 de-rating 50 MPa = 7.251887 ksi; fy = (65 - 7.251887) x
    # 0.96 = 55.438189, fu = (77 - 7.251887) x 0.96 = 66.958189 ksi (eq. 5.4,
    # 5.5); alpha_c = 0.6 + 0.4 x 66.958189 / 55.438189 = 1.083120;
    # Mp = 414.185 kN.m; (1.449 x 349 / (1.083120 x 414.185))^2 = 1.270706.
    pipe = make_pipe(internal=0, external=0)
    pipe.temperatureDeratingValues(150)
    pipe.updateStrengthValues()
    set_loads(pipe, moment={"functional": 349 / 1.2}, tension={})
    pipe.pressureContainmentResistance(WALL)
    pipe.localBucklingCombinedLoadingLoadControlled(
        WALL, "Seamless", "operation", pipeCondition=pipe_condition
    )
    assert 1 - pipe.localBucklingCombinedLoadingLoadControlledCheckMargin == pytest.approx(
        1.270706, rel=1e-6
    )


# Fourth follow-up: one strength basis for every path ------------------------------
# DNV-OS-F101 (Oct 2013) Sec. 5 C302 to C304, eq. 5.4 and 5.5: fy and fu are
# de-rated for temperature whatever pipeCondition says. The de-rating values
# come from temperatureDeratingValues (Figure 2, C-Mn). At 150 C: 50 MPa =
# 7.251887 ksi; fy = 55.438189, fu = 66.958189 ksi.


def hot_cold_pipe(temperature, **load_pressure):
    pipe = make_pipe(**load_pressure)
    pipe.temperatureDeratingValues(temperature)
    pipe.updateStrengthValues()
    return pipe


@pytest.mark.parametrize("temperature, pb", [(150, 5.566479), (20, 6.265506)])
def test_cold_pipe_pressure_containment_follows_temperature(temperature, pb):
    # Eq. 5.8, 5.9: 2 x 0.5 / 11.5 x fy x 2 / sqrt(3), fy = 55.438189 or 62.4 ksi.
    pipe = hot_cold_pipe(temperature)
    assert pipe.pressureContainmentResistance(WALL) == pytest.approx(pb, rel=1e-6)


@pytest.mark.parametrize("temperature, interaction", [(150, 1.270706), (20, 1.020382)])
def test_cold_pipe_bending_follows_temperature(temperature, interaction):
    # 150 C: alpha_c = 0.6 + 0.4 x 66.958189 / 55.438189 = 1.083120,
    # Mp = 414.185 kN.m, (1.449 x 349 / (1.083120 x 414.185))^2 = 1.270706.
    # 20 C: unchanged from the cold case, 1.020382.
    pipe = hot_cold_pipe(temperature, internal=0, external=0)
    set_loads(pipe, moment={"functional": 349 / 1.2}, tension={})
    pipe.pressureContainmentResistance(WALL)
    pipe.localBucklingCombinedLoadingLoadControlled(WALL, "Seamless", "operation")
    assert 1 - pipe.localBucklingCombinedLoadingLoadControlledCheckMargin == pytest.approx(
        interaction, rel=1e-6
    )


@pytest.mark.parametrize("temperature, ppr", [(150, 0.687621), (20, 0.773971)])
def test_cold_pipe_propagation_follows_temperature(temperature, ppr):
    # Eq. 5.16: 35 x fy x 1.00 x (0.5/12)^2.5 with fy = 55.438189 or 62.4 ksi.
    pipe = hot_cold_pipe(temperature, external=0.5, minimumInternal=0)
    pipe.propagationBuckling(WALL, "Seamless")
    assert pipe.propagationPressure == pytest.approx(ppr, rel=1e-6)


def test_hot_propagation_flips_to_fail():
    # Eq. 5.15 at 150 C (Figure 2 de-rating): RHS = 0.687621 / (1.26 x 1.15)
    # = 0.474548 ksi < 0.5 ksi; margin (0.474548 - 0.5) / 0.474548 = -0.053633.
    # With the former 1.14 - T/850 curve the margin was +0.049833 (pass).
    pipe = hot_cold_pipe(150, external=0.5, minimumInternal=0)
    pipe.propagationBuckling(WALL, "Seamless")
    assert pipe.propagationBucklingCheckMargin == pytest.approx(-0.053633, rel=1e-4)
    assert pipe.propagationBucklingCheckPass is False


def test_propagation_buckling_fallback_without_update():
    # No updateStrengthValues: collapse and eq. 5.16 use fy = SMYS x alpha_U
    # = 62.4 ksi: 35 x 62.4 x 1.00 x (0.5/12)^2.5 = 0.773971 ksi.
    pipe = rp.DNVOSF101Pipe(12, 0.5)
    pipe.updateOvality()
    pipe.propagationBuckling(0.5, "Seamless")
    assert pipe.propagationPressure == pytest.approx(0.773971, rel=1e-6)


def test_characteristic_strength_fallback_without_update():
    # No updateStrengthValues: fy = SMYS x alpha_U = 62.4 ksi, fu = 73.92 ksi,
    # pb = 2 x 0.5 / 11.5 x 62.4 x 2 / sqrt(3) = 6.265506 ksi.
    pipe = rp.DNVOSF101Pipe(12, 0.5)
    assert pipe.pressureContainmentResistance(0.5) == pytest.approx(6.265506, rel=1e-6)


# Temperature de-rating, DNV-OS-F101 (Oct 2013) Sec. 5 C304 and Figure 2 -----------
# C-Mn yield de-rating read from the Figure 2 chart (public text,
# PDF page 70, Sec. 5 page 70), reading precision +/-2 MPa: 0 MPa up to 50 C,
# 30 MPa at 100 C, 50 MPa at 150 C, 70 MPa at 200 C, linear between points.
# The chart groups 13Cr with C-Mn, but the module refuses 13Cr (C304 guidance
# note 2: testing normally required).
# 1 ksi = 6.894757 MPa. Guidance note: the yield de-rating is applied to fu.


@pytest.mark.parametrize("temperature, derating_ksi, pb", [
    (50, 0.0, 6.265506),         # 0 MPa
    (100, 4.351132, 5.846089),   # 30 MPa
    (120, 5.511434, 5.734245),   # 30 + 20 x 20/50 = 38 MPa
    (150, 7.251887, 5.566479),   # 50 MPa
])
def test_c_mn_derating_from_figure_2(temperature, derating_ksi, pb):
    # fy = (65 - derating) x 0.96; pb = 2 x 0.5 / 11.5 x fy x 2 / sqrt(3).
    pipe = make_pipe()
    pipe.temperatureDeratingValues(temperature)
    pipe.updateStrengthValues()
    assert pipe.fy_temp == pytest.approx(derating_ksi, rel=1e-6, abs=1e-12)
    assert pipe.fu_temp == pipe.fy_temp
    assert pipe.pressureContainmentResistance(WALL) == pytest.approx(pb, rel=1e-6)


def test_derating_above_figure_2_range_raises():
    pipe = make_pipe()
    pipe.temperatureDeratingValues(200)  # last chart point, 70 MPa
    assert pipe.fy_temp == pytest.approx(70 / 6.894757293168361)
    with pytest.raises(ValueError, match="200"):
        pipe.temperatureDeratingValues(201)


@pytest.mark.parametrize("material", ["22Cr", "25Cr", "13Cr"])
def test_derating_only_for_c_mn(material):
    with pytest.raises(ValueError, match="C-Mn"):
        make_pipe().temperatureDeratingValues(100, material=material)


# D/t applicability warnings, DNV-OS-F101 (Oct 2013) Sec. 5 D605 and D607:
# load controlled 15 <= D/t2 <= 45; D608 and D609: displacement controlled
# D/t2 <= 45 for pi >= pe and D/t2 < 45 for pmin < pe.
DT_WARNING = "D/t ratio outside of code limits"


@pytest.mark.parametrize("d_over_t, warns", [(14, True), (15, False), (24, False),
                                             (45, False), (46, True)])
def test_load_controlled_d_over_t_warning(d_over_t, warns, caplog):
    thickness = OD / d_over_t
    pipe = make_pipe(internal=0, external=0)
    set_loads(pipe, moment={"functional": 10.0}, tension={})
    pipe.pressureContainmentResistance(thickness)
    with caplog.at_level(logging.CRITICAL):
        pipe.localBucklingCombinedLoadingLoadControlled(thickness, "Seamless", "operation")
    assert (DT_WARNING in caplog.text) is warns
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckApplicable is (not warns)
    assert (pipe.localBucklingCombinedLoadingLoadControlledCheckPass is None) is warns
    assert (pipe.localBucklingCombinedLoadingLoadControlledCheckMargin is None) is warns


@pytest.mark.parametrize("d_over_t, external, warns", [
    (24, 0, False), (45, 0, False), (46, 0, True),   # pi >= pe: D/t2 <= 45
    (45, 0.5, True), (44, 0.5, False),              # pmin < pe: D/t2 < 45
])
def test_displacement_controlled_d_over_t_warning(d_over_t, external, warns, caplog):
    thickness = OD / d_over_t
    pipe = make_pipe(internal=0, minimumInternal=0, external=external)
    set_loads(pipe, strain={"functional": 0.001})
    pipe.pressureContainmentResistance(thickness)
    with caplog.at_level(logging.CRITICAL):
        pipe.localBucklingCombinedLoadingDisplacementControlled(thickness, "Seamless", "operation")
    assert (DT_WARNING in caplog.text) is warns
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckApplicable is (not warns)
    assert (pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is None) is warns
    assert (pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin is None) is warns


def test_temperature_change_withholds_burst_resistance_until_rechecked():
    pipe = rp.DNVOSF101Pipe(42, 0.625)
    pipe.updateThicknessFabricationTolerance(0.1)
    pipe.updateCorrosionAllowance(0.2)
    pipe.DNVThickness()
    pipe.temperatureDeratingValues(25)
    pipe.updateStrengthValues()
    pipe.pressureContainment("installation")
    assert pipe.burstResistance == pytest.approx(1.824134521389)
    pipe.temperatureDeratingValues(150)
    assert pipe.burstResistance is None
    # Eq. 5.8 with t1 = 0.525 in and the assumed 50 MPa reduction.
    assert pipe._burstResistance(pipe.thickness1["installation"]) == pytest.approx(1.620620410391)
    assert pipe.burstResistance is None
    pipe.pressureContainment("installation")
    assert pipe.burstResistance == pytest.approx(1.620620410391)


@pytest.mark.parametrize("history", ["fresh", "re-derated", "different thickness"])
@pytest.mark.parametrize("control, margin", [
    ("Load", 0.990096503487), ("Displacement", 0.884016030404),
])
def test_current_burst_used_by_combined_checks(control, margin, history):
    pipe = make_pipe(internal=1, minimumInternal=1, external=0)
    set_loads(pipe, moment={}, tension={}, strain={"functional": 0.001})
    if history == "re-derated":
        pipe.pressureContainment("installation")
    pipe.temperatureDeratingValues(150)
    pipe.updateStrengthValues()
    if history == "different thickness":
        pipe.pressureContainmentResistance(0.3)
    check = f"localBucklingCombinedLoading{control}Controlled"
    getattr(pipe, check)(WALL, "Seamless", "installation")
    assert getattr(pipe, check + "CheckMargin") == pytest.approx(margin, abs=1e-10)
    assert getattr(pipe, check + "CheckPass") is True
    assert getattr(pipe, check + "CheckApplicable") is True


@pytest.mark.parametrize("override, fy, fu", [
    ({"specifiedMinimumTensileStrength": 70}, 62.4, 67.2),
    ({"specifiedMinimumYieldStrength": 60}, 57.6, 73.92),
])
def test_independent_strength_overrides(override, fy, fu):
    pipe = make_pipe()
    pipe.updateStrengthValues(**override)
    assert pipe.minimumYieldStrength == pytest.approx(fy)
    assert pipe.minimumTensileStrength == pytest.approx(fu)


def test_displacement_external_pressure_withholds_and_restores_verdict(caplog):
    pipe = rp.DNVOSF101Pipe(12, 0.2)
    pipe.updateThicknessFabricationTolerance(0)
    pipe.updateCorrosionAllowance(0)
    pipe.updateOvality()
    pipe.DNVThickness()
    pipe.temperatureDeratingValues(20)
    pipe.updateStrengthValues()
    pressures = pipe.Parameters.loadPressure
    pressures.internal = pressures.minimumInternal = 0
    pressures.external = 0.05
    set_loads(pipe, strain={})
    # At D/t = 24, 1 - 1.449 * 0.05 / 2.5441434774 = +0.9715228325.
    for wall, expected in [(0.5, 0.971522832480), (0.2, None), (0.5, 0.971522832480)]:
        pipe.localBucklingCombinedLoadingDisplacementControlled(wall, "Seamless", "installation")
        if expected is None:
            assert DT_WARNING in caplog.text
            assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin is None
            assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is None
            assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckApplicable is False
        else:
            margin = pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin
            assert margin == pytest.approx(expected, abs=1e-10)
            assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is True
            assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckApplicable is True


@pytest.mark.parametrize("sign", [1, -1])
@pytest.mark.parametrize("moment, tension_component, pressure, ratios, governing", [
    ({"environmental": 150}, "functional", 0.1,
     (0.430789419278, 0.326355620665, 0.394890301005, 0.326355620665), (195, 1980)),
    ({"functional": 400, "environmental": -340}, "environmental", 0,
     (0.251293827912, 0.251293827912, 0.466688537551, 0.466688537551), (242, 1260)),
])
def test_axial_applicability_includes_every_pair(
    moment, tension_component, pressure, ratios, governing, sign, caplog
):
    pipe = make_pipe(internal=pressure, minimumInternal=0, external=0)
    pipe.temperatureDeratingValues(20)
    pipe.updateStrengthValues()
    pipe.pressureContainment("installation")
    set_loads(pipe, moment=moment, tension={tension_component: sign * 1800}, strain={})
    pipe.localBucklingCombinedLoadingLoadControlled(WALL, "Seamless", "installation")
    assert pipe.plasticTensionCapacity == pytest.approx(1127.203444108018)
    sp = pipe.plasticTensionCapacity * KIP_TO_KN
    assert sp == pytest.approx(5014.050724877365)
    forces = pipe._designLoadEffects("effectiveTension", "ULS", 1.0)
    assert [abs(force) / sp for force in forces] == pytest.approx(ratios)
    assert (pipe.Msd, pipe.Ssd) == pytest.approx((governing[0], sign * governing[1]))
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckMargin is None
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is None
    assert pipe.localBucklingCombinedLoadingLoadControlledCheckApplicable is False
    assert f"{max(ratios):.6f}" in caplog.text


def test_axial_limit_excludes_equality_and_restores_verdict():
    pipe = make_pipe(internal=0, external=0)
    pipe.Parameters.defaults.units = {"loadBendingMoment": "kip-in", "loadEffectiveTension": "kip"}
    pipe.pressureContainment("installation")
    # FLS has unit load factors. Use the section force in kip to exercise exact equality.
    sp = FY * math.pi * (OD - WALL) * WALL
    for ratio in (0.399, 0.4, 0.399):
        set_loads(pipe, moment={}, tension={"functional": -ratio * sp})
        pipe.localBucklingCombinedLoadingLoadControlled(
            WALL, "Seamless", "installation", limitState="FLS"
        )
        applicable = ratio < 0.4
        assert pipe.localBucklingCombinedLoadingLoadControlledCheckApplicable is applicable
        assert pipe.localBucklingCombinedLoadingLoadControlledCheckPass is (True if applicable else None)
        assert (pipe.localBucklingCombinedLoadingLoadControlledCheckMargin is None) is (not applicable)


@pytest.mark.parametrize("wall, external", [(0.5, 1.5), (0.4, 0.8642076593087292)])
def test_displacement_withholds_margin_for_nonpositive_strain_capacity(wall, external, caplog):
    # D608 Eq. 5.30 pressure multiplier = 1 - 5.75 * pe / pb with pmin = 0.
    # At t = 0.5, ec = -0.0063245453. At t = 0.4, pe = pb / 5.75 gives ec = 0.
    pipe = make_pipe(internal=2, minimumInternal=0, external=external)
    set_loads(pipe, strain={"functional": 0.001})
    pipe.localBucklingCombinedLoadingDisplacementControlled(wall, "Seamless", "installation")
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin is None
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is None
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckApplicable is False
    assert "nonpositive strain capacity" in caplog.text
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCriterion is None


# #4636 item 2 ---------------------------------------------------------------------
# DNV-OS-F101 (August 2012) Table 4-4, footnote 1 to the functional-load column
# (Sec.4, page 61): "If the functional load effect reduces the combined load
# effects, gammaF shall be taken as 1/1.1." The October 2013 edition cited by
# the module was not opened; the August 2012 text was read for this change.


def test_favourable_functional_factor_is_one_over_1_1_under_combination_a():
    # Functional moment -100 kN.m against environmental +600 kN.m, gamma_c 1.0.
    # a, unfavourable: -100 x 1.2   + 600 x 0.7 = 300.000
    # a, favourable:   -100 / 1.1   + 600 x 0.7 = 329.090909 (was -100/1.2 + 420 = 336.666667)
    # b, unfavourable: -100 x 1.1   + 600 x 1.3 = 670.000
    # b, favourable:   -100 / 1.1   + 600 x 1.3 = 689.090909
    pipe = make_pipe(internal=0, external=0)
    set_loads(pipe, moment={"functional": -100.0, "environmental": 600.0}, tension={})
    effects = pipe._designLoadEffects("bendingMoment", "ULS", 1.0)
    assert effects == pytest.approx([300.0, 329.090909, 670.0, 689.090909], rel=1e-8)


@pytest.mark.parametrize("state", ["FLS", "ALS"])
def test_other_limit_states_keep_their_own_functional_factor(state):
    # Combinations c and d (gamma_F 1.0) are outside the #4636 ruling: unchanged.
    pipe = make_pipe(internal=0, external=0)
    set_loads(pipe, moment={"functional": -100.0, "environmental": 600.0}, tension={})
    assert pipe._designLoadEffects("bendingMoment", state, 1.0) == pytest.approx([500.0, 500.0])


# #5704: DNV-OS-F101 (Jan 2000, amended Oct 2005) Table 5-8 (p. 39) gives two
# gamma_eps rows. The ini holds 2.0/2.5/3.3 (pipe with supplementary
# requirement U); pipe without U takes 2.1/2.6/3.5. The caller may pass the
# factor; the ini row stays the default.
@pytest.mark.parametrize("safety_class, gamma", [("low", 2.1), ("medium", 2.6), ("high", 3.5)])
def test_gamma_epsilon_row_without_supplementary_u(safety_class, gamma):
    pressure, strain = 1, 0.001
    pb = 2 * WALL / (OD - WALL) * FY * 2 / math.sqrt(3)
    ec = 0.78 * (WALL / OD - 0.01) * (1 + 5.75 * pressure / pb) * 0.92**-1.5 * 0.60
    assert rp.GAMMA_EPSILON_2005_WITHOUT_U[safety_class] == gamma
    pipe = make_pipe(internal=pressure, minimumInternal=pressure, external=0)
    set_loads(pipe, moment={}, tension={}, strain={"functional": strain})
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        WALL, "Seamless", "operation", safetyClass=safety_class,
        gammaEpsilon=rp.GAMMA_EPSILON_2005_WITHOUT_U[safety_class],
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        1 - 1.2 * strain * gamma / ec
    )


@pytest.mark.parametrize(
    "gamma", [np.int32(3), np.float64(3.5), 3, np.int64(2), np.uint8(3), np.float32(2.5)]
)
def test_gamma_epsilon_accepts_numpy_and_int(gamma):
    pressure, strain = 1, 0.001
    pb = 2 * WALL / (OD - WALL) * FY * 2 / math.sqrt(3)
    ec = 0.78 * (WALL / OD - 0.01) * (1 + 5.75 * pressure / pb) * 0.92**-1.5 * 0.60
    pipe = make_pipe(internal=pressure, minimumInternal=pressure, external=0)
    set_loads(pipe, moment={}, tension={}, strain={"functional": strain})
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        WALL, "Seamless", "operation", gammaEpsilon=gamma
    )
    margin = pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin
    assert isinstance(margin, float)
    assert margin == pytest.approx(1 - 1.2 * strain * float(gamma) / ec)


def test_gamma_epsilon_external_branch_uses_caller_factor():
    pipe = make_pipe(internal=0, minimumInternal=0.5)
    pipe.collapse(WALL, "Seamless")
    pipe.Parameters.loadPressure.external = 0.5 + 0.2 * pipe.collapsePressure
    set_loads(pipe, strain={"functional": 0.001})
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        WALL, "Seamless", "operation", gammaEpsilon=3.5
    )
    ec = 0.78 * (WALL / OD - 0.01) * 0.92**-1.5 * 0.60
    interaction = (1.2 * 0.001 * 3.5 / ec)**0.8 + 1.15 * 1.26 * 0.2
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        1 - interaction
    )


@pytest.mark.parametrize(
    "gamma",
    [
        float("nan"), float("inf"), 0, -2.5, True, "2.6", None,
        # Review round 2: each converted to 1.0 and turned a fail into a pass.
        np.bool_(True), b"1", np.complex128(1 + 4j),
        # After-merge read of #6034: np.timedelta64 subclasses
        # np.signedinteger, so it passed as numbers.Real. 1 ns converted to
        # 1.0 and turned a fail into a pass; the same duration as 1000 ps
        # converted to 1000.0. NaT raised TypeError, not ValueError.
        np.timedelta64(1, "ns"), np.timedelta64(1000, "ps"), np.timedelta64("NaT"),
        np.datetime64(1, "ns"),
        np.float64("nan"), np.float32("-inf"),
    ],
)
def test_gamma_epsilon_refuses_invalid_factor(gamma):
    if gamma is None:  # None keeps the ini row: 3.3 for the high class.
        pipe = make_pipe(internal=1, minimumInternal=1, external=0)
        set_loads(pipe, moment={}, tension={}, strain={"functional": 0.001})
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            WALL, "Seamless", "operation", gammaEpsilon=None
        )
        pb = 2 * WALL / (OD - WALL) * FY * 2 / math.sqrt(3)
        ec = 0.78 * (WALL / OD - 0.01) * (1 + 5.75 / pb) * 0.92**-1.5 * 0.60
        assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
            1 - 1.2 * 0.001 * 3.3 / ec
        )
        return
    pipe = make_pipe(internal=1, minimumInternal=1, external=0)
    set_loads(pipe, moment={}, tension={}, strain={"functional": 0.001})
    with pytest.raises(ValueError, match="gammaEpsilon must be a finite number > 0"):
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            WALL, "Seamless", "operation", gammaEpsilon=gamma
        )


# After-merge read of #6034: a duration is not a resistance factor. At
# functional strain 0.005 the external-pressure branch (eq. 5.31) fails with
# the ini factor 3.3 (margin -0.43057234) and passed with 1 ns read as 1.0
# (margin +0.27127751). It must raise instead.
@pytest.mark.parametrize("gamma", [np.timedelta64(1, "ns"), np.timedelta64(1000, "ps")])
def test_gamma_epsilon_external_branch_refuses_duration(gamma):
    pipe = make_pipe(internal=0, minimumInternal=0.5)
    pipe.collapse(WALL, "Seamless")
    pipe.Parameters.loadPressure.external = 0.5 + 0.2 * pipe.collapsePressure
    set_loads(pipe, strain={"functional": 0.005})
    with pytest.raises(ValueError, match="gammaEpsilon must be a finite number > 0"):
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            WALL, "Seamless", "operation", gammaEpsilon=gamma
        )


def test_gamma_epsilon_external_branch_default_fails_at_strain_0_005():
    # Hand check: ec = 0.78 * (0.5/12 - 0.01) * 0.60 / 0.92**1.5 = 0.0167944762;
    # (1.2 * 0.005 * 3.3 / ec)**0.8 = 1.14077234; + 1.15 * 1.26 * 0.2 = 0.2898;
    # margin = 1 - 1.43057234 = -0.43057234.
    pipe = make_pipe(internal=0, minimumInternal=0.5)
    pipe.collapse(WALL, "Seamless")
    pipe.Parameters.loadPressure.external = 0.5 + 0.2 * pipe.collapsePressure
    set_loads(pipe, strain={"functional": 0.005})
    pipe.localBucklingCombinedLoadingDisplacementControlled(WALL, "Seamless", "operation")
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin == pytest.approx(
        -0.43057234, abs=1e-8
    )
    assert pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass is False
