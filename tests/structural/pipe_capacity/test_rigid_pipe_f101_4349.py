"""Regressions for the legacy DNV-OS-F101 ``RigidPipe`` checks (#4349 follow-up).

Comparators are hand calculations from DNV-OS-F101 (Oct 2013), not the code
under test, with values from the module's own ``DNV-OS-F101.ini``:

* eq. 5.16 propagation pressure with the characteristic yield strength of
  eq. 5.4, fy = (SMYS - fy,temp) x alpha_U (Table 5-4), for cold pipe;
* Table 4-4: load combination b (gamma_F 1.1, gamma_E 1.3) is checked with
  combination a (gamma_F 1.2, gamma_E 0.7), and a favourable functional load
  takes gamma_F = 1/1.1 (footnote 1) in either combination.
"""

import importlib
import importlib.util
import math
import sys
from pathlib import Path

import pytest

OD = 12.0  # in
WALL = 0.5  # in

PIPE_CAPACITY = (
    Path(importlib.util.find_spec("digitalmodel").origin).parent
    / "structural"
    / "pipe_capacity"
)
INI = PIPE_CAPACITY / "custom" / "DNV_OS_F101" / "DNV-OS-F101.ini"


def _is_custom(name):
    return name == "custom" or name.startswith("custom.")


@pytest.fixture(scope="module")
def rp():
    """The legacy module, imported through its ``custom`` script layout."""
    saved_modules = {k: v for k, v in sys.modules.items() if _is_custom(k)}
    for name in saved_modules:
        del sys.modules[name]
    saved_path = list(sys.path)
    sys.path.insert(0, str(PIPE_CAPACITY))
    try:
        module = importlib.import_module("custom.DNV_OS_F101.RigidPipe")
        manager = importlib.import_module("custom.DNV_OS_F101.ConfigurationManager")
    finally:
        sys.path[:] = saved_path
    module.configuration_manager = manager.ConfigurationManager(str(INI))
    yield module
    for name in [k for k in sys.modules if _is_custom(k)]:
        del sys.modules[name]
    sys.modules.update(saved_modules)


def make_pipe(rp, **load_pressure):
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


def test_cold_propagation_pressure_uses_characteristic_yield(rp):
    pipe = make_pipe(rp)
    pipe.propagationBuckling(WALL, "Seamless", pipeCondition="Cold")

    # ppr = 35 fy alpha_fab (t/D)^2.5 with fy = (65 - 0) x 0.96 = 62.4 ksi and
    # alpha_fab = 0.96 (Seamless): 35 x 62.4 x 0.96 x (0.5/12)^2.5 = 0.7430 ksi.
    # SMYS in place of fy gives 0.7740 ksi, 4.2 % higher.
    expected = 35 * (65 * 0.96) * 0.96 * (WALL / OD) ** 2.5
    assert pipe.propagationPressure == pytest.approx(expected, rel=1e-12)
    assert pipe.propagationPressure == pytest.approx(0.743012, rel=1e-5)


def relative_design_strain(rp, strain):
    """Design strain of ``strain`` over that of a 0.001 functional strain.

    With no pressure, the displacement check gives (1 + margin) = k esd / ec,
    where ec and k do not depend on the strain components. The ratio of two
    cases is therefore esd / esd_ref, and esd_ref = 1.2 x 0.001 (combination a,
    adverse functional load, gamma_C = 1.0) governs every combination.
    """

    def scaled_strain(components):
        pipe = make_pipe(rp, internal=0.0, external=0.0, minimumInternal=0.0)
        pipe.Parameters.load.values["strain"] = {
            "functional": 0.0,
            "environmental": 0.0,
            "interference": 0.0,
            "accidental": 0.0,
            **components,
        }
        pipe.pressureContainmentResistance(WALL)
        pipe.localBucklingCombinedLoadingDisplacementControlled(
            WALL, "Seamless", "operation"
        )
        return 1 + pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin

    reference = scaled_strain({"functional": 0.001})
    assert math.isfinite(reference) and reference > 0
    return scaled_strain(strain) / reference


def test_displacement_check_includes_combination_b(rp):
    # Environmental strain only: combination a gives 0.7 x 0.001, combination b
    # gives 1.3 x 0.001 and governs. Ratio to 1.2 x 0.001 is 1.3 / 1.2.
    ratio = relative_design_strain(rp, {"environmental": 0.001})
    assert ratio == pytest.approx(1.3 / 1.2, rel=1e-12)


def test_displacement_check_favourable_functional_factor_is_one_over_1_1(rp):
    # F = -0.001 (favourable), E = 0.002, I = -0.003 with gamma_I 0.0 in
    # combination a and 1.1 in combination b. Candidates:
    #   a, gamma_F 1.2:   -0.0012    + 0.0014 = 0.000200
    #   a, gamma_F 1/1.1: -0.0009091 + 0.0014 = 0.000491  (governs)
    #   b, gamma_F 1.1:   -0.0011 + 0.0026 - 0.0033 = -0.0018
    #   b, gamma_F 1/1.1: -0.0009091 + 0.0026 - 0.0033 = -0.001609
    # Inverting combination a's own factor (1/1.2) would give 0.000567.
    ratio = relative_design_strain(
        rp, {"functional": -0.001, "environmental": 0.002, "interference": -0.003}
    )
    expected = (-0.001 / 1.1 + 0.7 * 0.002) / (1.2 * 0.001)
    assert ratio == pytest.approx(expected, rel=1e-12)
    assert ratio == pytest.approx(0.409091, rel=1e-5)
