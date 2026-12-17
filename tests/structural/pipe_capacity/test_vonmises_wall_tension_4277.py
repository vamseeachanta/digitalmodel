"""Legacy VonMises_Pipe effective/wall tension conversion (#4277 item 24).

Closed-end equilibrium gives T_wall = T_eff + P_i*A_i - P_o*A_o with
A = pi*D**2/4. Pressures are psi, diameters inches and tensions are entered
in kN, so every term is converted to lbf before it is combined.
"""

import importlib
import math

import pytest

MODULES = [
    "digitalmodel.structural.pipe_capacity.custom.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.common.PipeCapacity",
    "digitalmodel.asset_integrity.custom.PipeCapacity",
]

LBF_PER_KN = 1000.0 / 4.4482216152605


class _Cfg(dict):
    """Mapping with the ``equivalent_pipe`` attribute the class reads."""

    equivalent_pipe = {"section_properties": {"pipe": {}}}


def _cfg(p_i, p_o, d_i, d_o, effective_tension, axial_force):
    return _Cfg({
        "Outer_Pipe": {
            "Geometry": {"Nominal_OD": d_o, "Nominal_ID": d_i, "Design_WT": (d_o - d_i) / 2},
        },
        "Design": [{
            "InternalPressure": {"Outer_Pipe": p_i},
            "ExternalPressure": {"Outer_Pipe": p_o},
            "BendingMoment": 0,
            "EffectiveTension": effective_tension,
            "AxialForce": axial_force,
        }],
    })


def _init(module_name, cfg):
    cls = importlib.import_module(module_name).VonMises_Pipe
    vm = cls.__new__(cls)  # get_stress() needs the legacy sizing chain
    vm.cfg = cfg
    vm.init_calculate_required_properties("Outer_Pipe", 0)
    return vm


@pytest.mark.parametrize("module_name", MODULES)
def test_effective_to_wall_tension_adds_bore_end_thrust(module_name):
    # Audit case: pi = 1000 psi, ID 8 in, pe = Teff = 0 gives 50,265.48 lbf.
    vm = _init(module_name, _cfg(1000.0, 0.0, 8.0, 8.5, 0.0, None))
    assert vm.T == pytest.approx(16000.0 * math.pi, rel=1e-12)
    assert vm.T == pytest.approx(50265.48, abs=0.01)


@pytest.mark.parametrize("module_name", MODULES)
def test_wall_to_effective_tension_uses_areas_and_one_force_unit(module_name):
    # 100 kN wall tension, pi/pe = 1000/500 psi, ID/OD = 8/9 in:
    # 22,480.894 - 1000*16*pi + 500*20.25*pi = 4,024.037 lbf.
    vm = _init(module_name, _cfg(1000.0, 500.0, 8.0, 9.0, None, 100.0))
    assert vm.T == pytest.approx(100.0 * LBF_PER_KN, rel=1e-9)
    expected = 100.0 * LBF_PER_KN - 1000.0 * 16.0 * math.pi + 500.0 * 20.25 * math.pi
    assert vm.T_eff == pytest.approx(expected, rel=1e-9)
    assert vm.T_eff == pytest.approx(4024.037, abs=0.001)


@pytest.mark.parametrize("module_name", MODULES)
def test_forward_and_inverse_conversions_round_trip(module_name):
    forward = _init(module_name, _cfg(1000.0, 500.0, 8.0, 9.0, 50.0, None))
    wall_kn = forward.T / LBF_PER_KN
    inverse = _init(module_name, _cfg(1000.0, 500.0, 8.0, 9.0, None, wall_kn))
    assert inverse.T_eff == pytest.approx(50.0 * LBF_PER_KN, rel=1e-9)
