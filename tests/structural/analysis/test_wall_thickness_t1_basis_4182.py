"""Pressure-containment wall t1 against the held DNV editions, and the F201 riser example inputs (#4182).

DNV-OS-F101 (October 2013), Sec.5 Table 5-6, p. 71: in operation t1 = t - t_fab - t_corr.
DNV-OS-F201 (October 2010), Sec.5 C202, Eq. (5.5), p. 29: t1 = t_nom - t_fab - t_corr; Sec.5 D203 guidance note,
p. 32: with the negative fabrication tolerance as a percentage of nominal wall, t_nom = (t1 + t_corr) / (1 - %t_fab),
that is t1 = t_nom (1 - %t_fab) - t_corr: the tolerance is taken on the whole nominal wall, allowance included.
DNV-OS-F101 (October 2013), Sec.7 Table 7-18, p. 131: seamless pipe 10.0 <= t < 25.0 mm has a tolerance of +-0.125 t.
The current editions (DNV-ST-F101, DNV-ST-F201) are not held; this checks the held editions only.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.structural.analysis.wall_thickness import FabricationType, PipeGeometry, PipeMaterial

EXAMPLE = Path(__file__).resolve().parents[3] / "examples" / "workflows" / "riser-screening-f201" / "input.yml"


def test_t1_is_nominal_less_percentage_tolerance_less_allowance():
    # 21 in riser, t = 22.225 mm, 3 mm allowance, 12.5 %: t1 = 22.225 x 0.875 - 3 = 19.446875 - 3 = 16.446875 mm.
    # The other form, (t - c)(1 - f) = 19.225 x 0.875 = 16.821875 mm, is 2.3 % thicker and is not the DNV form.
    g = PipeGeometry(0.5334, 0.022225, corrosion_allowance=0.003, fabrication_tolerance=0.125)
    assert g.t1 == pytest.approx(0.016446875, rel=1e-12)
    # F201 D203 inverse returns the nominal wall.
    assert (g.t1 + 0.003) / (1 - 0.125) == pytest.approx(0.022225, rel=1e-12)
    assert g.t2 == pytest.approx(0.019225, rel=1e-12)


def test_f201_example_states_the_seamless_tolerance_it_uses():
    cfg = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))["riser_screening"]
    geometry, material = cfg["geometry"], cfg["material"]
    assert geometry["fabrication_tolerance"] == 0.125
    assert PipeMaterial.from_config(material).fabrication_type is FabricationType.SEAMLESS
    # Table 7-18 band for seamless pipe: 10.0 <= 22.225 < 25.0 mm, so +-0.125 t.
    assert 10.0 <= geometry["wall_thickness"] * 1000 < 25.0
    assert PipeGeometry(**geometry).t1 == pytest.approx(0.016446875, rel=1e-12)
