"""t1 agrees across the structural and subsea modules; F201 riser example burst governs (#4182).

Basis (held editions; DNV-ST-F101 and DNV-ST-F201 are not held):
DNV-OS-F101 (October 2013) Sec.5 C401 Table 5-6, p. 71, and Sec.13 D300 Eq. (13.1), p. 209;
DNV-OS-F201 (October 2010) Sec.5 C202 Eq. (5.5), p. 29. For a percentage tolerance f on the
nominal wall: t1 = t (1 - f) - c. The t1 pin itself is in test_wall_thickness_t1_basis_4182.py.
"""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.structural.analysis.wall_thickness import PipeGeometry
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.riser.riser_case_screening import run_riser_screening

EXAMPLE = (
    Path(__file__).resolve().parents[3]
    / "examples" / "workflows" / "riser-screening-f201" / "input.yml"
)


def test_structural_and_subsea_burst_use_the_same_t1():
    """Both modules compute p_b on the same t1.

    D = 323.9 mm, t = 20.000 mm, f = 12.5 %, c = 3.000 mm, SMYS 450, SMTS 535 MPa.
    t1   = 20.000 x 0.875 - 3.000 = 14.500 mm (the (t - c)(1 - f) form gave 14.875 mm)
    f_cb = min(450 x 0.96, 535 x 0.96 / 1.15) = min(432.000, 446.609) = 432.000 MPa
    p_b  = 2 x 14.5 / (323.9 - 14.5) x 2 / sqrt(3) x 432.0
         = 0.0937298 x 1.1547005 x 432.0 = 46.755 MPa
    """
    g = PipeGeometry(0.3239, 0.020, corrosion_allowance=0.003, fabrication_tolerance=0.125)
    assert g.t1 == pytest.approx(0.0145, abs=1e-12)
    mat = pp.PipeMaterial("X65", 450.0, 535.0)
    p_b = pp.dnv_burst_resistance(0.3239, 0.020, mat, t_fab_neg=12.5, t_corr=0.003)
    from_geometry = 2 * g.t1 / (0.3239 - g.t1) * 2 / math.sqrt(3) * 432.0
    assert p_b == pytest.approx(from_geometry, rel=1e-12)
    assert p_b == pytest.approx(46.755, abs=5e-4)


def test_riser_example_survival_burst_governs(tmp_path):
    """Survival case of the F201 riser screening example, hand check.

    D = 533.400 mm, t = 22.225 mm, f = 12.5 %, c = 3.000 mm
    t1   = 22.225 x 0.875 - 3.000 = 16.446875 mm
    f_cb = min(552 x 0.96, 621 x 0.96 / 1.15) = min(529.92, 518.40) = 518.40 MPa
    p_b  = 2 x 16.446875 / (533.4 - 16.446875) x 2 / sqrt(3) x 518.40 = 38.0887 MPa
    p_b,design = 38.0887 / (1.15 x 1.138) = 29.1043 MPa
    utilisation = (38.0 - 12.0) / 29.1043 = 0.8933, above combined 0.8746,
    so burst governs. The (t - c)(1 - f) form (t1 16.821875 mm) gave 0.8728.
    """
    cfg = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    cfg["riser_screening"]["output_dir"] = str(tmp_path)
    result = run_riser_screening(cfg)["riser_screening"]["result"]
    assert result["governing_case"] == "survival_1000yr"
    assert result["governing_check"] == "pressure_containment"
    survival = result["cases"][0]
    burst = survival["details"]["pressure_containment"]
    assert burst["t1"] == pytest.approx(0.016446875, abs=1e-12)
    assert burst["p_b"] == pytest.approx(38.0887e6, rel=1e-5)
    assert survival["checks"]["pressure_containment"] == pytest.approx(0.8933, abs=5e-5)
    assert survival["checks"]["combined"] == pytest.approx(0.8746, abs=5e-5)
