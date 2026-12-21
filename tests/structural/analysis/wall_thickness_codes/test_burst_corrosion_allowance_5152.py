# ABOUTME: Burst routes of API RP 1111 and ASME B31.8 use the wall less corrosion allowance (#5152)
# ABOUTME: Pins the issue case (508 x 22.2 mm X65, 3 mm allowance) and the RP 1111 riser zone

"""Issue #5152 case: 508 mm x 22.2 mm, X65 (SMYS 450 MPa, SMTS 531 MPa), 3 mm
corrosion allowance.

Comparators (closed-form, from the code equations evaluated by hand in the
issue on the wall without the 3 mm allowance, t = 19.2 mm):

- API RP 1111 Sec. 4.3.1, D/t > 15: P_b = 0.90 (SMYS + SMTS) t / (D - t)
  = 34.68 MPa; design limit 0.90 x 0.80 x P_b = 24.97 MPa (pipeline) and
  0.75 x 0.80 x P_b = 20.81 MPa (riser and platform piping).
- ASME B31.8 Barlow, F = 0.72, E = T = 1: 2 S t F / D = 24.49 MPa.

Before the fix the routes used the nominal 22.2 mm wall and allowed 29.05 and
28.32 MPa (1.16 times the limits above).
"""

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
)
from digitalmodel.structural.analysis.wall_thickness_codes import CODE_REGISTRY

MPA = 1.0e6
P_INT = 20.0 * MPA  # any positive net pressure; allowable = P_INT / utilisation


def _geometry(corrosion_allowance=0.003):
    return PipeGeometry(
        outer_diameter=0.508,
        wall_thickness=0.0222,
        corrosion_allowance=corrosion_allowance,
    )


def _material():
    return PipeMaterial(grade="X65", smys=450e6, smts=531e6)


def _allowable(code, zone="pipeline", corrosion_allowance=0.003):
    import digitalmodel.structural.analysis.wall_thickness_codes  # noqa: F401

    strategy = CODE_REGISTRY[code](zone=zone)
    util, details = strategy._check_burst(
        _geometry(corrosion_allowance), _material(), DesignLoads(internal_pressure=P_INT)
    )
    return P_INT / util, details


class TestApiRp1111Burst:
    def test_pipeline_limit_uses_wall_without_allowance(self):
        allowable, details = _allowable(DesignCode.API_RP_1111)
        assert allowable / MPA == pytest.approx(24.97, abs=0.01)
        assert details["t"] == pytest.approx(0.0192)
        assert details["zone"] == "pipeline"
        assert details["f_d"] == pytest.approx(0.72)

    def test_no_allowance_keeps_nominal_wall_result(self):
        allowable, _ = _allowable(DesignCode.API_RP_1111, corrosion_allowance=0.0)
        assert allowable / MPA == pytest.approx(29.05, abs=0.01)

    def test_riser_zone_uses_0_60_of_burst(self):
        allowable, details = _allowable(DesignCode.API_RP_1111, zone="riser")
        assert details["f_d_hydrotest"] == pytest.approx(0.75)
        assert details["f_d"] == pytest.approx(0.60)
        assert allowable / MPA == pytest.approx(20.81, abs=0.01)

    def test_unknown_zone_is_refused(self):
        with pytest.raises(ValueError, match="zone"):
            CODE_REGISTRY[DesignCode.API_RP_1111](zone="platform")

    def test_analyzer_check_api_burst_matches_strategy(self):
        analyzer = WallThicknessAnalyzer(
            _geometry(), _material(), DesignLoads(internal_pressure=P_INT),
            DesignFactors(), code=DesignCode.API_RP_1111,
        )
        util, details = analyzer.check_api_burst()
        assert P_INT / util / MPA == pytest.approx(24.97, abs=0.01)

    def test_analyzer_riser_zone_reaches_perform_analysis(self):
        analyzer = WallThicknessAnalyzer(
            _geometry(), _material(), DesignLoads(internal_pressure=P_INT),
            DesignFactors(), code=DesignCode.API_RP_1111, zone="riser",
        )
        result = analyzer.perform_analysis()
        assert result.details["burst"]["zone"] == "riser"
        assert P_INT / result.checks["burst"] / MPA == pytest.approx(20.81, abs=0.01)


class TestAsmeB318Burst:
    def test_pipeline_limit_uses_wall_without_allowance(self):
        allowable, details = _allowable(DesignCode.ASME_B31_8)
        assert allowable / MPA == pytest.approx(24.49, abs=0.01)
        assert details["t"] == pytest.approx(0.0192)
        assert details["t_nominal"] == pytest.approx(0.0222)

    def test_riser_zone_is_refused_as_not_established(self):
        with pytest.raises(ValueError, match="not established"):
            CODE_REGISTRY[DesignCode.ASME_B31_8](zone="riser")


def test_zone_refused_for_code_without_zone():
    analyzer = WallThicknessAnalyzer(
        _geometry(), _material(), DesignLoads(internal_pressure=P_INT),
        DesignFactors(), code=DesignCode.ASME_B31_4, zone="riser",
    )
    with pytest.raises(ValueError, match="only 'pipeline'"):
        analyzer.perform_analysis()
