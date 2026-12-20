"""Exact-limit verdicts of the pipeline pressure and wall thickness checks."""

import pytest

from digitalmodel.structural.analysis import wall_thickness as wt
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as dnv
from digitalmodel.subsea.pipeline import pipeline_pressure_workflow as flow

from tests.common.limit_probe import Probe, assert_exact_limit

X65 = pp.MATERIAL_LIBRARY["X65"]
# 0.5 m OD, 20 mm wall, X65; each probe varies one load through the limit.
D, T = 0.5, 0.020


def _sizing_hipps(setpoint):
    config = {"outer_diameter_m": D, "design_pressure_MPa": 20.3, "depth_m": 300.0,
              "material": "X65", "hipps_setpoint_MPa": setpoint}
    return flow.WallThicknessSizingWorkflow({"pipeline": config}).run()["hipps_setpoint_check"]["pass"]


def _legacy_combined(moment):
    with pytest.deprecated_call():
        return flow.api_combined_loading_check(D, T, X65, moment, 1e6, 12.0, 3.0)["pass"]


def _wall(code):
    def run(pressure):
        return wt.WallThicknessAnalyzer(
            wt.PipeGeometry(D, T, 0.001), wt.PipeMaterial("X65", 448e6, 531e6),
            wt.DesignLoads(pressure, 2e6), wt.DesignFactors(), code).perform_analysis().is_safe
    return run


PROBES = [
    Probe("subsea.pipeline.pipeline_pressure",
          lambda h: pp.api_propagating_buckle_check(h, D, T, X65.SMYS)["pass"], 10.0, 5000.0, "api_buckle"),
    Probe("subsea.pipeline.pipeline_pressure",
          lambda h: not pp.api_propagating_buckle_check(h, D, T, X65.SMYS)["arrestors_required"],
          10.0, 5000.0, "api_arrestors"),
    Probe("subsea.pipeline.pipeline_pressure_dnv",
          lambda h: dnv.dnv_external_collapse_check(h, D, T, X65)["pass"], 10.0, 9000.0, "dnv_collapse"),
    Probe("subsea.pipeline.pipeline_pressure_dnv",
          lambda h: dnv.dnv_propagating_buckle_check(h, D, T, X65)["pass"], 10.0, 5000.0, "dnv_buckle"),
    Probe("subsea.pipeline.pipeline_pressure_dnv",
          lambda m: dnv.dnv_combined_loading_check(D, T, X65, m, 1e6, 15.0, 3.0)["pass"],
          1e3, 1e8, "dnv_combined"),
    Probe("subsea.pipeline.pipeline_pressure_workflow", _legacy_combined, 1e3, 1e8, "legacy_combined"),
    Probe("subsea.pipeline.pipeline_pressure_workflow", _sizing_hipps, 10.0, 30.0, "hipps"),
    Probe("structural.analysis.wall_thickness", _wall(wt.DesignCode.DNV_ST_F101), 3e6, 9e7, "wall_f101"),
    Probe("structural.analysis.wall_thickness", _wall(wt.DesignCode.API_RP_1111), 3e6, 9e7, "wall_1111"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)
