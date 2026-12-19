"""Wall-thickness analyzer regressions from the #4277 audit (cloud job PRO-19).

Every expected value is hand arithmetic stated beside the assertion, not the
production output.
"""

import math

import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
)


# -- item 2: remaining wall t1 = t(1 - f) - CA ---------------------------------

def test_remaining_wall_deducts_tolerance_from_nominal_then_allowance():
    # 20 mm x (1 - 0.125) - 4 mm = 17.5 - 4 = 13.5 mm (audit comparator).
    g = PipeGeometry(0.5, 0.020, corrosion_allowance=0.004, fabrication_tolerance=0.125)
    assert g.t1 == pytest.approx(0.0135, rel=1e-12)


def test_remaining_wall_matches_pipeline_module_definition():
    # pipeline_pressure.dnv_burst_resistance uses t1 = t_nom(1 - f/100) - t_corr.
    import digitalmodel.subsea.pipeline.pipeline_pressure as pp

    mat = pp.PipeMaterial(name="X65", SMYS=450.0, SMTS=530.0)
    p_b = pp.dnv_burst_resistance(D=0.5, t_nom=0.020, mat=mat, t_fab_neg=12.5, t_corr=0.004)
    # DNV-ST-F101 Section 5 form (#5088): p_b = 2 t1/(D - t1) x f_cb x 2/sqrt(3),
    # f_cb = min(0.96 x 450, 0.96 x 530 / 1.15) = min(432, 442.4) = 432 MPa, so
    # p_b = 0.027 / 0.4865 x 432 x 1.154701 = 27.6843 MPa with t1 = 13.5 mm
    assert p_b == pytest.approx(27.6843, abs=1e-4)
    g = PipeGeometry(0.5, 0.020, corrosion_allowance=0.004, fabrication_tolerance=0.125)
    assert 2 * g.t1 / (0.5 - g.t1) * 432.0 * 2 / math.sqrt(3) == pytest.approx(
        p_b, rel=1e-12)


def test_tolerance_alone_can_exhaust_the_wall():
    # 10 mm x (1 - 0.5) - 5 mm = 0: no load-bearing wall remains.
    g = PipeGeometry(0.5, 0.010, corrosion_allowance=0.005, fabrication_tolerance=0.5)
    with pytest.raises(ValueError, match="t1 must be positive"):
        g.t1


# -- items 15, 16: loads that no check evaluates never pass ---------------------

_PIPE = PipeGeometry(0.27305, 0.0214, corrosion_allowance=0.001)
_X65 = PipeMaterial("X65", 448e6, 531e6)


def test_rp_2rd_axial_tension_is_reported_unevaluated_not_safe():
    # 10 MN on A = pi/4 (0.27305^2 - 0.23025^2) = 0.016918 m^2 gives
    # 591.07 MPa axial stress, 1.979 x the 2/3 x 448 = 298.67 MPa allowable.
    area = math.pi / 4 * (0.27305**2 - (0.27305 - 2 * 0.0214) ** 2)
    assert 10e6 / area / (2 / 3 * 448e6) == pytest.approx(1.979, abs=1e-3)
    result = WallThicknessAnalyzer(
        _PIPE, _X65, DesignLoads(effective_tension=10e6), DesignFactors(), DesignCode.API_RP_2RD
    ).perform_analysis()
    assert result.unevaluated_loads == ("effective_tension",)
    assert result.is_safe is False


@pytest.mark.parametrize("code", [DesignCode.API_RP_1111, DesignCode.API_RP_2RD])
def test_pressure_only_code_with_moment_and_tension_is_not_safe(code):
    loads = DesignLoads(bending_moment=100e6, effective_tension=100e6)
    result = WallThicknessAnalyzer(_PIPE, _X65, loads, DesignFactors(), code).perform_analysis()
    assert result.max_utilisation == 0.0  # pressure checks only, zero pressure
    assert result.unevaluated_loads == ("bending_moment", "effective_tension")
    assert result.is_safe is False


def test_pressure_only_code_without_mechanical_load_is_unchanged():
    result = WallThicknessAnalyzer(
        _PIPE, _X65, DesignLoads(internal_pressure=20e6, external_pressure=5e6),
        DesignFactors(), DesignCode.API_RP_1111,
    ).perform_analysis()
    assert result.unevaluated_loads == ()
    assert result.is_safe is True


def test_lookup_marks_unevaluated_points_not_allowable():
    from digitalmodel.structural.analysis.wall_thickness_lookup import (
        LookupConfig,
        MTLookupGenerator,
    )

    df = MTLookupGenerator(LookupConfig(
        _PIPE, _X65, codes=[DesignCode.API_RP_1111], n_moment_steps=2, n_tension_steps=2,
    )).generate()
    origin = df.iloc[0]
    assert origin["util_API_RP_1111"] == 0.0 and bool(origin["allowable_API_RP_1111"])
    loaded = df.iloc[1:]
    assert loaded["util_API_RP_1111"].isna().all()
    assert not loaded["allowable_API_RP_1111"].any()


# -- items 12, 37, 38: M-T report edition, conditions and key-point factor -------

def _report(code, monkeypatch=None, **kwargs):
    from digitalmodel.structural.analysis import wall_thickness_mt_report as report

    return report.generate_mt_report(
        _PIPE, _X65, internal_pressure=20e6, external_pressure=5e6, code=code, **kwargs
    )


def test_mt_report_rejects_an_unsupported_explicit_edition():
    with pytest.raises(ValueError, match="Unsupported edition 1800"):
        _report(DesignCode.API_RP_2RD, edition=1800)


def test_mt_report_declines_a_code_without_condition_curves():
    # F201 has no M-T condition set; it must not borrow the RP 1111 curves.
    with pytest.raises(ValueError, match="No M-T operating conditions.*DNV-ST-F201"):
        _report(DesignCode.DNV_ST_F201)


def test_mt_report_key_points_use_the_lowest_listed_factor(monkeypatch):
    from digitalmodel.structural.analysis import wall_thickness_mt_report as report

    observed = {}
    original = report._compute_key_points

    def observe(T_y, M_p, A, Z, sigma_h, sigma_allow):
        observed["allowable"] = sigma_allow
        return original(T_y, M_p, A, Z, sigma_h, sigma_allow)

    monkeypatch.setattr(report, "_compute_key_points", observe)
    _report(DesignCode.DNV_ST_F101)
    # Listed F101 factors are 0.831, 0.764 and 0.665; the most restrictive
    # allowable is 0.665 x 448 MPa = 297.92 MPa (audit: 0.831 gave 372.288 MPa).
    assert observed["allowable"] == pytest.approx(0.665 * 448e6, rel=1e-12)


def test_audit_screening_point_fails_at_the_most_restrictive_factor():
    from digitalmodel.structural.analysis import wall_thickness_mt_report as report

    # Uniaxial 350 MPa screening stress against SMYS 448 MPa (audit item 38):
    # 350 / (0.831 x 448) = 0.9401 PASS, 350 / (0.665 x 448) = 1.1748 FAIL.
    f_d = report._most_restrictive(report.DNV_ST_F101_CONDITIONS)["f_d"]
    assert 350 / (f_d * 448) == pytest.approx(1.1748, abs=1e-4)


# -- item 18: direct strategy calls reject a section with no remaining wall -----

def test_api_rp_1111_strategy_rejects_zero_remaining_wall_when_called_directly():
    from digitalmodel.structural.analysis.wall_thickness_codes.api_rp_1111 import ApiRp1111Strategy

    # CA equal to the 21.4 mm wall leaves 0 mm: no pressure capacity.
    gone = PipeGeometry(0.27305, 0.0214, corrosion_allowance=0.0214)
    with pytest.raises(ValueError, match="Remaining wall thickness must be positive"):
        ApiRp1111Strategy().run_checks(gone, _X65, DesignLoads(25e6, 5e6), DesignFactors())


# -- item 9: September 2015 API RP 1111 is the 5th edition ----------------------

def test_api_rp_1111_2015_edition_ordinal_follows_the_inventory_record():
    from pathlib import Path

    import yaml

    from digitalmodel.structural.analysis.wall_thickness_codes.api_rp_1111 import EDITION_METADATA

    inventory = Path(__file__).resolve().parents[3] / "docs/standards/subsea-pipelines-inventory.yaml"
    records = yaml.safe_load(inventory.read_text(encoding="utf-8"))
    rows = records if isinstance(records, list) else next(
        value for value in records.values() if isinstance(value, list)
    )
    record = next(row for row in rows if isinstance(row, dict) and row.get("code_id") == "API RP 1111")
    assert record["revision"].startswith("5th Ed, Sept 2015")
    assert EDITION_METADATA[2015].edition_label == "5th Edition"
