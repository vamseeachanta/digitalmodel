#!/usr/bin/env python3
"""Unit tests for diffraction report generator computation functions.

Tests the new Phase 1 computation functions added as part of WRK-130
(Diffraction Report Content & Flow Redesign).
"""

import math
from typing import Dict, List

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.report_generator import (
    DOF_NAMES,
    DiffractionReportData,
    HydrostaticData,
    MeshQualityData,
    RollDampingData,
    compute_coupling_significance,
    compute_natural_periods,
    compute_peak_responses,
    compute_radii_of_gyration,
    compute_stability,
    generate_diffraction_report,
    generate_executive_warnings,
)


# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------


def _make_hydrostatics(
    volume: float = 16000.0,
    mass: float = 16400000.0,
    c44: float = 1.608e9,
    c55: float = 2.5e10,
    lxx: float = 266666.667,
    lyy: float = 6666666.667,
    cob_z: float = -4.0,
    i44: float = 1.0e9,
    i55: float = 1.5e10,
    i66: float = 1.4e10,
) -> HydrostaticData:
    """Create a test HydrostaticData for a 100m x 20m x 8m barge."""
    C = [[0.0] * 6 for _ in range(6)]
    C[2][2] = 1025.0 * 9.81 * 2000.0  # Awp * rho * g (heave)
    C[3][3] = c44
    C[4][4] = c55

    I = [[0.0] * 6 for _ in range(6)]
    I[0][0] = mass
    I[1][1] = mass
    I[2][2] = mass
    I[3][3] = i44
    I[4][4] = i55
    I[5][5] = i66

    return HydrostaticData(
        volume=volume,
        mass=mass,
        centre_of_buoyancy=[0.0, 0.0, cob_z],
        centre_of_mass=[0.0, 0.0, -3.0],
        waterplane_area=2000.0,
        Lxx=lxx,
        Lyy=lyy,
        Lxy=0.0,
        centre_of_floatation=[0.0, 0.0],
        restoring_matrix=C,
        inertia_matrix=I,
    )


def _make_added_mass_diagonal(
    nfreq: int = 50,
    base_values: Dict[str, float] | None = None,
) -> Dict[str, List[float]]:
    """Create test added mass diagonal arrays."""
    if base_values is None:
        base_values = {
            "surge": 1e6, "sway": 1e6, "heave": 2e6,
            "roll": 5e8, "pitch": 8e9, "yaw": 7e9,
        }
    result: Dict[str, List[float]] = {}
    for dof in DOF_NAMES:
        base = base_values.get(dof, 1e6)
        # Slight frequency variation -- added mass decreases with frequency
        result[dof] = [base * (1.0 + 0.3 * (1 - i / nfreq)) for i in range(nfreq)]
    return result


# ---------------------------------------------------------------------------
# Tests: compute_stability
# ---------------------------------------------------------------------------


class TestComputeStability:
    def test_positive_gm(self):
        hs = _make_hydrostatics()
        result = compute_stability(hs)

        assert result["gm_transverse"] is not None
        assert result["gm_transverse"] > 0
        # GM_T = C44 / (rho * g * V) = 1.608e9 / (1025 * 9.81 * 16000)
        expected_gmt = 1.608e9 / (1025.0 * 9.81 * 16000.0)
        assert abs(result["gm_transverse"] - expected_gmt) < 0.01

    def test_gm_longitudinal(self):
        hs = _make_hydrostatics()
        result = compute_stability(hs)
        expected_gml = 2.5e10 / (1025.0 * 9.81 * 16000.0)
        assert result["gm_longitudinal"] is not None
        assert abs(result["gm_longitudinal"] - expected_gml) < 0.1

    def test_bm_transverse(self):
        hs = _make_hydrostatics()
        result = compute_stability(hs)
        expected_bmt = 266666.667 / 16000.0
        assert result["bm_transverse"] is not None
        assert abs(result["bm_transverse"] - expected_bmt) < 0.01

    def test_bm_longitudinal(self):
        hs = _make_hydrostatics()
        result = compute_stability(hs)
        expected_bml = 6666666.667 / 16000.0
        assert result["bm_longitudinal"] is not None
        assert abs(result["bm_longitudinal"] - expected_bml) < 0.1

    def test_kb(self):
        hs = _make_hydrostatics()
        result = compute_stability(hs)
        assert result["kb"] == -4.0

    def test_zero_volume_returns_none(self):
        hs = _make_hydrostatics(volume=0.0)
        result = compute_stability(hs)
        assert result["gm_transverse"] is None
        assert result["bm_transverse"] is None


# ---------------------------------------------------------------------------
# Tests: compute_radii_of_gyration
# ---------------------------------------------------------------------------


class TestComputeRadiiOfGyration:
    def test_basic(self):
        hs = _make_hydrostatics(mass=16400000.0, i44=1e9, i55=1.5e10, i66=1.4e10)
        result = compute_radii_of_gyration(hs)
        assert "r_xx" in result
        assert "r_yy" in result
        assert "r_zz" in result

        expected_rxx = math.sqrt(1e9 / 16400000.0)
        assert abs(result["r_xx"] - expected_rxx) < 0.01

    def test_zero_mass(self):
        hs = _make_hydrostatics(mass=0.0)
        result = compute_radii_of_gyration(hs)
        assert result == {"r_xx": None, "r_yy": None, "r_zz": None}


# ---------------------------------------------------------------------------
# Tests: compute_natural_periods
# ---------------------------------------------------------------------------


class TestComputeNaturalPeriods:
    def test_heave_roll_pitch_computed(self):
        hs = _make_hydrostatics()
        nfreq = 50
        freq = np.linspace(0.1, 3.0, nfreq).tolist()
        am_diag = _make_added_mass_diagonal(nfreq)
        result = compute_natural_periods(hs, am_diag, freq)

        # Should have values for heave, roll, pitch
        assert result["heave"] is not None
        assert result["roll"] is not None
        assert result["pitch"] is not None

        # Natural periods should be positive and reasonable
        assert result["heave"] > 0
        assert result["roll"] > 0
        assert result["pitch"] > 0

    def test_surge_sway_yaw_are_none(self):
        hs = _make_hydrostatics()
        nfreq = 50
        freq = np.linspace(0.1, 3.0, nfreq).tolist()
        am_diag = _make_added_mass_diagonal(nfreq)
        result = compute_natural_periods(hs, am_diag, freq)

        assert result["surge"] is None
        assert result["sway"] is None
        assert result["yaw"] is None

    def test_zero_stiffness_returns_none(self):
        hs = _make_hydrostatics(c44=0.0, c55=0.0)
        nfreq = 50
        freq = np.linspace(0.1, 3.0, nfreq).tolist()
        am_diag = _make_added_mass_diagonal(nfreq)
        result = compute_natural_periods(hs, am_diag, freq)

        assert result["roll"] is None
        assert result["pitch"] is None


# ---------------------------------------------------------------------------
# Tests: compute_peak_responses
# ---------------------------------------------------------------------------


class TestComputePeakResponses:
    def test_finds_peak_per_dof(self):
        """Peak should be identified at correct period and heading."""
        nfreq, nhead = 10, 3
        raw = np.zeros((nfreq, nhead, 6), dtype=complex)
        periods = np.linspace(5.0, 20.0, nfreq).tolist()
        headings = [0.0, 90.0, 180.0]

        # Plant a peak in surge at freq_idx=4, heading_idx=2
        raw[4, 2, 0] = 2.5 + 0j
        # Plant a peak in roll at freq_idx=7, heading_idx=1 (in radians)
        raw[7, 1, 3] = 0.05 + 0j  # 0.05 rad/m ≈ 2.86 deg/m

        result = compute_peak_responses(raw, periods, headings)

        assert "surge" in result
        assert abs(result["surge"]["period_s"] - periods[4]) < 0.01
        assert result["surge"]["heading_deg"] == 180.0
        assert abs(result["surge"]["amplitude"] - 2.5) < 0.01
        assert result["surge"]["unit"] == "m/m"

        assert "roll" in result
        assert abs(result["roll"]["period_s"] - periods[7]) < 0.01
        assert result["roll"]["heading_deg"] == 90.0
        assert abs(result["roll"]["amplitude"] - np.degrees(0.05)) < 0.01
        assert result["roll"]["unit"] == "deg/m"

    def test_skips_zero_amplitude_dofs(self):
        """DOFs with near-zero RAOs should be omitted."""
        nfreq, nhead = 5, 2
        raw = np.zeros((nfreq, nhead, 6), dtype=complex)
        periods = np.linspace(5.0, 15.0, nfreq).tolist()
        headings = [0.0, 180.0]

        # Only plant a peak in heave
        raw[2, 0, 2] = 1.0 + 0j

        result = compute_peak_responses(raw, periods, headings)

        assert "heave" in result
        assert "surge" not in result
        assert "sway" not in result


# ---------------------------------------------------------------------------
# Tests: compute_coupling_significance
# ---------------------------------------------------------------------------


class TestComputeCouplingSignificance:
    def test_no_coupling_for_symmetric(self):
        """Symmetric body: off-diagonal should be zero."""
        nfreq = 10
        # Build diagonal-only added mass array
        am_full = np.zeros((nfreq, 6, 6))
        for i in range(6):
            am_full[:, i, i] = 1e6 * (i + 1)

        am_diag = {dof: am_full[:, i, i].tolist() for i, dof in enumerate(DOF_NAMES)}
        dm_diag = {dof: [0.0] * nfreq for dof in DOF_NAMES}

        result = compute_coupling_significance(
            am_diag, dm_diag, added_mass_full=am_full,
        )
        assert len(result) == 0

    def test_significant_coupling_detected(self):
        """Body with surge-pitch coupling above threshold."""
        nfreq = 10
        am_full = np.zeros((nfreq, 6, 6))
        for i in range(6):
            am_full[:, i, i] = 1e6

        # Add 10% surge-pitch coupling (above 5% threshold)
        am_full[:, 0, 4] = 1e5  # A_15
        am_full[:, 4, 0] = 1e5  # A_51

        am_diag = {dof: am_full[:, i, i].tolist() for i, dof in enumerate(DOF_NAMES)}
        dm_diag = {dof: [0.0] * nfreq for dof in DOF_NAMES}

        result = compute_coupling_significance(
            am_diag, dm_diag, added_mass_full=am_full,
        )
        assert "A_15" in result
        assert result["A_15"] >= 0.05


# ---------------------------------------------------------------------------
# Tests: generate_executive_warnings
# ---------------------------------------------------------------------------


class TestGenerateExecutiveWarnings:
    def test_no_warnings_for_healthy_vessel(self):
        data = DiffractionReportData(
            vessel_name="test",
            gm_transverse=5.0,
            mesh_quality=MeshQualityData(
                panel_count=500, mean_area=1.0,
                min_area=0.5, max_area=2.0, area_ratio=4.0,
            ),
            roll_damping=RollDampingData(
                frequencies_rad_s=[1.0], periods_s=[6.28],
                roll_damping_percent_critical=[5.0],
                B_44=[1e6], A_44=[1e7], C_44=1e9, I_44=1e9,
                zeta_at_peak=5.0,
            ),
        )
        warnings = generate_executive_warnings(data)
        assert len(warnings) == 0

    def test_negative_gm_warning(self):
        data = DiffractionReportData(
            vessel_name="test",
            gm_transverse=-0.5,
        )
        warnings = generate_executive_warnings(data)
        assert any("CRITICAL" in w and "Negative GM_T" in w for w in warnings)

    def test_low_gm_warning(self):
        data = DiffractionReportData(
            vessel_name="test",
            gm_transverse=0.5,
        )
        warnings = generate_executive_warnings(data)
        assert any("WARNING" in w and "Low GM_T" in w for w in warnings)

    def test_high_mesh_area_ratio_warning(self):
        data = DiffractionReportData(
            vessel_name="test",
            mesh_quality=MeshQualityData(
                panel_count=500, mean_area=1.0,
                min_area=0.1, max_area=5.0, area_ratio=50.0,
            ),
        )
        warnings = generate_executive_warnings(data)
        assert any("NOTE" in w and "area ratio" in w.lower() for w in warnings)
        assert any("adjacent panels" in w for w in warnings)

    def test_low_panel_count_warning(self):
        data = DiffractionReportData(
            vessel_name="test",
            mesh_quality=MeshQualityData(
                panel_count=50, mean_area=1.0,
                min_area=0.5, max_area=2.0, area_ratio=4.0,
            ),
        )
        warnings = generate_executive_warnings(data)
        assert any("panel count" in w.lower() for w in warnings)

    def test_low_roll_damping_warning(self):
        data = DiffractionReportData(
            vessel_name="test",
            roll_damping=RollDampingData(
                frequencies_rad_s=[1.0], periods_s=[6.28],
                roll_damping_percent_critical=[0.5],
                B_44=[1e4], A_44=[1e7], C_44=1e9, I_44=1e9,
                zeta_at_peak=0.5,
            ),
        )
        warnings = generate_executive_warnings(data)
        assert any("roll damping" in w.lower() for w in warnings)


# ---------------------------------------------------------------------------
# Tests: generate_diffraction_report with benchmark sections
# ---------------------------------------------------------------------------


class TestBenchmarkSectionsRendering:
    """Verify that benchmark_html_sections are injected into the unified report."""

    def test_report_without_benchmark_sections(self, tmp_path):
        """Standalone report (no benchmark) still renders correctly."""
        data = DiffractionReportData(
            vessel_name="standalone_test",
            frequencies_rad_s=[0.5, 1.0, 1.5],
            periods_s=[12.57, 6.28, 4.19],
        )
        out = tmp_path / "standalone.html"
        result = generate_diffraction_report(data, out)
        html = result.read_text(encoding="utf-8")

        assert "standalone_test" in html
        assert "Diffraction Analysis Report" in html
        # No benchmark CSS classes present
        assert ".dof-grid" not in html

    def test_report_with_benchmark_sections(self, tmp_path):
        """Report with benchmark sections has both physics chain and benchmark content."""
        data = DiffractionReportData(
            vessel_name="benchmark_test",
            solver_names=["OrcaWave", "AQWA"],
            frequencies_rad_s=[0.5, 1.0, 1.5],
            periods_s=[12.57, 6.28, 4.19],
            benchmark_html_sections={
                "input_comparison": '<h2>Input Comparison</h2><p>BENCH_INPUT</p>',
                "input_files": '<h2>Input Files</h2><p>BENCH_FILES</p>',
                "mesh_schematic": '<h2>Mesh</h2><p>BENCH_MESH</p>',
                "consensus_summary": '<h2>Consensus</h2><p>BENCH_CONSENSUS</p>',
                "hydro_coefficients": '<h2>Coefficients</h2><p>BENCH_COEFFS</p>',
                "dof_sections": '<h2>Per-DOF</h2><p>BENCH_DOF</p>',
                "raw_rao_data": '<h2>Raw Data</h2><p>BENCH_RAW</p>',
                "overlay_plots": '<h2>Overlay</h2><p>BENCH_OVERLAY</p>',
            },
            notes=["Note 1", "Note 2"],
        )
        out = tmp_path / "benchmark.html"
        result = generate_diffraction_report(data, out)
        html = result.read_text(encoding="utf-8")

        # Physics chain sections present
        assert "benchmark_test" in html
        assert "Diffraction Analysis Report" in html

        # All benchmark sections injected
        assert "BENCH_INPUT" in html
        assert "BENCH_FILES" in html
        assert "BENCH_MESH" in html
        assert "BENCH_CONSENSUS" in html
        assert "BENCH_COEFFS" in html
        assert "BENCH_DOF" in html
        assert "BENCH_RAW" in html
        assert "BENCH_OVERLAY" in html

        # Notes rendered
        assert "Note 1" in html
        assert "Note 2" in html

        # Benchmark CSS present
        assert ".dof-grid" in html
        assert ".consensus-badge" in html

    def test_empty_benchmark_sections_omitted(self, tmp_path):
        """Empty-string benchmark sections don't render empty divs."""
        data = DiffractionReportData(
            vessel_name="sparse_test",
            benchmark_html_sections={
                "input_comparison": '<p>ONLY_THIS</p>',
                "input_files": "",
                "mesh_schematic": "",
                "consensus_summary": "",
                "hydro_coefficients": "",
                "dof_sections": "",
                "raw_rao_data": "",
                "overlay_plots": "",
            },
        )
        out = tmp_path / "sparse.html"
        result = generate_diffraction_report(data, out)
        html = result.read_text(encoding="utf-8")

        assert "ONLY_THIS" in html
        # Count section divs — empty strings should not create sections
        # Only the non-empty input_comparison should appear as benchmark section
        assert html.count("ONLY_THIS") == 1

    def test_section_ordering(self, tmp_path):
        """Benchmark sections appear in correct physics-chain order."""
        data = DiffractionReportData(
            vessel_name="order_test",
            frequencies_rad_s=[0.5, 1.0],
            periods_s=[12.57, 6.28],
            benchmark_html_sections={
                "input_comparison": "<!-- INPUT_CMP -->",
                "consensus_summary": "<!-- CONSENSUS -->",
                "dof_sections": "<!-- DOF_SEC -->",
                "raw_rao_data": "<!-- RAW_DATA -->",
            },
        )
        out = tmp_path / "order.html"
        result = generate_diffraction_report(data, out)
        html = result.read_text(encoding="utf-8")

        # Verify ordering: input_comparison before consensus,
        # consensus before dof_sections, dof_sections before raw_rao_data
        pos_input = html.index("<!-- INPUT_CMP -->")
        pos_consensus = html.index("<!-- CONSENSUS -->")
        pos_dof = html.index("<!-- DOF_SEC -->")
        pos_raw = html.index("<!-- RAW_DATA -->")

        assert pos_input < pos_consensus
        assert pos_consensus < pos_dof
        assert pos_dof < pos_raw


# ---------------------------------------------------------------------------
# #625: validation sanity-check section
# ---------------------------------------------------------------------------

from unittest.mock import patch as _patch  # noqa: E402


class TestValidationSanitySection:
    """generate_diffraction_report renders a sanity section from a supplied
    validation report, and never re-runs validation."""

    def _data(self):
        return DiffractionReportData(
            vessel_name="sanity_test",
            frequencies_rad_s=[0.5, 1.0, 1.5],
            periods_s=[12.57, 6.28, 4.19],
        )

    def test_renders_verdict_and_issue_summary(self, tmp_path):
        validation_report = {
            "overall_status": "WARNING",
            "vessel_name": "sanity_test",
            "physical_validity": {
                "raos": ["Surge: Maximum RAO magnitude 6.0 exceeds typical range"],
                "added_mass": [],
            },
            "frequency_coverage": {
                "discretization": ["Only 3 frequencies - may be insufficient"],
            },
        }
        out = tmp_path / "sanity.html"
        result = generate_diffraction_report(
            self._data(), out, validation_report=validation_report
        )
        html = result.read_text(encoding="utf-8")

        assert "Validation Sanity Check" in html
        assert "WARNING" in html
        assert "Surge: Maximum RAO magnitude" in html or "physical_validity" in html

    def test_no_section_when_no_report(self, tmp_path):
        out = tmp_path / "no_sanity.html"
        result = generate_diffraction_report(self._data(), out)
        html = result.read_text(encoding="utf-8")
        assert "Validation Sanity Check" not in html

    def test_does_not_revalidate(self, tmp_path):
        """Report rendering must NOT instantiate OutputValidator (no rerun)."""
        validation_report = {"overall_status": "PASS"}
        out = tmp_path / "no_revalidate.html"
        with _patch(
            "digitalmodel.hydrodynamics.diffraction.output_validator.OutputValidator"
        ) as mock_validator:
            generate_diffraction_report(
                self._data(), out, validation_report=validation_report
            )
        mock_validator.assert_not_called()


def test_boolean_gm_cannot_approve_stability():
    from digitalmodel.hydrodynamics.diffraction.report_builders_header import (
        _build_executive_summary_html,
    )
    from digitalmodel.hydrodynamics.diffraction.report_builders_hydrostatics import (
        _build_stability_html,
    )

    with pytest.raises(ValueError, match="gm_transverse"):
        DiffractionReportData(vessel_name="Box", gm_transverse=True)
    data = DiffractionReportData(vessel_name="Box", hydrostatics=_make_hydrostatics())
    data.gm_transverse = True
    for build in (_build_executive_summary_html, _build_stability_html):
        assert "NOT EVALUATED" in build(data)


def test_mesh_ratio_derived_from_areas():
    from digitalmodel.hydrodynamics.diffraction.report_builders_header import (
        _build_executive_summary_html,
    )

    mesh = MeshQualityData(panel_count=120, min_area=0.05, mean_area=0.5,
                           max_area=1, area_ratio=1)
    html = _build_executive_summary_html(DiffractionReportData(vessel_name="Box", mesh_quality=mesh))
    assert "ratio 20.0" in html and "WARN" in html


@pytest.mark.parametrize("minimum", [0, math.nan, -1])
def test_invalid_panel_area(minimum):
    with pytest.raises(ValueError, match="min_area"):
        MeshQualityData(panel_count=200, min_area=minimum, mean_area=2, max_area=10, area_ratio=0)


@pytest.mark.parametrize("period", [0, -1, math.nan, math.inf, None])
def test_unresolved_roll_period(period):
    from digitalmodel.hydrodynamics.diffraction.report_builders_hydrostatics import (
        _build_natural_periods_html,
    )

    data = DiffractionReportData(vessel_name="Box", natural_periods={"roll": period})
    row = _build_natural_periods_html(data).split("<td>Roll</td>")[1].split("</tr>")[0]
    assert "not evaluated" in row.lower()
    assert "mooring" not in row.lower() and "0.0000" not in row


def test_cylinder_coupling_depends_on_origin():
    from digitalmodel.hydrodynamics.diffraction.report_builders_header import _get_hull_type_note

    # Newman, JFM (2022), eq. 2.12, doi:10.1017/jfm.2022.709
    note = _get_hull_type_note("cylinder", "coefficients")
    assert "surge–pitch" in note and "sway–roll" in note and "origin" in note


@pytest.mark.parametrize(("peak", "expected"), [(8, "1.000000 %"), (9, "not evaluated")])
def test_optional_peak_damping(peak, expected):
    from digitalmodel.hydrodynamics.diffraction.report_builders_responses import (
        _build_roll_damping_html,
    )

    # B44 / (2 sqrt((I44+A44) C44)) = 200/20000 = 1%.
    rd = RollDampingData(frequencies_rad_s=[math.pi / 4], periods_s=[8],
                         roll_damping_percent_critical=[1], B_44=[200], A_44=[1000],
                         C_44=10000, I_44=9000, peak_roll_rao_period=peak)
    assert expected in _build_roll_damping_html(rd, "cdn")
    warnings = generate_executive_warnings(DiffractionReportData(vessel_name="Box", roll_damping=rd))
    assert any("damping" in warning.lower() for warning in warnings)


@pytest.mark.parametrize("peak", [
    math.inf, 0.0, -8.0, math.nan, True, np.bool_(True), None, np.ma.masked,
    np.ma.array(1, mask=True), np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    1 + 0j, "1", "invalid", np.full((2, 1), np.nan),
])
def test_invalid_peak_period_infers_no_resonance_damping(tmp_path, peak):
    # Include the one-second sample that a boolean would select after a float cast.
    first = peak if isinstance(peak, float) and not math.isnan(peak) else 1.0
    rd = RollDampingData(frequencies_rad_s=[math.tau if first == 1 else 0, math.pi / 4],
                         periods_s=[first, 8.0],
                         roll_damping_percent_critical=[3.0, 1.0], B_44=[600.0, 200.0],
                         A_44=[1000.0, 1000.0], C_44=10000.0, I_44=9000.0,
                         peak_roll_rao_period=peak)
    assert rd.peak_index is None and rd.peak_damping is None
    html = generate_diffraction_report(
        DiffractionReportData(vessel_name="Box", roll_damping=rd), tmp_path / "r.html"
    ).read_text(encoding="utf-8")
    row = html.split("Roll Damping at Resonance")[1].split("</tr>")[0]
    assert "3.00% critical" not in row and ">OK<" not in row
    assert "NOT EVALUATED" in row


def test_integer_peak_selects_one_second_sample():
    # 100 * 600 / (2 * sqrt((9000 + 1000) * 10000)) = 3% critical.
    rd = RollDampingData(frequencies_rad_s=[math.tau, math.pi / 4], periods_s=[1, 8],
                         roll_damping_percent_critical=[3, 1], B_44=[600, 200],
                         A_44=[1000, 1000], C_44=10000, I_44=9000,
                         peak_roll_rao_period=np.int32(1))
    assert rd.peak_index == 0 and rd.peak_damping == 3


def test_unvalidated_peak_update_cannot_select_sample():
    rd = RollDampingData(frequencies_rad_s=[math.tau], periods_s=[1],
                         roll_damping_percent_critical=[3], B_44=[600],
                         A_44=[1000], C_44=10000, I_44=9000)
    # Pydantic copies with updates skip field validation.
    updated = rd.model_copy(update={"peak_roll_rao_period": True})
    assert updated.peak_damping is None


@pytest.mark.parametrize("period", [
    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), None, np.nan,
    np.inf, 0, -1, np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    1 + 0j, "1", "invalid",
])
def test_invalid_sample_period_cannot_certify_damping(tmp_path, period):
    # The actual samples are at two and eight seconds. Neither is at one second.
    rd = RollDampingData(frequencies_rad_s=[math.pi, math.pi / 4], periods_s=[period, np.int32(8)],
                         roll_damping_percent_critical=[3, 1], B_44=[600, 200],
                         A_44=[1000, 1000], C_44=10000, I_44=9000, peak_roll_rao_period=1)
    html = generate_diffraction_report(
        DiffractionReportData(vessel_name="Box", roll_damping=rd), tmp_path / "r.html"
    ).read_text(encoding="utf-8")
    row = html.split("Roll Damping at Resonance")[1].split("</tr>")[0]
    assert "NOT EVALUATED" in row and "3.00% critical" not in row
    assert rd.peak_index is None and rd.peak_damping is None
    # A missing sample must not shift the index of the valid 200/20000 = 1% sample.
    assert rd.model_copy(update={"peak_roll_rao_period": 8}).peak_damping == 1
    assert rd.model_copy(update={"periods_s": [period, 8]}).peak_index is None


@pytest.mark.parametrize("periods", [{1: 2, 8: 8}, "18", None, True])
def test_roll_sample_column_requires_a_sequence(periods):
    with pytest.raises(ValueError, match="periods_s"):
        RollDampingData(frequencies_rad_s=[math.pi, math.pi / 4], periods_s=periods,
                        roll_damping_percent_critical=[3, 1], B_44=[600, 200],
                        A_44=[1000, 1000], C_44=10000, I_44=9000, peak_roll_rao_period=1)


@pytest.mark.parametrize(("frequencies", "periods", "expected"), [
    ([math.pi, math.pi / 4], [8, 2], "NOT EVALUATED"),
    ([math.pi, math.pi / 4], [8, 8], "NOT EVALUATED"),
    ([math.pi / 4, math.pi / 4], [8, 8], "NOT EVALUATED"),
    ([math.pi / 4, math.pi / 4], [8, 2], "NOT EVALUATED"),
    ([math.pi / 4], [8, 2], "NOT EVALUATED"),
    ([], [8, 2], "NOT EVALUATED"),
    ([math.pi, math.pi / 4], [2, np.int32(8)], "LOW"),
])
def test_roll_verdict_needs_unique_paired_sample(tmp_path, frequencies, periods, expected):
    # Synthetic critical damping = 2 * sqrt((9000 + 1000) * 10000) = 20000.
    # At T = 8 s, omega = 2*pi/8 rad/s and B44 = 200, hence 1% critical.
    rd = RollDampingData(
        frequencies_rad_s=frequencies, periods_s=periods,
        roll_damping_percent_critical=[3, 1], B_44=[600, 200],
        A_44=[1000, 1000], C_44=10000, I_44=9000, peak_roll_rao_period=np.int32(8),
    )
    html = generate_diffraction_report(
        DiffractionReportData(vessel_name="Box", roll_damping=rd), tmp_path / "r.html"
    ).read_text(encoding="utf-8")
    row = html.split("Roll Damping at Resonance")[1].split("</tr>")[0]
    assert f">{expected}<" in row
    if expected == "LOW":
        assert "1.00% critical" in row and rd.peak_index == 1
    else:
        assert rd.peak_index is None and rd.peak_damping is None
        assert "3.000000 %" not in html


@pytest.mark.parametrize("frequency", [
    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), None,
    np.nan, np.inf, 0, -1, np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    1 + 0j, "1", "invalid",
])
def test_invalid_frequency_cannot_select_one_radian_sample(frequency):
    rd = RollDampingData(
        frequencies_rad_s=[frequency], periods_s=[math.tau],
        roll_damping_percent_critical=[3], B_44=[600], A_44=[1000],
        C_44=10000, I_44=9000, peak_roll_rao_period=math.tau,
    )
    assert rd.peak_damping is None
    assert rd.model_copy(update={"frequencies_rad_s": [frequency]}).peak_index is None
    assert rd.model_copy(update={"frequencies_rad_s": [np.int32(1)]}).peak_damping == 3


@pytest.mark.parametrize("damping", [
    [3], [True, 1], [np.bool_(True), 1], [np.ma.masked, 1], [None, 1],
    [np.nan, 1], [np.inf, 1], [np.timedelta64(3, "s"), 1],
    [np.datetime64("2026-01-01"), 1], [3 + 0j, 1], ["3", 1], ["invalid", 1],
])
def test_roll_inference_requires_aligned_finite_damping(damping):
    rd = RollDampingData(
        frequencies_rad_s=[math.pi, math.pi / 4], periods_s=[2, 8],
        roll_damping_percent_critical=damping, B_44=[600, 200],
        A_44=[1000, 1000], C_44=10000, I_44=9000, peak_roll_rao_period=2,
    )
    assert rd.peak_damping is None
    assert rd.model_copy(update={"roll_damping_percent_critical": damping}).peak_damping is None


@pytest.mark.parametrize("supplied", [True, np.bool_(True), np.ma.masked, np.nan,
                                      np.timedelta64(3, "s"), np.datetime64("2026-01-01"),
                                      3 + 0j, "3", "invalid"])
def test_invalid_supplied_damping_cannot_fall_back_to_inference(supplied):
    rd = RollDampingData(
        frequencies_rad_s=[math.pi], periods_s=[2],
        roll_damping_percent_critical=[3], B_44=[600], A_44=[1000],
        C_44=10000, I_44=9000, peak_roll_rao_period=2, zeta_at_peak=supplied,
    )
    assert rd.peak_damping is None
