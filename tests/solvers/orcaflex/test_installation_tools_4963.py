"""Installation-tool checks against hand calculations (issue #4963).

No licensed solver is needed: every function under test is plain Python.
"""

from __future__ import annotations

import math

import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.operability_analysis import OperabilityAnalyzer


# --------------------------------------------------------------------------
# Weather downtime
# --------------------------------------------------------------------------
@pytest.fixture
def analyzer(tmp_path):
    return OperabilityAnalyzer(tmp_path)


def _scatter(occ):
    return pd.DataFrame(
        {"Hs": [1.0, 2.0, 3.0], "Tp": [6.0, 8.0, 10.0], "occurrence_pct": occ}
    )


class TestWeatherDowntime:
    def test_scatter_summing_to_97_pct_is_normalised(self, analyzer):
        """Hand calculation, limit Hs = 2.5 m.

        Occurrences 60 + 30 + 7 = 97 %.  Exceeding bin: Hs 3.0 m, 7 %.
        Downtime fraction = 7 / 97 = 0.0721649
        Downtime = 0.0721649 x 8760 h/yr = 632.165 h/yr = 26.340 d/yr
        Operability = 90 / 97 = 92.7835 %
        (Unnormalised code gave 7 % downtime and 93 % operability.)
        """
        stats = analyzer.calculate_weather_downtime(_scatter([60, 30, 7]), 2.5)
        assert stats["scatter_total_input"] == pytest.approx(97.0)
        assert stats["downtime_percentage"] == pytest.approx(100 * 7 / 97, rel=1e-9)
        assert stats["operational_percentage"] == pytest.approx(100 * 90 / 97, rel=1e-9)
        assert stats["downtime_hours_per_year"] == pytest.approx(632.165, abs=1e-3)
        assert stats["downtime_days_per_year"] == pytest.approx(26.340, abs=1e-3)

    def test_scatter_given_as_fractions_is_normalised(self, analyzer):
        """Fractions 0.60 + 0.30 + 0.10 = 1.0; downtime = 0.10 / 1.0 = 10 %
        = 876 h/yr.  The old code gave 0.1 % downtime, i.e. 99.9 % operable."""
        stats = analyzer.calculate_weather_downtime(_scatter([0.6, 0.3, 0.1]), 2.5)
        assert stats["downtime_percentage"] == pytest.approx(10.0)
        assert stats["downtime_hours_per_year"] == pytest.approx(876.0)

    @pytest.mark.parametrize("occ", [[0, 0, 0], [60, -5, 45], [60, float("nan"), 40]])
    def test_invalid_scatter_raises(self, analyzer, occ):
        with pytest.raises(ValueError, match="occurrence"):
            analyzer.calculate_weather_downtime(_scatter(occ), 2.5)


# --------------------------------------------------------------------------
# Critical headings: intact and damaged limits
# --------------------------------------------------------------------------
class TestCriticalHeadings:
    def test_damaged_rows_are_judged_against_the_damaged_limit(self, analyzer):
        """MBL 10 000 kN, SF intact 1.67, SF damaged 1.25.

        Intact limit  = 10 000 / 1.67 = 5988.0 kN
        Damaged limit = 10 000 / 1.25 = 8000.0 kN
        Damaged row, 8 500 kN: UR = 8500 / 8000 = 1.0625 -> FAIL
        Damaged row, 7 000 kN: UR = 7000 / 8000 = 0.875  -> PASS
        Intact row,  5 000 kN: UR = 5000 / 5988 = 0.835  -> PASS
        """
        results = pd.DataFrame({
            "heading": [0, 45, 90],
            "max_tension": [8500.0, 7000.0, 5000.0],
            "condition": ["damaged", "damaged", "intact"],
        })
        report = analyzer.generate_critical_headings_report(
            results, mbl=10000.0, sf_intact=1.67, sf_damaged=1.25
        )
        by_heading = report.set_index("heading")
        assert by_heading.loc[0, "utilization_ratio"] == pytest.approx(8500 / 8000)
        assert "FAIL" in by_heading.loc[0, "status"]
        assert by_heading.loc[45, "utilization_ratio"] == pytest.approx(0.875)
        assert "PASS" in by_heading.loc[45, "status"]
        assert by_heading.loc[90, "utilization_ratio"] == pytest.approx(5000 / (10000 / 1.67))
        assert list(by_heading["limit_kN"]) == pytest.approx([8000.0, 8000.0, 10000 / 1.67])

    def test_damaged_rows_without_damaged_factor_raise(self, analyzer):
        results = pd.DataFrame({
            "heading": [0], "max_tension": [5000.0], "condition": ["damaged"],
        })
        with pytest.raises(ValueError, match="sf_damaged"):
            analyzer.generate_critical_headings_report(results, mbl=10000.0, sf_intact=1.67)

    def test_unknown_condition_raises(self, analyzer):
        results = pd.DataFrame({
            "heading": [0], "max_tension": [5000.0], "condition": ["transient"],
        })
        with pytest.raises(ValueError, match="transient"):
            analyzer.generate_critical_headings_report(
                results, mbl=10000.0, sf_intact=1.67, sf_damaged=1.25
            )

    def test_without_condition_column_all_rows_are_intact(self, analyzer):
        results = pd.DataFrame({"heading": [0], "max_tension": [5000.0]})
        report = analyzer.generate_critical_headings_report(
            results, mbl=10000.0, sf_intact=2.0, sf_damaged=1.25
        )
        assert report.loc[0, "utilization_ratio"] == pytest.approx(1.0)


# --------------------------------------------------------------------------
# Umbilical installation: vessel reference point rotation
# --------------------------------------------------------------------------
def _expected_origin(target, ref_local, heading_deg):
    """Hand rotation: global = origin + R(heading) . local, so
    origin = target - (x cos h - y sin h, x sin h + y cos h)."""
    h = math.radians(heading_deg)
    x, y = ref_local
    return (target[0] - (x * math.cos(h) - y * math.sin(h)),
            target[1] - (x * math.sin(h) + y * math.cos(h)))


ROTATION_CASES = [
    # target 1000 m along lay direction 0 deg; reference point 10 m fwd,
    # 5 m to port; heading 90 deg.  Point offset = (-5, +10) m, so the
    # vessel origin is at (1005.0, -10.0) m.
    ((10.0, 5.0), 90.0, (1005.0, -10.0)),
    # heading 0 deg: origin = (1000 - 10, 0 - 5) = (990.0, -5.0) m
    ((10.0, 5.0), 0.0, (990.0, -5.0)),
    # heading 30 deg, ref (-60, 12) m: offset = (-60 cos30 - 12 sin30,
    # -60 sin30 + 12 cos30) = (-57.962, -19.608) m -> (1057.962, 19.608) m
    ((-60.0, 12.0), 30.0, (1057.962, 19.608)),
]


class TestUmbilicalReferencePointRotation:
    @pytest.mark.parametrize("ref_local, heading, expected", ROTATION_CASES)
    def test_iv_to_host(self, ref_local, heading, expected):
        from digitalmodel.solvers.orcaflex.umbilical_installation_IV_to_host import (
            InstallationVtoHost,
        )

        cfg = {"installation": {
            "lay_direction": 0.0,
            "host": {"reference_location": [0.0, 0.0]},
            "installation_vessel": {"reference_location": list(ref_local)},
        }}
        target = {"value": 1000.0, "initial_heading": heading,
                  "keychain_target_vessel": ["Vessels", "IV"],
                  "keychain_target_line": []}
        out = InstallationVtoHost().get_target_reference_distance(cfg, target)
        assert _expected_origin((1000.0, 0.0), ref_local, heading) == pytest.approx(expected, abs=1e-3)
        assert out["Vessels"]["IV"]["InitialX"] == pytest.approx(expected[0], abs=0.05)
        assert out["Vessels"]["IV"]["InitialY"] == pytest.approx(expected[1], abs=0.05)

    @pytest.mark.parametrize("ref_local, heading, expected", ROTATION_CASES)
    def test_lower_2nd_end(self, ref_local, heading, expected):
        from digitalmodel.solvers.orcaflex.umbilical_installation_lower_2nd_end import (
            Lower2ndEnd,
        )

        cfg = {"installation": {
            "lay_direction": 0.0,
            "reference_distance_definition": [0.0, 0.0],
            "installation_vessel": {"reference_location": list(ref_local)},
        }}
        target = {"value": 1000.0, "initial_heading": heading,
                  "keychain_target_vessel": ["Vessels", "IV"]}
        out = Lower2ndEnd().get_target_reference_distance(cfg, target, step_cfg={})
        assert out["Vessels"]["IV"]["InitialX"] == pytest.approx(expected[0], abs=0.05)
        assert out["Vessels"]["IV"]["InitialY"] == pytest.approx(expected[1], abs=0.05)

    @pytest.mark.parametrize("ref_local, heading, expected", ROTATION_CASES)
    def test_both_tools_place_the_vessel_identically(self, ref_local, heading, expected):
        from digitalmodel.solvers.orcaflex.umbilical_installation_IV_to_host import (
            vessel_origin_for_reference_point,
        )

        x0, y0 = vessel_origin_for_reference_point((1000.0, 0.0), ref_local, heading)
        assert (x0, y0) == pytest.approx(expected, abs=1e-3)


# --------------------------------------------------------------------------
# Missing templates
# --------------------------------------------------------------------------
class TestTemplates:
    @pytest.mark.parametrize("getter, name", [
        ("get_umbilical_LineType_template", "umbilical_LineType_template.yml"),
        ("get_wave_template", "wave_template.yml"),
        ("get_current_template", "current_template.yml"),
    ])
    def test_missing_template_raises_naming_it(self, getter, name):
        from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
            MissingTemplateError,
            OrcaflexModelUtilities,
        )

        with pytest.raises(MissingTemplateError, match=name):
            getattr(OrcaflexModelUtilities(), getter)()

    def test_packaged_template_still_loads(self):
        from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
            OrcaflexModelUtilities,
        )

        assert isinstance(OrcaflexModelUtilities().get_6d_buoy_template(), dict)


# --------------------------------------------------------------------------
# Line type OD from displaced mass: units
# --------------------------------------------------------------------------
class TestUmbilicalLineTypeOD:
    @staticmethod
    def _line(density, unit=None):
        line = {"ID": 0.0, "OD": 0.12, "seawater_density": density,
                "mass": {"air": 30.0, "water": 18.0},
                "stiffness": {"bending": 10000.0, "axial": 500000.0, "torsion": 1000.0}}
        if unit is not None:
            line["seawater_density_unit"] = unit
        return line

    @pytest.fixture(autouse=True)
    def _template(self, monkeypatch):
        from digitalmodel.solvers.orcaflex import orcaflex_linetypes

        template = {"LineTypes": {"New": "U", "U": {"EI": [None, None]}}}
        monkeypatch.setattr(
            orcaflex_linetypes.omu, "get_umbilical_LineType_template", lambda: template
        )

    def test_od_hand_calculation_kg_per_m3(self):
        """Displaced mass = 30 - 18 = 12 kg/m; rho = 1025 kg/m3.
        OD = sqrt(4 x 12 / (pi x 1025)) = sqrt(0.0149063) = 0.1221 m."""
        from digitalmodel.solvers.orcaflex.orcaflex_linetypes import OrcaflexLineTypes

        props = OrcaflexLineTypes().assign_key_umbilical_properties(self._line(1025.0, "kg/m3"))
        assert props["OD"] == pytest.approx(math.sqrt(4 * 12 / (math.pi * 1025)), abs=1e-4)
        assert props["OD"] == pytest.approx(0.1221, abs=1e-4)

    def test_te_per_m3_gives_the_same_od(self):
        from digitalmodel.solvers.orcaflex.orcaflex_linetypes import OrcaflexLineTypes

        props = OrcaflexLineTypes().assign_key_umbilical_properties(self._line(1.025, "te/m3"))
        assert props["OD"] == pytest.approx(0.1221, abs=1e-4)

    def test_unknown_unit_raises(self):
        from digitalmodel.solvers.orcaflex.orcaflex_linetypes import OrcaflexLineTypes

        with pytest.raises(ValueError, match="seawater_density_unit"):
            OrcaflexLineTypes().assign_key_umbilical_properties(self._line(1025.0, "lb/ft3"))


# --------------------------------------------------------------------------
# Tensioner layout
# --------------------------------------------------------------------------
class TestTensionerCount:
    def test_tensioner_count_other_than_six_raises(self):
        from types import SimpleNamespace

        from digitalmodel.solvers.orcaflex.orcaflex_model_components import (
            OrcaflexModelComponents,
        )

        comp = OrcaflexModelComponents.__new__(OrcaflexModelComponents)
        comp.riser_model = SimpleNamespace(
            project_tensioners=pd.DataFrame({
                "Row length": [20.0], "Separation between rows": [10.0],
                "vertical_length_of_tensioner": [40.0], "No.of Tensioners": [4],
            }),
            stack_up_table=pd.DataFrame({"Component": ["Tensioners"]}),
        )
        comp.stack_up_properties_df = pd.DataFrame({"elevation_above_MSL": [15.0]})
        with pytest.raises(NotImplementedError, match="4"):
            comp.tensioner_vessel_locations(type="tensioner")
