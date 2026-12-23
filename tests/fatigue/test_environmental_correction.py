"""Tests for environmental_correction — environment correction factors."""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.citations import Citation, CitationResolutionError, validate_citation
from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.fatigue.environmental_correction import (
    environment_correction,
    zone_factor,
    temperature_derating_factor,
    apply_environment_to_sn,
    EnvironmentInput,
)


class TestZoneFactor:
    """Test structural zone factors."""

    def test_atmospheric_is_one(self):
        assert zone_factor("atmospheric") == 1.0

    def test_splash_less_than_one(self):
        f = zone_factor("splash")
        assert f < 1.0
        assert f > 0.0

    def test_submerged_is_one(self):
        assert zone_factor("submerged") == 1.0

    def test_invalid_zone_raises(self):
        with pytest.raises(ValueError):
            zone_factor("deep_space")


class TestTemperatureDerating:
    """Test temperature derating factor."""

    def test_ambient_no_derating(self):
        """At 20°C, no derating needed."""
        assert temperature_derating_factor(20.0) == 1.0

    def test_100c_no_derating(self):
        """At 100°C, no derating per DNV."""
        assert temperature_derating_factor(100.0) == 1.0

    def test_200c_has_derating(self):
        """At 200°C, derating factor < 1."""
        f = temperature_derating_factor(200.0)
        assert f < 1.0
        assert f > 0.8  # roughly 0.93

    @pytest.mark.parametrize("temperature, expected", [
        (150.0, 0.97088), (200.0, 0.93492), (250.0, 0.89210), (300.0, 0.84242),
    ])
    def test_dnv_is_c203_section_1_2_2(self, temperature, expected):
        """#5787: R_T = 1.0376 - 0.239e-3 T - 1.372e-6 T^2 (DNV-RP-C203, Oct 2011).
        Hand values: 200 C, 1.0376 - 0.0478 - 0.05488 = 0.93492;
        300 C, 1.0376 - 0.0717 - 0.12348 = 0.84242."""
        assert temperature_derating_factor(temperature, standard="DNV") == pytest.approx(
            expected, abs=5e-6
        )

    def test_dnv_matches_the_free_corrosion_factor(self):
        """The DNV option and the free-corrosion curve use one equation (#5787)."""
        from digitalmodel.fatigue.environmental_correction import (
            _environment_temperature_factor,
        )
        for env in ("air", "seawater_cp", "free_corrosion"):
            inp = EnvironmentInput(environment=env, temperature=250.0)
            assert _environment_temperature_factor(inp) == temperature_derating_factor(250.0)

    def test_api_derating(self):
        """API derating at 200°C."""
        f_api = temperature_derating_factor(200.0, standard="API")
        f_dnv = temperature_derating_factor(200.0, standard="DNV")
        # API is slightly more conservative
        assert f_api <= f_dnv


class TestEnvironmentCorrection:
    """Test main environment correction function."""

    def test_air_baseline(self):
        """Air environment → life_factor = 1.0."""
        inp = EnvironmentInput(environment="air")
        result = environment_correction(inp)
        assert result.life_factor == 1.0
        assert result.log_a_adjustment == 0.0
        assert result.endurance_limit_factor == 1.0

    def test_seawater_cp_reduces_life(self):
        """Seawater with CP → life_factor < 1.0."""
        inp = EnvironmentInput(environment="seawater_cp")
        result = environment_correction(inp)
        assert result.life_factor < 1.0
        assert result.log_a_adjustment < 0.0

    def test_free_corrosion_removes_endurance_limit(self):
        """Free corrosion → endurance_limit_factor = 0, slope change."""
        inp = EnvironmentInput(environment="free_corrosion")
        result = environment_correction(inp)
        assert result.endurance_limit_factor == 0.0
        assert result.slope_change is True

    def test_splash_zone_penalty(self):
        """Splash zone adds penalty beyond base environment."""
        inp_sub = EnvironmentInput(environment="seawater_cp", zone="submerged")
        inp_splash = EnvironmentInput(environment="seawater_cp", zone="splash")
        r_sub = environment_correction(inp_sub)
        r_splash = environment_correction(inp_splash)
        assert r_splash.life_factor < r_sub.life_factor

    def test_marginal_cp_potential(self):
        """CP potential above -750 mV → extra penalty."""
        inp_good = EnvironmentInput(environment="seawater_cp", cp_potential=-850.0)
        inp_bad = EnvironmentInput(environment="seawater_cp", cp_potential=-700.0)
        r_good = environment_correction(inp_good)
        r_bad = environment_correction(inp_bad)
        assert r_bad.life_factor < r_good.life_factor


class TestApplyToSN:
    """Test applying environmental correction to S-N parameters."""

    def test_air_no_change(self):
        inp = EnvironmentInput(environment="air")
        result = apply_environment_to_sn(12.164, 3.0, 52.63, inp)
        assert abs(result["log_a"] - 12.164) < 0.001
        assert result["endurance_limit"] == 52.63

    @pytest.mark.parametrize(("detail", "log_a", "m", "limit", "expected_log_a"), [
        (detail,
         c203.BILINEAR[detail].log_a1_air if branch == 1 else c203.BILINEAR[detail].log_a2,
         c203.BILINEAR[detail].m1 if branch == 1 else c203.BILINEAR[detail].m2,
         c203.BILINEAR[detail].fatigue_limit_mpa,
         c203.FREE_CORROSION[detail].log_a)
        for detail, branch in [("B1", 1), ("B1", 2), ("D", 1)]
    ])
    def test_free_corrosion_table_2_3(self, detail, log_a, m, limit, expected_log_a):
        inp = EnvironmentInput(environment="free_corrosion", detail_class=detail)
        result = apply_environment_to_sn(log_a, m, limit, inp)
        assert (result["log_a"], result["m"]) == (expected_log_a, 3.0)
        assert result["endurance_limit"] is None

    def test_free_corrosion_requires_a_tabulated_air_curve(self):
        inp = EnvironmentInput(environment="free_corrosion", detail_class="B1")
        with pytest.raises(ValueError, match="Table 2-1"):
            apply_environment_to_sn(15.117, 3.0, None, inp)

    @pytest.mark.parametrize("temperature, cycles", [(100.0, 486_407), (200.0, 397_487)])
    def test_free_corrosion_temperature_adjusted_life(self, temperature, cycles):
        inp = EnvironmentInput(environment="free_corrosion", detail_class="D", temperature=temperature)
        curve = apply_environment_to_sn(12.164, 3.0, 52.63, inp)
        assert 10**curve["log_a"] / 100**curve["m"] == pytest.approx(cycles, abs=0.5)

    @pytest.mark.parametrize("detail", c203.CLASSES)
    @pytest.mark.parametrize("branch", [1, 2])
    @pytest.mark.parametrize("precision", [float, np.float32])
    def test_free_corrosion_air_segment_precision(self, detail, branch, precision):
        air = c203.BILINEAR[detail]
        log_a, m = (air.log_a1_air, air.m1) if branch == 1 else (air.log_a2, air.m2)
        inp = EnvironmentInput(environment="free_corrosion", detail_class=detail)
        out = apply_environment_to_sn(float(precision(log_a)), float(precision(m)), None, inp)
        assert (out["log_a"], out["m"]) == (c203.FREE_CORROSION[detail].log_a, 3.0)

    @pytest.mark.parametrize("detail", [None, "T", "T_AIR"])
    @pytest.mark.parametrize("log_a, m", [(12.164, 3.0), (15.606, 5.0)])
    def test_free_corrosion_requires_supported_detail(self, detail, log_a, m):
        # The tubular T and plated D air segments have identical coefficients.
        inp = EnvironmentInput(environment="free_corrosion", detail_class=detail)
        with pytest.raises(ValueError, match="detail class"):
            apply_environment_to_sn(log_a, m, 52.63, inp)

    def test_free_corrosion_rejects_other_class_segment(self):
        inp = EnvironmentInput(environment="free_corrosion", detail_class="B1")
        with pytest.raises(ValueError, match="Table 2-1"):
            apply_environment_to_sn(12.164, 3.0, 52.63, inp)

    @pytest.mark.parametrize("stress, ratio", [(150.0, 0.313), (200.0, 0.417)])
    def test_b1_life_factor_is_labelled_as_estimate(self, stress, ratio):
        # DNV-RP-C203 (October 2011), B1, Tables 2-1 and 2-3.
        inp = EnvironmentInput(environment="free_corrosion", detail_class="B1")
        air = c203.BILINEAR["B1"]
        out = apply_environment_to_sn(air.log_a1_air, air.m1, air.fatigue_limit_mpa, inp)
        air_life = 10**air.log_a1_air / stress**air.m1
        converted_life = 10**out["log_a"] / stress**out["m"]
        assert converted_life / air_life == pytest.approx(ratio, abs=0.0005)
        assert out["legacy_life_factor_estimate"] == 0.33
        assert "life_factor" not in out

    @pytest.mark.parametrize("environment, ambient_factor", [("air", 1.0), ("seawater_cp", 0.3981)])
    @pytest.mark.parametrize("temperature, stress_factor", [(200.0, 0.93492), (300.0, 0.84242)])
    def test_temperature_changes_only_life_factor(self, environment, ambient_factor,
                                                temperature, stress_factor):
        air = c203.BILINEAR["D"]
        ambient = apply_environment_to_sn(
            air.log_a1_air, air.m1, air.fatigue_limit_mpa,
            EnvironmentInput(environment=environment, temperature=20.0),
        )
        heated = apply_environment_to_sn(
            air.log_a1_air, air.m1, air.fatigue_limit_mpa,
            EnvironmentInput(environment=environment, temperature=temperature),
        )
        for key in ("log_a", "m", "endurance_limit"):
            assert heated[key] == ambient[key]
        assert ambient["life_factor"] == ambient_factor
        assert heated["life_factor"] == pytest.approx(ambient_factor * stress_factor**3, abs=1.5e-4)

    def test_seawater_cp_reduces_intercept(self):
        inp = EnvironmentInput(environment="seawater_cp")
        result = apply_environment_to_sn(12.164, 3.0, 52.63, inp)
        assert result["log_a"] < 12.164

    @pytest.mark.parametrize("detail", c203.CLASSES)
    def test_seawater_cp_matches_table_2_2(self, detail):
        """Air to CP conversion lands on the tabulated curve in both segments."""
        curve = c203.BILINEAR[detail]
        inp = EnvironmentInput(environment="seawater_cp")
        first = apply_environment_to_sn(curve.log_a1_air, curve.m1, None, inp)
        second = apply_environment_to_sn(curve.log_a2, curve.m2, None, inp)
        assert first["log_a"] == pytest.approx(curve.log_a1_cp, abs=1e-9)
        assert first["life_factor"] == pytest.approx(
            10 ** (curve.log_a1_cp - curve.log_a1_air), abs=1e-4
        )
        assert second["log_a"] == pytest.approx(curve.log_a2, abs=1e-9)
        assert second["life_factor"] == 1.0

    def test_seawater_cp_untabulated_slope_keeps_the_estimate(self):
        result = apply_environment_to_sn(12.0, 3.5, None, EnvironmentInput(environment="seawater_cp"))
        assert (result["log_a"], result["life_factor"]) == (11.8, 0.63)


class TestTemperatureCitation:
    """Temperature provenance is distinct from the curve-table gap (#4349)."""

    @staticmethod
    def _curve():
        air = c203.BILINEAR["D"]
        return apply_environment_to_sn(
            air.log_a1_air, air.m1, None,
            EnvironmentInput(environment="free_corrosion", detail_class="D", temperature=200.0),
        )

    def test_temperature_citation_metadata(self):
        citations = self._curve()["citations"]
        assert len(citations) == 1
        citation = Citation(**citations[0])
        assert citation.code_id == "DNV-RP-C203"
        assert citation.publisher == "DNV"
        assert citation.revision == "2011-10"
        assert citation.section == "1.2.2, equations (1.2.1) and (1.2.2)"
        assert citation.wiki_path == (
            "wikis/marine-engineering/wiki/papers/"
            "dnv-rp-c203-2011-fatigue-design-of-offshore-steel-structure.md"
        )

    @pytest.mark.xfail(
        strict=True, raises=CitationResolutionError,
        reason="#4349: October 2011 temperature source absent from citation corpus",
    )
    def test_temperature_citation_resolves(self):
        # Use the committed citation corpus; no synthetic standards page.
        corpus = Path(__file__).resolve().parents[1] / "citations" / "fixtures" / "knowledge"
        assert corpus.is_dir()
        for metadata in self._curve()["citations"]:
            try:
                validate_citation(Citation(**metadata), repo_root=corpus)
            except CitationResolutionError as exc:
                assert exc.reason == "page_missing"
                raise
