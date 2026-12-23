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

    @pytest.mark.parametrize("slope, expected", [(4.0, 0.76400782), (5.0, 0.71428619)])
    def test_dnv_air_life_factor_uses_given_slope(self, slope, expected):
        """0.93492^4 and 0.93492^5 at 200 C, without the slope assumption."""
        result = environment_correction(
            EnvironmentInput(environment="air", temperature=200.0), m=slope
        )
        assert result.life_factor == pytest.approx(expected, abs=5e-9)
        assert result.assumptions == []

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
    # DNV-RP-C203 (October 2011) Sec. 1.2.2 factors (#5787).
    @pytest.mark.parametrize("temperature, stress_factor", [(200.0, 0.93492), (300.0, 0.84242)])
    def test_temperature_derates_the_curve_once(self, environment, ambient_factor,
                                               temperature, stress_factor):
        """Eq. (1.2.2): log a falls by 3 log10(R_T), the limit by R_T (#5787 round 2).

        Class D air at 200 C: 12.164 + 3 log10(0.93492) = 12.07632; limit
        52.63 x 0.93492 = 49.2048 MPa. CP at 200 C: 11.764 - 0.08768 = 11.67632.
        """
        air = c203.BILINEAR["D"]
        ambient = apply_environment_to_sn(
            air.log_a1_air, air.m1, air.fatigue_limit_mpa,
            EnvironmentInput(environment=environment, temperature=20.0),
        )
        heated = apply_environment_to_sn(
            air.log_a1_air, air.m1, air.fatigue_limit_mpa,
            EnvironmentInput(environment=environment, temperature=temperature),
        )
        assert heated["m"] == ambient["m"]
        assert heated["log_a"] == pytest.approx(
            ambient["log_a"] + 3.0 * np.log10(stress_factor), abs=1e-4
        )
        limit_factor = 1.0 if environment == "air" else 0.9  # 0.9: #4949 assumption
        assert heated["endurance_limit"] == pytest.approx(
            air.fatigue_limit_mpa * limit_factor * stress_factor, abs=1e-12
        )
        assert ambient["life_factor"] == pytest.approx(ambient_factor, abs=5e-5)
        assert heated["life_factor"] == pytest.approx(
            ambient["life_factor"] * stress_factor**3, abs=1e-12
        )
        assert "do not apply it again" in heated["description"]

    def test_hot_class_d_air_curve_values(self):
        """Review round 1, point 2: class D air at 200 C, 100 MPa.

        Hot curve 10^12.07632335 / 100^3 = 1,192,129.27 cycles; the ambient
        curve gave 1,458,814, so 1.3 million cycles used to pass on the curve
        alone. Round 2: the rounded 12.0763 gave 1,192,065; full precision is
        now returned, so the tolerance is half a cycle.
        """
        curve = apply_environment_to_sn(
            12.164, 3, 52.63, EnvironmentInput(environment="air", temperature=200.0)
        )
        assert curve["log_a"] == pytest.approx(12.07632335, abs=5e-9)
        assert curve["endurance_limit"] == pytest.approx(49.2048396, abs=5e-8)
        assert 10 ** curve["log_a"] / 100.0**3 == pytest.approx(1_192_129.27, abs=0.5)
        assert 10 ** curve["log_a"] / 100.0**3 < 1_300_000

    @pytest.mark.parametrize("environment", ["air", "seawater_cp"])
    @pytest.mark.parametrize("slope", [3.0, 4.0, 5.0])
    def test_temperature_life_ratio_uses_the_segment_slope(self, environment, slope):
        """Eq. (1.2.2): life ratio R_T^m at 200 C for each Table 2-1 / 2-2 slope.

        0.93492^3 = 0.81719058, ^4 = 0.76400782, ^5 = 0.71428619. CP ambient
        shifts are 10^-0.4, 10^-0.2 and 10^0.
        """
        r_t = 0.93492
        cp = {3.0: 10**-0.4, 4.0: 10**-0.2, 5.0: 1.0}[slope]
        ambient = 1.0 if environment == "air" else cp
        curve = apply_environment_to_sn(
            12.0, slope, None, EnvironmentInput(environment=environment, temperature=200.0)
        )
        assert curve["life_factor"] == pytest.approx(ambient * r_t**slope, abs=1e-12)
        assert curve["assumptions"] == []

    def test_b1_air_m4_at_200c_fails(self):
        """Review round 1, point 1: B1 air m = 4, 200 C, 200 MPa, 650,000 cycles.

        Life ratio 0.93492^4 = 0.76400782, allowable 625,141 cycles, so the
        utilisation is 1.0398 and the verdict FAIL (R_T^3 gave PASS at 0.9721).
        """
        from digitalmodel.fatigue.fatigue_reporting import FatigueCheckLocation

        curve = apply_environment_to_sn(
            15.117, 4, None, EnvironmentInput(environment="air", temperature=200.0)
        )
        n_air = 10**15.117 / 200.0**4
        utilisation = 650_000 / (n_air * curve["life_factor"])
        assert utilisation == pytest.approx(1.0398, abs=1e-4)
        loc = FatigueCheckLocation(
            location_id="B1", utilisation=utilisation, assumptions=curve["assumptions"]
        )
        assert loc.pass_fail == "FAIL"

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
        assert result["log_a"] == pytest.approx(11.8, abs=1e-12)
        assert result["life_factor"] == pytest.approx(0.63, abs=1e-12)


class TestReviewRound2:
    """#5787 second read, round 2 (22 Dec 2026): two false-PASS paths."""

    @staticmethod
    def _verdict(utilisation, assumptions):
        from digitalmodel.fatigue.fatigue_reporting import FatigueCheckLocation

        return FatigueCheckLocation(
            location_id="X", utilisation=utilisation, assumptions=assumptions
        ).pass_fail

    def test_public_fields_carry_temperature(self):
        """Point 1: class D air at 200 C, 100 MPa, 1.3 million cycles.

        3 log10(0.93492) = -0.08767665; limit factor 0.93492. Capacity
        10^(12.164 - 0.08767665) / 100^3 = 1,192,129 cycles, so the
        utilisation is 1.09049 and the verdict FAIL (was PASS at 0.89113).
        """
        r = environment_correction(EnvironmentInput(environment="air", temperature=200), m=3)
        assert r.log_a_adjustment == pytest.approx(-0.08767665, abs=5e-9)
        assert r.endurance_limit_factor == pytest.approx(0.93492, abs=1e-12)
        n = 10 ** (12.164 + r.log_a_adjustment) / 100**3
        assert 1_300_000 / n == pytest.approx(1.09049, abs=5e-6)
        assert self._verdict(1_300_000 / n, r.assumptions) == "FAIL"

    def test_public_fields_without_slope_use_m3_and_name_it(self):
        r = environment_correction(EnvironmentInput(environment="air", temperature=200))
        assert r.log_a_adjustment == pytest.approx(-0.08767665, abs=5e-9)
        assert r.assumptions != []

    @pytest.mark.parametrize("environment", ["air", "seawater_cp"])
    @pytest.mark.parametrize("temperature", [20.0, 200.0, 300.0])
    @pytest.mark.parametrize("slope", [3.0, 4.0, 5.0])
    def test_both_apis_agree(self, environment, temperature, slope):
        """The curve helper consumes the public corrections once.

        Seawater-CP differs only by the tabulated shift that replaces the
        class-independent -0.2 estimate, which is the same at every
        temperature, so the temperature parts must agree exactly.
        """
        hot = EnvironmentInput(environment=environment, temperature=temperature)
        cold = EnvironmentInput(environment=environment, temperature=20.0)
        r_hot = environment_correction(hot, m=slope)
        r_cold = environment_correction(cold, m=slope)
        c_hot = apply_environment_to_sn(12.0, slope, 50.0, hot)
        c_cold = apply_environment_to_sn(12.0, slope, 50.0, cold)
        assert c_hot["log_a"] - c_cold["log_a"] == pytest.approx(
            r_hot.log_a_adjustment - r_cold.log_a_adjustment, abs=1e-12
        )
        assert c_hot["endurance_limit"] == pytest.approx(
            50.0 * r_hot.endurance_limit_factor, abs=1e-12
        )
        if environment == "air":
            assert c_hot["log_a"] == pytest.approx(12.0 + r_hot.log_a_adjustment, abs=1e-12)
            assert c_hot["life_factor"] == pytest.approx(r_hot.life_factor, abs=1e-15)
            assert 10 ** r_hot.log_a_adjustment == pytest.approx(r_hot.life_factor, rel=1e-12)

    def test_b1_boundary_at_250c_fails_on_both_paths(self):
        """Point 2: B1 air, m = 4, 250 C, 200 MPa, 518,260 cycles.

        R_T = 0.89210, R_T^4 = 0.63336514; capacity 518,243.87 cycles and
        utilisation 1.00003112, FAIL. The former 4-dp factor 0.6334 gave
        518,272.39 (PASS at 0.99997609); the former log a 14.9187 gave
        518,298.58 (PASS at 0.99992557).
        """
        c = apply_environment_to_sn(
            15.117, 4, None, EnvironmentInput(environment="air", temperature=250)
        )
        assert c["assumptions"] == []
        n0 = 10**15.117 / 200**4
        by_factor = n0 * c["life_factor"]
        by_curve = 10 ** c["log_a"] / 200**4
        for capacity in (by_factor, by_curve):
            assert capacity == pytest.approx(518_243.87, abs=0.01)
            assert 518_260 / capacity == pytest.approx(1.00003112, abs=5e-9)
            assert self._verdict(518_260 / capacity, c["assumptions"]) == "FAIL"
        r = environment_correction(EnvironmentInput(environment="air", temperature=250), m=4)
        assert self._verdict(518_260 / (n0 * r.life_factor), r.assumptions) == "FAIL"


class TestReviewRound3:
    """#5787 second read, round 3 (22 Dec 2026): a signed slope gave PASS.

    Class D air, 100 MPa, 200 C, 1.5 million cycles. Ambient capacity
    10^12.164 / 100^3 = 1,458,814.26 cycles (utilisation 1.02823, FAIL).
    With m = 3 the life factor is 0.93492^3 = 0.81719058, capacity
    1,192,129.27, utilisation 1.25825, FAIL. The regression slope m = -3
    gave 0.93492^-3 = 1.22370476, capacity 1,785,157.95 and PASS at
    0.84026; m = 0 restored ambient life. Both are now rejected.
    """

    BAD = [-3, -3.0, 0, 0.0, -0.0, float("nan"), float("inf"), float("-inf"),
           np.float64(-3.0)]

    def test_positive_exponent_fails_the_case(self):
        from digitalmodel.fatigue.fatigue_reporting import FatigueCheckLocation

        r = environment_correction(EnvironmentInput(environment="air", temperature=200), m=3)
        n = 10**12.164 / 100**3 * r.life_factor
        assert r.life_factor == pytest.approx(0.81719058, abs=5e-9)
        assert n == pytest.approx(1_192_129.27, abs=0.01)
        assert 1_500_000 / n == pytest.approx(1.25825281, abs=5e-8)
        loc = FatigueCheckLocation(location_id="D", utilisation=1_500_000 / n,
                                   assumptions=r.assumptions)
        assert loc.pass_fail == "FAIL"

    @pytest.mark.parametrize("environment", ["air", "seawater_cp"])
    @pytest.mark.parametrize("temperature", [20.0, 200.0])
    @pytest.mark.parametrize("m", BAD)
    def test_environment_correction_rejects_bad_exponent(self, environment, temperature, m):
        inp = EnvironmentInput(environment=environment, temperature=temperature)
        with pytest.raises(ValueError, match="m must be finite"):
            environment_correction(inp, m=m)

    @pytest.mark.parametrize("environment", ["air", "seawater_cp"])
    @pytest.mark.parametrize("temperature", [20.0, 200.0])
    @pytest.mark.parametrize("m", BAD)
    def test_apply_to_sn_rejects_bad_exponent(self, environment, temperature, m):
        inp = EnvironmentInput(environment=environment, temperature=temperature)
        with pytest.raises(ValueError, match="m must be finite"):
            apply_environment_to_sn(12.164, m, 52.63, inp)

    def test_omitted_slope_keeps_guarded_default(self):
        r = environment_correction(EnvironmentInput(environment="air", temperature=200))
        assert r.life_factor == pytest.approx(0.81719058, abs=5e-9)
        assert r.assumptions != []

    def test_free_corrosion_ignores_supplied_exponent(self):
        inp = EnvironmentInput(environment="free_corrosion", temperature=200)
        assert (environment_correction(inp, m=-3).life_factor
                == environment_correction(inp).life_factor)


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
