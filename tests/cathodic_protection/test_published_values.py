"""Published-value checks for potential criteria and corrosion-rate models (#2213).

One point per model, each against a value derived here from the published
model form (derivation in the docstring), or marked ``xfail`` when the
published value could not be derived confidently from a source in the repo.

The corrosion-rate tests live in this file rather than ``test_corrosion_rate.py``
because that file is owned by PR #2215.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.cathodic_protection.corrosion_rate import (
    CO2CorrosionInput,
    de_waard_milliams_co2,
    norsok_m506_co2,
)
from digitalmodel.cathodic_protection.cp_reporting import (
    ComplianceStatus,
    compliance_check_potential,
)
from digitalmodel.cathodic_protection.iso_15589_2 import check_protection_potential


class TestIso15589_1Table1Potentials:
    """ISO 15589-1:2015 Table 1 protection potentials vs Cu/CuSO4 (CSE).

    The package has no ISO 15589-1 module; the criteria are exercised through
    ``cp_reporting.compliance_check_potential`` (criterion + 20 mV marginal
    band, NACE SP0169 wording) with the Table 1 values as the criterion:

    - aerobic soil / water, normal conditions: -0.85 V
    - anaerobic (sulphate-reducing bacteria) conditions: -0.95 V
    - aerobic, soil resistivity 100-1000 ohm-m: -0.75 V
    - aerobic, soil resistivity > 1000 ohm-m: -0.65 V
    """

    TABLE_1 = [
        pytest.param(-0.85, id="aerobic_normal"),
        pytest.param(-0.95, id="anaerobic_srb"),
        pytest.param(-0.75, id="resistivity_100_to_1000_ohm_m"),
        pytest.param(-0.65, id="resistivity_above_1000_ohm_m"),
    ]

    @pytest.mark.parametrize("criterion", TABLE_1)
    def test_potential_50_mv_more_negative_is_compliant(self, criterion):
        check = compliance_check_potential(criterion - 0.05, criterion_V=criterion)
        assert check.status is ComplianceStatus.COMPLIANT
        assert check.criterion_value == pytest.approx(criterion)
        assert check.unit == "V vs CSE"

    @pytest.mark.parametrize("criterion", TABLE_1)
    def test_potential_at_criterion_is_compliant(self, criterion):
        assert compliance_check_potential(criterion, criterion_V=criterion).status is ComplianceStatus.COMPLIANT

    @pytest.mark.parametrize("criterion", TABLE_1)
    def test_potential_10_mv_short_is_marginal(self, criterion):
        assert (
            compliance_check_potential(criterion + 0.01, criterion_V=criterion).status
            is ComplianceStatus.MARGINAL
        )

    @pytest.mark.parametrize("criterion", TABLE_1)
    def test_potential_50_mv_short_is_non_compliant(self, criterion):
        assert (
            compliance_check_potential(criterion + 0.05, criterion_V=criterion).status
            is ComplianceStatus.NON_COMPLIANT
        )

    def test_default_criterion_is_the_aerobic_value(self):
        """The -0.85 V CSE default equals ISO 15589-1 Table 1, aerobic normal."""
        assert compliance_check_potential(-0.90).criterion_value == pytest.approx(-0.85)

    def test_iso_15589_2_offshore_window(self):
        """ISO 15589-2 (offshore) window -0.80 to -1.10 V vs Ag/AgCl/seawater.

        -0.80 V vs Ag/AgCl/seawater is the -0.85 V vs CSE aerobic criterion
        of ISO 15589-1 Table 1 expressed against the seawater electrode
        (NACE SP0169 lists the pair -0.850 CSE / -0.800 Ag/AgCl seawater).
        """
        assert check_protection_potential(-0.80)["pass"]
        assert check_protection_potential(-1.10)["pass"]
        assert not check_protection_potential(-0.79)["pass"]
        assert not check_protection_potential(-1.11)["pass"]
        window = check_protection_potential(-0.90)
        assert window["criterion_min"] == pytest.approx(-0.80)
        assert window["criterion_max"] == pytest.approx(-1.10)


class TestDeWaardMilliams1975:
    def test_60c_1bar_co2_from_the_published_equation(self):
        """de Waard & Milliams (1975): log10 V = 5.8 - 1710 / T[K] + 0.67 log10 pCO2.

        At 60 degC (333.15 K), pCO2 = 1 bar (log10 = 0) and pH 4.0 (below the
        module's pH-correction threshold, and no fugacity correction below
        10 bar):
            log10 V = 5.8 - 1710 / 333.15 = 5.8 - 5.13282 = 0.66718
            V = 10^0.66718 = 4.647 mm/yr.
        The published nomogram reads ~4.6-4.7 mm/yr at this point (the paper
        uses T = t + 273, which gives 4.62 mm/yr; the module uses 273.15).
        """
        result = de_waard_milliams_co2(
            CO2CorrosionInput(temperature_c=60.0, co2_partial_pressure_bar=1.0, ph=4.0)
        )
        expected = 10.0 ** (5.8 - 1710.0 / 333.15)
        assert expected == pytest.approx(4.647, abs=0.001)
        assert result.corrosion_rate_mm_yr == pytest.approx(expected, abs=5e-4)
        assert result.model_used == "de_Waard_Milliams_1975"
        assert result.fugacity_correction == 1.0

    def test_pco2_exponent_0_67(self):
        """Tenfold pCO2 multiplies the rate by 10^0.67 = 4.677 (pH 4, < 10 bar)."""
        r1 = de_waard_milliams_co2(CO2CorrosionInput(temperature_c=40.0, co2_partial_pressure_bar=0.5, ph=4.0))
        r10 = de_waard_milliams_co2(CO2CorrosionInput(temperature_c=40.0, co2_partial_pressure_bar=5.0, ph=4.0))
        assert r10.corrosion_rate_mm_yr / r1.corrosion_rate_mm_yr == pytest.approx(10.0**0.67, rel=2e-3)


class TestNorsokM506:
    def test_20c_1bar_ph4_6_19pa_published_point(self):
        """Hand check against NeqSim NorsokM506Rev2.java (#5789).

        f_CO2 = 1 bar and S = 19 Pa make the f_CO2 and shear terms 1.
        K_t(20 degC) = 4.762; f(pH) at 20 degC, 4.6 <= pH <= 6.5:
        5.1885 - 1.2353 x 4.6 + 0.0708 x 4.6^2 = 1.004248.
        CR = 4.762 x 1.004248 = 4.7822 mm/y.
        """
        result = norsok_m506_co2(
            temperature_c=20.0, co2_fugacity_bar=1.0, ph=4.6, wall_shear_stress_Pa=19.0
        )
        assert result.model_used == "NORSOK_M506_rev2"
        assert result.corrosion_rate_mm_yr == pytest.approx(4.7822, abs=1e-4)

    def test_ph_interval_endpoint_takes_the_upper_interval(self):
        """Implementation choice: at a shared Table 2 endpoint the upper pH
        interval applies (no M-506 precedence rule confirmed, open-6).

        20 degC, f_CO2 1 bar, S 19 Pa. At pH 4.6 the upper quadratic gives
        5.1885 - 1.2353 x 4.6 + 0.0708 x 4.6^2 = 1.004248, CR = 4.7822 mm/y;
        the lower line would give 2.0676 - 0.2309 x 4.6 = 1.00546,
        CR = 4.7880 mm/y (0.0058 mm/y higher). Away from the endpoint:
        pH 4.0: 2.0676 - 0.2309 x 4.0 = 1.144, CR = 4.762 x 1.144 = 5.4477 mm/y;
        pH 5.5: 5.1885 - 1.2353 x 5.5 + 0.0708 x 5.5^2 = 0.53605,
        CR = 4.762 x 0.53605 = 2.5527 mm/y.
        """
        r46 = norsok_m506_co2(20.0, co2_fugacity_bar=1.0, ph=4.6, wall_shear_stress_Pa=19.0)
        assert r46.corrosion_rate_mm_yr == pytest.approx(4.7822, abs=1e-4)
        assert r46.corrosion_rate_mm_yr != pytest.approx(4.7880, abs=1e-4)
        r40 = norsok_m506_co2(20.0, co2_fugacity_bar=1.0, ph=4.0, wall_shear_stress_Pa=19.0)
        assert r40.corrosion_rate_mm_yr == pytest.approx(5.4477, abs=1e-4)
        r55 = norsok_m506_co2(20.0, co2_fugacity_bar=1.0, ph=5.5, wall_shear_stress_Pa=19.0)
        assert r55.corrosion_rate_mm_yr == pytest.approx(2.5527, abs=1e-4)

    def test_linear_rate_interpolation_between_table_temperatures(self):
        """Clause 5.2: 30 degC is the mean of the 20 and 40 degC rates.

        pH 4.6 uses the same f(pH) = 1.004248 at 20 and 40 degC:
        (4.762 + 8.927) / 2 x 1.004248 = 6.8736 mm/y.
        """
        r = norsok_m506_co2(30.0, co2_fugacity_bar=1.0, ph=4.6, wall_shear_stress_Pa=19.0)
        assert r.corrosion_rate_mm_yr == pytest.approx(6.8736, abs=1e-4)

    def test_5c_and_15c_use_exponent_0_36(self):
        """Eqs. (2) and (3): f_CO2^0.36; Eq. (3) at 5 degC has no shear term.

        pH 4.0 (f = 2.0676 - 0.2309 x 4 = 1.144), f_CO2 = 2 bar, S = 50 Pa:
        5 degC: 0.42 x 2^0.36 x 1.144 = 0.42 x 1.283426 x 1.144 = 0.6167 mm/y.
        """
        r5 = norsok_m506_co2(5.0, co2_fugacity_bar=2.0, ph=4.0, wall_shear_stress_Pa=50.0)
        assert r5.corrosion_rate_mm_yr == pytest.approx(
            0.42 * 2.0**0.36 * 1.144, abs=1e-4
        )
        assert r5.corrosion_rate_mm_yr == pytest.approx(0.6167, abs=1e-4)
        r15 = norsok_m506_co2(15.0, co2_fugacity_bar=2.0, ph=4.0, wall_shear_stress_Pa=50.0)
        shear = (50.0 / 19.0) ** (0.146 + 0.0324 * math.log10(2.0))
        assert r15.corrosion_rate_mm_yr == pytest.approx(
            1.59 * 2.0**0.36 * shear * 1.144, abs=1e-4
        )

    @pytest.mark.parametrize(
        "kwargs",
        [
            {"temperature_c": 4.0},
            {"temperature_c": 151.0},
            {"ph": 3.4},
            {"ph": 6.6},
            {"wall_shear_stress_Pa": 0.0},
            {"wall_shear_stress_Pa": 0.5},
            {"wall_shear_stress_Pa": 151.0},
        ],
    )
    def test_out_of_range_inputs_raise(self, kwargs):
        args = {"temperature_c": 40.0, "co2_fugacity_bar": 1.0, "ph": 4.5,
                "wall_shear_stress_Pa": 10.0}
        args.update(kwargs)
        with pytest.raises(ValueError):
            norsok_m506_co2(**args)

    def test_pressure_cannot_be_mistaken_for_fugacity(self):
        with pytest.raises(TypeError, match="co2_partial_pressure_bar"):
            norsok_m506_co2(40.0, co2_partial_pressure_bar=5.0, wall_shear_stress_Pa=19.0)
        with pytest.raises(TypeError, match="positional"):
            norsok_m506_co2(40.0, 5.0, wall_shear_stress_Pa=19.0)

    @pytest.mark.parametrize(
        "name", ["temperature_c", "co2_fugacity_bar", "ph", "wall_shear_stress_Pa"]
    )
    @pytest.mark.parametrize(
        "invalid, error",
        [
            (True, TypeError),
            (np.bool_(True), TypeError),
            ("5", TypeError),
            (5 + 1j, TypeError),
            (np.complex128(5 + 1j), TypeError),
            (None, TypeError),
            (math.nan, ValueError),
            (math.inf, ValueError),
            (-math.inf, ValueError),
        ],
    )
    def test_requires_finite_real_inputs(self, name, invalid, error):
        args = dict(temperature_c=40.0, co2_fugacity_bar=4.0, ph=4.5, wall_shear_stress_Pa=19.0)
        args[name] = invalid
        with pytest.raises(error, match=name):
            norsok_m506_co2(**args)

    def test_result_reports_fugacity_not_partial_pressure(self):
        """The input is f_CO2 (Eq. 4: f = phi x p). The result must not call it p.

        Partial pressure 5 bar, coefficient 0.8: the caller passes
        f_CO2 = 5 x 0.8 = 4 bar. 40 degC, pH 4.5 (< 4.6, so
        f(pH) = 2.0676 - 0.2309 x 4.5 = 1.02855), S 19 Pa (shear term 1):
        CR = 8.927 x 4^0.62 x 1.02855 = 8.927 x 2.361985 x 1.02855
        = 21.6874 mm/y. The partial pressure (5 bar) and the coefficient
        (0.8) are not known to the function, so both are reported as None.
        """
        p, phi = 5.0, 0.8
        r = norsok_m506_co2(40.0, co2_fugacity_bar=p * phi, ph=4.5, wall_shear_stress_Pa=19.0)
        assert r.corrosion_rate_mm_yr == pytest.approx(21.6874, abs=1e-4)
        assert r.corrosion_rate_mm_yr == pytest.approx(
            8.927 * 4.0**0.62 * (2.0676 - 0.2309 * 4.5), abs=1e-4
        )
        assert r.co2_fugacity_bar == pytest.approx(4.0)
        assert r.co2_pressure_bar is None
        assert r.fugacity_correction is None

    def test_de_waard_result_keeps_partial_pressure(self):
        """de Waard-Milliams takes partial pressure; its result keeps that meaning."""
        r = de_waard_milliams_co2(
            CO2CorrosionInput(temperature_c=60.0, co2_partial_pressure_bar=12.0, ph=4.0)
        )
        assert r.co2_pressure_bar == 12.0
        assert r.co2_fugacity_bar is None
        assert r.fugacity_correction == 0.9
        assert "pressure_adjustment" in r.model_used

    @pytest.mark.parametrize(
        "f_co2", [math.nan, math.inf, np.float64("nan"), -math.inf, 0.0, -1.0]
    )
    def test_nonfinite_or_nonpositive_fugacity_raises(self, f_co2):
        """NaN and inf passed the old ``<= 0`` guard.

        NaN gave a NaN rate. At 19 Pa, inf gave +inf, because
        (19/19)**inf is 1; at 10 Pa the shear term is 0 and inf x 0 is NaN.
        """
        with pytest.raises(ValueError):
            norsok_m506_co2(40.0, co2_fugacity_bar=f_co2, ph=4.5, wall_shear_stress_Pa=19.0)

    @pytest.mark.parametrize("f_co2", [0.05, 0.0999, 10.001, 11.0, np.float64(11.0)])
    def test_fugacity_outside_published_range_raises(self, f_co2):
        """Published application range of the 2005 model: f_CO2 0.01 to 1 MPa,
        that is 0.1 to 10 bar. Outside it the rate would be an extrapolation
        (40 degC, pH 4.5, 19 Pa: 1.4332 mm/y at 0.05 bar, 40.6064 at 11 bar).
        """
        with pytest.raises(ValueError):
            norsok_m506_co2(40.0, co2_fugacity_bar=f_co2, ph=4.5, wall_shear_stress_Pa=19.0)

    @pytest.mark.parametrize(
        "f_co2, expected",
        [(0.1, 2.2026), (np.float32(0.1), 2.2026), (10.0, 38.2764), (np.int32(10), 38.2764)],
    )
    def test_fugacity_range_boundaries_accepted(self, f_co2, expected):
        """40 degC, pH 4.5 (f(pH) = 2.0676 - 0.2309 x 4.5 = 1.02855), S 19 Pa
        (shear term 1): CR = 8.927 x 1.02855 x f^0.62 = 9.181866 x f^0.62.
        f = 0.1: 9.181866 x 0.239883 = 2.2026 mm/y.
        f = 10:  9.181866 x 4.168694 = 38.2764 mm/y.
        """
        r = norsok_m506_co2(40.0, co2_fugacity_bar=f_co2, ph=4.5, wall_shear_stress_Pa=19.0)
        assert r.corrosion_rate_mm_yr == pytest.approx(expected, abs=1e-4)
        assert r.corrosion_rate_mm_yr == pytest.approx(
            8.927 * float(f_co2) ** 0.62 * (2.0676 - 0.2309 * 4.5), abs=1e-4
        )

    def test_numpy_integer_inputs(self):
        """int32/int64 inputs give the same results as Python floats.

        20 degC is a table temperature (the input is converted to float
        before the table lookup); 30 degC is interpolated. f_CO2 2 bar
        (np.int64), pH 5 (np.int32), S 19 Pa.
        """
        for t in (20, 30):
            a = norsok_m506_co2(np.int32(t), co2_fugacity_bar=np.int64(2), ph=np.int32(5),
                                wall_shear_stress_Pa=np.int32(19))
            b = norsok_m506_co2(float(t), co2_fugacity_bar=2.0, ph=5.0, wall_shear_stress_Pa=19.0)
            assert a.corrosion_rate_mm_yr == b.corrosion_rate_mm_yr
            assert a.co2_fugacity_bar == 2.0
            assert type(a.temperature_c) is float

    def test_pco2_exponent_0_62_is_the_published_one(self):
        """NeqSim Rev. 2 fugacity exponent at 40 degC.

        Tenfold CO2 fugacity at fixed T and pH, with S = 19 Pa (shear term 1),
        multiplies the rate by 10^0.62 = 4.169 (no fugacity correction).
        """
        r1 = norsok_m506_co2(40.0, co2_fugacity_bar=0.5, ph=4.5, wall_shear_stress_Pa=19.0)
        r10 = norsok_m506_co2(40.0, co2_fugacity_bar=5.0, ph=4.5, wall_shear_stress_Pa=19.0)
        assert r10.corrosion_rate_mm_yr / r1.corrosion_rate_mm_yr == pytest.approx(
            math.pow(10.0, 0.62), rel=2e-3
        )
