# ABOUTME: USNA EN400 worked examples as pytest fixtures for naval architecture TDD
# ABOUTME: Five cases (inclining, Rn, Cf, Froude, density) are independent hand calculations
"""
USNA EN400 Worked Examples — Parametrized Test Fixtures

Source: USNA EN400 Principles of Ship Performance (Summer 2020)
Purpose: TDD validation infrastructure for naval architecture modules.

Modules implemented: fundamentals, hydrostatics, integration,
    stability, resistance, submarines
Modules pending: curves_of_form (needs ship hydrostatic data tables)

Usage:
    PYTHONPATH=src uv run python -m pytest tests/naval_architecture/ -v
    PYTHONPATH=src uv run python -m pytest tests/naval_architecture/ -k "hydrostatics"
    PYTHONPATH=src uv run python -m pytest tests/naval_architecture/ -k "stability"
"""

from fractions import Fraction
from math import ulp
from pathlib import Path

import pytest
import yaml


SIMPSON_POLYNOMIAL_VECTORS = yaml.safe_load(
    Path(__file__).with_name("simpson_polynomial_vectors.yaml").read_text(
        encoding="utf-8"
    )
)


# ---------------------------------------------------------------------------
# Chapter 1: Engineering Fundamentals
# ---------------------------------------------------------------------------
class TestEN400Ch1Fundamentals:
    """Basic engineering calculations — unit conversions, buoyancy."""

    def test_example_1_1_mass_to_weight(self):
        """Example 1.1 (p.17): Convert 1 slug to weight in pounds."""
        from digitalmodel.naval_architecture.fundamentals import (
            mass_to_weight,
        )

        result = mass_to_weight(mass_slug=1.0)
        assert abs(result - 32.17) < 0.01

    def test_example_1_2_displaced_volume_to_weight(self):
        """Example 1.2 (p.17): 4000 ft³ displaced volume → LT."""
        from digitalmodel.naval_architecture.fundamentals import (
            displaced_volume_to_weight_lt,
        )

        result = displaced_volume_to_weight_lt(
            volume_ft3=4000.0, water="saltwater"
        )
        assert abs(result - 114.29) < 0.1

    def test_example_1_3_density_interpolation(self):
        """Example 1.3 (p.21): Interpolate fresh water density at 62.7°F."""
        from digitalmodel.naval_architecture.fundamentals import (
            interpolate_water_density,
        )

        result = interpolate_water_density(temp_f=62.7, water="freshwater")
        assert abs(result - 1.93776) < 0.00001


# ---------------------------------------------------------------------------
# Chapter 2: Hull Form and Geometry
# ---------------------------------------------------------------------------
class TestEN400Ch2HullFormGeometry:
    """Simpson's rule integration, waterplane area, sectional area."""

    def test_example_2_1_buoyant_force(self):
        """Example 2.1 (p.49): Buoyant force on 20 ft³ in salt water."""
        from digitalmodel.naval_architecture.hydrostatics import (
            buoyant_force,
        )

        result = buoyant_force(volume_ft3=20.0, water="saltwater")
        assert abs(result - 1280.0) < 1.0

    def test_example_2_2_submerged_volume_from_buoyancy(self):
        """Example 2.2 (p.49): Submerged volume for 4000 LT fresh water."""
        from digitalmodel.naval_architecture.hydrostatics import (
            submerged_volume,
        )

        result = submerged_volume(
            displacement_lt=4000.0, water="freshwater"
        )
        assert abs(result - 143590.0) < 100.0

    @pytest.mark.parametrize(
        "offsets_ft, spacing_ft, expected_area_ft2",
        [
            pytest.param(
                # Lpp=326.4 ft, 5 stations, spacing=81.6 ft
                [0.39, 12.92, 20.97, 21.71, 12.58],
                81.6,
                10523.0,
                id="example_2_3_waterplane_area",
            ),
        ],
    )
    def test_simpsons_first_rule_area(
        self, offsets_ft, spacing_ft, expected_area_ft2
    ):
        """Example 2.3 (p.70): Waterplane area via Simpson's 1st rule."""
        from digitalmodel.naval_architecture.integration import (
            simpsons_first_rule,
        )

        half_area = simpsons_first_rule(offsets_ft, spacing_ft)
        area = 2 * half_area
        assert abs(area - expected_area_ft2) < 10.0

    @pytest.mark.parametrize(
        "vector", SIMPSON_POLYNOMIAL_VECTORS, ids=lambda vector: vector["id"]
    )
    def test_simpsons_first_rule_polynomial(self, vector):
        """Integrate synthetic dimensionless polynomials against hand calculus.

        Method reference: digitalmodel.naval_architecture.integration.
        simpsons_first_rule docstring (equally spaced stations, odd count).
        All coefficients, bounds and affine constants are synthetic test inputs,
        not extracted literature values. The YAML ordinates are direct samples:

        translated_quadratic: f(x) = (x - 2)^2 + 1 on [1, 5].
        F(x) = (x - 2)^3/3 + x; F(5) = 14, F(1) = 2/3;
        integral = 14 - 2/3 = 40/3.

        mixed_sign_cubic: f(x) = x^3 - 2*x + 1 on [-2, 1].
        F(x) = x^4/4 - x^2 + x; F(1) = 1/4, F(-2) = -2;
        integral = 1/4 - (-2) = 9/4. Ordinates include both signs.

        affine_rescaled_quadratic: u = 3*x + 5 maps [1, 5] to [8, 20].
        g(u) = f((u - 5)/3) = (u - 11)^2/9 + 1.
        G(u) = (u - 11)^3/27 + u; G(20) = 47, G(8) = 7;
        integral = 47 - 7 = 40 = 3*(40/3), since du = 3*dx.

        One binary64 ULP of the rounded exact fraction allows only roundoff.
        """
        from digitalmodel.naval_architecture.integration import (
            simpsons_first_rule,
        )

        expected = float(Fraction(vector["integral"]))
        result = simpsons_first_rule(vector["ordinates"], vector["spacing"])
        assert result == pytest.approx(expected, rel=0.0, abs=ulp(expected))

    def test_simpsons_first_rule_affine_spacing(self):
        """Check the synthetic u = 3*x + 5 substitution derived above.

        F(5) - F(1) = 14 - 2/3 = 40/3 for the original quadratic;
        G(20) - G(8) = 47 - 7 = 40 for the transformed quadratic.
        The shift leaves ordinates unchanged and du = 3*dx scales the area.
        """
        from digitalmodel.naval_architecture.integration import (
            simpsons_first_rule,
        )

        vectors = {vector["id"]: vector for vector in SIMPSON_POLYNOMIAL_VECTORS}
        original = vectors["translated_quadratic"]
        transformed = vectors["affine_rescaled_quadratic"]
        scale, shift = 3.0, 5.0  # Synthetic substitution in the docstring.
        assert transformed["stations"] == [
            scale * x + shift for x in original["stations"]
        ]
        assert transformed["ordinates"] == original["ordinates"]
        assert transformed["spacing"] == scale * original["spacing"]

        original_area = simpsons_first_rule(
            original["ordinates"], original["spacing"]
        )
        transformed_area = simpsons_first_rule(
            transformed["ordinates"], transformed["spacing"]
        )
        expected = float(Fraction(transformed["integral"]))
        assert transformed_area == pytest.approx(
            scale * original_area, rel=0.0, abs=ulp(expected)
        )

    @pytest.mark.parametrize(
        "ordinates, message",
        [
            pytest.param([], "Need at least 3 ordinates", id="empty"),
            pytest.param([1.0], "Need at least 3 ordinates", id="one"),
            pytest.param([1.0, 1.0], "Need at least 3 ordinates", id="two"),
            pytest.param(
                [1.0, 1.0, 1.0, 1.0],
                "requires odd number of ordinates, got 4",
                id="even_composite",
            ),
        ],
    )
    def test_simpsons_first_rule_invalid_ordinate_count(self, ordinates, message):
        """Preserve the production count guards with synthetic unit ordinates.

        Reference: simpsons_first_rule docstring and existing ValueError guards
        in digitalmodel.naval_architecture.integration; spacing is a unit step.
        """
        from digitalmodel.naval_architecture.integration import (
            simpsons_first_rule,
        )

        with pytest.raises(ValueError, match=message):
            simpsons_first_rule(ordinates, spacing=1.0)


# ---------------------------------------------------------------------------
# Chapter 3: Hydrostatics
# ---------------------------------------------------------------------------
class TestEN400Ch3Hydrostatics:
    """Draft, displacement, trim, curves of form, inclining experiment."""

    @pytest.mark.xfail(
        reason="curves_of_form needs ship hydrostatic data tables"
    )
    def test_example_3_1_displacement_from_curves_of_form(self):
        """Example 3.1 (p.100): DDG51 displacement at 21.0 ft draft."""
        from digitalmodel.naval_architecture.curves_of_form import (
            displacement_at_draft,
        )

        result = displacement_at_draft(vessel="DDG51", draft_ft=21.0)
        assert abs(result - 8600.0) < 200.0

    def test_example_3_2_vertical_cg_shift(self):
        """Example 3.2 (p.107): FFG-7 KG shift from weight addition."""
        from digitalmodel.naval_architecture.hydrostatics import (
            vertical_cg_after_weight_change,
        )

        result = vertical_cg_after_weight_change(
            displacement_lt=4092.0,
            initial_kg_ft=18.5,
            weight_lt=100.0,
            weight_kg_ft=30.0,
        )
        assert abs(result - 18.774) < 0.01

    def test_example_3_3_transverse_cg_shift(self):
        """Example 3.3 (p.110): Transverse CG shift from weight move."""
        from digitalmodel.naval_architecture.hydrostatics import (
            transverse_cg_after_weight_shift,
        )

        result = transverse_cg_after_weight_shift(
            displacement_lt=4092.0,
            initial_tcg_ft=2.0,
            weight_moved_lt=50.0,
            distance_ft=30.0,
            direction="port",
        )
        assert abs(result - 1.633) < 0.01

    def test_inclining_experiment_gm_hand_calc(self):
        """GM from an inclining experiment, an independent hand-calculated case.

        Not EN400 Example 3.4: that example (Summer 2020 notes) reads GM from
        the slope of a tan(phi) plot, 28591 / 7986 = 3.58 ft, before solving
        for KG. The inputs here are this test's own.

        Hand calculation, GM = w d / (W tan phi), with W the displacement
        before the shift: 30 * 20 / (4092 * 0.0149) = 600 / 60.9708 =
        9.840776 ft. Adding the moved weight to W (4122 LT) gives 9.769 ft;
        the old 0.5 ft band let that through.
        """
        from digitalmodel.naval_architecture.hydrostatics import (
            gm_from_inclining_experiment,
        )

        result = gm_from_inclining_experiment(
            weight_moved_lt=30.0,
            distance_ft=20.0,
            displacement_lt=4092.0,
            tan_phi=0.0149,
        )
        assert result == pytest.approx(9.840776, rel=1e-6)


# ---------------------------------------------------------------------------
# Chapter 4: Stability
# ---------------------------------------------------------------------------
class TestEN400Ch4Stability:
    """Righting arm curves, GZ, free surface effect, damage stability."""

    @pytest.mark.parametrize(
        "heel_deg, kn_ft, kg_ft, expected_gz_ft",
        [
            # Inputs from EN400 Example 4.1 (Summer 2020 notes): DDG51 at
            # 8600 LT, KG = 23.84 ft, cross-curve KN values. Targets are
            # recalculated from those inputs, KN - 23.84 sin(heel), not the
            # printed table (see the docstring).
            pytest.param(0, 0.0, 23.84, 0.0, id="heel_0"),
            pytest.param(10, 5.08, 23.84, 0.940227, id="heel_10"),
            pytest.param(20, 10.10, 23.84, 1.946240, id="heel_20"),
            pytest.param(30, 15.02, 23.84, 3.100000, id="heel_30"),
            pytest.param(40, 19.67, 23.84, 4.345943, id="heel_40"),
        ],
    )
    def test_righting_arm_gz_correction(
        self, heel_deg, kn_ft, kg_ft, expected_gz_ft
    ):
        """GZ = KN(cross curves) - KG * sin(heel), recalculated targets.

        Each target is KN - 23.84 sin(heel) to 6 decimals, so the check is
        1e-6 ft. Hand calculation at 10 deg: 5.08 - 23.84 * 0.173648 =
        0.940227 ft. KG * tan(heel) instead of sin gives 0.876365 ft there,
        which the old 0.15 ft band let through.

        Two discrepancies with the printed Example 4.1 table: it gives 3.11 ft
        at 30 deg and 4.36 ft at 40 deg, because its sine-correction row
        prints 11.91 and 15.31 ft where 23.84 sin(30) = 11.92 and
        23.84 sin(40) = 15.3241. The published inputs give 3.100000 and
        4.345943 ft, which this test checks.
        """
        from digitalmodel.naval_architecture.stability import (
            gz_from_cross_curves,
        )

        result = gz_from_cross_curves(
            heel_deg=heel_deg, kn_ft=kn_ft, kg_ft=kg_ft
        )
        assert result == pytest.approx(expected_gz_ft, rel=0.0, abs=1e-6)

    def test_example_4_2_cosine_correction_for_tcg(self):
        """Example 4.2 (p.157): GZ with TCG offset (cosine correction)."""
        from digitalmodel.naval_architecture.stability import (
            gz_with_tcg_correction,
        )

        result = gz_with_tcg_correction(
            gz_ft=1.95, tcg_ft=0.4, heel_deg=20.0
        )
        assert abs(result - 1.574) < 0.05

    def test_example_4_4_free_surface_correction(self):
        """Example 4.4 (p.170): Free surface effect on GM."""
        from digitalmodel.naval_architecture.stability import (
            free_surface_correction,
        )

        fsc, gm_eff = free_surface_correction(
            displacement_lt=4092.0,
            kg_ft=18.9,
            km_ft=22.49,
            tank_length_ft=40.0,
            tank_breadth_ft=30.0,
            rho_fluid=1.756,
        )
        assert abs(fsc - 0.555) < 0.05
        assert abs(gm_eff - 3.035) < 0.1


# ---------------------------------------------------------------------------
# Chapter 7: Resistance and Powering
# ---------------------------------------------------------------------------
class TestEN400Ch7ResistancePowering:
    """Ship resistance, EHP, model testing, Reynolds number."""

    def test_example_7_1_shaft_horsepower(self):
        """Example 7.1 (p.253): SHP from EHP and propulsive coefficient."""
        from digitalmodel.naval_architecture.resistance import (
            shaft_horsepower,
        )

        result = shaft_horsepower(ehp=30000.0, propulsive_coefficient=0.60)
        assert abs(result - 50000.0) < 100.0

    def test_reynolds_number_450ft_15kn_hand_calc(self):
        """Rn for a 450 ft ship at 15 kn, an independent hand-calculated case.

        Not EN400 Example 7.2: that example (Summer 2020 notes) uses a 250 ft
        ship, 250 * 15 * 1.688 / 1.2791e-5 = 4.949e8.
        """
        from digitalmodel.naval_architecture.resistance import (
            reynolds_number,
        )

        result = reynolds_number(
            length_ft=450.0,
            speed_knots=15.0,
            nu=1.2791e-5,
        )
        # Hand calculation: 1 kn = 1852 m/h and 1 ft = 0.3048 m (both exact,
        # NIST SP 811), so 1 kn = 1.687810 ft/s and
        # Rn = 15 * 1.687810 * 450 / 1.2791e-5 = 8.90682e8. A 6000 ft
        # nautical mile gives 8.795e8, 1.3 % low, which the old 5 % band let
        # through.
        assert result == pytest.approx(8.90682e8, rel=1e-4)

    def test_ittc_1957_cf_model_hand_calc(self):
        """ITTC 1957 Cf for a model, an independent hand-calculated case.

        Not EN400 Example 7.3: that example (Summer 2020 notes) asks only for
        the Reynolds number of a 5 ft model at 5 ft/s,
        5 * 5 / 1.092e-5 = 2.29e6.
        """
        from digitalmodel.naval_architecture.resistance import (
            ittc_1957_cf,
        )

        rn_model = 5.0 * 15.0 / 1.2260e-5
        result = ittc_1957_cf(rn=rn_model)
        # Hand calculation with the ITTC 1957 line, Cf = 0.075/(log10 Rn - 2)^2
        # (ITTC Recommended Procedure 7.5-02-02-01): Rn = 6.117455e6,
        # log10 Rn - 2 = 4.786571, Cf = 0.075 / 22.911260 = 0.0032735.
        # A 0.070 numerator gives 0.003055, which the old 0.0005 band (15 %)
        # let through.
        assert result == pytest.approx(0.0032735, rel=1e-4)

    def test_froude_scaling_model_to_ship_hand_calc(self):
        """Model-to-ship speed by Froude scaling, an independent case.

        Not EN400 Example 7.4: that example (Summer 2020 notes) goes the other
        way, ship to model, 59.08 * sqrt(18 / 435) = 12.02 ft/s.
        """
        from digitalmodel.naval_architecture.resistance import (
            froude_speed_scaling,
        )

        result_knots = froude_speed_scaling(
            model_speed_fps=3.0,
            ship_length_ft=435.0,
            model_length_ft=15.0,
        )
        # Hand calculation: Vs = 3 * sqrt(435 / 15) = 16.15549 ft/s, and
        # 16.15549 / 1.687810 ft/s per kn = 9.57187 kn. A 6000 ft nautical
        # mile gives 9.693 kn, which the old 0.5 kn band let through.
        assert result_knots == pytest.approx(9.57187, rel=1e-4)


# ---------------------------------------------------------------------------
# Chapter 10: Submarines
# ---------------------------------------------------------------------------
class TestEN400Ch10Submarines:
    """Submarine buoyancy, trim, depth changes."""

    def test_example_10_1_mbt_capacity(self):
        """Example 10.1 (p.349): MBT water required to submerge."""
        from digitalmodel.naval_architecture.submarines import (
            mbt_capacity,
        )

        result = mbt_capacity(
            surface_disp_lt=6900.0, submerged_disp_lt=7800.0
        )
        assert abs(result - 900.0) < 1.0

    def test_water_density_compensation_hand_calc(self):
        """Water to flood for a density change, an independent case.

        Not EN400 Example 10.2: that example (Summer 2020 notes) has an
        8000 LT submarine and densities 1.9827 to 1.9890,
        8000 * (1.9890 / 1.9827 - 1) = 25.42 LT, printed as 25 LT.
        """
        from digitalmodel.naval_architecture.submarines import (
            density_compensation,
        )

        result = density_compensation(
            submerged_weight_lt=7200.0,
            rho_initial=1.9890,
            rho_final=1.9976,
        )
        # Hand calculation: the hull volume is fixed, so the buoyancy grows
        # by the density ratio. Water to flood = W (rho_f / rho_i - 1) =
        # 7200 * (1.9976 / 1.9890 - 1) = 31.1312 LT. Taking the change
        # against the final density, W (1 - rho_i / rho_f) = 30.997 LT,
        # which the old 2 LT band let through.
        assert result == pytest.approx(31.13122, rel=1e-5)

    def test_example_10_3_submerged_stability(self):
        """Example 10.3 (p.355): Submarine stability with weight shift."""
        from digitalmodel.naval_architecture.submarines import (
            submerged_bg_after_weight_shift,
        )

        result = submerged_bg_after_weight_shift(
            displacement_lt=7200.0,
            kb_ft=15.0,
            kg_ft=13.5,
            moved_weight_lt=6.0,
            old_pos_ft=10.0,
            new_pos_ft=20.0,
        )
        assert abs(result - 1.492) < 0.01
