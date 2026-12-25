"""
Test suite for catenary adapter backward compatibility.

Tests that the adapter provides 100% compatibility with the legacy
catenaryMethods.py dict-based API.

Author: Digital Model Project
Date: 2025-10-03
"""

import pytest
import math
import warnings

import numpy as np
import sys
from pathlib import Path

# Add src to path for imports
src_path = Path(__file__).parent.parent.parent / "src"
sys.path.insert(0, str(src_path))

from digitalmodel.marine_ops.marine_analysis.catenary.adapter import (
    catenaryEquation,
    catenaryForces,
    validate_catenary_data,
    ADAPTER_VERSION
)


class TestCatenaryEquationForceMethod:
    """Test force-based catenary calculation (legacy F, w, d method)."""

    def test_basic_force_calculation(self):
        """Test basic force-based calculation with known values."""
        data = {
            "F": 100000.0,
            "w": 500.0,
            "d": 100.0,
            "X": None,
            "q": None
        }

        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = catenaryEquation(data)

            # Check deprecation warning was raised
            assert len(w) == 1
            assert issubclass(w[0].category, DeprecationWarning)
            assert "deprecated" in str(w[0].message).lower()

        # Check required output fields exist
        assert "S" in result
        assert "X" in result
        assert "W" in result
        assert "THorizontal" in result

        # Check values are positive and reasonable
        assert result["S"] > 0
        assert result["X"] > 0
        assert result["W"] > 0
        assert result["THorizontal"] > 0

        # Weight should equal w * S
        assert abs(result["W"] - data["w"] * result["S"]) < 1e-6

        # Input values should be preserved
        assert result["F"] == data["F"]
        assert result["w"] == data["w"]
        assert result["d"] == data["d"]

    def test_force_method_exact_closed_form_match(self):
        """Verify the E1-E2 vertex-catenary geometry and force equilibrium."""
        data = {
            "F": 50000.0,
            "w": 250.0,
            "d": 50.0,
            "X": None,
            "q": None
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            result = catenaryEquation(data)

        # Independent E1-E2 closed form, with F in N and w in N/m.
        F = data["F"]
        w = data["w"]
        d = data["d"]

        expected_S = math.sqrt(d * (2 * F / w - d))
        expected_THorizontal = F - w * d
        a = expected_THorizontal / w
        expected_X = a * math.acosh(1 + d / a)
        expected_W = w * expected_S

        # Check exact match (within floating point precision)
        assert abs(result["S"] - expected_S) < 1e-9
        assert abs(result["X"] - expected_X) < 1e-9
        assert abs(result["W"] - expected_W) < 1e-9
        assert abs(result["THorizontal"] - expected_THorizontal) < 1e-9
        assert math.hypot(result["THorizontal"], result["W"]) == pytest.approx(F, rel=0, abs=1e-9)

    def test_force_method_multiple_scenarios(self):
        """Test force method with various parameter combinations."""
        test_cases = [
            {"F": 150000.0, "w": 600.0, "d": 120.0},
            {"F": 15000.0, "w": 150.0, "d": 30.0},
            {"F": 500000.0, "w": 2000.0, "d": 200.0},
        ]

        for params in test_cases:
            data = {**params, "X": None, "q": None}

            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                result = catenaryEquation(data)

            # Verify W = w * S relationship
            assert abs(result["W"] - params["w"] * result["S"]) < 1e-6

            # Verify THorizontal < F (horizontal component < total force)
            assert result["THorizontal"] < params["F"]

    def test_force_method_invalid_inputs(self):
        """Test that invalid inputs raise appropriate errors."""
        # F/w <= d should fail
        with pytest.raises(ValueError, match=r"F must exceed w\*d"):
            data = {"F": 100.0, "w": 50.0, "d": 100.0, "X": None, "q": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)

        # Negative F
        with pytest.raises(ValueError, match="F, w and d must be finite and positive"):
            data = {"F": -100.0, "w": 50.0, "d": 50.0, "X": None, "q": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)

        # Zero w
        with pytest.raises(ValueError, match="F, w and d must be finite and positive"):
            data = {"F": 1000.0, "w": 0.0, "d": 50.0, "X": None, "q": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)


class TestCatenaryEquationAngleMethod:
    """Test angle-based catenary calculation (legacy q, d method)."""

    def test_basic_angle_calculation(self):
        """Test basic angle-based calculation."""
        data = {
            "q": 30.0,
            "d": 100.0,
            "F": None,
            "w": None,
            "X": None
        }

        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = catenaryEquation(data)

            # Check deprecation warning
            assert len(w) == 1
            assert issubclass(w[0].category, DeprecationWarning)

        # Check required output fields
        assert "S" in result
        assert "X" in result
        assert "BendRadius" in result

        # Check values are positive
        assert result["S"] > 0
        assert result["X"] > 0
        assert result["BendRadius"] > 0

        # Input values should be preserved
        assert result["q"] == data["q"]
        assert result["d"] == data["d"]

    def test_angle_method_exact_legacy_match(self):
        """Angle method against a hand-worked catenary.

        q is measured from the vertical, so the line meets the fairlead at
        theta = 90 - q to the horizontal. With the catenary parameter a, a
        line hanging from its vertex obeys d = a (cosh(X/a) - 1),
        S = a sinh(X/a) and tan(theta) = sinh(X/a), so sec(theta) =
        cosh(X/a) and a = d cos(theta) / (1 - cos(theta)).

        At q = 30 deg, theta = 60 deg and cos(theta) = 1/2, so a = d,
        S = d tan(60) = d sqrt(3) and X = d asinh(sqrt(3)) = d ln(2 + sqrt(3)).
        The old case, q = 45 deg, has theta = q, so it could not tell
        90 - q from q.
        """
        d = 80.0
        data = {"q": 30.0, "d": d, "F": None, "w": None, "X": None}

        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            result = catenaryEquation(data)

        assert result["BendRadius"] == pytest.approx(d, rel=1e-12)
        assert result["S"] == pytest.approx(d * math.sqrt(3.0), rel=1e-12)
        assert result["X"] == pytest.approx(
            d * math.log(2.0 + math.sqrt(3.0)), rel=1e-12
        )
        # The returned shape closes on the stated depth and arc length.
        a, x = result["BendRadius"], result["X"]
        assert a * (math.cosh(x / a) - 1.0) == pytest.approx(d, rel=1e-12)
        assert a * math.sinh(x / a) == pytest.approx(result["S"], rel=1e-12)

    def test_angle_method_various_angles(self):
        """Test angle method with various angle values."""
        test_angles = [10, 20, 30, 45, 60, 75, 85]

        for q in test_angles:
            data = {"q": q, "d": 100.0, "F": None, "w": None, "X": None}

            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                result = catenaryEquation(data)

            # All results should be positive
            assert result["S"] > 0
            assert result["X"] > 0
            assert result["BendRadius"] > 0

            # As angle increases, bend radius should decrease
            # (steeper angle = tighter bend)

    def test_angle_method_invalid_inputs(self):
        """Test that invalid angle inputs raise errors."""
        # Angle > 90
        with pytest.raises(ValueError, match="Angle q must be between 0 and 90"):
            data = {"q": 95.0, "d": 100.0, "F": None, "w": None, "X": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)

        # Negative angle
        with pytest.raises(ValueError, match="Angle q must be between 0 and 90"):
            data = {"q": -10.0, "d": 100.0, "F": None, "w": None, "X": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)

        # Negative d
        with pytest.raises(ValueError, match="Vertical distance d must be positive"):
            data = {"q": 30.0, "d": -50.0, "F": None, "w": None, "X": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)


class TestCatenaryEquationEdgeCases:
    """Test edge cases and error handling."""

    def test_missing_required_parameter(self):
        """Test that missing 'd' parameter raises error."""
        with pytest.raises(ValueError, match="Required parameter 'd'"):
            data = {"F": 1000.0, "w": 50.0, "X": None, "q": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)

    def test_insufficient_parameters(self):
        """Test that insufficient parameters raise error."""
        with pytest.raises(ValueError, match="Insufficient parameters"):
            data = {"d": 100.0, "F": None, "w": None, "X": None, "q": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)

    def test_x_based_not_implemented(self):
        """Test that X-based method raises NotImplementedError."""
        with pytest.raises(NotImplementedError, match="X-based calculation not implemented"):
            data = {"X": 200.0, "d": 100.0, "F": None, "w": None, "q": None}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryEquation(data)

    def test_deprecation_warning_content(self):
        """Test that deprecation warning has correct message."""
        data = {"q": 30.0, "d": 100.0, "F": None, "w": None, "X": None}

        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            catenaryEquation(data)

            assert len(w) == 1
            message = str(w[0].message).lower()
            assert "deprecated" in message
            assert "catenary" in message or "adapter" in message


class TestCatenaryForces:
    """Test catenary forces calculation."""

    def test_basic_forces_calculation(self):
        """Test basic forces calculation."""
        data = {
            "weightPerUnitLength": 500.0,
            "S": 150.0,
            "q": 30.0
        }

        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = catenaryForces(data)

            # Check deprecation warning
            assert len(w) == 1
            assert issubclass(w[0].category, DeprecationWarning)

        # Check output fields
        assert "Fv" in result
        assert "F" in result
        assert "Fh" in result

        # Check values
        assert result["Fv"] > 0
        assert result["F"] > 0
        assert result["Fh"] > 0

        # Fv should equal weightPerUnitLength * S
        expected_Fv = data["weightPerUnitLength"] * data["S"]
        assert abs(result["Fv"] - expected_Fv) < 1e-9

    def test_forces_exact_legacy_match(self):
        """Fairlead forces against a hand-worked case.

        The suspended weight is carried by the vertical component,
        Fv = w S = 600 * 200 = 120000 N. The line meets the fairlead at
        theta = 90 - q = 60 deg to the horizontal (q from the vertical), so
        F = Fv / sin(60) = 2 Fv / sqrt(3) = 138564.065 N and
        Fh = F cos(60) = Fv / sqrt(3) = 69282.032 N. The old case,
        q = 45 deg, has sin = cos, so it could not tell 90 - q from q.
        """
        data = {"weightPerUnitLength": 600.0, "S": 200.0, "q": 30.0}

        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            result = catenaryForces(data)

        fv = 120000.0
        assert result["Fv"] == pytest.approx(fv, rel=1e-12)
        assert result["F"] == pytest.approx(2.0 * fv / math.sqrt(3.0), rel=1e-12)
        assert result["Fh"] == pytest.approx(fv / math.sqrt(3.0), rel=1e-12)
        assert math.hypot(result["Fh"], result["Fv"]) == pytest.approx(
            result["F"], rel=1e-12
        )

    def test_forces_various_scenarios(self):
        """Test forces with various parameter combinations."""
        test_cases = [
            {"weightPerUnitLength": 300.0, "S": 100.0, "q": 20.0},
            {"weightPerUnitLength": 800.0, "S": 250.0, "q": 50.0},
            {"weightPerUnitLength": 450.0, "S": 180.0, "q": 35.0},
        ]

        for params in test_cases:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                result = catenaryForces(params)

            # Verify Fv = w * S
            expected_Fv = params["weightPerUnitLength"] * params["S"]
            assert abs(result["Fv"] - expected_Fv) < 1e-9

            # Verify F > Fv (total force > vertical component)
            assert result["F"] >= result["Fv"]

            # Verify Fh > 0 (horizontal component exists)
            assert result["Fh"] > 0

    def test_forces_invalid_inputs(self):
        """Test that invalid inputs raise errors."""
        # Missing parameter
        with pytest.raises(ValueError, match="Missing required parameters"):
            data = {"weightPerUnitLength": 500.0, "S": 100.0}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryForces(data)

        # Negative weight
        with pytest.raises(ValueError, match="weightPerUnitLength must be positive"):
            data = {"weightPerUnitLength": -500.0, "S": 100.0, "q": 30.0}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryForces(data)

        # Invalid angle
        with pytest.raises(ValueError, match="Angle q must be between"):
            data = {"weightPerUnitLength": 500.0, "S": 100.0, "q": 95.0}
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                catenaryForces(data)


class TestValidation:
    """Test validation helper functions."""

    def test_validate_force_method(self):
        """Test validation for force method."""
        valid_data = {"F": 1000.0, "w": 50.0, "d": 100.0}
        # Should not raise
        validate_catenary_data(valid_data, "force")

        invalid_data = {"F": 1000.0, "w": 50.0}  # Missing d
        with pytest.raises(ValueError, match="Missing required parameters"):
            validate_catenary_data(invalid_data, "force")

    def test_validate_angle_method(self):
        """Test validation for angle method."""
        valid_data = {"q": 30.0, "d": 100.0}
        # Should not raise
        validate_catenary_data(valid_data, "angle")

        invalid_data = {"q": 30.0}  # Missing d
        with pytest.raises(ValueError, match="Missing required parameters"):
            validate_catenary_data(invalid_data, "angle")

    def test_validate_unknown_method(self):
        """Test validation with unknown method."""
        with pytest.raises(ValueError, match="Unknown method"):
            validate_catenary_data({"d": 100.0}, "unknown")


class TestIntegration:
    """Integration tests combining multiple functions."""

    def test_force_then_forces(self):
        """Test using catenaryEquation then catenaryForces."""
        # First calculate catenary geometry
        catenary_data = {
            "F": 80000.0,
            "w": 400.0,
            "d": 90.0,
            "X": None,
            "q": None
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            catenary_result = catenaryEquation(catenary_data)

        # Now calculate forces (need to add q parameter)
        # In practice, q would be derived from geometry
        # For this test, use a known angle
        forces_data = {
            "weightPerUnitLength": catenary_data["w"],
            "S": catenary_result["S"],
            "q": 35.0  # Example angle
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            forces_result = catenaryForces(forces_data)

        # Verify consistency
        assert forces_result["Fv"] == catenary_data["w"] * catenary_result["S"]

    def test_angle_workflow(self):
        """Test complete angle-based workflow."""
        # Calculate geometry from angle
        geometry_data = {
            "q": 40.0,
            "d": 120.0,
            "F": None,
            "w": None,
            "X": None
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            geometry_result = catenaryEquation(geometry_data)

        # Use results in forces calculation
        forces_data = {
            "weightPerUnitLength": 550.0,
            "S": geometry_result["S"],
            "q": geometry_data["q"]
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            forces_result = catenaryForces(forces_data)

        # All values should be positive and consistent
        assert all(v > 0 for k, v in forces_result.items()
                   if k in ["Fv", "F", "Fh"])


def _quiet(func, data):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return func(data)


class TestNonFiniteInputsRefused:
    """NaN and inf pass a plain `<= 0` guard; they must be refused (#6264)."""

    BAD = [float("nan"), np.float64("nan"), float("inf"), -float("inf")]

    @pytest.mark.parametrize("d", BAD)
    def test_angle_method_refuses_non_finite_d(self, d):
        data = {"q": 30.0, "d": d, "F": None, "w": None, "X": None}
        with pytest.raises(ValueError, match="d must be positive and finite"):
            _quiet(catenaryEquation, data)

    @pytest.mark.parametrize("key", ["weightPerUnitLength", "S"])
    @pytest.mark.parametrize("bad", BAD)
    def test_forces_refuse_non_finite_weight_or_length(self, key, bad):
        data = {"weightPerUnitLength": 600.0, "S": 200.0, "q": 30.0, key: bad}
        with pytest.raises(ValueError, match="must be positive and finite"):
            _quiet(catenaryForces, data)

    @pytest.mark.parametrize("key", ["weightPerUnitLength", "S"])
    def test_forces_refuse_zero_numpy_int(self, key):
        data = {"weightPerUnitLength": 600.0, "S": 200.0, "q": 30.0,
                key: np.int32(0)}
        with pytest.raises(ValueError, match="must be positive"):
            _quiet(catenaryForces, data)

    def test_numpy_int_inputs_still_accepted(self):
        """int32 inputs give the same hand-worked result as floats."""
        forces = _quiet(catenaryForces, {"weightPerUnitLength": np.int32(600),
                                         "S": np.int32(200), "q": np.int32(30)})
        assert forces["Fv"] == pytest.approx(120000.0, rel=1e-12)
        assert forces["F"] == pytest.approx(240000.0 / math.sqrt(3.0), rel=1e-12)
        floats = _quiet(catenaryEquation, {"q": 30.0, "d": 100.0, "F": None,
                                           "w": None, "X": None})
        ints = _quiet(catenaryEquation, {"q": np.int32(30), "d": np.int32(100),
                                         "F": None, "w": None, "X": None})
        assert ints["S"] == pytest.approx(floats["S"], rel=1e-12)
        assert ints["BendRadius"] == pytest.approx(floats["BendRadius"], rel=1e-12)


class TestAdapterMetadata:
    """Test adapter version and metadata."""

    def test_version_available(self):
        """Test that adapter version is defined."""
        assert ADAPTER_VERSION is not None
        assert isinstance(ADAPTER_VERSION, str)
        assert len(ADAPTER_VERSION) > 0

    def test_module_exports(self):
        """Test that module exports expected functions."""
        from digitalmodel.marine_ops.marine_analysis.catenary import adapter

        assert hasattr(adapter, 'catenaryEquation')
        assert hasattr(adapter, 'catenaryForces')
        assert hasattr(adapter, 'validate_catenary_data')


if __name__ == "__main__":
    # Run tests with verbose output
    pytest.main([__file__, "-v", "--tb=short"])
