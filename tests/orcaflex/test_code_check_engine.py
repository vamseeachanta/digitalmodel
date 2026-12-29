"""Tests for digitalmodel.orcaflex.code_check_engine module."""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.orcaflex.code_check_engine import (
    APIRP2RDInput,
    APIRP2SKInput,
    DNVOSF201Input,
    LoadCondition,
    MooringCodeCheckResult,
    SafetyClass,
    UtilisationEnvelope,
    check_api_rp_2rd,
    check_dnv_os_f201,
    check_mooring_api_2sk,
)


class TestAPIRP2RD:
    """Tests for API RP 2RD riser code check."""

    def test_low_load_passes(self):
        """Low tension and bending should give utilisation < 1."""
        pipe = APIRP2RDInput()
        arc = np.array([0.0, 100.0, 200.0])
        tensions = np.array([100.0, 150.0, 200.0])
        moments = np.array([10.0, 20.0, 30.0])
        results = check_api_rp_2rd(pipe, arc, tensions, moments)
        assert len(results) == 3
        for r in results:
            assert r.utilisation < 1.0

    def test_high_load_fails(self):
        """Very high tension should give utilisation > 1."""
        pipe = APIRP2RDInput(wall_thickness=0.015)  # thin wall
        arc = np.array([0.0])
        tensions = np.array([50000.0])  # very high
        moments = np.array([5000.0])
        results = check_api_rp_2rd(pipe, arc, tensions, moments)
        assert results[0].utilisation > 1.0
        assert results[0].model_dump(by_alias=True)["pass"] is False

    def test_utilisation_increases_with_load(self):
        """Higher loads should give higher utilisation."""
        pipe = APIRP2RDInput()
        arc = np.array([0.0, 0.0])
        t_low = np.array([100.0, 500.0])
        m = np.array([10.0, 10.0])
        results = check_api_rp_2rd(pipe, arc, t_low, m)
        assert results[1].utilisation > results[0].utilisation

    def test_design_factor_effect(self):
        """Lower design factor should give higher utilisation."""
        pipe_strict = APIRP2RDInput(design_factor=0.5)
        pipe_lenient = APIRP2RDInput(design_factor=0.8)
        arc = np.array([0.0])
        t = np.array([500.0])
        m = np.array([50.0])
        r_strict = check_api_rp_2rd(pipe_strict, arc, t, m)
        r_lenient = check_api_rp_2rd(pipe_lenient, arc, t, m)
        assert r_strict[0].utilisation > r_lenient[0].utilisation


class TestDNVOSF201:
    """Tests for DNV-OS-F201 combined loading check."""

    def test_low_load_passes(self):
        """Low combined loading should pass."""
        pipe = DNVOSF201Input()
        arc = np.array([0.0, 50.0, 100.0])
        t = np.array([100.0, 200.0, 300.0])
        m = np.array([10.0, 20.0, 30.0])
        results = check_dnv_os_f201(pipe, arc, t, m)
        assert len(results) == 3
        for r in results:
            assert r.utilisation < 1.0

    def test_safety_class_factors(self):
        """Higher safety class should give stricter check."""
        pipe_low = DNVOSF201Input(safety_class=SafetyClass.LOW)
        pipe_high = DNVOSF201Input(safety_class=SafetyClass.HIGH)
        assert pipe_high.safety_class_factor() > pipe_low.safety_class_factor()

    def test_high_load_fails(self):
        """Extreme loading should fail."""
        pipe = DNVOSF201Input(wall_thickness=0.012)  # thin
        arc = np.array([0.0])
        t = np.array([20000.0])
        m = np.array([3000.0])
        results = check_dnv_os_f201(pipe, arc, t, m)
        assert results[0].utilisation > 1.0


RISER_CHECKS = {
    "api": (APIRP2RDInput, check_api_rp_2rd),
    "dnv": (DNVOSF201Input, check_dnv_os_f201),
}


def _limit_tension_kN(code, utilisation):
    """Pure tension (kN) that gives the stated utilisation.

    API: u = (T / Ty) / design_factor, so T = u * design_factor * Ty.
    DNV: u = gamma_SC * gamma_m * (T / Sp)^2, so T = Sp * sqrt(u / (gamma_SC * gamma_m)).
    """
    if code == "api":
        pipe = APIRP2RDInput()
        return utilisation * pipe.design_factor * pipe.yield_tension / 1000.0
    pipe = DNVOSF201Input()
    gamma = pipe.safety_class_factor() * pipe.material_factor
    return pipe.plastic_axial_resistance / 1000.0 * math.sqrt(utilisation / gamma)


@pytest.mark.parametrize("code", RISER_CHECKS)
class TestRiserChecksFailClosed:
    """Direct calls are guarded like the workflow route (#3280 C02, C03, C04, C06)."""

    @pytest.mark.parametrize("true_value, reported, passes", [
        (1.00004, 1.0, False),  # rounds to 1.0 but exceeds the limit
        (0.99996, 1.0, True),
        (0.9998, 0.9998, True),
        (1.0002, 1.0002, False),
    ])
    def test_verdict_uses_the_unrounded_utilisation(self, code, true_value, reported, passes):
        model, check = RISER_CHECKS[code]
        result = check(model(), [0.0], [_limit_tension_kN(code, true_value)], [0.0])[0]
        assert result.utilisation == pytest.approx(true_value, abs=1e-9)
        assert round(result.utilisation, 4) == reported
        assert UtilisationEnvelope(arc_lengths=[0], utilisations=[result.utilisation]).passes() is passes
        assert result.pass_ is passes

    @pytest.mark.parametrize("changes, message", [
        ({"wall_thickness": 0.4}, "twice wall_thickness"),
        ({"outer_diameter": 0.05, "wall_thickness": 0.025}, "twice wall_thickness"),
        ({"smys": math.inf, "smts": math.inf}, "smys must be finite"),
        ({"outer_diameter": math.inf}, "outer_diameter must be finite"),
    ])
    def test_unusable_pipe_is_refused(self, code, changes, message):
        with pytest.raises(ValidationError, match=message):
            RISER_CHECKS[code][0](**changes)

    def test_zero_capacity_is_refused_not_zero_utilisation(self, code):
        """Set after construction, so only the capacity check can catch it."""
        model, check = RISER_CHECKS[code]
        pipe = model()
        pipe.smys = 0.0
        with pytest.raises(ValueError, match="must be finite and positive"):
            check(pipe, [0.0], [1.0e9], [1.0e9])

    @pytest.mark.parametrize("position, name", [
        (0, "arc_lengths"), (1, "tensions_kN"), (2, "bending_moments_kNm")])
    @pytest.mark.parametrize("value", [math.nan, math.inf])
    def test_nonfinite_station_or_load_is_named(self, code, position, name, value):
        model, check = RISER_CHECKS[code]
        arrays = [[0.0], [100.0], [10.0]]
        arrays[position] = [value]
        with pytest.raises(ValueError, match=f"{name} must be finite"):
            check(model(), *arrays)

    def test_load_length_must_match_the_stations(self, code):
        model, check = RISER_CHECKS[code]
        with pytest.raises(ValueError, match="tensions_kN .* one value per arc length"):
            check(model(), [0.0, 1.0], [100.0], [10.0, 10.0])


def test_nonzero_pressure_is_refused():
    """C03: pressure is not in either criterion, so it cannot be cleared."""
    loads = ([0.0], [100.0], [10.0])
    with pytest.raises(ValueError, match="pressures_MPa is nonzero"):
        check_api_rp_2rd(APIRP2RDInput(), *loads, [5.0])
    with pytest.raises(ValueError, match="external_pressure_MPa is nonzero"):
        check_dnv_os_f201(DNVOSF201Input(), *loads, [5.0])
    with pytest.raises(ValueError, match="internal_pressure_MPa is nonzero"):
        check_dnv_os_f201(DNVOSF201Input(), *loads, None, [5.0])
    assert check_api_rp_2rd(APIRP2RDInput(), *loads, [0.0])[0].pass_
    assert check_dnv_os_f201(DNVOSF201Input(), *loads, [0.0], [0.0])[0].pass_


def test_unapplied_condition_factor_is_refused():
    """C04: the factor does not enter the calculation."""
    with pytest.raises(ValueError, match="condition_factor is not applied"):
        check_dnv_os_f201(DNVOSF201Input(condition_factor=1.2), [0.0], [100.0], [10.0])


class TestAPIRP2SK:
    """Tests for API RP 2SK mooring safety factor check."""

    def test_intact_safety_factor(self):
        """Intact condition should require SF = 1.67."""
        inp = APIRP2SKInput(mbl_kN=7000.0, condition=LoadCondition.EXTREME)
        assert inp.required_safety_factor() == pytest.approx(1.67)

    def test_damaged_safety_factor(self):
        """Damaged condition should require SF = 1.25."""
        inp = APIRP2SKInput(mbl_kN=7000.0, condition=LoadCondition.ACCIDENTAL)
        assert inp.required_safety_factor() == pytest.approx(1.25)

    def test_input_requires_breaking_load(self):
        with pytest.raises(ValidationError, match="mbl_kN"):
            APIRP2SKInput()

    def test_temporary_condition_factor_not_established(self):
        """#5703: API RP 2SK (2005) Sec. 7.2, Table 5 has no temporary row.

        On main before #5703 this condition returned an uncited 1.05.
        """
        inp = APIRP2SKInput(mbl_kN=7000.0, condition=LoadCondition.TEMPORARY)
        with pytest.raises(ValueError, match="not established"):
            inp.required_safety_factor()
        with pytest.raises(ValueError, match="Table 5"):
            check_mooring_api_2sk("ML1", 3000.0, 7000.0, LoadCondition.TEMPORARY)

    def test_citation_names_2005_table_5(self):
        """#5703: the factors are in Sec. 7.2, Table 5, not Sec. 6.2, Table 1."""
        for doc in (APIRP2SKInput.__doc__, check_mooring_api_2sk.__doc__):
            assert "Sec. 7.2, Table 5" in doc
            assert "6.2" not in doc

    def test_mooring_check_passes(self):
        """Low tension relative to MBL should pass."""
        result = check_mooring_api_2sk(
            line_name="ML1",
            max_tension_kN=3000.0,
            mbl_kN=7000.0,
            condition=LoadCondition.EXTREME,
        )
        assert result.model_dump(by_alias=True)["pass"] is True
        assert result.safety_factor > 1.67

    def test_mooring_check_fails(self):
        """High tension should fail."""
        result = check_mooring_api_2sk(
            line_name="ML1",
            max_tension_kN=6000.0,
            mbl_kN=7000.0,
            condition=LoadCondition.EXTREME,
        )
        assert result.model_dump(by_alias=True)["pass"] is False

    def test_utilisation_format(self):
        """Utilisation should be ratio of max tension to allowable."""
        result = check_mooring_api_2sk("ML1", 4000.0, 7000.0)
        assert 0 < result.utilisation < 2.0

    @pytest.mark.parametrize(
        "tension", [-100.0, math.nan, math.inf, -math.inf, False, True, np.bool_(False)]
    )
    def test_invalid_maximum_tension_rejected(self, tension):
        with pytest.raises(ValueError, match="max_tension_kN"):
            check_mooring_api_2sk("ML1", tension, 1000.0)

    @pytest.mark.parametrize("mbl", [True, np.bool_(True)])
    def test_boolean_breaking_load_rejected(self, mbl):
        with pytest.raises(ValueError, match="mbl_kN"):
            check_mooring_api_2sk("ML1", 0.5, mbl)

    def test_unloaded_line(self):
        result = check_mooring_api_2sk("ML1", 0.0, 1000.0)
        assert result.safety_factor == math.inf
        assert result.utilisation == 0.0
        assert result.pass_ is True


class TestUtilisationEnvelope:
    """Tests for utilisation envelope."""

    def test_max_utilisation(self):
        """Max utilisation should be the highest value."""
        env = UtilisationEnvelope(
            arc_lengths=[0, 50, 100],
            utilisations=[0.5, 0.9, 0.7],
        )
        assert env.max_utilisation == pytest.approx(0.9)
        assert env.max_utilisation_location == pytest.approx(50.0)

    def test_passes(self):
        """Should pass if all utilisations below limit."""
        env = UtilisationEnvelope(arc_lengths=[0, 1, 2], utilisations=[0.5, 0.7, 0.9])
        assert env.passes(limit=1.0) is True
        assert env.passes(limit=0.8) is False

    @pytest.mark.parametrize("utilisations", [[], [0.5, math.nan]])
    def test_unestablished_envelope_does_not_pass(self, utilisations):
        assert UtilisationEnvelope(arc_lengths=list(range(len(utilisations))), utilisations=utilisations).passes() is False

    def test_to_dict(self):
        """Dict export should contain required keys."""
        env = UtilisationEnvelope(
            arc_lengths=[0, 100],
            utilisations=[0.5, 0.8],
            code_standard="API_RP_2RD",
        )
        d = env.to_dict()
        assert d["code_standard"] == "API_RP_2RD"
        assert d["overall_pass"] is True
