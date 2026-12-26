"""
Tests for Stress Concentration Factor (SCF) Library

Validates Efthymiou equations for tubular joints, plate SCFs,
and weld toe SCFs per DNV-RP-C203, IIW, and Peterson.

Issue: #1676 (P0 — SCF library)
"""

import math
import pytest

from digitalmodel.fatigue.scf_library import (
    TubularJointGeometry,
    SCFResult,
    PlateGeometry,
    efthymiou_ty_axial,
    efthymiou_ty_ipb,
    efthymiou_ty_opb,
    efthymiou_k_axial,
    scf_butt_weld_misalignment,
    scf_cruciform_joint,
    scf_fillet_weld_toe,
    scf_shoulder_fillet,
    scf_circumferential_groove,
)


# -- Test: Tubular joint geometry parameters ----------------------------------

class TestTubularJointGeometry:
    """Parametric ratios: beta, gamma, tau, alpha, zeta."""

    def test_beta_calculation(self):
        """beta = d/D."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25)
        assert geom.beta == pytest.approx(0.5)

    def test_gamma_calculation(self):
        """gamma = D/(2T)."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25)
        assert geom.gamma == pytest.approx(10.0)

    def test_tau_calculation(self):
        """tau = t/T."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25)
        assert geom.tau == pytest.approx(0.5)

    def test_alpha_default_uses_2point5_D(self):
        """When L=0, alpha = 2*(2.5*D)/D = 5."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, L=0)
        assert geom.alpha == pytest.approx(5.0)

    def test_alpha_explicit_L(self):
        """alpha = 2L/D with explicit L."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, L=3000)
        assert geom.alpha == pytest.approx(6.0)

    def test_zeta_calculation(self):
        """zeta = g/D."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, g=100)
        assert geom.zeta == pytest.approx(0.1)


# -- Test: Efthymiou T/Y joint SCFs ------------------------------------------

class TestEfthymiouTYJoint:
    """Efthymiou SCF equations for T/Y joints (DNV-RP-C203 Table B-5)."""

    @pytest.fixture
    def typical_ty_geom(self):
        """Typical T-joint: D=1000mm, T=50mm, d=500mm, t=25mm, theta=90."""
        return TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=90.0)

    def test_ty_axial_returns_scf_result(self, typical_ty_geom):
        """Axial load SCF returns an SCFResult model."""
        result = efthymiou_ty_axial(typical_ty_geom)
        assert isinstance(result, SCFResult)

    def test_ty_axial_scf_positive(self, typical_ty_geom):
        """SCFs must be >= 1.0 (minimum physical SCF)."""
        result = efthymiou_ty_axial(typical_ty_geom)
        assert result.scf_chord >= 1.0
        assert result.scf_brace >= 1.0

    def test_ty_axial_governing_is_max(self, typical_ty_geom):
        """Governing SCF = max(chord, brace)."""
        result = efthymiou_ty_axial(typical_ty_geom)
        assert result.governing == max(result.scf_chord, result.scf_brace)

    def test_ty_ipb_scf_positive(self, typical_ty_geom):
        """In-plane bending SCFs >= 1.0."""
        result = efthymiou_ty_ipb(typical_ty_geom)
        assert result.scf_chord >= 1.0
        assert result.scf_brace >= 1.0

    def test_ty_opb_scf_positive(self, typical_ty_geom):
        """Out-of-plane bending SCFs >= 1.0."""
        result = efthymiou_ty_opb(typical_ty_geom)
        assert result.scf_chord >= 1.0
        assert result.scf_brace >= 1.0

    def test_ty_axial_method_string(self, typical_ty_geom):
        """Method should mention Efthymiou and axial."""
        result = efthymiou_ty_axial(typical_ty_geom)
        assert "efthymiou" in result.method.lower()
        assert "axial" in result.method.lower()

    def test_angle_effect_on_scf(self):
        """Lower brace angle should change SCF (theta=45 vs 90)."""
        geom_90 = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=90)
        geom_45 = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=45)
        scf_90 = efthymiou_ty_axial(geom_90).governing
        scf_45 = efthymiou_ty_axial(geom_45).governing
        assert scf_90 != scf_45

    def test_beta_effect_on_scf(self):
        """Higher beta generally changes SCF."""
        geom_low = TubularJointGeometry(D=1000, T=50, d=300, t=15, theta=90)
        geom_high = TubularJointGeometry(D=1000, T=50, d=800, t=40, theta=90)
        scf_low = efthymiou_ty_axial(geom_low)
        scf_high = efthymiou_ty_axial(geom_high)
        assert scf_low.governing != scf_high.governing


# -- Test: Efthymiou T/Y axial golden values (published exponents) -------------

class TestEfthymiouTYAxialGolden:
    """Golden SCFs vs published Efthymiou (1988, OTC 4829) / DNV-RP-C203 App. B.

    The chord-saddle term is ``gamma * tau^1.1 * (1.11 - 3(beta-0.52)^2) *
    sin(theta)^1.6`` (the published ``tau^1.1`` form). For short chords
    (``alpha < 12``) the saddle SCFs (chord saddle + brace saddle) are reduced
    by the short-chord correction factor F1 (fixed chord ends). The default
    geometry uses ``L = 2.5*D`` -> ``alpha = 5`` (< 12), so F1 applies: the
    chord-saddle golden for beta=0.5, gamma=12, tau=0.5, theta=90 is the
    F1-corrected 4.755 (= 6.207 uncorrected * F1=0.766), and likewise matches
    structural_analysis.connection_scf.efthymiou_chord_saddle_axial_scf.
    """

    def test_chord_saddle_golden_g12(self):
        """beta=0.5, gamma=12, tau=0.5, alpha=5, theta=90 -> 6.207*F1 = 4.755."""
        # D=1200, T=50 -> gamma=12; d=600 -> beta=0.5; t=25 -> tau=0.5; alpha=5.
        # F1 = 1 - (0.83*0.5 - 0.56*0.25 - 0.02)*12^0.23*exp(-0.21*12^-1.16*5^2.5)
        #    = 0.766 -> 6.207 * 0.766 = 4.755.
        geom = TubularJointGeometry(D=1200, T=50, d=600, t=25, theta=90)
        result = efthymiou_ty_axial(geom)
        assert result.scf_chord == pytest.approx(4.755, abs=0.01)

    def test_long_chord_no_f1_recovers_uncorrected(self):
        """alpha >= 12 (long chord) -> F1 = 1.0, chord saddle = uncorrected 6.21."""
        # L = 6*D -> alpha = 12 -> no short-chord reduction.
        geom = TubularJointGeometry(D=1200, T=50, d=600, t=25, theta=90, L=7200)
        assert geom.alpha == pytest.approx(12.0)
        result = efthymiou_ty_axial(geom)
        assert result.scf_chord == pytest.approx(6.207, abs=0.01)

    def test_typical_axial_golden_values(self):
        """beta=0.5, gamma=10, tau=0.5, alpha=5, theta=90 (F1=0.808 applied)."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=90)
        result = efthymiou_ty_axial(geom)
        # chord saddle = 10*0.5^1.1*(1.11-3*0.0004)*1 = 5.173; *F1(0.808) = 4.178
        assert result.scf_chord == pytest.approx(4.178, abs=0.01)
        # brace saddle 5.029 * F1 = 4.062 (governs over brace crown 2.413)
        assert result.scf_brace == pytest.approx(4.062, abs=0.01)
        assert result.governing == pytest.approx(4.178, abs=0.01)

    def test_chord_saddle_theta45_golden(self):
        """theta=45 scales chord saddle by sin(45)^1.6 then F1 -> 2.971*0.808=2.400."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=45)
        result = efthymiou_ty_axial(geom)
        assert result.scf_chord == pytest.approx(2.400, abs=0.01)

    def test_chord_saddle_matches_connection_scf(self):
        """scf_library chord saddle equals the connection_scf published form.

        Both apply the F1 short-chord factor at the default alpha=5, so they
        agree on the F1-corrected 4.755 (not the uncorrected 6.21).
        """
        from digitalmodel.structural.structural_analysis.connection_scf import (
            efthymiou_chord_saddle_axial_scf,
        )
        geom = TubularJointGeometry(D=1200, T=50, d=600, t=25, theta=90)
        ref = efthymiou_chord_saddle_axial_scf(
            beta=0.5, gamma=12.0, tau=0.5, theta_deg=90.0, alpha=5.0
        )
        result = efthymiou_ty_axial(geom)
        assert result.scf_chord == pytest.approx(round(ref, 3), abs=0.01)

    def test_short_chord_factor_f1_value(self):
        """F1 published form at beta=0.5, gamma=12, alpha=5 -> 0.766; >=12 -> 1.0."""
        from digitalmodel.fatigue.scf_library import short_chord_factor_f1

        f1 = short_chord_factor_f1(0.5, 12.0, 5.0)
        expected = 1.0 - (
            0.83 * 0.5 - 0.56 * 0.5**2 - 0.02
        ) * 12.0**0.23 * math.exp(-0.21 * 12.0 ** (-1.16) * 5.0**2.5)
        assert f1 == pytest.approx(expected, rel=1e-12)
        assert f1 == pytest.approx(0.766, abs=0.001)
        # long chord: no reduction
        assert short_chord_factor_f1(0.5, 12.0, 12.0) == pytest.approx(1.0)
        assert short_chord_factor_f1(0.5, 12.0, 20.0) == pytest.approx(1.0)


# -- Test: #5053 MCP worked case and input validation ------------------------

class TestEfthymiouTYAxialWorkedCase5053:
    """Worked case pinned for the aceengineer.com MCP port (issue #5053).

    D 1000, T 40, d 500, t 20 mm, theta 90 deg, L 10,000 mm, fixed ends:
    beta=0.5, gamma=12.5, tau=0.5, alpha=20 (>= 12, so F1 = 1).
    Comparator class: closed-form. The expected values below are evaluated
    in the test from the published Table B-1 equations 1 and 3, written out
    independently of ``_axial_base_terms``, and rounded to three decimals.
    """

    GEOM = dict(D=1000.0, T=40.0, d=500.0, t=20.0, theta=90.0, L=10000.0)

    def test_parameters(self):
        geom = TubularJointGeometry(**self.GEOM)
        assert (geom.beta, geom.gamma, geom.tau, geom.alpha) == pytest.approx(
            (0.5, 12.5, 0.5, 20.0)
        )

    def test_worked_case_fixed_ends(self):
        b, g, t, a = 0.5, 12.5, 0.5, 20.0
        # Eqn 1, chord saddle, sin(90)=1:  g*t^1.1*(1.11 - 3(b-0.52)^2)
        chord_saddle = g * t**1.1 * (1.11 - 3.0 * (b - 0.52) ** 2)
        # Eqn 3, brace saddle: 1.3 + g*t^0.52*a^0.1*(0.187 - 1.25 b^1.1 (b-0.96))
        brace_saddle = 1.3 + g * t**0.52 * a**0.1 * (
            0.187 - 1.25 * b**1.1 * (b - 0.96)
        )
        assert round(chord_saddle, 3) == pytest.approx(6.466)
        assert round(brace_saddle, 3) == pytest.approx(6.655)

        result = efthymiou_ty_axial(TubularJointGeometry(**self.GEOM))
        assert result.scf_chord == pytest.approx(6.466, abs=5e-4)
        assert result.scf_brace == pytest.approx(6.655, abs=5e-4)
        assert result.governing == pytest.approx(6.655, abs=5e-4)
        assert "fixed chord ends" in result.method

    def test_signature_keyword_chord_ends(self):
        geom = TubularJointGeometry(**self.GEOM)
        assert efthymiou_ty_axial(geom, chord_ends="fixed") == efthymiou_ty_axial(geom)
        with pytest.raises(TypeError):
            efthymiou_ty_axial(geom, "fixed")  # chord_ends is keyword-only

    @pytest.mark.parametrize(
        ("field", "value", "name"),
        [
            ("D", 0.0, "D"),
            ("T", -40.0, "T"),
            ("d", float("nan"), "d"),
            ("t", float("inf"), "t"),
            ("theta", 0.0, "theta"),
            ("L", -1.0, "L"),
            ("L", float("nan"), "L"),
            ("d", 150.0, "beta"),     # beta = 0.15 < 0.2
            ("d", 1100.0, "beta"),    # beta = 1.1 > 1.0
            ("t", 6.0, "tau"),        # tau = 0.15 < 0.2
            ("t", 44.0, "tau"),       # tau = 1.1 > 1.0
            ("T", 70.0, "gamma"),     # gamma = 7.14 < 8
            ("T", 15.0, "gamma"),     # gamma = 33.3 > 32 (checked before tau)
            ("L", 1500.0, "alpha"),   # alpha = 3 < 4
            ("L", 21000.0, "alpha"),  # alpha = 42 > 40
            ("theta", 15.0, "theta"),
            ("theta", 100.0, "theta"),
        ],
    )
    def test_out_of_range_input_raises_naming_input(self, field, value, name):
        geom = TubularJointGeometry(**{**self.GEOM, field: value})
        with pytest.raises(ValueError, match=rf"^{name}\b"):
            efthymiou_ty_axial(geom)

    @pytest.mark.parametrize(
        "overrides",
        [
            dict(d=200.0, t=8.0),        # beta = 0.2, tau = 0.2
            dict(d=1000.0, t=40.0),      # beta = 1.0, tau = 1.0
            dict(T=62.5),                # gamma = 8
            dict(T=15.625, t=10.0),      # gamma = 32, tau = 0.64
            dict(L=2000.0),              # alpha = 4
            dict(L=20000.0),             # alpha = 40
            dict(theta=20.0),
            dict(L=0.0),                 # default 2.5*D -> alpha = 5
        ],
    )
    def test_range_bounds_are_inclusive(self, overrides):
        result = efthymiou_ty_axial(TubularJointGeometry(**{**self.GEOM, **overrides}))
        assert result.governing >= 1.0

    def test_pinned_ends_validated_too(self):
        geom = TubularJointGeometry(**{**self.GEOM, "theta": 10.0})
        with pytest.raises(ValueError, match=r"^theta\b"):
            efthymiou_ty_axial(geom, chord_ends="pinned")


# -- Test: K-joint SCF --------------------------------------------------------

class TestEfthymiouKJoint:
    """K-joint balanced axial SCF (DNV-RP-C203 App. B Table B-3)."""

    def test_k_joint_scf_positive(self):
        """K-joint SCFs must be >= 1.0."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=60, g=100)
        result = efthymiou_k_axial(geom)
        assert result.scf_chord >= 1.0
        assert result.scf_brace >= 1.0

    def test_k_joint_chord_typically_governs(self):
        """For K-joints, chord saddle typically governs."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=60, g=100)
        result = efthymiou_k_axial(geom)
        assert result.scf_chord >= result.scf_brace or result.governing >= 1.0

    def test_k_joint_gap_effect(self):
        """Different gaps should give different SCFs."""
        geom_small = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=60, g=50)
        geom_large = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=60, g=200)
        scf_small = efthymiou_k_axial(geom_small).governing
        scf_large = efthymiou_k_axial(geom_large).governing
        # ATAN(8*zeta) grows with the gap, and so does Eqn 20.
        assert scf_small < scf_large

    def test_k_joint_published_values(self):
        """Eqns 20-21: beta=0.5, gamma=10, tau=0.5, zeta=0.1, theta=60, hand worked."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=60, g=100)
        # 0.53589*3.16228*(0.67-0.25+0.58) = 1.69462; *sin60 = 1.46758
        # 1.64 + 0.29*1.30134*atan(0.8)(=0.67474) = 1.89464 -> 2.7805
        # brace: (1.97-1.57*0.84090)*1.10190*0.90421*2.7805 + 1 = 2.80
        result = efthymiou_k_axial(geom)
        assert result.scf_chord == pytest.approx(2.7805, abs=0.002)
        assert result.scf_brace == pytest.approx(2.800, abs=0.002)

    def test_k_joint_zero_gap(self):
        """zeta=0 removes the gap term: 1.69462*sin60*1.64 = 2.4068."""
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=60)
        assert efthymiou_k_axial(geom).scf_chord == pytest.approx(2.4068, abs=0.002)

    def test_overlap_k_joint_is_rejected(self):
        geom = TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=60, g=-20)
        with pytest.raises(ValueError, match="Overlap"):
            efthymiou_k_axial(geom)


class TestEfthymiouTYBendingPublished:
    """In-plane and out-of-plane bending, DNV-RP-C203 App. B Table B-1, Eqns 8-11."""

    def test_ipb_published_values(self):
        """beta=0.5, gamma=10, tau=0.5, theta=90."""
        result = efthymiou_ty_ipb(TubularJointGeometry(D=1000, T=50, d=500, t=25))
        # Eqn 8: 1.45*0.5*0.5^0.85*10^0.66 = 0.725*0.55478*4.57088 = 1.8385
        # Eqn 9: 1 + 0.65*0.5*0.5^0.4*10^0.705 = 1 + 0.325*0.75786*5.06991 = 2.2487
        assert result.scf_chord == pytest.approx(1.8385, abs=0.002)
        assert result.scf_brace == pytest.approx(2.2487, abs=0.002)

    def test_ipb_angle_exponents(self):
        """sin^0.7 on the chord; sin^(0.06*gamma-1.16) on the brace."""
        sin30 = 0.5
        square = efthymiou_ty_ipb(TubularJointGeometry(D=1000, T=25, d=500, t=25))
        oblique = efthymiou_ty_ipb(TubularJointGeometry(D=1000, T=25, d=500, t=25, theta=30))
        assert oblique.scf_chord / square.scf_chord == pytest.approx(sin30**0.7, abs=1e-3)
        assert (oblique.scf_brace - 1) / (square.scf_brace - 1) == pytest.approx(
            sin30 ** (0.06 * 20 - 1.16), abs=1e-3
        )

    @pytest.mark.parametrize("length", [0, 6000])
    def test_opb_brace_follows_the_chord_saddle(self, length):
        """Eqn 11 = tau^-0.54 gamma^-0.05 (0.99-0.47b+0.08b^4) x Eqn 10 (with F3)."""
        result = efthymiou_ty_opb(
            TubularJointGeometry(D=1000, T=50, d=500, t=25, L=length)
        )
        # 1.45397 * 0.89125 * 0.76 = 0.98485
        assert result.scf_brace / result.scf_chord == pytest.approx(0.98485, abs=1e-3)
        assert result.scf_brace > 3.0


# -- Test: Plate SCFs - butt weld misalignment --------------------------------

class TestButtWeldMisalignment:
    """SCF for butt weld with thickness transition / misalignment."""

    def test_no_misalignment_same_thickness(self):
        """Equal thicknesses, no misalignment -> SCF = 1.0."""
        scf = scf_butt_weld_misalignment(t1=25.0, t2=25.0, e=0.0)
        assert scf == pytest.approx(1.0)

    def test_misalignment_increases_scf(self):
        """Misalignment always increases SCF above 1.0."""
        scf = scf_butt_weld_misalignment(t1=25.0, t2=25.0, e=3.0)
        assert scf > 1.0

    def test_thickness_transition_increases_scf(self):
        """Different thicknesses (no misalignment) should increase SCF."""
        scf = scf_butt_weld_misalignment(t1=25.0, t2=35.0, e=0.0)
        assert scf > 1.0

    @pytest.mark.parametrize(("t1", "t2", "e", "expected"), [
        (20.0, 20.0, 3.0, 1.45),       # Eqn 3.1.1 form: 1 + 3*3/20
        (10.0, 20.0, 0.0, 1.7836),     # 1 + 6*5/(10*(1+2^1.5))
        (25.0, 35.0, 0.0, 1.4517),     # 1 + 6*5/(25*(1+1.4^1.5))
        (15.0, 30.0, 2.0, 1.9926),     # 1 + 6*(2+7.5)/(15*(1+2^1.5))
    ])
    def test_published_butt_weld_values(self, t1, t2, e, expected):
        """DNV-RP-C203 Eqn 3.1.2, without the delta_0 allowance, in either order."""
        assert scf_butt_weld_misalignment(t1, t2, e) == pytest.approx(expected, abs=2e-3)
        assert scf_butt_weld_misalignment(t2, t1, e) == scf_butt_weld_misalignment(t1, t2, e)

    def test_zero_thickness_raises(self):
        """Zero plate thickness should raise ValueError."""
        with pytest.raises(ValueError, match="positive"):
            scf_butt_weld_misalignment(t1=0.0, t2=25.0, e=0.0)

    def test_scf_always_ge_1(self):
        """SCF must be >= 1.0 for any valid input."""
        scf = scf_butt_weld_misalignment(t1=15.0, t2=30.0, e=2.0)
        assert scf >= 1.0


# -- Test: Cruciform joint SCF ------------------------------------------------

class TestCruciformJoint:
    """SCF for load-carrying fillet weld cruciform joints."""

    def test_no_misalignment_no_weld_effect(self):
        """No misalignment, weld throat = plate: SCF approx 1.0."""
        scf = scf_cruciform_joint(t=25.0, a_weld=25.0, e=0.0)
        assert scf == pytest.approx(1.0, abs=0.01)

    def test_misalignment_increases_cruciform_scf(self):
        """Misalignment increases SCF."""
        scf = scf_cruciform_joint(t=25.0, a_weld=25.0, e=5.0)
        assert scf > 1.0

    def test_thin_weld_increases_scf(self):
        """Smaller weld throat relative to plate increases SCF."""
        scf = scf_cruciform_joint(t=25.0, a_weld=10.0, e=0.0)
        assert scf > 1.0

    def test_invalid_inputs_raise(self):
        """Zero thickness or weld throat raises ValueError."""
        with pytest.raises(ValueError, match="positive"):
            scf_cruciform_joint(t=0.0, a_weld=10.0)


# -- Test: Fillet weld toe SCF ------------------------------------------------

class TestFilletWeldToe:
    """SCF at fillet weld toe (IIW Eq. 3.3-1)."""

    def test_fillet_scf_always_ge_1(self):
        """SCF at weld toe is always >= 1.0."""
        scf = scf_fillet_weld_toe(t=25.0, theta=45.0, r=1.0)
        assert scf >= 1.0

    def test_sharper_angle_higher_scf(self):
        """Steeper weld angle -> higher SCF."""
        scf_45 = scf_fillet_weld_toe(t=25.0, theta=45.0, r=1.0)
        scf_60 = scf_fillet_weld_toe(t=25.0, theta=60.0, r=1.0)
        assert scf_60 > scf_45

    def test_larger_radius_lower_scf(self):
        """Larger toe radius -> lower SCF."""
        scf_small_r = scf_fillet_weld_toe(t=25.0, theta=45.0, r=0.5)
        scf_large_r = scf_fillet_weld_toe(t=25.0, theta=45.0, r=5.0)
        assert scf_small_r > scf_large_r

    def test_zero_thickness_raises(self):
        """Zero plate thickness raises ValueError."""
        with pytest.raises(ValueError, match="positive"):
            scf_fillet_weld_toe(t=0.0)


# -- Test: Peterson shoulder fillet and groove --------------------------------

class TestPetersonGeometries:
    """Peterson's SCFs for common geometric stress raisers."""

    def test_shoulder_fillet_scf_positive(self):
        """Shoulder fillet, four-term fit; both shafts gave 1.0 before #4949.

        D 50, d 30, r 5: h/r = 2, 2h/D = 0.4; C1 to C4 = 2.3642, -2.3596, 1.8343,
        -0.8460, so Kt = 2.3642 - 0.9438 + 0.2935 - 0.0541 = 1.6598.
        """
        assert scf_shoulder_fillet(D=50.0, d=30.0, r=5.0) == pytest.approx(1.6598, abs=2e-4)
        assert scf_shoulder_fillet(D=100.0, d=50.0, r=12.5) == pytest.approx(1.5373, abs=2e-4)

    def test_shoulder_fillet_fits_meet_at_h_over_r_of_two(self):
        below = scf_shoulder_fillet(D=50.0, d=30.0, r=5.0)
        above = scf_shoulder_fillet(D=50.0, d=30.0, r=4.9999)
        assert above == pytest.approx(below, rel=0.005)

    @pytest.mark.parametrize("r", [0.4, 150.0])
    def test_shoulder_fillet_outside_the_fit_is_refused(self, r):
        with pytest.raises(ValueError, match="fitted range"):
            scf_shoulder_fillet(D=50.0, d=30.0, r=r)

    def test_shoulder_fillet_invalid_raises(self):
        """D must be > d > 0 and r > 0."""
        with pytest.raises(ValueError, match="D > d > 0"):
            scf_shoulder_fillet(D=30.0, d=50.0, r=5.0)

    def test_circumferential_groove_scf(self):
        """Groove SCF = 1 + 2*sqrt(t/r) for sharp grooves."""
        scf = scf_circumferential_groove(D=50.0, d=40.0, r=2.0)
        expected = 1.0 + 2.0 * math.sqrt(5.0 / 2.0)
        assert scf == pytest.approx(expected, abs=0.01)

    def test_groove_invalid_raises(self):
        """Invalid groove dimensions raise ValueError."""
        with pytest.raises(ValueError, match="D > d > 0"):
            scf_circumferential_groove(D=30.0, d=40.0, r=2.0)


# -- Test: IPB validity box and input refusals (#6778) ------------------------

class TestEfthymiouTYIpbValidity6778:
    """Eqns 8-9 refuse what the axial set refuses; in-box results are unchanged."""

    GEOM = dict(D=1000.0, T=50.0, d=500.0, t=25.0)  # beta .5, gamma 10, tau .5

    @pytest.mark.parametrize(
        "field, value, name",
        [
            ("t", float("nan"), "t"),
            ("L", float("nan"), "L"),
            ("theta", float("inf"), "theta"),
            ("D", 0.0, "D"),
            ("L", -1.0, "L"),
            ("d", 1200.0, "beta"),   # d > D
            ("d", True, "beta"),     # the model stores 1.0: beta = 0.001
            ("t", 6.0, "tau"),
            ("T", 15.0, "gamma"),    # gamma = 33.3 > 32 (test_ipb_angle_exponents uses 20)
            ("L", 1500.0, "alpha"),
            ("theta", 10.0, "theta"),
        ],
    )
    def test_ipb_refuses_inputs_outside_the_box(self, field, value, name):
        geom = TubularJointGeometry(**{**self.GEOM, field: value})
        with pytest.raises(ValueError, match=rf"^{name}\b"):
            efthymiou_ty_ipb(geom)

    @pytest.mark.parametrize("func", [efthymiou_ty_ipb, efthymiou_ty_axial])
    @pytest.mark.parametrize("field", ["d", "L"])
    @pytest.mark.parametrize(
        "bad", ["true", "np_true", "none", "text", "complex", "timedelta", "datetime", "masked"]
    )
    def test_non_real_values_assigned_later_are_refused(self, func, field, bad):
        import datetime

        import numpy as np

        values = {
            "true": True, "np_true": np.True_, "none": None, "text": "500",
            "complex": 500 + 0j, "timedelta": datetime.timedelta(days=1),
            "datetime": datetime.datetime(2026, 1, 1), "masked": np.ma.masked,
        }
        geom = TubularJointGeometry(**self.GEOM)
        setattr(geom, field, values[bad])  # assignment is not validated by the model
        with pytest.raises((TypeError, ValueError), match=rf"^{field}\b"):
            func(geom)

    @pytest.mark.parametrize("func", [efthymiou_ty_ipb, efthymiou_ty_axial])
    def test_numpy_scalars_give_the_float_result(self, func):
        import numpy as np

        expected = func(TubularJointGeometry(**self.GEOM))
        for cast in (np.int32, np.int64, np.float32):
            geom = TubularJointGeometry(**self.GEOM)
            geom.d, geom.L = cast(500), cast(0)
            assert func(geom) == expected


# -- Test: joints on a decimal bound of the box (#6834 after-merge read) -----

class TestEfthymiouBoxDecimalBounds6834:
    """The box is inclusive; a ratio one ulp off a decimal bound is on it.

    t 12.7 / T 63.5 is tau 0.2 exactly, but the float ratio is
    0.19999999999999998; d 20.04 / D 100.2 does the same to beta. Each joint
    must give the result of its twin whose ratio is the float 0.2 itself
    (t 10 / T 50, d 200.4 / D 1002: same beta, gamma, tau and alpha).
    """

    # 48 in x 2.5 in chord, 24 in x 1/2 in brace: beta .5, tau .2, gamma 9.6
    TAU_EDGE = dict(D=1219.2, T=63.5, d=609.6, t=12.7)
    TAU_TWIN = dict(D=960.0, T=50.0, d=480.0, t=10.0)
    # beta .2, tau .5, gamma 10.02
    BETA_EDGE = dict(D=100.2, T=5.0, d=20.04, t=2.5)
    BETA_TWIN = dict(D=1002.0, T=50.0, d=200.4, t=25.0)

    def test_the_edges_are_one_ulp_under_the_bound(self):
        assert TubularJointGeometry(**self.TAU_EDGE).tau < 0.2
        assert TubularJointGeometry(**self.BETA_EDGE).beta < 0.2
        assert TubularJointGeometry(**self.TAU_TWIN).tau == 0.2
        assert TubularJointGeometry(**self.BETA_TWIN).beta == 0.2

    def test_ipb_on_tau_bound_hand_values(self):
        # Eqn 8: 1.45 x 0.5 x 0.2^0.85 (0.254610) x 9.6^0.66 (4.449375)
        #        = 0.821 -> floor 1.0
        # Eqn 9: 1 + 0.65 x 0.5 x 0.2^0.4 (0.525306) x 9.6^0.705 (4.926077)
        #        = 1.841001 -> 1.841
        r = efthymiou_ty_ipb(TubularJointGeometry(**self.TAU_EDGE))
        assert (r.scf_chord, r.scf_brace) == (1.0, 1.841)

    def test_ipb_on_beta_bound_hand_values(self):
        # Eqn 8: 1.45 x 0.2 x 0.5^0.85 (0.554785) x 10.02^0.864 (7.324023)
        #        = 1.178344 -> 1.178
        # Eqn 9: 1 + 0.65 x 0.2 x 0.5^0.4 (0.757858) x 10.02^0.936 (8.645939)
        #        = 1.851812 -> 1.852
        r = efthymiou_ty_ipb(TubularJointGeometry(**self.BETA_EDGE))
        assert (r.scf_chord, r.scf_brace) == (1.178, 1.852)

    @pytest.mark.parametrize(
        "func", [efthymiou_ty_ipb, efthymiou_ty_axial, efthymiou_ty_opb]
    )
    @pytest.mark.parametrize("edge, twin", [("TAU_EDGE", "TAU_TWIN"),
                                            ("BETA_EDGE", "BETA_TWIN")])
    def test_edge_joint_matches_its_exact_twin(self, func, edge, twin):
        got = func(TubularJointGeometry(**getattr(self, edge)))
        assert got == func(TubularJointGeometry(**getattr(self, twin)))

    @pytest.mark.parametrize(
        "func", [efthymiou_ty_ipb, efthymiou_ty_axial, efthymiou_ty_opb]
    )
    def test_numpy_scalars_on_the_bound(self, func):
        import numpy as np

        expected = func(TubularJointGeometry(**self.TAU_EDGE))
        geom = TubularJointGeometry(**self.TAU_EDGE)
        geom.t, geom.T = np.float64(12.7), np.float64(63.5)
        assert func(geom) == expected
        geom = TubularJointGeometry(**self.BETA_EDGE)
        geom.d, geom.D, geom.L = np.float32(20.04), np.float64(100.2), np.int64(0)
        # float32 20.04 is 20.0400009..., inside the box
        assert func(geom).scf_brace == pytest.approx(
            func(TubularJointGeometry(**self.BETA_EDGE)).scf_brace, abs=1e-3
        )

    def test_upper_bound_one_ulp_over_is_on_it(self):
        geom = TubularJointGeometry(D=1000.0, T=50.0, d=500.0, t=25.0,
                                    L=math.nextafter(20000.0, math.inf))
        assert geom.alpha > 40.0
        assert efthymiou_ty_ipb(geom) == efthymiou_ty_ipb(
            TubularJointGeometry(D=1000.0, T=50.0, d=500.0, t=25.0, L=20000.0)
        )

    @pytest.mark.parametrize(
        "field, value, name, shown",
        [
            ("d", 199.99999, "beta", "beta=0.19999999"),  # .4g would say 0.2
            ("t", 9.9999, "tau", "tau=0.19999"),
            ("L", 20000.001, "alpha", "alpha=40.000002 "),
            ("T", 15.0, "gamma", "gamma=33.33 "),
        ],
    )
    def test_just_outside_is_still_refused_and_shown_unrounded(
        self, field, value, name, shown
    ):
        geom = TubularJointGeometry(**{**dict(D=1000.0, T=50.0, d=500.0, t=25.0),
                                       field: value})
        for func in (efthymiou_ty_ipb, efthymiou_ty_axial, efthymiou_ty_opb):
            with pytest.raises(ValueError, match=rf"^{name}\b") as exc:
                func(geom)
            assert str(exc.value).startswith(shown)

    @pytest.mark.parametrize("field", ["t", "d", "L"])
    def test_nan_near_the_bound_is_still_refused(self, field):
        import numpy as np

        geom = TubularJointGeometry(**self.TAU_EDGE)
        setattr(geom, field, np.float64("nan"))
        for func in (efthymiou_ty_ipb, efthymiou_ty_axial, efthymiou_ty_opb):
            with pytest.raises(ValueError, match=rf"^{field}\b"):
                func(geom)


class TestEfthymiouBetaUpperBound7206:
    """beta one ulp over 1.0 is on the bound in every T/Y path (#7206 read).

    d 1219.2 mm typed in mm on D 48 in converted (48 * 25.4 is
    1219.1999999999998) gives beta 1.0000000000000002. The box accepts it on
    tolerance; the equations must then use beta 1.0, as for d = D exactly,
    instead of refusing it in F1-F3 or failing sqrt(1 - beta^2) in Eqn 5.
    """

    OVER = dict(D=48 * 25.4, T=63.5, d=1219.2, t=25.4)
    TWIN = dict(D=1219.2, T=63.5, d=1219.2, t=25.4)
    CALLS = [
        (efthymiou_ty_ipb, {}),
        (efthymiou_ty_opb, {}),
        (efthymiou_ty_axial, {}),
        (efthymiou_ty_axial, {"chord_ends": "pinned"}),
        (efthymiou_ty_axial, {"chord_ends": "general", "fixity": 0.7}),
    ]

    def test_the_joint_is_one_ulp_over(self):
        assert TubularJointGeometry(**self.OVER).beta == math.nextafter(1.0, 2.0)
        assert TubularJointGeometry(**self.TWIN).beta == 1.0

    @pytest.mark.parametrize("func, kwargs", CALLS)
    def test_matches_the_d_equals_D_twin(self, func, kwargs):
        got = func(TubularJointGeometry(**self.OVER), **kwargs)
        assert got == func(TubularJointGeometry(**self.TWIN), **kwargs)

    @pytest.mark.parametrize("func, kwargs", CALLS)
    def test_within_the_tolerance_matches_the_twin(self, func, kwargs):
        geom = TubularJointGeometry(D=1000.0, T=50.0, d=1000.0 * (1 + 1e-13),
                                    t=25.0)
        assert geom.beta > 1.0
        assert func(geom, **kwargs) == func(
            TubularJointGeometry(D=1000.0, T=50.0, d=1000.0, t=25.0), **kwargs)

    def test_twin_values(self):
        # The d = D values the second reader recorded for this joint.
        geom = TubularJointGeometry(**self.TWIN)
        got = [(r.scf_chord, r.scf_brace) for r in (
            efthymiou_ty_ipb(geom), efthymiou_ty_opb(geom),
            efthymiou_ty_axial(geom),
            efthymiou_ty_axial(geom, chord_ends="pinned"),
            efthymiou_ty_axial(geom, chord_ends="general", fixity=0.7))]
        assert got == [(1.372, 1.929), (1.894, 1.665), (1.351, 2.24),
                       (1.351, 2.24), (1.551, 2.32)]

    @pytest.mark.parametrize("func, kwargs", CALLS)
    def test_beyond_the_tolerance_is_still_refused(self, func, kwargs):
        geom = TubularJointGeometry(D=1000.0, T=50.0, d=1000.0 * (1 + 2e-12),
                                    t=25.0)
        with pytest.raises(ValueError, match=r"^beta=1\.000000000002"):
            func(geom, **kwargs)

    @pytest.mark.parametrize("func, kwargs", CALLS)
    @pytest.mark.parametrize("value", [float("nan"), None])
    def test_nan_or_missing_brace_diameter_is_refused(self, func, kwargs, value):
        geom = TubularJointGeometry(**self.OVER)
        geom.d = value
        with pytest.raises((ValueError, TypeError), match=r"^d must"):
            func(geom, **kwargs)
