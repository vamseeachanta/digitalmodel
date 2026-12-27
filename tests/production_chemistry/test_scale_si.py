# ABOUTME: Tests for production_chemistry.scale_si — ionic-strength hand-check,
# ABOUTME: qualitative Oddo-Tomson behavior anchors, profile/mixing contracts.

"""Tests for the mineral-scale saturation-index workflow (issue #1295).

Each test is labeled with its anchoring:

* derivation-anchored — checks arithmetic that follows from a stated
  formula (ionic strength definition, coefficient-override algebra,
  mixing-endpoint identity);
* behavior-anchored — checks well-known qualitative scale behaviors that
  any physically consistent coefficient set must reproduce (the module
  ships configurable defaults, not verified paper coefficients).
"""

import math

import numpy as np
import pytest

from digitalmodel.production_chemistry.scale_si import (
    SCALE_FAMILIES,
    BrineComposition,
    CorrelationCoefficients,
    default_coefficients,
    ionic_strength,
    mix_brines,
    mixing_sweep,
    saturation_indices,
    si_profile,
)


# ---------------------------------------------------------------------------
# Fixtures: synthetic demo brines (no client data)
# ---------------------------------------------------------------------------


def formation_water(**overrides) -> BrineComposition:
    """Synthetic barium-rich, sulfate-poor formation water."""
    defaults = dict(
        na=31_000.0,
        k=400.0,
        mg=500.0,
        ca=2_000.0,
        sr=400.0,
        ba=250.0,
        fe=5.0,
        cl=53_000.0,
        so4=10.0,
        hco3=1_500.0,
        tds=89_000.0,
        ph=6.6,
        co2_mole_fraction_gas=0.02,
    )
    defaults.update(overrides)
    return BrineComposition(**defaults)


def seawater(**overrides) -> BrineComposition:
    """Standard-seawater major-ion composition (Millero et al. 2008)."""
    defaults = dict(
        na=10_770.0,
        k=399.0,
        mg=1_290.0,
        ca=412.0,
        sr=7.9,
        ba=0.01,
        fe=0.002,
        cl=19_350.0,
        so4=2_712.0,
        hco3=142.0,
        tds=35_170.0,
        ph=8.1,
    )
    defaults.update(overrides)
    return BrineComposition(**defaults)


# ---------------------------------------------------------------------------
# Ionic strength (derivation-anchored)
# ---------------------------------------------------------------------------


def test_ionic_strength_hand_check():
    """derivation-anchored: I = 1/2 sum(c_i z_i^2) for a 4-ion brine.

    0.1 M Na+ (2299 mg/L / 22.99), 0.1 M Cl-, 0.01 M Ca2+, 0.01 M SO4^2-:
    I = 0.5 * (0.1*1 + 0.1*1 + 0.01*4 + 0.01*4) = 0.14 mol/L.
    """
    brine = BrineComposition(
        na=2_299.0, cl=3_545.3, ca=400.78, so4=960.60, ph=7.0
    )
    assert brine.molarity("na") == pytest.approx(0.1, rel=1e-3)
    assert brine.molarity("ca") == pytest.approx(0.01, rel=1e-3)
    assert ionic_strength(brine) == pytest.approx(0.14, rel=1e-3)


def test_negative_concentration_rejected():
    """derivation-anchored: composition validation."""
    with pytest.raises(ValueError):
        BrineComposition(na=-1.0)


# ---------------------------------------------------------------------------
# saturation_indices contract
# ---------------------------------------------------------------------------


def test_all_families_returned_with_basis():
    res = saturation_indices(formation_water(), t_f=150.0, p_psia=2_000.0)
    assert set(res) == set(SCALE_FAMILIES)
    for family, r in res.items():
        assert r.family == family
        assert math.isfinite(r.si)
        assert "Oddo-Tomson" in r.basis
        # honesty statement must travel with every number
        assert "NOT verified paper values" in r.basis


def test_calcite_requires_carbonate_route():
    brine = formation_water(ph=None, co2_mole_fraction_gas=None)
    with pytest.raises(ValueError, match="calcite"):
        saturation_indices(brine, t_f=150.0, p_psia=2_000.0)


def test_calcite_gas_route_preferred_and_reports_estimated_ph():
    res = saturation_indices(formation_water(), t_f=150.0, p_psia=2_000.0)
    assert "gas-CO2 route" in res["calcite"].basis
    assert 3.0 < res["calcite"].details["estimated_ph"] < 9.0


def test_coefficient_override_shifts_si_by_a0_delta():
    """derivation-anchored: SI = log10(IAP) + pK_cond, so raising the barite
    a0 by exactly 1.0 must raise the barite SI by exactly 1.0."""
    brine = formation_water()
    base = saturation_indices(brine, 150.0, 2_000.0)["barite"].si
    coeffs = default_coefficients()
    c = coeffs["barite"]
    coeffs["barite"] = CorrelationCoefficients(
        a0=c.a0 + 1.0, a_t=c.a_t, a_t2=c.a_t2, a_t3=c.a_t3,
        a_p=c.a_p, a_sqrt_i=c.a_sqrt_i, a_i=c.a_i,
    )
    shifted = saturation_indices(brine, 150.0, 2_000.0, coefficients=coeffs)
    assert shifted["barite"].si == pytest.approx(base + 1.0, abs=1e-12)


# ---------------------------------------------------------------------------
# Qualitative behavior anchors (behavior-anchored)
# ---------------------------------------------------------------------------


def test_calcite_si_increases_with_temperature():
    """behavior-anchored: calcite is retrograde-soluble — heating a fixed
    composition raises the calcite SI (both carbonate routes)."""
    gas = formation_water()
    si_cold = saturation_indices(gas, 100.0, 3_000.0)["calcite"].si
    si_hot = saturation_indices(gas, 250.0, 3_000.0)["calcite"].si
    assert si_hot > si_cold

    ph_route = formation_water(co2_mole_fraction_gas=None)  # falls back to pH
    si_cold_ph = saturation_indices(ph_route, 100.0, 3_000.0)["calcite"].si
    si_hot_ph = saturation_indices(ph_route, 250.0, 3_000.0)["calcite"].si
    assert si_hot_ph > si_cold_ph


def test_pressure_drop_increases_calcite_si():
    """behavior-anchored: depressurization strips CO2 (raises in-situ pH),
    so calcite SI rises as pressure falls at fixed T — the classic reason
    calcite scale forms across chokes and up the tubing."""
    brine = formation_water()
    si_hi_p = saturation_indices(brine, 180.0, 6_000.0)["calcite"].si
    si_lo_p = saturation_indices(brine, 180.0, 500.0)["calcite"].si
    assert si_lo_p > si_hi_p


def test_barite_si_decreases_with_temperature_at_low_t():
    """behavior-anchored: barite solubility increases with temperature in
    the low-T range, so barite SI falls as the brine heats up."""
    brine = formation_water()
    si_cold = saturation_indices(brine, 80.0, 2_000.0)["barite"].si
    si_warm = saturation_indices(brine, 200.0, 2_000.0)["barite"].si
    assert si_warm < si_cold


def test_anhydrite_overtakes_gypsum_at_high_temperature():
    """behavior-anchored: gypsum is the stable CaSO4 phase cold, anhydrite
    hot (crossover ~40 degC) — so the anhydrite SI must exceed the gypsum
    SI at high T and sit below it at low T."""
    brine = formation_water()
    cold = saturation_indices(brine, 70.0, 1_000.0)
    hot = saturation_indices(brine, 250.0, 1_000.0)
    assert cold["anhydrite"].si < cold["gypsum"].si
    assert hot["anhydrite"].si > hot["gypsum"].si


def test_halite_only_near_saturation_tds():
    """behavior-anchored: halite SI is strongly negative for a typical
    ~90 g/L brine and approaches 0 only for a near-saturated NaCl brine."""
    typical = saturation_indices(formation_water(), 100.0, 1_000.0)["halite"].si
    assert typical < -0.5

    near_sat = formation_water(
        na=140_000.0, cl=216_000.0, tds=360_000.0
    )  # ~7.0 mol/kg Na, slightly above NaCl saturation (6.15 mol/kg)
    si_sat = saturation_indices(near_sat, 77.0, 1_000.0)["halite"].si
    assert si_sat > typical
    assert abs(si_sat) < 0.4


# ---------------------------------------------------------------------------
# si_profile (bottomhole -> wellhead trending)
# ---------------------------------------------------------------------------


def _linear_profile(n=10, t=(250.0, 120.0), p=(9_000.0, 250.0)):
    return [
        (t[0] + (t[1] - t[0]) * i / (n - 1), p[0] + (p[1] - p[0]) * i / (n - 1))
        for i in range(n)
    ]


def test_si_profile_shape_order_and_dsi():
    brine = formation_water()
    profile = _linear_profile()
    df = si_profile(brine, profile)
    assert len(df) == len(profile)
    # rows returned in input (bottomhole -> wellhead) order
    assert list(df["t_f"]) == [tp[0] for tp in profile]
    assert list(df["p_psia"]) == [tp[1] for tp in profile]
    for family in SCALE_FAMILIES:
        assert f"si_{family}" in df.columns
        assert df[f"dsi_{family}"].iloc[0] == pytest.approx(0.0, abs=1e-12)


def test_si_profile_pure_depressurization_is_monotonic_for_calcite():
    """behavior-anchored: along an isothermal monotonic pressure drawdown
    the calcite SI must rise monotonically step over step."""
    brine = formation_water()
    profile = [(180.0, p) for p in (8_000.0, 6_000.0, 4_000.0, 2_000.0, 500.0)]
    si = si_profile(brine, profile)["si_calcite"].to_list()
    assert all(b > a for a, b in zip(si, si[1:]))


def test_si_profile_empty_rejected():
    with pytest.raises(ValueError, match="tp_profile"):
        si_profile(formation_water(), [])


# ---------------------------------------------------------------------------
# mixing_sweep (waterflood compatibility)
# ---------------------------------------------------------------------------


def test_mixing_endpoints_equal_pure_brines():
    """derivation-anchored: fraction 0 and 1 must reproduce the pure-brine
    saturation indices exactly."""
    fw, sw = formation_water(), seawater()
    t_f, p = 100.0, 150.0
    df = mixing_sweep(fw, sw, [0.0, 0.5, 1.0], t_f=t_f, p_psia=p)
    pure_a = saturation_indices(fw, t_f, p)
    pure_b = saturation_indices(sw, t_f, p)
    for family in SCALE_FAMILIES:
        assert df[f"si_{family}"].iloc[0] == pytest.approx(
            pure_a[family].si, abs=1e-9
        )
        assert df[f"si_{family}"].iloc[-1] == pytest.approx(
            pure_b[family].si, abs=1e-9
        )


def test_seawater_mixing_drives_barite_si_up():
    """behavior-anchored: blending sulfate-rich seawater into barium-rich
    formation water must push the barite SI above both endpoints — the
    classic waterflood incompatibility."""
    fractions = [i / 20 for i in range(21)]
    df = mixing_sweep(formation_water(), seawater(), fractions, t_f=100.0,
                      p_psia=150.0)
    si = df["si_barite"]
    assert si.max() > si.iloc[0]
    assert si.max() > si.iloc[-1]
    # and the peak sits at an interior fraction
    peak_fraction = df.loc[si.idxmax(), "fraction_b"]
    assert 0.0 < peak_fraction < 1.0


def test_mix_brines_linear_concentrations_and_h_ion_mixing():
    """derivation-anchored: concentrations mix linearly with volume
    fraction; hydrogen-ion concentration (not pH) mixes linearly."""
    fw, sw = formation_water(), seawater()
    mixed = mix_brines(fw, sw, 0.25)
    assert mixed.ba == pytest.approx(0.75 * fw.ba + 0.25 * sw.ba, rel=1e-12)
    assert mixed.so4 == pytest.approx(0.75 * fw.so4 + 0.25 * sw.so4, rel=1e-12)
    h_expected = 0.75 * 10.0 ** (-fw.ph) + 0.25 * 10.0 ** (-sw.ph)
    assert mixed.ph == pytest.approx(-math.log10(h_expected), rel=1e-12)
    # CO2 fraction defined on only one brine -> dropped at interior fractions
    assert mixed.co2_mole_fraction_gas is None


def test_mixing_fraction_out_of_range_rejected():
    with pytest.raises(ValueError, match="fraction_b"):
        mix_brines(formation_water(), seawater(), 1.5)


# ---------------------------------------------------------------------------
# Halite on a molal basis (issue #6048)
# ---------------------------------------------------------------------------

# Saturated NaCl at 25 degC: 35.96 g per 100 g water (6.153 mol/kg) at a
# solution density of 1.1984 g/mL (IUPAC Solubility Data Series 47, p. 181).
# 35.96 / 135.96 = 26.449 wt %; x 1198.4 g/L = 316,965 mg/L NaCl, split by
# 22.990 / 58.443 into 124,686 mg/L Na and 192,279 mg/L Cl.
SAT_NACL = dict(na=124_686.0, cl=192_279.0, ph=7.0)
SAT_DENSITY = 1.1984
LB_FT3_TO_G_ML = 0.45359237 / 0.3048**3 / 1000.0


def test_halite_si_zero_for_saturated_nacl_with_density():
    """sourced value: a NaCl-saturated brine at 25 degC sits at SI = 0."""
    brine = BrineComposition(**SAT_NACL, density_g_ml=SAT_DENSITY)
    assert brine.water_kg_per_l() == pytest.approx(0.881435, abs=1e-9)
    assert brine.molality("na") == pytest.approx(6.153, rel=2e-3)
    si = saturation_indices(brine, 77.0, 14.7)["halite"].si
    assert si == pytest.approx(0.0, abs=0.05)


def test_halite_si_zero_for_saturated_nacl_density_estimated():
    """No density given: it is estimated from TDS and SI is still ~0."""
    brine = BrineComposition(**SAT_NACL)
    assert brine.solution_density_g_ml == pytest.approx(1.2021159, abs=1e-6)
    si = saturation_indices(brine, 77.0, 14.7)["halite"].si
    assert si == pytest.approx(0.0, abs=0.05)


def test_estimated_density_pure_water_is_correlation_intercept():
    """62.368 lb/ft3 x 0.016018463 (g/mL)/(lb/ft3) = 0.99903952 g/mL."""
    assert BrineComposition().solution_density_g_ml == pytest.approx(
        62.368 * LB_FT3_TO_G_ML, abs=1e-12
    )
    assert BrineComposition().solution_density_g_ml == pytest.approx(
        0.99903952, abs=1e-8
    )


def test_estimated_density_is_fixed_point_in_g_ml():
    """Review repro 1: the estimate satisfies the correlation in g/mL, and
    SI sign follows (1.20258564 g/mL, SI +0.000629)."""
    brine = BrineComposition(na=125_000.0, cl=192_763.0, ph=7.0)
    rho = brine.solution_density_g_ml
    s_wt = brine.tds_mg_l / (1.0e4 * rho)
    lb_ft3 = 62.368 + 0.438603 * s_wt + 1.60074e-3 * s_wt**2
    assert rho == pytest.approx(lb_ft3 * LB_FT3_TO_G_ML, abs=1e-12)
    assert rho == pytest.approx(1.20258564, abs=1e-8)
    si = saturation_indices(brine, 77.0, 14.7)["halite"].si
    assert si == pytest.approx(0.000629, abs=2e-6)


@pytest.mark.parametrize("density", [1.19, 1.21])
def test_halite_si_insensitive_to_density_in_plausible_band(density):
    """derivation-anchored: with mg/L held, 1.19 / 1.21 g/mL change the water
    mass by -0.953 % / +1.316 % from the 1.1984 g/mL baseline, so SI moves by
    +0.008317 / -0.011356 from the +0.001777 baseline (under the 0.015
    limit)."""
    base = saturation_indices(
        BrineComposition(**SAT_NACL, density_g_ml=SAT_DENSITY), 77.0, 14.7
    )["halite"].si
    si = saturation_indices(
        BrineComposition(**SAT_NACL, density_g_ml=density), 77.0, 14.7
    )["halite"].si
    assert abs(si - base) < 0.015


def test_density_nan_falls_back_to_estimate():
    nan_d = BrineComposition(**SAT_NACL, density_g_ml=float("nan"))
    none_d = BrineComposition(**SAT_NACL)
    assert nan_d.molality("na") == pytest.approx(none_d.molality("na"))


def test_density_numpy_int_and_float32_accepted():
    np = pytest.importorskip("numpy")
    b = BrineComposition(
        na=np.int32(124_686), cl=np.int32(192_279), density_g_ml=np.float32(1.1984)
    )
    assert b.molality("cl") == pytest.approx(6.153, rel=2e-3)
    est = BrineComposition(na=np.int32(124_686), cl=np.int32(192_279))
    assert est.solution_density_g_ml == pytest.approx(
        BrineComposition(**SAT_NACL).solution_density_g_ml, abs=1e-12
    )


def test_density_too_low_for_tds_rejected():
    with pytest.raises(ValueError, match="density"):
        BrineComposition(**SAT_NACL, density_g_ml=0.3)
    with pytest.raises(ValueError, match="density"):
        BrineComposition(na=1.0, density_g_ml=-1.0)


@pytest.mark.parametrize("density", [1198.4, 1.0 + 124_686e-6 + 192_279e-6 + 0.0501])
def test_density_with_too_much_water_rejected(density):
    """Review round 5, point 2: 1198.4 (kg/m3 typed as g/mL) leaves
    1198.4 - 0.316965 = 1198.08 kg water per litre and scored halite SI
    -6.26 on a saturated brine.  Water above 1.05 kg/L is refused; the
    second case is 0.316965 + 1.0501 g/mL, just over the bound."""
    with pytest.raises(ValueError, match="water mass"):
        BrineComposition(**SAT_NACL, density_g_ml=density)


@pytest.mark.parametrize(
    "density",
    [True, False, np.bool_(True), float("inf"), -float("inf"), "1.1984",
     1.1984 + 0j, np.timedelta64(1, "s"), np.array([1.1984])],
    ids=repr,
)
def test_density_non_real_or_infinite_refused_when_built(density):
    """Review round 5, point 2: True read as 1.0 g/mL (water 0.683035 kg/L,
    SI +0.22) and inf was only refused on use.  Both now fail at build."""
    with pytest.raises((TypeError, ValueError)):
        BrineComposition(**SAT_NACL, density_g_ml=density)


def test_density_at_water_bound_accepted():
    """Pure water at 1.05 g/mL (water mass exactly 1.05 kg/L) is kept."""
    assert BrineComposition(density_g_ml=1.05).water_kg_per_l() == 1.05


def test_estimated_density_nonphysical_water_mass_rejected():
    """Review repro 3: 2,000,000 mg/L TDS estimates ~1.974 g/mL, below the
    2 kg/L of solids, so water mass is negative and SI must not be scored."""
    brine = BrineComposition(**SAT_NACL, tds=2_000_000.0)
    with pytest.raises(ValueError, match="water mass"):
        brine.water_kg_per_l()
    with pytest.raises(ValueError, match="water mass"):
        saturation_indices(brine, 77.0, 14.7)


@pytest.mark.parametrize("tds", [5.0e6, 1.0e9])
def test_estimated_density_nonconvergence_rejected(tds):
    with pytest.raises(ValueError, match="did not converge"):
        BrineComposition(tds=tds).solution_density_g_ml


def test_dilute_brine_molality_close_to_molarity():
    b = BrineComposition(na=2_299.0, cl=3_545.3)
    assert b.molality("na") == pytest.approx(b.molarity("na"), rel=0.01)


def test_halite_absent_ions_give_nan():
    si = saturation_indices(BrineComposition(ca=100.0, hco3=100.0, ph=7.0), 77.0, 14.7)
    assert math.isnan(si["halite"].si)


def test_mix_brines_carries_density():
    a = BrineComposition(**SAT_NACL, density_g_ml=SAT_DENSITY)
    b = BrineComposition(na=10.0, cl=15.0, density_g_ml=1.0)
    assert mix_brines(a, b, 0.5).density_g_ml == pytest.approx(1.0992)


@pytest.mark.parametrize("missing", [None, float("nan")])
def test_mix_brines_keeps_known_water_mass(missing):
    """Review repro 2: 0.1 % pure water with no density keeps A's known water
    mass; only the missing stream is estimated (0.99903952 g/mL)."""
    a = BrineComposition(**SAT_NACL, density_g_ml=SAT_DENSITY)
    water = BrineComposition(ph=7.0, density_g_ml=missing)
    mixed = mix_brines(a, water, 0.001)
    rho_w = 62.368 * LB_FT3_TO_G_ML
    assert mixed.density_g_ml == pytest.approx(0.999 * SAT_DENSITY + 0.001 * rho_w)
    assert mixed.water_kg_per_l() == pytest.approx(0.999 * 0.881435 + 0.001 * rho_w)
    # Same mass balance with the stream order reversed.
    rev = mix_brines(water, a, 0.999)
    assert rev.water_kg_per_l() == pytest.approx(mixed.water_kg_per_l())
    supplied = mix_brines(a, BrineComposition(ph=7.0, density_g_ml=rho_w), 0.001)
    si_mixed = saturation_indices(mixed, 77.0, 14.7)["halite"].si
    si_supplied = saturation_indices(supplied, 77.0, 14.7)["halite"].si
    assert si_mixed == pytest.approx(si_supplied, abs=1e-12)


def test_mix_brines_endpoints_keep_own_density():
    a = BrineComposition(**SAT_NACL, density_g_ml=SAT_DENSITY)
    b = BrineComposition(na=1.0)
    assert mix_brines(a, b, 0.0).density_g_ml == SAT_DENSITY
    assert mix_brines(a, b, 1.0).density_g_ml is None


@pytest.mark.parametrize("water_density", [None, float("nan"), "model"])
def test_mix_brines_two_implicit_densities_conserve_water(water_density):
    """Review round 2, finding 1: 89 % of the 360,000 mg/L example plus 11 %
    pure water, both densities implicit, must hold
    0.89 x 0.867204901 + 0.11 x 0.999039524 = 0.881706709 kg water/L
    (SI +0.001122), the same as supplying the model's pure-water density.
    Estimating from the mixed TDS gave 0.883736633 kg/L and SI -0.000876."""
    rho_w = 62.368 * LB_FT3_TO_G_ML
    a = BrineComposition(na=140_000.0, cl=216_000.0, tds=360_000.0, ph=7.0)
    d = rho_w if water_density == "model" else water_density
    water = BrineComposition(ph=7.0, density_g_ml=d)
    mixed = mix_brines(a, water, 0.11)
    assert a.water_kg_per_l() == pytest.approx(0.867204901, abs=1e-9)
    assert mixed.water_kg_per_l() == pytest.approx(0.881706709, abs=1e-9)
    si = saturation_indices(mixed, 77.0, 14.7)["halite"].si
    assert si == pytest.approx(0.001122, abs=1e-6)
    assert si > 0.0


def test_mix_brines_numpy_fraction_and_int32_ions():
    np = pytest.importorskip("numpy")
    a = BrineComposition(na=np.int32(124_686), cl=np.int32(192_279))
    b = BrineComposition(na=np.int32(10), cl=np.int32(15))
    mixed = mix_brines(a, b, np.float32(0.5))
    assert mixed.density_g_ml == pytest.approx(
        0.5 * a.solution_density_g_ml + 0.5 * b.solution_density_g_ml
    )
    assert mix_brines(a, b, np.int32(0)).density_g_ml is None


@pytest.mark.parametrize("water_density", [1.0, None])
@pytest.mark.parametrize("bad_first", [True, False])
def test_mix_brines_rejects_contributor_without_water(water_density, bad_first):
    """Review round 2, finding 2: a 2,000,000 mg/L stream has water mass
    -0.025950 kg/L; diluting it 1:1 with water gave a positive total
    ((-0.025950 + 1) / 2 = 0.487025 kg/L, SI -0.085005) instead of raising."""
    bad = BrineComposition(**SAT_NACL, tds=2_000_000.0)
    water = BrineComposition(ph=7.0, density_g_ml=water_density)
    args = (bad, water) if bad_first else (water, bad)
    with pytest.raises(ValueError, match="water mass"):
        mix_brines(*args, 0.5)


def test_mix_brines_zero_weight_stream_unused():
    bad = BrineComposition(**SAT_NACL, tds=2_000_000.0)
    water = BrineComposition(ph=7.0, density_g_ml=1.0)
    assert mix_brines(water, bad, 0.0).water_kg_per_l() == pytest.approx(1.0)
    assert mix_brines(bad, water, 1.0).water_kg_per_l() == pytest.approx(1.0)


@pytest.mark.parametrize("bad_tds", [float("inf"), float("nan")])
def test_mix_brines_nonfinite_stream_refused_when_built(bad_tds):
    """Review round 3, finding 1: a stream with infinite or NaN TDS or a
    NaN ion can no longer reach mix_brines; main's #6049 refuses it when
    the brine is built.  The saturated stream alone still gives TDS
    124685.743 + 192278.541 -> 316965 mg/L, 0.881435 kg water/L and halite
    SI +0.001777."""
    with pytest.raises(ValueError, match="tds"):
        BrineComposition(tds=bad_tds, ph=7.0)
    with pytest.raises(ValueError, match="na concentration"):
        BrineComposition(na=float("nan"), cl=15.0, density_g_ml=1.0)
    a = BrineComposition(**SAT_NACL, density_g_ml=SAT_DENSITY)
    assert saturation_indices(a, 77.0, 14.7)["halite"].si == pytest.approx(
        0.001777, abs=1e-6
    )


def test_mix_brines_numpy_endpoint_returns_selected_stream():
    np = pytest.importorskip("numpy")
    a = BrineComposition(**SAT_NACL, density_g_ml=SAT_DENSITY)
    water = BrineComposition(cl=15.0, ph=7.0, density_g_ml=1.0)
    pure = saturation_indices(a, 77.0, 14.7)["halite"].si
    for mixed in (mix_brines(a, water, np.int32(0)), mix_brines(water, a, np.int32(1))):
        assert mixed == a
        assert mixed is not a
        assert mixed.tds_mg_l == pytest.approx(316_965.0, abs=0.5)
        assert mixed.water_kg_per_l() == pytest.approx(0.881435, abs=1e-6)
        assert saturation_indices(mixed, 77.0, 14.7)["halite"].si == pure

# ---------------------------------------------------------------------------
# Barite pK_cond vs the USGS PHREEQC databases (issue #6046)
# ---------------------------------------------------------------------------

# Expected pK_cond for a trace brine (I ~ 8e-6 mol/L, 1 atm): the mean of the
# barite log K in wateq4f.dat, phreeqc.dat and llnl.dat, minus 0.012 for the
# trace activity correction.  Values only (Parkhurst and Appelo 2013).
_BARITE_PK_EXPECTED = [(25.0, 9.944), (60.0, 9.605), (100.0, 9.511), (150.0, 9.719)]


def _trace_barite_brine() -> BrineComposition:
    """2e-6 mol/L Ba and SO4 only: I = 8e-6 mol/L (pH set for calcite)."""
    return BrineComposition(
        ba=2e-6 * 137.327 * 1000.0, so4=2e-6 * 96.06 * 1000.0, ph=7.0
    )


@pytest.mark.parametrize("t_c, expected", _BARITE_PK_EXPECTED)
def test_barite_pk_cond_matches_usgs_databases(t_c, expected):
    """data-anchored: default barite pK_cond within 0.05 log units of the
    USGS database mean from 25 to 150 degC."""
    brine = _trace_barite_brine()
    assert brine.ionic_strength() == pytest.approx(8e-6, rel=1e-9)
    res = saturation_indices(brine, t_c * 1.8 + 32.0, 14.7)["barite"]
    assert res.pk_cond == pytest.approx(expected, abs=0.05)


def test_barite_solubility_maximum_near_100c():
    """data-anchored: barite pKsp has its minimum near 100 degC and rises
    again by 150 degC, as in all three USGS databases."""
    brine = _trace_barite_brine()
    pk = {
        t_c: saturation_indices(brine, t_c * 1.8 + 32.0, 14.7)["barite"].pk_cond
        for t_c in (60.0, 100.0, 150.0)
    }
    assert pk[100.0] < pk[60.0]
    assert pk[100.0] < pk[150.0]
    assert pk[150.0] - pk[100.0] == pytest.approx(0.208, abs=0.05)


def test_barite_unusual_inputs():
    """NaN temperature is refused (#6049); NumPy int32 temperature equals the
    float result; a brine with no barium at all gives SI NaN, not an error."""
    np = pytest.importorskip("numpy")
    brine = _trace_barite_brine()
    with pytest.raises(ValueError, match="t_f"):
        saturation_indices(brine, float("nan"), 14.7)
    as_int = saturation_indices(brine, np.int32(212), 14.7)["barite"].pk_cond
    as_float = saturation_indices(brine, 212.0, 14.7)["barite"].pk_cond
    assert as_int == pytest.approx(as_float, abs=1e-12)
    no_ba = BrineComposition(so4=2_700.0, ph=7.0)
    assert math.isnan(saturation_indices(no_ba, 212.0, 14.7)["barite"].si)


# ---------------------------------------------------------------------------
# Non-finite inputs are refused, not passed through as SI = NaN (#6049)
# ---------------------------------------------------------------------------

NAN = float("nan")
INF = float("inf")


@pytest.mark.parametrize("bad", [NAN, INF, -INF])
def test_non_finite_temperature_refused(bad):
    with pytest.raises(ValueError, match="t_f"):
        saturation_indices(formation_water(), bad, 14.7)


@pytest.mark.parametrize("bad", [NAN, INF, 0.0, -1.0])
def test_non_finite_or_non_positive_pressure_refused(bad):
    with pytest.raises(ValueError, match="p_psia"):
        saturation_indices(formation_water(), 150.0, bad)


@pytest.mark.parametrize("bad", [NAN, INF])
def test_non_finite_ph_refused(bad):
    with pytest.raises(ValueError, match="ph"):
        BrineComposition(ca=1_000.0, hco3=500.0, ph=bad)


@pytest.mark.parametrize("ion", ["na", "ca", "ba", "cl", "so4", "hco3"])
def test_nan_ion_refused(ion):
    with pytest.raises(ValueError, match=ion):
        BrineComposition(**{ion: NAN})


@pytest.mark.parametrize("field_name", ["tds", "co2_mole_fraction_gas"])
def test_nan_tds_and_co2_fraction_refused(field_name):
    with pytest.raises(ValueError, match=field_name):
        BrineComposition(ca=1_000.0, **{field_name: NAN})


def test_si_profile_nan_step_refused():
    with pytest.raises(ValueError, match="t_f"):
        si_profile(formation_water(), [(200.0, 3_000.0), (NAN, 500.0)])


def test_numpy_integer_inputs_still_accepted():
    """NumPy int32 / int64 inputs pass validation and match float inputs."""
    np = pytest.importorskip("numpy")
    as_np = BrineComposition(ca=np.int32(1_000), hco3=np.int64(500), ph=np.int32(7))
    as_py = BrineComposition(ca=1_000.0, hco3=500.0, ph=7.0)
    si_np = saturation_indices(as_np, np.int32(150), np.int64(1_000))["calcite"].si
    si_py = saturation_indices(as_py, 150.0, 1_000.0)["calcite"].si
    assert si_np == pytest.approx(si_py, abs=1e-12)


# ---------------------------------------------------------------------------
# Bounds are checked on the value the brine keeps, not a float copy
# (follow-up to #6259: Fraction(2**54 + 1, 2**54) rounds to 1.0 and a tiny
# negative Fraction or Decimal rounds to -0.0, so both passed the float check)
# ---------------------------------------------------------------------------

from decimal import Decimal  # noqa: E402
from fractions import Fraction  # noqa: E402

ABOVE_ONE = Fraction(2**54 + 1, 2**54)  # float() is exactly 1.0
TINY_NEGATIVE = [Fraction(-1, 10**400), Decimal("-1e-400")]  # float() is -0.0


def _calcite_brine(**extra) -> BrineComposition:
    return BrineComposition(ca=1_000, hco3=500, ph=7, **extra)


def test_rounding_cases_round_to_the_bound():
    """Guard the premise: each case is out of range only before rounding."""
    assert float(ABOVE_ONE) == 1.0 and ABOVE_ONE > 1
    for value in TINY_NEGATIVE:
        assert float(value) == 0.0 and math.copysign(1.0, float(value)) == -1.0
        assert value < 0


def test_co2_fraction_just_above_one_refused():
    with pytest.raises(ValueError, match="co2_mole_fraction_gas"):
        _calcite_brine(co2_mole_fraction_gas=ABOVE_ONE)


@pytest.mark.parametrize("value", TINY_NEGATIVE, ids=["fraction", "decimal"])
@pytest.mark.parametrize("field_name", ["na", "ba", "so4", "tds", "co2_mole_fraction_gas"])
def test_tiny_negative_rounding_to_minus_zero_refused(field_name, value):
    with pytest.raises(ValueError, match=field_name):
        _calcite_brine(**{field_name: value})


def test_long_double_just_above_one_refused():
    """NumPy long double: 1 + eps rounds to 1.0 as binary64 on x86 Linux."""
    np = pytest.importorskip("numpy")
    eps = np.finfo(np.longdouble).eps
    if np.finfo(np.longdouble).nmant <= np.finfo(np.float64).nmant:
        pytest.skip("long double is binary64 on this platform")
    value = np.longdouble(1) + eps
    assert float(value) == 1.0 and value > 1
    with pytest.raises(ValueError, match="co2_mole_fraction_gas"):
        _calcite_brine(co2_mole_fraction_gas=value)


@pytest.mark.parametrize(
    "value",
    [0, 1, 0.0, 1.0, Fraction(0), Fraction(1), Decimal("1"), Decimal("0")],
)
def test_co2_fraction_endpoints_still_valid(value):
    brine = _calcite_brine(co2_mole_fraction_gas=value)
    assert brine.co2_mole_fraction_gas == value


def test_co2_fraction_numpy_endpoints_still_valid():
    np = pytest.importorskip("numpy")
    for value in [np.int64(0), np.int8(1), np.uint64(1), np.float32(1.0), np.array(1.0)]:
        assert _calcite_brine(co2_mole_fraction_gas=value).co2_mole_fraction_gas == value


def test_negative_zero_and_numpy_integer_ions_still_valid():
    """-0.0 equals zero, as on base; NumPy integer ions keep their values."""
    np = pytest.importorskip("numpy")
    BrineComposition(na=-0.0, tds=-0.0, ph=7.0)
    brine = BrineComposition(
        na=np.uint16(10), ca=np.int64(1_000), hco3=np.int32(500), ph=np.int8(7)
    )
    assert brine.na == 10 and brine.ca == 1_000


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf"), Decimal("NaN")])
@pytest.mark.parametrize("field_name", ["na", "tds", "co2_mole_fraction_gas"])
def test_non_finite_still_refused_before_bounds(field_name, bad):
    with pytest.raises(ValueError, match=field_name):
        _calcite_brine(**{field_name: bad})


def test_missing_ion_value_is_a_type_error():
    with pytest.raises(TypeError, match="na"):
        _calcite_brine(na=None)


def test_exact_inputs_give_the_hand_calculated_calcite_si():
    """150 degF, 1,000 psia, Ca 1,000 mg/L, HCO3 500 mg/L, pH 7 (measured-pH route).

    Hand calculation (40-digit Decimal, independent of the module):
    [Ca] = 1/40.078 mol/L and [HCO3] = 0.5/61.016 mol/L (Ca 1 g/L, HCO3 0.5 g/L);
    I = (4*[Ca] + [HCO3])/2 = 2*(1/40.078) + (0.5/61.016)/2
    = 0.053999975713 mol/L;
    K = 2.548 - 9.93e-3*150 + 1.256e-5*150**2 - 2.03e-8*150**3 + 3.5e-5*1000
    + 2.55*sqrt(I) - I = 1.846153842999 (calcite_ph constants as refit in
    #6080); log10([Ca][HCO3]) = -3.689379769982; SI = -3.689379769982 + 7 - K
    = 1.464466387019.  Exact Fraction inputs at the bounds give the same SI.
    """
    exact = BrineComposition(
        ca=Fraction(1_000), hco3=Fraction(500), ph=7, na=Fraction(0), tds=Fraction(1500)
    )
    result = saturation_indices(exact, 150.0, 1_000.0)["calcite"]
    assert result.details["ionic_strength_mol_l"] == pytest.approx(0.053999975713, abs=1e-12)
    assert result.si == pytest.approx(1.464466387019, abs=1e-12)


def test_fully_missing_family_ions_still_give_nan_si_column():
    """A brine with no Ca (the calcite column fully absent) gives NaN calcite SI
    at every profile step; zero-valued inputs pass the exact bounds."""
    brine = BrineComposition(na=Fraction(0), so4=2_700, hco3=500, ph=7)
    profile = si_profile(brine, [(150.0, 1_000.0), (200.0, 3_000.0)])
    assert profile["si_calcite"].isna().all()


# ---------------------------------------------------------------------------
# Carbonate-system constants vs USGS PHREEQC database values (issue #6047)
# ---------------------------------------------------------------------------
#
# Independent targets are evaluated here from the analytical log K
# expressions (A1 + A2*T + A3/T + A4*log10(T) + A5/T^2 + A6*T^2, T in K)
# transcribed from usgs-coupled/phreeqc3 master at commit
# c58ac3ff80ae9b7fe3634fc946bf7158e98170cc (21 Dec 2026): wateq4f.dat,
# phreeqc.dat and llnl.dat.  No pressure correction is applied (all three
# on the same basis); the gas standard state is 1 atm, converted to the
# module's psia fugacity by + log10(101325 / 6894.757293168) = 1.167198.

_CO2AQ = (464.1965, 0.09344813, -26986.16, -165.75951, 2248628.9)  # CO3-2 + 2H+ = CO2 + H2O
_HCO3 = (107.8871, 0.03252849, -5151.79, -38.92561, 563713.9)  # CO3-2 + H+ = HCO3-
_WATEQ4F = {
    "calcite": (-171.9065, -0.077993, 2839.319, 71.595, 0.0),
    "co2_g": (108.3865, 0.01985076, -6919.53, -40.45154, 669365.0),
}
_PHREEQC = {
    "calcite": (-67.87, -5.1813e-2, 0.0, 30.25746),
    "co2_g": (10.5624, -2.3547e-2, -3972.8, 0.0, 5.8746e5, 1.9194e-5),
}
_LLNL_CALCITE_H = (-1.4978e2, -4.837e-2, 4.8974e3, 6.0458e1, 7.6464e1)  # CaCO3 + H+ = Ca+2 + HCO3-
_LLNL_CO2_G = (-8.5938e1, -3.0431e-2, 2.0702e3, 3.2427e1, 3.2328e1)  # CO2(g) + H2O = H+ + HCO3-
_ATM_TO_PSIA = math.log10(101325.0 / 6894.757293168)


def _analytic(c, t_k):
    c = tuple(c) + (0.0,) * (6 - len(c))
    return (
        c[0] + c[1] * t_k + c[2] / t_k + c[3] * math.log10(t_k)
        + c[4] / t_k**2 + c[5] * t_k**2
    )


def _database_mean_k(t_c):
    """(calcite_ph, calcite_co2, ph_from_co2) targets at I = 0, psia basis."""
    t_k = t_c + 273.15
    k_ph, k_gas = [], []
    for db in (_WATEQ4F, _PHREEQC):
        k_ph.append(_analytic(db["calcite"], t_k) + _analytic(_HCO3, t_k))
        # -(log KH + log K1) = log K(CO2aq) - log K(HCO3-) - log K(CO2(g))
        k_gas.append(
            _analytic(_CO2AQ, t_k) - _analytic(_HCO3, t_k)
            - _analytic(db["co2_g"], t_k)
        )
    k_ph.append(_analytic(_LLNL_CALCITE_H, t_k))
    k_gas.append(-_analytic(_LLNL_CO2_G, t_k))
    ph = sum(k_ph) / 3.0
    gas = sum(k_gas) / 3.0 + _ATM_TO_PSIA
    return {"calcite_ph": ph, "calcite_co2": gas - ph, "ph_from_co2": gas}


def test_database_targets_reproduce_published_25c_constants():
    """derivation-anchored: the transcribed expressions give the databases'
    tabulated 25 degC values (wateq4f calcite -8.48, HCO3- 10.329, CO2(g)
    -1.468; llnl calcite + H+ 1.8487, CO2(g) -7.8136).  llnl's own
    analytical expressions give 1.8247 and -7.8287 at 25 degC, 0.024 and
    0.015 below its tabulated log_k values; PHREEQC uses the expression
    when one is given, so the targets do too."""
    t_k = 298.15
    assert _analytic(_WATEQ4F["calcite"], t_k) == pytest.approx(-8.48, abs=0.01)
    assert _analytic(_HCO3, t_k) == pytest.approx(10.329, abs=0.01)
    assert _analytic(_WATEQ4F["co2_g"], t_k) == pytest.approx(-1.468, abs=0.01)
    assert _analytic(_PHREEQC["co2_g"], t_k) == pytest.approx(-1.468, abs=0.01)
    assert _analytic(_LLNL_CALCITE_H, t_k) == pytest.approx(1.8487, abs=0.03)
    assert _analytic(_LLNL_CO2_G, t_k) == pytest.approx(-7.8136, abs=0.02)
    assert _ATM_TO_PSIA == pytest.approx(1.167198, abs=1e-6)


@pytest.mark.parametrize("name", ["calcite_ph", "calcite_co2", "ph_from_co2"])
@pytest.mark.parametrize("t_c", [25.0 + 5.0 * k for k in range(26)])
def test_carbonate_constants_match_database_values(name, t_c):
    """reference-anchored: default carbonate constants within 0.003 log
    units of the three-database mean from 25 to 150 degC (issue #6047)."""
    t_f = t_c * 1.8 + 32.0
    k = default_coefficients()[name].value(t_f, 14.7, 0.0)
    assert k == pytest.approx(_database_mean_k(t_c)[name], abs=0.003)


@pytest.mark.parametrize("t_f", [77.0, 140.0, 212.0, 302.0])
def test_carbonate_constants_are_mutually_consistent(t_f):
    """derivation-anchored: at I = 0 the pH equation substituted into the
    measured-pH SI equation must give the gas-CO2 SI, so
    K_ph_from_co2 = K_calcite_ph + K_calcite_co2 (pressure terms cancel)."""
    c = default_coefficients()
    for p in (14.7, 5_000.0):
        lhs = c["ph_from_co2"].value(t_f, p, 0.0)
        rhs = c["calcite_ph"].value(t_f, p, 0.0) + c["calcite_co2"].value(t_f, p, 0.0)
        assert lhs == pytest.approx(rhs, abs=1e-9)


def test_estimated_ph_at_150c_matches_database():
    """reference-anchored: in-situ pH for Ca and HCO3 1e-3 mol/L, fCO2 1 psia
    at 150 degC.  I = (4 + 1) * 0.001 / 2 = 0.0025 mol/L, so the expected
    pH is -3 + K(I=0) - 0.51*sqrt(0.0025) + 0.3*0.0025, with K(I=0) the
    database mean 9.979811 -> 6.955061."""
    hco3_mg_l = 1e-3 * 61.016 * 1000.0
    brine = BrineComposition(ca=40.078, hco3=hco3_mg_l, co2_mole_fraction_gas=1.0)
    res = saturation_indices(brine, t_f=302.0, p_psia=1.0)
    i_molar = res["calcite"].details["ionic_strength_mol_l"]
    assert i_molar == pytest.approx(0.0025, rel=1e-9)
    expected = (
        -3.0 + _database_mean_k(150.0)["ph_from_co2"]
        - 0.51 * math.sqrt(0.0025) + 0.3 * 0.0025
    )
    assert expected == pytest.approx(6.955061, abs=1e-6)
    assert res["calcite"].details["estimated_ph"] == pytest.approx(expected, abs=0.003)


def test_carbonate_constant_accepts_numpy_scalars_and_propagates_nan():
    """unusual inputs: NumPy integer/float temperatures give the same value
    as a Python float; a NaN temperature yields NaN, not a number."""
    np = pytest.importorskip("numpy")
    c = default_coefficients()["calcite_co2"]
    ref = c.value(212.0, 14.7, 0.0)
    assert c.value(np.int32(212), np.int64(15) - 0.3, 0.0) == pytest.approx(ref)
    assert c.value(np.float32(212.0), 14.7, np.float64(0.0)) == pytest.approx(ref)
    # The cubic T term: under NumPy 2 promotion np.int32(1300)**3 stays
    # int32 and wraps around; value() converts T to a Python float first.
    with np.errstate(over="ignore"):
        assert c.value(np.int32(1300), 14.7, 0.0) == pytest.approx(
            c.value(1300.0, 14.7, 0.0)
        )
    assert math.isnan(c.value(float("nan"), 14.7, 0.0))


def test_calcite_si_nan_when_bicarbonate_missing():
    """unusual input: a brine with no bicarbonate gives SI = NaN."""
    brine = formation_water(hco3=0.0)
    res = saturation_indices(brine, t_f=212.0, p_psia=2_000.0)
    assert math.isnan(res["calcite"].si)


def test_calcite_nan_bicarbonate_refused():
    """unusual input: a NaN bicarbonate is refused when the brine is built
    (#6049), so no calcite SI or estimated pH is ever computed from it."""
    with pytest.raises(ValueError, match="hco3"):
        formation_water(hco3=float("nan"))


def test_decimal_co2_fraction_under_float_operation_trap_still_scores():
    """Bounds are ints, so a Decimal compare does not signal FloatOperation.

    Same brine as the hand calculation; a CO2 fraction of 0 takes the pH route,
    so the SI is 1.464466387019.
    """
    from decimal import FloatOperation, localcontext

    with localcontext() as ctx:
        ctx.traps[FloatOperation] = True
        brine = BrineComposition(
            ca=1_000.0, hco3=500.0, ph=7.0, co2_mole_fraction_gas=Decimal("0")
        )
    result = saturation_indices(brine, 150.0, 1_000.0)["calcite"]
    assert result.si == pytest.approx(1.464466387019, abs=1e-12)


def test_saline_calcite_routes_agree():
    # At I=1 the two ionic terms sum to -0.5 + 0.2 = -0.3.
    ions = dict(na=22300.3, cl=34743.94, ca=400.78, hco3=610.16)
    gas = BrineComposition(**ions, co2_mole_fraction_gas=0.01)
    result = saturation_indices(gas, 77, 21)["calcite"]
    assert result.si == pytest.approx(-0.032424, abs=1e-6)
    measured = BrineComposition(**ions, ph=result.details["estimated_ph"])
    assert saturation_indices(measured, 77, 21)["calcite"].si == pytest.approx(result.si)


def test_zero_tds_cannot_hide_halite():
    ions = dict(na=126445, cl=194991.5, ph=7)
    with pytest.raises(ValueError, match="tds"):
        BrineComposition(**ions, tds=0)
    # 2 log10(5.5 / 0.883309) - 1.5764.
    result = saturation_indices(BrineComposition(**ions), 77, 14.7)
    assert result["halite"].si == pytest.approx(0.012100, abs=1e-6)


def test_half_precision_barite():
    # log10((1/137327)(96/96060)) + 9.775895.
    water = BrineComposition(ba=np.float16(1), so4=np.float16(96), tds=200, ph=7)
    assert saturation_indices(water, 77, 14.7)["barite"].si == pytest.approx(1.637867)


def test_unsigned_ph_mixes_equal_hydrogen_concentrations():
    ions = dict(ca=400.78, hco3=610.16)
    water = mix_brines(BrineComposition(**ions, ph=np.uint8(7)), BrineComposition(**ions, ph=7), 0.5)
    assert water.ph == pytest.approx(7)
    assert saturation_indices(water, 77, 14.7)["calcite"].si == pytest.approx(0.772704)


@pytest.mark.parametrize("key", ["ca", "ph", "co2_mole_fraction_gas"])
def test_decimal_brine_scores(key):
    inputs = dict(ca=1000, hco3=500, ph=7)
    if key == "co2_mole_fraction_gas":
        inputs[key] = 0.01
    expected = saturation_indices(BrineComposition(**inputs), 150, 1000)["calcite"].si
    inputs[key] = Decimal(str(inputs[key]))
    assert saturation_indices(BrineComposition(**inputs), 150, 1000)["calcite"].si == pytest.approx(expected)


@pytest.mark.parametrize("field", ["a0", "a_t", "a_t2", "a_t3", "a_p", "a_sqrt_i", "a_i"])
def test_calibration_requires_finite_coefficients(field):
    with pytest.raises(ValueError, match=field):
        CorrelationCoefficients(**{field: math.nan})


@pytest.mark.parametrize("sweep", [False, True])
def test_mixing_requires_numeric_fraction(sweep):
    a = BrineComposition(ba=137.327, ph=7)
    b = BrineComposition(so4=96.06, ph=7)
    with pytest.raises(TypeError, match="fraction_b"):
        if sweep:
            mixing_sweep(a, b, [True])
        else:
            mix_brines(a, b, True)
    assert mixing_sweep(a, b, [0.5]).si_barite.iloc[0] == pytest.approx(3.174406)


@pytest.mark.parametrize("temperature", [-459.67, -999])
def test_absolute_zero_excluded(temperature):
    with pytest.raises(ValueError, match="t_f"):
        saturation_indices(BrineComposition(ca=1000, hco3=500, ph=7), temperature, 1000)
