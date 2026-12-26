"""sn_fatigue_life: independent cases. DNV-RP-C203 S-N curves, thickness correction (t/t_ref)^k above 25 mm, Palmgren-Miner sum."""

import math

TOOL = "sn_fatigue_life"
FUNCTION = "digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck"
UNITS_AND_DEFAULTS = [
    "detail_class: tool enum B1 to W3; function weld_class str, the same DNV-RP-C203 letters - agree",
    "environment: tool enum air / seawater_cp / free_corrosion, required; function the same strings, default 'air' - the tool has no default",
    "thickness_mm: tool mm, required, 3 to 200; function mm, default None (no thickness correction) - the tool has no default",
    "stress_histogram: tool stress_range_mpa [MPa] and cycles [count]; function StressBin(stress_range MPa, cycles) - agree",
    "histogram_period_years: tool years, required; function block_years, default 1.0 - the tool has no default",
    "design_life_years: tool years, required, max 100; function default 25.0 - the tool has no default",
    "allowable_damage: tool 1/DFF, required, (0, 1]; function default 1.0, any positive value - the tool has no default",
    "reference thickness 25 mm and class exponent k: tool constants (or code_values); function t_ref_mm default 25.0 and "
    "thickness_exponent default from c203_sn_tables (the same 2011 values) - agree",
    "fatigue_life_years: tool field; the function returns life_factor = allowable / total damage - the adapter gives "
    "life_factor x design_life_years (= allowable x period / block damage)",
    "bins: the tool lists occupied bins only; the function's bins table keeps zero-cycle bins with zero damage - the "
    "adapter lists the occupied ones",
    "below 1e4 allowable cycles: the tool calculates, warns and gives pass_fail OUTSIDE_CURVE_RANGE (FAIL if the in-range "
    "bins alone fail); the function raises ValueError - a stated difference, not a finding",
    "no bin with cycles > 0: the tool refuses; the function returns zero damage and PASS",
    "code_values (another edition's m1, log10_a1, m2, log10_a2, slope_change_cycles, thickness_exponent_k, "
    "reference_thickness_mm): tool-only; code_values_needed lists them with our values. With code_values the reply "
    "holds with_supplied_values and with_our_values; without it the plain result uses the 2011 tables",
    "thickness: the tool takes the plate thickness; DNV-RP-C203 uses an effective thickness for butt welds "
    "(min(14 + 0.66 L, t), Della Santa et al. 2024 Sec. 3.6) - not modelled by either",
]

# DNV-RP-C203 values used below, written here from the published sources, not from the tool or digitalmodel:
# m1, log a1, m2, log a2, knee cycles, thickness exponent k.
CURVES = {
    # Table 2-1, in air. Mehmanparast and Lotsberg (2025) and Della Santa et al. (2024) Tables 4-5.
    ("D", "air"): (3.0, 12.164, 5.0, 15.606, 1e7, 0.20),
    # Table 2-2, seawater with CP: knee at 1e6, same second segment. Della Santa et al. (2024) Tables 4-5 only.
    ("D", "seawater_cp"): (3.0, 11.764, 5.0, 15.606, 1e6, 0.20),
    # Table 2-3, free corrosion: one slope m = 3. Della Santa et al. (2024) Tables 4-5 only.
    ("D", "free_corrosion"): (3.0, 11.687, None, None, None, 0.20),
    # Table 2-1, B1 in air: m1 4, log a1 15.117 (SINTEF SIMA manual); log a2 17.146, k 0 not confirmed twice.
    ("B1", "air"): (4.0, 15.117, 5.0, 17.146, 1e7, 0.0),
}
T_REF = 25.0  # mm, DNV-RP-C203 Sec. 2.4 (Mehmanparast and Lotsberg 2025; Della Santa et al. 2024; SDC Verifier help)


def allowable(curve, s):
    """log N = log a - m log S: log a1, m1 at and above the knee stress S_D = 10^((log a1 - log N_D) / m1), log a2, m2 below."""
    m1, a1, m2, a2, nd = curve[:5]
    if m2 is not None:
        sd = 10 ** ((a1 - math.log10(nd)) / m1)
        if s < sd:
            return 10 ** (a2 - m2 * math.log10(s))
    return 10 ** (a1 - m1 * math.log10(s))


def miner(curve, t, hist, period, design, allow, t_ref=T_REF):
    k = curve[5]
    factor = (t / t_ref) ** k if t > t_ref else 1.0
    bins = []
    for s, n in hist:
        if n <= 0:
            continue  # a bin with no cycles adds no damage
        applied = s * factor
        big_n = allowable(curve, applied)
        bins.append((s, applied, n, big_n, n / big_n))
    block = math.fsum(b[4] for b in bins)
    total = block * design / period
    out = {
        "miner_damage_over_design_life": total,
        "fatigue_life_years": allow / block * period,
        "pass_fail": "PASS" if total <= allow else "FAIL",
    }
    for i, (s, applied, n, big_n, d) in enumerate(bins):
        out[f"bins.{i}.thickness_corrected_stress_range_mpa"] = applied
        out[f"bins.{i}.allowable_cycles"] = big_n
        out[f"bins.{i}.damage_per_histogram_period"] = d
    return out


def args(cls, env, t, hist, period, design, allow, **extra):
    return dict(
        detail_class=cls,
        environment=env,
        thickness_mm=t,
        stress_histogram=[dict(stress_range_mpa=s, cycles=n) for s, n in hist],
        histogram_period_years=period,
        design_life_years=design,
        allowable_damage=allow,
        **extra,
    )


def case(case_id, kind, cls, env, t, hist, period, design, allow, note, status="confirmed", source=None, **more):
    return dict(
        id=case_id,
        kind=kind,
        args=args(cls, env, t, hist, period, design, allow),
        expected=miner(CURVES[cls, env], t, hist, period, design, allow),
        tol={"rel": 1e-9},
        units=UNITS,
        source=source or METHOD,
        status=status,
        note=note,
        **more,
    )


UNITS = {
    "miner_damage_over_design_life": "-",
    "fatigue_life_years": "years",
    "pass_fail": "-",
    "thickness_corrected_stress_range_mpa": "MPa",
    "allowable_cycles": "cycles",
    "damage_per_histogram_period": "-",
}
METHOD = (
    "closed form: DNV-RP-C203 (2011) Sec. 2.4, log N = log a - m log(S (t/t_ref)^k), t_ref 25 mm, k only for t > t_ref; "
    "Palmgren-Miner D = sum n/N scaled by design life / histogram period, life = allowable x period / block damage; "
    "class D air values m1 3, log a1 12.164, m2 5, log a2 15.606, knee 1e7, k 0.20 from Mehmanparast and Lotsberg, "
    "Eng. Struct. 2025 (Sec. 2.1) and Della Santa et al., Wind 4 (2024) 13, Tables 4-5"
)
CP_SOURCE = METHOD + "; Table 2-2 seawater with CP for D, log a1 11.764 to a 1e6 knee, then log a2 15.606: Della Santa et al. 2024 only"
FC_SOURCE = METHOD + "; Table 2-3 free corrosion for D, m 3, log a 11.687, no knee: Della Santa et al. 2024 only"

# A user curve with an exact knee: S_D = 10^((12 - 6)/3) = 100 MPa at 1e6 cycles, and log a2 = 6 + 5 x 2 = 16.
USER = [("m1", 3, "dimensionless"), ("log10_a1", 12, "dimensionless"), ("m2", 5, "dimensionless"),
        ("log10_a2", 16, "dimensionless"), ("slope_change_cycles", 1000000, "cycles"),
        ("thickness_exponent_k", 0.2, "dimensionless"), ("reference_thickness_mm", 25, "mm")]
USER_CURVE = (3.0, 12.0, 5.0, 16.0, 1e6, 0.2)


def code_values(values):
    return dict(standard="Example curve", edition="test", clause="2.4",
                values=[dict(field=f, value=v, unit=u) for f, v, u in values])


THREE = [(120, 1000), (70, 20000), (40, 300000)]
ACROSS = [(50, 400000)]
KNEE = [(10 ** ((12.164 - 7) / 3), 1000000), (52.63, 1000000)]
ZERO = [(900, 0), (80, 100000), (30, 0)]
OUTSIDE = [(550, 100), (60, 100000)]
USER_HIST = [(100, 100000), (50, 1000000)]
INTS = [(60, 200000), (30, 4000000)]

CASES = [
    case(
        "typical_d_air_three_bins_both_segments", "typical", "D", "air", 25, THREE, 0.5, 20, 0.5,
        "D air, t = 25 (no correction), knee S_D = 10^((12.164 - 7)/3) = 52.6421 MPa. 120 MPa: N = 10^12.164 / 120^3 = "
        "844,221, d = 1000/N = 0.0011845; 70 MPa: N = 10^12.164 / 343,000 = 4.25310e6, d = 0.0047025; 40 MPa < S_D: "
        "N = 10^(15.606 - 5 log 40) = 3.94188e7, d = 0.0076106. Block 0.0134976 per 0.5 yr; x 20/0.5 = 0.53990 > 0.5: FAIL; "
        "life 0.5 / 0.0134976 x 0.5 = 18.522 yr.",
    ),
    dict(
        id="published_d_seawater_cp_fatigue_limit_at_1e7",
        kind="typical",
        args=args("D", "seawater_cp", 25, [(52.63, 5000000)], 25, 25, 1),
        expected={"bins.0.allowable_cycles": 1e7, "miner_damage_over_design_life": 0.5, "pass_fail": "PASS"},
        tol={"rel": 1e-3},
        units=UNITS,
        source="published: DNV-RP-C203 Table 2-2, class D in seawater with CP, fatigue limit 52.63 MPa at 1e7 cycles on the "
        "m2 = 5 segment (log a2 15.606, same as in air); 52.63 MPa at 1e7 for D in Mehmanparast and Lotsberg 2025; "
        "the CP second segment only in Della Santa et al. 2024",
        status="assumed",
        note="CP knee S_D = 10^((11.764 - 6)/3) = 83.43 MPa, so 52.63 MPa is on the second segment: log N = 15.606 - 5 log 52.63 "
        "= 15.606 - 8.60617 = 6.99983, N = 9.996e6, published 1e7 (tolerance 1e-3 covers the 4-figure 52.63). "
        "5e6 cycles over 25 of 25 years: damage 0.5, PASS.",
    ),
    case(
        "typical_d_seawater_cp_above_and_below_knee", "typical", "D", "seawater_cp", 25, [(90, 100000), (60, 2000000)], 1, 10, 1,
        "D CP, knee 83.43 MPa at 1e6. 90 MPa >= S_D: N = 10^11.764 / 729,000 = 796,659, d = 0.125524; 60 MPa < S_D: "
        "N = 10^(15.606 - 5 log 60) = 5.19091e6, d = 0.385289. Block 0.510813 per year, x 10 = 5.10813 > 1: FAIL; "
        "life 1 / 0.510813 = 1.95766 yr.",
        status="assumed", source=CP_SOURCE,
    ),
    case(
        "limit_thickness_equals_reference_25", "limit", "D", "air", 25, [(80, 100000)], 1, 25, 1,
        "t = t_ref = 25 mm: the correction applies only for t > t_ref, so S stays 80 MPa. N = 10^12.164 / 512,000 = "
        "2.84925e6, d = 0.0350970 per year, x 25 = 0.877426: PASS; life 28.4925 yr.",
    ),
    case(
        "limit_d_air_exact_knee_and_tabulated_limit", "limit", "D", "air", 25, KNEE, 1, 10, 1,
        "Knee S_D = 10^((12.164 - 7)/3) = 52.642115454076695 MPa (the same double in Python and in Node): at and above S_D "
        "log a1 applies, N = 1e7 exactly (the second segment there would give 10^(15.606 - 5 x 1.721333) = 9.98466e6, "
        "0.153 % less). 52.63 MPa, the tabulated fatigue limit, is just below S_D: N = 10^(15.606 - 5 log 52.63) = "
        "9.99618e6. Block 1e6/1e7 + 1e6/9.99618e6 = 0.200038, x 10 = 2.00038: FAIL; life 4.99904 yr.",
    ),
    case(
        "nonlinear_thickness_moves_bin_across_knee", "nonlinear", "D", "air", 50, ACROSS, 1, 20, 1,
        "t = 50: factor (50/25)^0.20 = 1.148698. 50 MPa alone is below the 52.6421 MPa knee (m = 5), but the corrected "
        "57.4349 MPa is above it, so m = 3: N = 10^12.164 / 57.4349^3 = 7.69967e6 (uncorrected on m = 5 it would be "
        "1.29e7). d = 400,000 / N = 0.0519503 per year; x 20 = 1.03901 > 1: FAIL; life 19.2492 yr.",
    ),
    case(
        "limit_b1_zero_thickness_exponent", "limit", "B1", "air", 100, [(150, 200000), (90, 5000000)], 1, 25, 1,
        "B1, k = 0: no correction even at 100 mm. Knee 10^((15.117 - 7)/4) = 106.97 MPa (the tabulated fatigue limit). "
        "150 MPa: m1 = 4, N = 10^15.117 / 150^4 = 2.58604e6, d = 0.0773384; 90 MPa < knee: N = 10^(17.146 - 5 log 90) = "
        "2.37021e7, d = 0.210951. Block 0.288290, x 25 = 7.20725: FAIL; life 3.46873 yr.",
        status="assumed",
        source=METHOD + "; B1 m1 4 and log a1 15.117 in SINTEF SIMA manual (DNVGL-RP-0005 B1); log a2 17.146 and k = 0 one source",
    ),
    case(
        "nonlinear_d_free_corrosion_no_knee", "nonlinear", "D", "free_corrosion", 40, [(30, 1000000), (100, 10000)], 1, 20, 1,
        "Free corrosion: one slope m = 3, no knee, so 30 MPa stays on m = 3 (in air it would be on m = 5). t = 40: factor "
        "1.6^0.20 = 1.098561; 30 -> 32.9568 MPa: N = 10^11.687 / 32.9568^3 = 1.35883e7, d = 0.0735929; 100 -> 109.856 MPa: "
        "N = 10^11.687 / 109.856^3 = 366,883, d = 0.0272566. Block 0.100850, x 20 = 2.01699: FAIL; life 9.91577 yr.",
        status="assumed", source=FC_SOURCE,
    ),
    case(
        "unusual_zero_cycle_bins_omitted", "unusual", "D", "air", 25, ZERO, 1, 25, 1,
        "900 MPa and 30 MPa have 0 cycles and add no damage; 900 MPa would give 10^12.164 / 7.29e8 = 2001 < 1e4 cycles, "
        "but an empty bin must not trigger the outside-range verdict. Only 80 MPa x 1e5 counts: as "
        "limit_thickness_equals_reference_25, damage 0.877426, PASS; bin 0 is the 80 MPa bin.",
    ),
    dict(
        id="unusual_bin_below_1e4_cycles_outside_curve_range",
        kind="unusual",
        args=args("D", "air", 25, OUTSIDE, 1, 10, 1),
        expected=dict(miner(CURVES["D", "air"], 25, OUTSIDE, 1, 10, 1), pass_fail="OUTSIDE_CURVE_RANGE"),
        direct_expected={"raises": "ValueError", "match": "fewer than 10,000 allowable cycles"},
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + "; S-N curves stated from 1e4 cycles (tool validity_range); the tool withholds PASS, the function refuses",
        status="confirmed",
        note="550 MPa: N = 10^12.164 / 1.66375e8 = 8768.2 < 1e4, d = 100/N = 0.0114049; 60 MPa: N = 10^12.164 / 216,000 = "
        "6.75377e6, d = 0.0148065. Damage 10 x 0.0262114 = 0.262114 <= 1 and the in-range bin alone 0.148 <= 1, so "
        "the tool gives OUTSIDE_CURVE_RANGE (no PASS); life 38.151 yr. The function raises ValueError below 1e4 cycles.",
    ),
    dict(
        id="limit_code_values_exact_knee",
        kind="limit",
        channels=("mcp",),
        args=args("D", "air", 25, USER_HIST, 1, 5, 0.7, code_values=code_values(USER)),
        expected={
            "with_supplied_values.miner_damage_over_design_life": 5 * (0.1 + 1e6 / 10 ** (16 - 5 * math.log10(50))),
            "with_supplied_values.bins.0.allowable_cycles": 1e6,
            "with_supplied_values.bins.1.allowable_cycles": 10 ** (16 - 5 * math.log10(50)),
            "with_supplied_values.verdicts.0.value": "PASS",
            "with_our_values.miner_damage_over_design_life": miner(CURVES["D", "air"], 25, USER_HIST, 1, 5, 0.7)[
                "miner_damage_over_design_life"],
            "with_our_values.pass_fail": "FAIL",
        },
        tol={"rel": 1e-9},
        units={"miner_damage_over_design_life": "-", "allowable_cycles": "cycles"},
        source=METHOD + "; supplied curve: closed form, m1 3, log a1 12, m2 5, log a2 16, knee 1e6 (exact knee stress 100 MPa)",
        status="confirmed",
        note="Supplied curve: S_D = 10^((12 - 6)/3) = 100 MPa exactly; at S = S_D the first segment applies: N = 1e12 / 1e6 = 1e6, "
        "d = 0.1. 50 MPa: N = 10^16 / 50^5 = 3.2e7, d = 0.03125. 5 years: 0.65625 <= 0.7, PASS. Our D air values with the "
        "same histogram: 100 MPa N = 10^12.164 / 1e6 = 1.45881e6, d = 0.0685490; 50 MPa < 52.6421: N = 10^15.606 / 50^5 = "
        "1.29169e7, d = 0.0774178; block 0.145967, x 5 = 0.729841 > 0.7: FAIL. The supplied pass_fail is moved into "
        "verdicts[0].",
    ),
    dict(
        id="unusual_code_values_missing_fields_refused",
        kind="unusual",
        channels=("mcp",),
        args=args("D", "air", 25, USER_HIST, 1, 5, 1, code_values=code_values(USER[:2])),
        expected={"refused": True},
        refusal_match="code_values lacks m2, log10_a2",
        units={},
        source="tool rule (code-values.js): every needed field must come from the user's edition; a missing one is not filled",
        status="confirmed",
        note="Only m1 and log10_a1 are supplied for a two-slope curve; m2, log10_a2, slope_change_cycles, "
        "thickness_exponent_k and reference_thickness_mm are missing: the tool must refuse, not mix in ours.",
    ),
    dict(
        id="unusual_all_bins_zero_cycles",
        kind="unusual",
        args=args("D", "air", 25, [(80, 0), (40, 0)], 1, 25, 1),
        expected={"refused": True},
        refusal_match="at least one bin must have more than zero cycles",
        direct_expected={"miner_damage_over_design_life": 0.0, "pass_fail": "PASS"},
        tol={"abs": 1e-12},
        units={"miner_damage_over_design_life": "-"},
        source="closed form: a histogram with no cycles has zero Miner damage; the tool refuses it (crossCheck)",
        status="confirmed",
        note="Sum n/N over bins with n = 0 is 0. The tool refuses ('at least one bin must have more than zero cycles'); "
        "the function returns zero damage and PASS, which is the Miner sum.",
    ),
    dict(
        id="unusual_zero_design_life_refused",
        direct_expected={"raises": "ValueError", "match": "design_life_years must be finite and positive"},
        kind="unusual",
        args=args("D", "air", 25, [(80, 100000)], 1, 0, 1),
        expected={"refused": True},
        refusal_match="design_life_years: must be greater than 0 years",
        units={},
        source="tool schema: design_life_years exclusiveMinimum 0; function positive('design_life_years')",
        status="confirmed",
        note="A zero design life has no damage to check; both the tool and the function must refuse.",
    ),
    dict(
        id="unusual_nan_stress_range_direct",
        kind="unusual",
        channels=("direct",),
        args=args("D", "air", 25, [(80, 100000)], 1, 25, 1),
        direct_args=args("D", "air", 25, [(float("nan"), 100000)], 1, 25, 1),
        expected={"raises": "ValueError", "match": "histogram stress and cycles must be finite"},
        units={},
        source="closed form: a NaN stress range has no allowable cycles; the function should refuse it",
        status="confirmed",
        note="NaN must raise, not return NaN damage or a PASS.",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=args("D", "air", 50, INTS, 1, 20, 1),
        direct_args=lambda: (lambda np: dict(
            args("D", "air", np.int64(50), [(np.int64(s), np.int64(n)) for s, n in INTS], np.int64(1), np.int64(20), np.int64(1))
        ))(__import__("numpy")),
        expected=miner(CURVES["D", "air"], 50, INTS, 1, 20, 1),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Every number a numpy.int64. Factor 2^0.2 = 1.148698; 60 -> 68.9219 MPa (m = 3): N = 10^12.164 / 68.9219^3 = "
        "4.45583e6, d = 0.0448851; 30 -> 34.4610 MPa (m = 5): N = 10^(15.606 - 5 log 34.4610) = 8.30546e7, d = "
        "0.0481611. Block 0.0930461, x 20 = 1.86092: FAIL; life 10.7474 yr.",
    ),
]


def direct(a):
    from digitalmodel.fatigue.weld_fatigue_quickcheck import StressBin, weld_fatigue_quickcheck

    r = weld_fatigue_quickcheck(
        [StressBin(b["stress_range_mpa"], b["cycles"]) for b in a["stress_histogram"]],
        a["detail_class"],
        environment=a["environment"],
        thickness_mm=a["thickness_mm"],
        design_life_years=a["design_life_years"],
        block_years=a["histogram_period_years"],
        allowable_damage=a["allowable_damage"],
    )
    occupied = r.bins[r.bins["cycles"] > 0]
    return {
        "miner_damage_over_design_life": float(r.total_damage),
        "fatigue_life_years": float(r.life_factor * r.design_life_years),
        "pass_fail": r.pass_fail,
        "bins": [
            {
                "stress_range_mpa": float(row.nominal_stress_range),
                "thickness_corrected_stress_range_mpa": float(row.applied_stress_range),
                "cycles": float(row.cycles),
                "allowable_cycles": float(row.allowable_cycles),
                "damage_per_histogram_period": float(row.damage),
            }
            for row in occupied.itertuples()
        ],
    }
