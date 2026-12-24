"""casing_kick_tolerance: independent cases. Static shut-in kick tolerance, BSEE TAP 008 Eq. (1) solved for kick length, IADC field-unit factors."""

TOOL = "casing_kick_tolerance"
FUNCTION = (
    "digitalmodel.well.drilling.casing_seats.kick_tolerance "
    "(with MW and FG_req as in casing_seats.select_casing_seats)"
)
UNITS_AND_DEFAULTS = [
    "depths: tool TVD ft, function CasingSection.shoe_ft / bottom_ft TVD ft - agree",
    "pore, fracture, margins, kick intensity, influx density: tool ppg EMW, function ppg EMW - agree",
    "hole and pipe diameters: tool in, function in - agree; minimum_volume_bbl: tool bbl, function bbl - agree",
    "mud weight: tool MW = pore + trip margin and FG_req = MW + kick margin, as select_casing_seats (casing_seats.py:254-255) - agree",
    "fracture EMW at the shoe: the tool takes it as an input; the function takes it from a CasingSection that select_casing_seats "
    "builds from a profile - the adapter builds the CasingSection directly",
    "no defaults: the tool requires every margin, intensity, density and minimum volume; the function has keyword-only "
    "arguments with no defaults and also requires three basis strings, which the tool does not ask for - the adapter supplies them",
    "shoe_margin_pass_fail (FG >= MW + kick margin) is tool-only: kick_tolerance does not check it, select_casing_seats guarantees it",
    "factors: tool and function 0.052 psi/ft per ppg and 1029.4 in2 ft/bbl, the IADC field-unit values (exact: 0.051948 and 1029.42)",
    "one annulus only: the tool takes one pipe OD beside the influx; a BHA plus drill pipe split and Boyle's-law expansion are not modelled "
    "(stated in the tool's validity_range)",
    "the SG hint factor 8.345 ppg/SG (tool) differs from the IADC sheet's 8.33; it is used only in unit hints and notes, never in the result",
]

PSI_PER_FT_PER_PPG = 0.052  # IADC WellSharp formula sheet, field units, rev 4 (2025), formula 13
CAPACITY_DIVISOR = 1029.4  # same sheet, formula 11
DIRECT_FIELDS = {
    "shoe_margin_psi",
    "zero_volume_kick_intensity_ppg",
    "annular_capacity_bbl_ft",
    "influx_height_ft",
    "kick_tolerance_bbl",
    "no_tolerance",
    "volume_pass_fail",
}


def args(shoe, bottom, pore, fg, trip, kick_margin, ki, influx, hole, pipe, minimum):
    return dict(
        shoe_depth_ft=shoe,
        section_bottom_depth_ft=bottom,
        pore_emw_at_bottom_ppg=pore,
        fracture_emw_at_shoe_ppg=fg,
        trip_margin_ppg=trip,
        kick_margin_ppg=kick_margin,
        kick_intensity_ppg=ki,
        influx_density_ppg=influx,
        hole_diameter_in=hole,
        pipe_diameter_in=pipe,
        minimum_volume_bbl=minimum,
    )


def static(a):
    """BSEE TAP 008 Eq. (1): KT = (rho_ff - rho_m) Dff / D - (rho_m - rho_k) Lk / D, solved for Lk at KT = KI."""
    mw = a["pore_emw_at_bottom_ppg"] + a["trip_margin_ppg"]
    required = mw + a["kick_margin_ppg"]
    shoe, bottom, fg = a["shoe_depth_ft"], a["section_bottom_depth_ft"], a["fracture_emw_at_shoe_ppg"]
    ki0 = (fg - mw) * shoe / bottom  # KT at zero kick length
    length = max(0.0, (ki0 - a["kick_intensity_ppg"]) * bottom / (mw - a["influx_density_ppg"]))
    if abs((ki0 - a["kick_intensity_ppg"]) * bottom) <= 1e-9:
        length = 0.0  # equality at KI_0 is no tolerance
    capacity = (a["hole_diameter_in"] ** 2 - a["pipe_diameter_in"] ** 2) / CAPACITY_DIVISOR
    volume = length * capacity
    none = length == 0.0
    shoe_ok = fg >= required - 1e-9
    vol_ok = (not none) and volume >= a["minimum_volume_bbl"]
    return {
        "mud_weight_ppg": mw,
        "required_fracture_emw_ppg": required,
        "shoe_margin_psi": PSI_PER_FT_PER_PPG * (fg - mw) * shoe,  # IADC formula 25 (MAASP)
        "zero_volume_kick_intensity_ppg": ki0,
        "open_hole_length_ft": bottom - shoe,
        "annular_capacity_bbl_ft": capacity,
        "influx_height_ft": length,
        "kick_tolerance_bbl": volume,
        "no_tolerance": none,
        "shoe_margin_pass_fail": "PASS" if shoe_ok else "FAIL",
        "volume_pass_fail": "PASS" if vol_ok else "FAIL",
        "pass_fail": "PASS" if shoe_ok and vol_ok else "FAIL",
    }


UNITS = {
    "mud_weight_ppg": "ppg",
    "required_fracture_emw_ppg": "ppg",
    "shoe_margin_psi": "psi",
    "zero_volume_kick_intensity_ppg": "ppg",
    "open_hole_length_ft": "ft",
    "annular_capacity_bbl_ft": "bbl/ft",
    "influx_height_ft": "ft",
    "kick_tolerance_bbl": "bbl",
    "no_tolerance": "-",
    "shoe_margin_pass_fail": "-",
    "volume_pass_fail": "-",
    "pass_fail": "-",
}
METHOD = (
    "closed form: static shut-in kick tolerance, Ohara and Flores-Avila (ed. J.R. Smith, LSU), Improved Kick Tolerance "
    "Analysis, BSEE Technology Assessment Program project 008, Eq. (1), solved for the kick length Lk; capacity "
    "(D^2 - d^2)/1029.4 bbl/ft and 0.052 psi/ft per ppg from the IADC WellSharp formula sheet, field units, rev 4 "
    "(26 Mar 2025), formulas 11, 13 and 25; same H in the drillingformulas.com kick tolerance example"
)

# Published example: drillingformulas.com, "Kick tolerance calculation" (2011, updated 2014, after Lapeyrouse,
# Formulas and Calculations for Drilling, Production and Workover, 2nd ed.). Shoe 5,500 ft TVD, hole 9,500 ft TVD,
# mud 12.0 ppg, maximum formation pressure 12.5 ppg, LOT 14.7 ppg, 12-1/4 in hole, 5 in DP, 6.5 in BHA,
# gas gradient 0.11 psi/ft.
PUB = args(5500, 9500, 12.0, 14.7, 0, 0.5, 0.5, 0.11 / 0.052, 12.25, 5, 25)
PUB_BHA = dict(PUB, pipe_diameter_in=6.5)
EQUAL = args(10000, 13000, 13.0, 14.0, 0.3, 0.7, 0.4, 1.8, 8.5, 5, 5)
ZERO = args(6000, 8000, 10.3, 11.6, 0.4, 0.5, 0.675, 2.0, 8.5, 5, 0)
NEG = args(7000, 9000, 11.0, 11.2, 0.5, 0.5, 0.5, 2.0, 8.5, 5, 10)
HEAVY = args(4000, 6000, 9.7, 11.0, 0.3, 0.5, 0.2, 8.0, 8.5, 6.5, 20)
SWAB = args(3000, 5000, 9.0, 12.0, 0.5, 1.0, 0, 1.5, 17.5, 5, 0)
SMALL = args(8000, 11000, 12.0, 13.4, 0.5, 0.05, 0.3, 2.0, 8.5, 5, 10)
INTS = args(5000, 8000, 10, 13, 1, 1, 1, 2, 12, 5, 20)

CASES = [
    dict(
        id="published_drillingformulas_shoe_volume",
        kind="typical",
        args=PUB,
        expected={
            "influx_height_ft": 1021,
            "annular_capacity_bbl_ft": 0.1215,
            "kick_tolerance_bbl": 124.1,
            "shoe_margin_psi": 772,
            "mud_weight_ppg": 12.0,
            "pass_fail": "PASS",
        },
        tol={"rel": 1e-3},
        units=UNITS,
        source="published: drillingformulas.com, Kick tolerance calculation (2011, updated 2014): influx height about 1,021 ft, "
        "hole/DP capacity 0.1215 bbl/ft, influx volume at shoe 124.1 bbl, MASICP 2.7 x 0.052 x 5,500 = 772 psi; "
        "H also from BSEE TAP 008 Eq. (1)",
        status="confirmed",
        note="MW 12.0 = pore 12.0 + trip 0; KI 0.5; gas 0.11 psi/ft = 2.11538 ppg. H = (5500 x 2.7 - 9500 x 0.5) / (12 - 2.11538) "
        "= 10100 / 9.88462 = 1021.79 ft (published 1,021 from rounded pressures 4204 + 2496 - 6175 = 525 psi over 0.514 psi/ft). "
        "Capacity (12.25^2 - 5^2)/1029.4 = 125.0625/1029.4 = 0.121490674 bbl/ft; volume 1021.789883 x 0.121490674 = 124.138 bbl. The published kick tolerance, "
        "84.5 bbl, adds a Boyle's-law correction that the tool does not model; 124.1 is the published volume at the shoe "
        "with the same height and the DP annulus. FG 14.7 >= 12.5 and 124.1 >= 25: PASS.",
    ),
    dict(
        id="typical_bha_annulus_single_section",
        kind="typical",
        args=PUB_BHA,
        expected=static(PUB_BHA),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + "; capacity hole/BHA 0.1047 bbl/ft also published in the drillingformulas.com example",
        status="confirmed",
        note="Same well with the 6.5 in BHA beside the whole influx: capacity (150.0625 - 42.25)/1029.4 = 0.104733 bbl/ft, "
        "volume 1021.789883 x 0.104733340 = 107.015 bbl. The published two-section volume, 850 ft x 0.1047 + 171 ft x 0.1215 = 109.8 bbl, "
        "is not computed: the tool takes one annulus.",
    ),
    dict(
        id="limit_fracture_equals_mw_plus_kick_margin",
        kind="limit",
        args=EQUAL,
        expected=static(EQUAL),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="MW 13.0 + 0.3 = 13.3, FG_req 13.3 + 0.7 = 14.0 = FG: the shoe check passes at equality. Margin 10000 x 0.7 = 7000 ft ppg, "
        "demand 13000 x 0.4 = 5200, H = 1800 / (13.3 - 1.8) = 156.522 ft; capacity (72.25 - 25)/1029.4 = 0.0459005; "
        "volume 7.1844 bbl >= 5: PASS; shoe margin 0.052 x 7000 = 364 psi; KI_0 = 7000/13000 = 0.538462 ppg.",
    ),
    dict(
        id="limit_kick_intensity_equals_zero_volume_intensity",
        kind="limit",
        args=ZERO,
        expected=static(ZERO),
        tol={"rel": 1e-9, "abs": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="MW 10.3 + 0.4 = 10.7, FG 11.6: KI_0 = 6000 x 0.9 / 8000 = 0.675 ppg = KI, so H = 0 (floating-point remainder "
        "about 1e-11 ft ppg treated as zero): no tolerance, volume 0, FAIL at any minimum volume including 0; "
        "shoe check 11.6 >= 11.2 passes; shoe margin 0.052 x 5400 = 280.8 psi.",
    ),
    dict(
        id="limit_fracture_below_mud_weight",
        kind="limit",
        args=NEG,
        expected=static(NEG),
        tol={"rel": 1e-9, "abs": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="MW 11.5 > FG 11.2: shoe margin 0.052 x 7000 x (-0.3) = -109.2 psi, KI_0 = -2100/9000 = -0.233333 ppg, "
        "H = max(0, negative) = 0: no tolerance; FG 11.2 < FG_req 12.0: shoe check FAIL.",
    ),
    dict(
        id="nonlinear_heavy_influx",
        kind="nonlinear",
        args=HEAVY,
        expected=static(HEAVY),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="H is hyperbolic in the density gap MW - rho_k. MW 10.0, influx 8.0 ppg (gap 2.0): H = (4000 x 1.0 - 6000 x 0.2) / 2.0 "
        "= 1400 ft (a 2 ppg gas would give 2800/8 = 350 ft). Capacity (72.25 - 42.25)/1029.4 = 0.0291432; volume 40.80 bbl >= 20.",
    ),
    dict(
        id="unusual_influx_reaches_shoe_refused",
        kind="unusual",
        args=dict(HEAVY, influx_density_ppg=9.0),
        expected={"refused": True},
        refusal_match="The influx height limit reaches the casing shoe",
        direct_expected={"raises": "InfluxAboveShoeRefused", "match": "reaches the shoe"},
        units={},
        source=METHOD + "; validity: Eq. (1) holds only while the kick is below the weakest zone",
        status="confirmed",
        note="Gap 10.0 - 9.0 = 1.0: H = 2800 ft >= open hole 2000 ft. The bubble would reach the shoe, so the static shoe criterion "
        "has no volume limit; the tool and the function must refuse.",
    ),
    dict(
        id="unusual_swabbed_kick_zero_minimum",
        kind="unusual",
        args=SWAB,
        expected=static(SWAB),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="KI 0 (swabbed kick) and minimum 0. MW 9.5, FG_req 10.5 <= 12.0. H = 3000 x 2.5 / (9.5 - 1.5) = 937.5 ft < 2000 ft; "
        "capacity (306.25 - 25)/1029.4 = 0.273217; volume 256.14 bbl; any positive volume passes a zero minimum.",
    ),
    dict(
        id="unusual_small_kick_margin_withholds_pass",
        kind="unusual",
        channels=("mcp",),
        args=SMALL,
        expected=dict(
            {k: v for k, v in static(SMALL).items() if not k.endswith("pass_fail")},
            pass_fail="CHECK_UNITS",
            shoe_margin_pass_fail="CHECK_UNITS",
            volume_pass_fail="CHECK_UNITS",
        ),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + "; tool unit check: kick_margin_ppg ordinary 0.1 to 3 ppg, a passing verdict is withheld outside it",
        status="confirmed",
        note="Kick margin 0.05 ppg (0.05 SG would be 0.42 ppg) is below the ordinary 0.1 ppg: numbers stand, the passing verdicts "
        "become CHECK_UNITS. MW 12.5, H = (8000 x 0.9 - 11000 x 0.3) / 10.5 = 371.43 ft, volume 17.049 bbl >= 10.",
    ),
    dict(
        id="unusual_shoe_below_bottom_refused",
        kind="unusual",
        args=dict(NEG, shoe_depth_ft=9500),
        expected={"refused": True},
        refusal_match="shoe_depth_ft must be less than section_bottom_depth_ft",
        direct_expected={"raises": "ValueError", "match": "shoe must be shallower than section bottom"},
        units={},
        source="closed form: the open hole has length bottom - shoe > 0; a shoe below the section bottom is inconsistent",
        status="confirmed",
        note="Shoe 9500 ft below the 9000 ft bottom: both the tool and the function must refuse.",
    ),
    dict(
        id="unusual_nan_fracture_direct",
        kind="unusual",
        channels=("direct",),
        args=EQUAL,
        direct_args=dict(EQUAL, fracture_emw_at_shoe_ppg=float("nan")),
        expected={"raises": "ValueError", "match": "shoe fracture EMW must be finite"},
        units={},
        source="closed form: a NaN fracture EMW has no kick tolerance; the function should refuse it",
        status="confirmed",
        note="NaN must raise, not return NaN or a zero tolerance.",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=INTS,
        direct_args=lambda: {k: __import__("numpy").int64(v) for k, v in INTS.items()},
        expected=static(INTS),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Every input a numpy.int64. MW 11, H = (5000 x 2 - 8000 x 1) / (11 - 2) = 222.222 ft; capacity (144 - 25)/1029.4 "
        "= 0.115601; volume 25.689 bbl >= 20: PASS; shoe margin 520 psi; KI_0 0.25 ppg.",
    ),
]


def direct(a):
    from digitalmodel.well.drilling.casing_seats import CasingSection, kick_tolerance

    mud = a["pore_emw_at_bottom_ppg"] + a["trip_margin_ppg"]
    section = CasingSection(
        a["shoe_depth_ft"],
        a["section_bottom_depth_ft"],
        mud,
        mud + a["kick_margin_ppg"],
        a["fracture_emw_at_shoe_ppg"],
        "fracture_gradient",
    )
    kt = kick_tolerance(
        section,
        influx_density_ppg=a["influx_density_ppg"],
        hole_diameter_in=a["hole_diameter_in"],
        pipe_diameter_in=a["pipe_diameter_in"],
        design_kick_intensity_ppg=a["kick_intensity_ppg"],
        minimum_volume_bbl=a["minimum_volume_bbl"],
        influx_density_basis="independent check",
        kick_intensity_basis="independent check",
        minimum_volume_basis="independent check",
    )
    return {
        "shoe_margin_psi": float(kt.shoe_margin_psi),
        "zero_volume_kick_intensity_ppg": float(kt.zero_volume_kick_intensity_ppg),
        "annular_capacity_bbl_ft": float(kt.annular_capacity_bbl_ft),
        "influx_height_ft": float(kt.influx_height_ft),
        "kick_tolerance_bbl": float(kt.volume_bbl),
        "no_tolerance": kt.status == "no tolerance",
        "volume_pass_fail": "PASS" if kt.passes else "FAIL",
    }
