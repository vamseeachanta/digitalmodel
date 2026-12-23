"""Synthetic verification cases for #4677.

The calculation sequence and observation types follow an independent in-house
calculation. All dimensions, hydrostatics and readings are synthetic.
"""

import math
from statistics import mean

import pytest

from digitalmodel.naval_architecture import tonnage
from digitalmodel.naval_architecture.hydrostatics import gm_from_inclining_experiment
from digitalmodel.naval_architecture.integration import simpsons_first_rule
from digitalmodel.naval_architecture.tank_gauging import (
    CalibrationTable,
    liquid_mass_kg,
)
from digitalmodel.naval_architecture.vessel_stability_screening import (
    Citation,
    HydroRow,
    HydrostaticTable,
    WeatherCriterion,
    WeightItem,
    build_loading_condition,
    governing_kg_limit,
    max_kg_screening,
    rectangular_fsm_t_m,
)


def test_allowable_fluid_kg_by_draft():
    """US Coast Guard (2025), 46 CFR §§170.170(a)(1) and 171.050(a)-(b).

    A powered passenger vessel in partially protected waters has vertical
    sides, a full-width passenger deck and a rectangular wind profile.
    Tabulate KM minus the larger of the two required GMs. The synthetic
    cross-curves give GZ >= GM sin(T) throughout the passenger heel range.
    """
    hydro = HydrostaticTable(
        (
            HydroRow(2.0, 800, 5.5),
            HydroRow(3.0, 1200, 5.0),
            HydroRow(4.0, 1600, 4.8),
        )
    )
    length, beam, deck, profile_top = 40.0, 10.0, 5.0, 13.0
    pressure = 0.036 + (length / 1309) ** 2
    passenger_moment = 64.0 * (2 / 3) * (beam / 4)  # t m
    heels = [0, 10, 20, 30, 40]
    # Hand values using W = 400*d, H = 6.5 and A = 40*(13-d).
    # Draft, weather GM, passenger GM, allowable KG, all in metres.
    for draft, wind_gm, pax_gm, kg in (
        (2.0, 0.52957643, 0.53477079, 4.96522921),
        (2.5, 0.40440382, 0.42781663, 4.82218337),
        (3.0, 0.40011586, 0.35651386, 4.59988414),
        (3.5, 0.43441150, 0.30558331, 4.46558850),
        (4.0, 0.54015641, 0.33333333, 4.25984359),
    ):
        row = hydro.at_draft(draft)
        freeboard = deck - draft
        # Weather uses half the freeboard, passenger heel uses all of it.
        weather = WeatherCriterion(
            wind_pressure_t_m2=pressure,
            windage_area_m2=length * (profile_top - draft),
            windage_lever_m=(profile_top + draft) / 2 - draft / 2,
            max_heel_deg=14.0,
            citation=Citation("46 CFR", "2025", "170.170(a)(1)"),
        )
        sines = [math.sin(math.radians(angle)) for angle in heels]
        kn = [row.km_m * s + 0.8 * s**3 for s in sines]
        limits = max_kg_screening(
            heels, kn, row.km_m, row.displacement_t, weather=weather, tolerance_m=1e-8,
            half_freeboard_immersion_deg=math.degrees(math.atan(freeboard / beam)),
        )
        governing = governing_kg_limit(limits)
        assert governing.key == "cfr_170_170_weather_gm"
        assert row.km_m - governing.kg_limit_m == pytest.approx(wind_gm, abs=2e-8)

        tan_t = min(math.tan(math.radians(14)), 2 * freeboard / beam)
        required = passenger_moment / (row.displacement_t * tan_t)
        assert required == pytest.approx(pax_gm, abs=1e-8)
        allowable = min(governing.kg_limit_m, row.km_m - required)
        assert allowable == pytest.approx(kg, abs=2e-8)


def test_inclining_survey_to_lightship():
    """ASTM International (2021), F1321-21 §§5.1-5.5, 8.1.2.

    IMO (2008), MSC.267(85), Annex 1 §§2.1, 4.3. For this ideal linear
    experiment every nonzero moment gives the same fluid GM. The hydrostatic
    table refers to the surveyed water density and the vessel is on even keel.
    """
    hydro = HydrostaticTable(
        (
            HydroRow(1.8, 450, 5.2, lcb_m=15),
            HydroRow(2.2, 550, 4.8, lcb_m=15),
        )
    )
    aft = (1.99, 2.01)  # port and starboard marks in metres
    forward = (1.98, 2.02)
    row = hydro.at_draft(mean((mean(aft), mean(forward))))
    assert (row.displacement_t, row.km_m) == pytest.approx((500, 5))

    # Centred sounding in a 3 x 4 m rectangular freshwater tank.
    tank = CalibrationTable(((0, 0), (2, 24)), "sounding", 2)
    sounding = mean((0.99, 1.01))
    mass_t = liquid_mass_kg(tank.volume_at(sounding), 1000) / 1000
    fsm = rectangular_fsm_t_m(3, 4, 1)
    assert (mass_t, fsm) == pytest.approx((12, 16))

    # Signed moves of one 10 t weight. Batten readings in mm include
    # distinct initial zeros for the 5 m and 6 m pendulums.
    positions_m = (0, 1, 2, 1, 0, -1, -2, -1, 0)
    first_mm = (5, 105, 205, 105, 5, -95, -195, -95, 5)
    second_mm = (-6, 114, 234, 114, -6, -126, -246, -126, -6)
    gms = []
    for position, first, second in zip(positions_m, first_mm, second_mm, strict=True):
        tangent = mean(((first - first_mm[0]) / 5000, (second - second_mm[0]) / 6000))
        if position == 0:
            assert tangent == pytest.approx(0)
            continue
        # The weight ratio is dimensionless. Using tonnes and metres gives GM in m.
        gms.append(
            gm_from_inclining_experiment(10, position, row.displacement_t, tangent)
        )
    assert gms == pytest.approx([1.0] * 6)

    temporary = build_loading_condition(
        "deduct",
        [
            WeightItem("water", mass_t, 0.5 + sounding / 2, 10, fsm),
            WeightItem("test weight", 10, 5, 15),
        ],
    )
    # Fluid KG = 5 - 1. Subtract the virtual moment once before removing
    # 62 t m vertically and 270 t m longitudinally from the actual moments.
    solid_kg = row.km_m - mean(gms) - temporary.fsm_total_t_m / row.displacement_t
    assert solid_kg == pytest.approx(3.968)
    lightship = row.displacement_t - temporary.displacement_t
    vcg = (
        row.displacement_t * solid_kg - temporary.displacement_t * temporary.kg_m
    ) / lightship
    lcg = (
        row.displacement_t * row.lcb_m - temporary.displacement_t * temporary.lcg_m
    ) / lightship
    assert (lightship, vcg, lcg) == pytest.approx((478, 4.02092050, 15.12552301))


def test_standard_regulatory_gross_register_tonnage():
    """US Coast Guard (2025), 46 CFR Part 69, Subpart C.

    §§69.107(a), 69.109(g)-(l), 69.113(b), 69.117(b)(3). The 36 ft hull
    has a pointed bow, upright stern and 6 ft depth throughout. Six length
    intervals and four depth intervals give exact third-intervals of 2 ft
    and 0.5 ft. A 100 ft³ galley qualifies for exemption by assumption.
    """
    breadths_ft = [12, 12, 12, 10, 6]  # full breadths from deck to floor
    sections_ft2 = [
        simpsons_first_rule([scale * b for b in breadths_ft], 1.5)
        for scale in (0, 0.5, 0.8, 1, 1, 1, 1)
    ]
    assert sections_ft2 == pytest.approx([0, 32.5, 52, 65, 65, 65, 65])
    under_deck = simpsons_first_rule(sections_ft2, 6)
    house = simpsons_first_rule([8, 8, 8], 6) * 6
    assert (under_deck, house) == pytest.approx((1898, 576))
    # 18.98 under deck + 5.76 superstructure - 1.00 exempt register ton.
    grt = tonnage.gross_register_tonnage(under_deck + house, exempt_volume_ft3=100)
    assert grt == pytest.approx(23.74)
