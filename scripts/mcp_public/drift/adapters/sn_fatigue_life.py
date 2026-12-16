from digitalmodel.fatigue.weld_fatigue_quickcheck import (
    weld_fatigue_quickcheck,
    StressBin,
)


def run(a):
    hist = [
        StressBin(b["stress_range_mpa"], b["cycles"]) for b in a["stress_histogram"]
    ]
    r = weld_fatigue_quickcheck(
        hist,
        a["detail_class"],
        environment=a["environment"],
        thickness_mm=a["thickness_mm"],
        design_life_years=a["design_life_years"],
        block_years=a["histogram_period_years"],
        allowable_damage=a["allowable_damage"],
    )
    occupied = r.bins[r.bins["cycles"] > 0]  # glue: the tool lists only occupied bins
    return {
        "pass_fail": r.pass_fail,
        "miner_damage_over_design_life": r.total_damage,
        "allowable_damage": r.allowable_damage,
        "fatigue_life_years": r.life_factor * r.design_life_years,
        "bins": [
            {
                "stress_range_mpa": x.nominal_stress_range,
                "thickness_corrected_stress_range_mpa": x.applied_stress_range,
                "cycles": x.cycles,
                "allowable_cycles": x.allowable_cycles,
                "damage_per_histogram_period": x.damage,
            }
            for x in occupied.itertuples()
        ],
    }
