"""Input sweep #5364 (PRO-70), field development: NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import pytest

from digitalmodel.field_development.concept_selection import concept_selection
from digitalmodel.field_development.rig_capability import resolve_rig
from digitalmodel.field_development.schematics.elements.seabed import compute_water_column_height
from digitalmodel.field_development.screening import voltage_drop_three_phase_v

NAN = math.nan

CASES = {
    "concept_selection": (concept_selection, dict(water_depth=1200.0, reservoir_size_mmbbl=500.0, distance_to_infra_km=30.0, fluid_type="oil"),
                          [dict(water_depth=NAN), dict(reservoir_size_mmbbl=NAN), dict(distance_to_infra_km=NAN),
                           dict(distance_to_infra_km=-30.0)]),
    "resolve_rig": (resolve_rig, dict(spec={}), [dict(spec={"overrides": {"ht_track_record": -3}})]),
    "compute_water_column_height": (compute_water_column_height,
                                    dict(water_depth_m=100.0, fig_height_m=10.0, min_frac=0.2, max_frac=0.8),
                                    [dict(water_depth_m=-100.0), dict(fig_height_m=-10.0), dict(min_frac=-0.2),
                                     dict(max_frac=1.5)]),
    "voltage_drop_three_phase_v": (voltage_drop_three_phase_v,
                                   dict(current_a=100.0, length_m=1000.0, resistance_ohm_per_m=1e-4,
                                        reactance_ohm_per_m=1e-4, power_factor=0.9),
                                   [dict(resistance_ohm_per_m=-1e-4), dict(reactance_ohm_per_m=NAN)]),
}


@pytest.mark.parametrize("name", sorted(CASES))
def test_valid_call_runs(name):
    function, kwargs, _ = CASES[name]
    function(**kwargs)


@pytest.mark.parametrize("name, bad", [(n, b) for n in sorted(CASES) for b in CASES[n][2]],
                         ids=lambda v: v if isinstance(v, str) else ",".join(f"{k}" for k in v))
def test_bad_input_is_refused(name, bad):
    function, kwargs, _ = CASES[name]
    with pytest.raises(ValueError):
        function(**dict(kwargs, **bad))
