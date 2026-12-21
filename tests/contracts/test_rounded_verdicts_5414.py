"""Verdicts, limit checks and branch choices compare full values, not rounded ones (#5414).

Each test builds an input just past a limit that the rounded comparison let through on
main, and fails there. Rounding stays for the reported numbers only.
"""

import math

import pandas as pd
import pytest

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    ChainDatabaseClient,
    chain_mbl_kn,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.connector_db_client import (
    ConnectorDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.mooring.database_clients.wire_rope_db_client import (
    WireRopeDatabaseClient,
)
from digitalmodel.data_systems.data_procurement.riser.database_clients.pipe_db_client import (
    PipeSpecificationClient,
)


def _first_rounded_up(records, full_value):
    """The first record whose full value is below its value rounded to 0.1 by more than
    floating-point noise (within_limit treats 1e-9 relative as equal)."""
    for record in records:
        full = full_value(record)
        if round(full, 1) - full > 1e-9 * abs(full):
            return record, full
    raise AssertionError("no record rounds up; the probe needs one")



# --- catalogue selection: a component short of the requirement by less than 0.05 kN ---


def test_chain_short_of_the_required_mbl_is_not_selected():
    client = ChainDatabaseClient()
    chain, mbl = _first_rounded_up(
        client.chain_database,
        lambda c: chain_mbl_kn(c["grade"], c["diameter"]) if c["minimum_breaking_load"] is not None else 0.0,
    )
    required = round(mbl, 1)  # main stored this rounded MBL and selected the chain
    found = client.find_by_design_load(required, grade=chain["grade"], safety_factor=1.0)
    assert chain["diameter"] not in [c["diameter"] for c in found]
    assert any(c["minimum_breaking_load"] >= required for c in found)


def test_wire_rope_short_of_the_required_mbl_is_not_selected():
    client = WireRopeDatabaseClient()
    rope, mbl = _first_rounded_up(
        client.rope_database,
        lambda r: client.CONSTRUCTION_FACTORS[r["construction"]]["mbl_factor"] * r["diameter"] ** 2,
    )
    found = client.find_by_design_load(
        round(mbl, 1), construction=rope["construction"], safety_factor=1.0
    )
    assert rope["diameter"] not in [r["diameter"] for r in found]


def test_connector_at_the_required_wll_within_float_noise_is_still_selected():
    """No connector WLL falls short by more than float noise, so this guards the change:
    6 x 60 mm squared is 212.39999999999998, not below a 212.4 kN requirement."""
    client = ConnectorDatabaseClient()
    found = client.find_by_working_load(212.4, connector_type="bow_shackle", safety_margin=1.0)
    assert 60 in [c["pin_diameter"] for c in found]


def test_pipe_short_of_the_required_burst_pressure_is_not_selected():
    client = PipeSpecificationClient()

    def burst(p):
        od_m = p["outer_diameter_in"] * 25.4 / 1000
        wall_m = p["wall_thickness_in"] * 25.4 / 1000
        return 2 * p["yield_strength_mpa"] * wall_m / od_m

    pipe, full = _first_rounded_up(client.pipe_database, burst)
    found = client.find_by_pressure_rating(
        round(full, 1), diameter=pipe["nominal_diameter"], safety_factor=1.0
    )
    keys = [(p["schedule"], p["grade"]) for p in found]
    assert (pipe["schedule"], pipe["grade"]) not in keys


# --- concept screening: a small positive suitability is not gated as zero ---


def test_small_positive_suitability_is_not_gated(monkeypatch):
    from digitalmodel.field_development import concept_screening as cs

    monkeypatch.setattr(cs, "_suitability", lambda host, spec: 0.004)  # main: round -> 0.0, gated
    spec = cs.ProspectSpec(
        name="synthetic", water_depth_m=1500.0, well_count=8,
        reservoir_size_mmbbl=300.0, production_capacity_bopd=80000.0,
    )
    result = cs.screen_concepts(spec)
    assert result.ranked
    for row in result.ranked:
        assert row.gated is False
        assert row.suitability == 0.004  # shown with the digit that makes it non-zero


# --- pressure loss: the flow regime follows the full Reynolds number ---


def test_flow_just_above_re_3000_takes_the_turbulent_branch():
    from digitalmodel.subsea.pipeline.pressure_loss import Pressureloss

    inner = 0.1
    area = math.pi / 4 * inner**2
    u_full = 0.03004  # Re = 3004 at 1000 kg/m3, 1 mPa s; U rounds to 0.03 and Re to 3000
    flow_bpm = u_full * area * 60 / 0.1589873
    out = Pressureloss().flow_parameters(
        {"pipe_data": {"flow_rate": flow_bpm}},
        {"internal_area": area, "inner_diameter": inner, "depth_in_meters": 100.0,
         "acceleration": 9.81, "e_by_D": 0.0001},
        {"density": 1000.0, "viscosity": 0.001},
    )
    assert out["reynolds_number"] == 3000.0  # the retained worksheet value is unchanged
    assert out["flow_regime"] == "turbulent"
    turbulent = out["friction_factor_turbulent"] * 100.0 / inner * 0.03**2 / 2 / 9.81
    assert out["friction_loss"] == pytest.approx(round(turbulent, 2), abs=0.006)


# --- lateral buckling: an anchor length just outside the pipe is not taken as inside ---


def test_anchor_length_just_past_the_pipe_end_uses_the_reference_length(monkeypatch):
    from digitalmodel.subsea.pipeline import lateral_buckling as lb

    monkeypatch.setattr(lb, "get_tension", lambda cfg, key: 0.0)
    length = [0.0, 100.0, 200.0]
    df = pd.DataFrame({
        "length": length,
        "longitudinal_stress_mid_zone": [0.0, 0.0, 0.0],
        # hot end minus mid zone reaches zero at 200.0004: outside 0..200, rounds to 200.0
        "longitudinal_stress_hot_end": [-200.0004, -100.0004, -0.0004],
        "longitudinal_stress_cold_end": [-50.0, 50.0, 150.0],  # zero at 50, inside
    })
    pipe = {"internal_fluid": {"pressure": 0.0}, "section": {"A": 1.0, "Ai": 1.0},
            "material": {"E": 1.0, "ThermalExpansionCoefficient": 1.0, "Poissonsratio": 0.3}}
    cfg = {"pipeline": {"pipe_properties": [pipe], "system_properties": {},
                        "friction_force": {"axial": 2.0}}}
    anchor = lb.LateralBuckling().get_anchor_length(cfg, df)
    # reference length (2 x 200 / (2 x 2)) = 100 in = 2.54 m; main used 200 in = 5.08 m
    assert anchor["start"] == round(100 * 0.0254, 1)


# --- warm start: an expected value below the margin is not rounded up to it ---


def test_warm_start_ev_below_the_margin_stays_cold():
    from digitalmodel.solvers.openfoam.warm_start.decision import decide

    # N_cold 4000, no record: EV = 0.5 x 1600 - 0.5 x 1200 = 200; margin 0.0501 x 4000 = 200.4
    d = decide("geometry", 4000, 400, [], margin_fraction=0.0501)
    assert (d.ev, d.margin) == (200, 200)
    assert d.decision == "COLD_BY_EV"
    assert "EV=200.0 margin=200.4" in d.block()


# --- plate buckling: the slenderness that picks the resistance formula is not rounded ---


def test_plate_slenderness_just_below_one_keeps_its_branch_and_value():
    from digitalmodel.infrastructure.base_solvers.structural.plate_buckling import PlateBuckling

    pb = PlateBuckling()
    elastic = {"elastic_resistance_longtudinal_stress": 100.0,
               "elastic_resistance_transverse_stress": 100.0,
               "elastic_resistance_shear_stress": 100.0}
    characteristic = {"normal_stress_kx": 99.2, "normal_stress_tk": 50.0}
    fea = {"vonmises_stress": 50.0, "longtudinal_stress": 30.0,
           "transverse_stress": 20.0, "shear_stress": 10.0}
    ratio = pb.reduced_slenders_ratio({}, elastic, characteristic,
                                      {"yield_strength": 250.0, "c": 2.0}, fea)
    lam = math.sqrt(0.992)  # 0.99599, which main rounded to 1.00
    assert ratio["reduced_ratio_longtudinal_direction"] == pytest.approx(lam, rel=1e-12)
    resistance = pb.resistance_ultimate_check({}, ratio, characteristic)
    assert resistance["longtudinal"] == round(99.2 / math.sqrt(1 + lam**4), 2)


# --- display: a rounded number does not read as the limit beside the other verdict ---


@pytest.mark.parametrize(
    ("value", "digits", "limit", "shown"),
    [(1.00004, 2, 1.0, 1.00004), (0.99996, 2, 1.0, 0.99996), (0.004, 2, 0.0, 0.004),
     (1.234, 2, 1.0, 1.23), (1.0, 2, 1.0, 1.0), (1.0 + 1e-12, 2, 1.0, 1.0)],
)
def test_display_round_never_shows_the_limit_for_a_value_beyond_it(value, digits, limit, shown):
    from digitalmodel.common.limits import display_round

    assert display_round(value, digits, limit) == shown
