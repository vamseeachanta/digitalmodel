"""Ring main follow-up to #7768: elevation map domain, regime-boundary roots, stagnant legs.

Comparators are written here without the code under test:

* elevations: the pump head is p / (rho g) + loss + rise, so a 20 m rise adds
  exactly 20 m to the head of the zero-rise case;
* two equal 100 m paths (one of them cut into 25 m + 75 m) split the flow in
  half by symmetry; at the flows below the half flow gives Re = V D / nu of
  exactly 2300 and 4000 (V = q / (pi D^2 / 4));
* a laminar loop has the Hagen-Poiseuille closed-form root
  Q0 = sum L_i S_i / sum L_i.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.process_piping.floater_screen import fire_water_demand, ring_main_network

G = 9.80665
PIPE = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025.0,
            kinematic_viscosity_m2_s=1.19e-6)
BASIS = {"standard": "user basis", "edition": "project", "clause": "rate table"}
LAMINAR = dict(inner_diameter_m=0.1, roughness_m=0.0, density_kg_m3=900.0,
               kinematic_viscosity_m2_s=1.0e-3)


def _fire_water(lengths=(100.0, 100.0), pipe=PIPE, **ring_extra):
    ring = dict(segments=[{"length_m": x} for x in lengths], offtakes_m3_h={"1": 240.0},
                **pipe, **ring_extra)
    pumps = [dict(name=k, flow_m3_h=240.0, head_m=80.0, common_mode={"power": k},
                  basis=BASIS) for k in ("A", "B")]
    return fire_water_demand(
        deluge_zones=[{"name": "z", "area_m2": 400.0, "application_rate_lpm_m2": 10.0}],
        rate_basis=BASIS, ring_main=ring, remote_pressure_required_kpa=700.0,
        pump_systems=pumps,
        redundancy=dict(BASIS, required_independent_systems=2, capacity_fraction=1.0))


# --- 1. node_elevations_m: only an omitted or null map defaults to zero rise ---

@pytest.mark.parametrize("bad", [[], False, 0, "", "20", (), np.bool_(False), 0.0])
def test_non_mapping_elevations_are_refused_before_the_pump_check(bad):
    with pytest.raises(ValueError, match="node_elevations_m"):
        _fire_water(node_elevations_m=bad)


def test_omitted_or_null_elevations_mean_zero_rise_and_twenty_metres_fails():
    # 400 m2 x 10 L/min/m2 = 4000 L/min = 240 m3/h.
    flat = _fire_water()
    assert _fire_water(node_elevations_m=None)["pump_head_m"] == flat["pump_head_m"]
    loss = flat["ring_main"]["head_loss_m"]
    assert flat["pump_head_m"] == pytest.approx(700e3 / (1025.0 * G) + loss, rel=1e-12)
    assert flat["pump_head_m"] == pytest.approx(69.707968, abs=5e-7)
    assert flat["pump_redundancy"]["meets_requirement"] is True
    risen = _fire_water(node_elevations_m={"1": 20})
    assert risen["pump_head_m"] == pytest.approx(flat["pump_head_m"] + 20.0, rel=1e-12)
    assert risen["pump_head_m"] == pytest.approx(89.707968, abs=5e-7)
    assert risen["pump_redundancy"]["meets_requirement"] is False


@pytest.mark.parametrize("bad", [
    float("nan"), math.inf, None, True, np.bool_(True), "20", 1j,
    np.timedelta64(20), np.datetime64("2026-01-01"), datetime.timedelta(1),
    np.ma.masked,
])
def test_elevation_values_outside_the_real_finite_domain_are_refused(bad):
    with pytest.raises(ValueError, match="node_elevations_m"):
        ring_main_network(segments=[{"length_m": 100}] * 2, offtakes_m3_h={1: 240},
                          node_elevations_m={1: bad}, **PIPE)


def test_numpy_integer_node_keys_are_nodes_but_timedelta_and_bool_keys_are_not():
    kw = dict(segments=[{"length_m": 100}] * 2, **PIPE)
    plain = ring_main_network(offtakes_m3_h={1: 240.0}, node_elevations_m={1: 20}, **kw)
    numpy = ring_main_network(offtakes_m3_h={np.int64(1): np.float64(240.0)},
                              node_elevations_m={np.uint8(1): np.int32(20)}, **kw)
    assert numpy["governing_node"] == 1
    assert numpy["nodes"][1]["head_below_supply_m"] == plain["nodes"][1]["head_below_supply_m"]
    for key in (np.timedelta64(1), np.bool_(True), "\u0661", "1.0"):
        with pytest.raises(ValueError, match="node"):
            ring_main_network(offtakes_m3_h={key: 240.0}, **kw)


# --- 2. a balanced split exactly at a regime boundary is kept ---

def _half_flow_at(re):
    # q = Re nu (pi D^2 / 4) / D for each half, doubled, in m3/h.
    d, nu = 0.3, 1.2e-6
    return 2 * re * nu * math.pi * d / 4 * 3600


@pytest.mark.parametrize("re, regime", [(2300, "transitional"), (4000, "turbulent")])
def test_subdividing_a_path_keeps_the_split_regimes_and_pump_duty(re, regime):
    pipe = dict(PIPE, kinematic_viscosity_m2_s=1.2e-6)
    # The review's flows; the formula lands one unit in the last place below them,
    # on the other side of the regime boundary, so the literals are used.
    q = {2300: 4.682229690910228, 4000: 8.143008158104745}[re]
    assert _half_flow_at(re) == pytest.approx(q, rel=1e-14)
    whole = ring_main_network(segments=[{"length_m": 100}] * 2, offtakes_m3_h={1: q}, **pipe)
    cut = ring_main_network(segments=[{"length_m": x} for x in (100, 25, 75)],
                            offtakes_m3_h={1: q}, **pipe)
    for r in (whole, cut):
        flows = [abs(s["flow_m3_h"]) for s in r["segments"]]
        assert flows == pytest.approx([q / 2] * len(flows), rel=1e-12)
        assert {s["regime"] for s in r["segments"]} == {regime}
        assert abs(r["loop_head_residual_m"]) <= 1e-9 * sum(
            s["head_loss_m"] for s in r["segments"])
    assert cut["head_loss_m"] == pytest.approx(whole["head_loss_m"], rel=1e-12)
    assert len(cut["warnings"]) == len(whole["warnings"]) + (regime == "transitional")


def test_subdividing_a_path_keeps_the_fire_water_pump_duty():
    whole = _fire_water((100.0, 100.0))
    cut = _fire_water((100.0, 25.0, 75.0))
    assert cut["pump_head_m"] == pytest.approx(whole["pump_head_m"], rel=1e-12)
    assert cut["pump_redundancy"]["meets_requirement"] is True


# --- 3. a stagnant segment is reported as carrying no flow ---

def test_laminar_stagnant_segment_reports_no_flow():
    lengths, s = [200.0, 100.0, 100.0], [0.0, 1.0, 3.0]
    q0 = sum(L * si for L, si in zip(lengths, s)) / sum(lengths)
    assert q0 == 1.0                                # (100 x 1 + 100 x 3) / 400
    r = ring_main_network(segments=[{"length_m": x, "velocity_limit_m_s": 3.0}
                                    for x in lengths],
                          offtakes_m3_h={1: 1.0, 2: 2.0}, **LAMINAR)
    assert [x["flow_m3_h"] for x in r["segments"]] == [1.0, 0.0, -2.0]
    middle = r["segments"][1]
    assert (middle["status"], middle["regime"], middle["velocity_m_s"]) == ("no flow", "none", 0)
    assert middle["velocity_check"] == {"status": "not established", "gap": "no flow"}
    for row in (r["segments"][0], r["segments"][2]):
        assert (row["status"], row["regime"]) == ("open", "laminar")
        assert row["velocity_check"]["status"] == "within"
