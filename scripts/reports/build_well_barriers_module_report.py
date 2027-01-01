# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well barriers module report (#7864).

Scope: the two record-acceptance checks, pressure test and cement bond,
(revision B) plug placement, (revision C) the permanent-barrier screen and
(revision D) the barrier-envelope count per well state and (revision E) the
directed leak-path ranking.
"""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/well/barriers"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the pressure-test and cement-bond acceptance "
        "checks: code review, hand-calculated worked examples and four sweeps. "
        "The review found no defect needing a code change; four open findings "
        "are recorded. The other four sub-modules are inventoried and left to "
        "follow-up reports."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds plug_placement: required P&A plug intervals for a reservoir and a liner-top "
        "rule worked by hand, three proposed plugs (one passes, one is short on all three "
        "rules, one meets every limit exactly), the FlowZone handed to the permanent "
        "screen and the refusal of a rule that cannot be met below MD 0. The review found "
        "no defect needing a code change. Three sub-modules remain for follow-up reports."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Adds permanent: screen_permanent_barriers worked by hand for one synthetic zone and "
        "four envelopes (two qualify with 5.0 and 4.0 MPa base margins, one is short and not "
        "verified rock to rock, one has no cover above the zone and no formation margin), and "
        "three variants that hold the screen: a shared independence group, one envelope "
        "only and an unknown gas-migration observation. The review found no defect needing a "
        "code change. Two sub-modules remain for follow-up reports."
    ),
}, {
    "revision": "D", "date": "2026-12-25",
    "change": (
        "Adds two_barrier: six synthetic well states assessed at one, two and three required "
        "envelopes and worked by hand, covering an unverified element, an element unverified "
        "in one of two envelopes, a shared element and an element-disjoint set that is not "
        "first in input order. The review found no defect needing a code change; two open "
        "findings (F5, F6) are recorded. One sub-module remains for a follow-up report."
    ),
}, {
    "revision": "E", "date": "2026-12-25",
    "change": (
        "Adds leak_path: rank_leak_paths worked by hand for one synthetic well graph (reservoir, "
        "tubing, A-annulus, surface and aquifer sinks, six failure events), with the shared "
        "DHSV event in two surface paths, a known-failed DHSV, an open master valve without "
        "closure credit and two refusals. The review found no defect needing a code change; "
        "one open finding (F7, synchronized proof tests) is recorded. Every sub-module of the "
        "package is now covered."
    ),
}, {
    "revision": "F", "date": "2026-12-26",
    "change": "Integrate constant failure rates over the test interval, exclude unused rate evidence and preserve validated plug inputs.",
}, {
    "revision": "G", "date": "2026-12-27",
    "change": (
        "plug_placement now refuses a rule only when the reference is shallower than the "
        "above-minimum; a shallow but feasible reference gets a top clamped at MD 0 and a base "
        "extended to the minimum length. The plug-placement text states the feasibility check, "
        "the clamp and the extension and works a reservoir reference of 20.0 m by hand."
    ),
}, {
    "revision": "H", "date": "2026-12-28",
    "change": "Correct the coordinate, hold-time and round-off descriptions. Protect all five files, including the manifest, during rebuilds. Calculation results are unchanged.",
}, {
    "revision": "I", "date": "2026-12-29",
    "change": "Mark the exponential failure model as an assumption and the interval average as a derivation; reference C gives only its first-order limit.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "basis.py", "pressure_test.py", "cement_bond.py", "plug_placement.py",
    "permanent.py", "two_barrier.py", "leak_path.py",
    "docs/well-barrier-screening.html",
)] + [
    "scripts/reports/build_well_barriers_module_report.py",
    "tests/reporting/test_well_barriers_module_report.py",
    "tests/well/barriers/test_pressure_test.py",
    "tests/well/barriers/test_cement_bond.py",
    "tests/well/barriers/test_plug_placement.py",
    "tests/well/barriers/test_permanent.py",
    "tests/well/barriers/test_two_barrier.py",
    "tests/well/barriers/test_leak_path.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
LATER = "Follow-up report; not reviewed here."
INVENTORY = {
    "PressureTestCriteria": ("Test pressure (> 0) and allowed decline (>= 0) in the caller's pressure unit, hold duration in minutes (> 0), basis text.",
                             "Frozen criteria record; plain floats."),
    "PressureTestResult": ("-", "passes; start, end and minimum pressure; decline; recorded minutes; defects; criteria."),
    "assess_pressure_test": ("Times [min], strictly increasing; pressures (>= 0); PressureTestCriteria.",
                             "PressureTestResult; defects below_test_pressure, decline, short_record."),
    "CementBondCriteria": ("Minimum bond index in (0, 1]; minimum bonded length (> 0) in the caller's depth unit; basis text.",
                           "Frozen criteria record; plain floats."),
    "CementBondResult": ("-", "passes; longest run, its top and base; total bonded and logged length; defects; criteria."),
    "assess_cement_bond": ("Nonnegative measured depths, strictly increasing; bond index in [0, 1]; CementBondCriteria.",
                           "CementBondResult; defect bond_length."),
}
INVENTORY.update({
    "PlugRule": ("Required barriers (positive integer); minimum plug length (> 0), extent above (> 0) and below (>= 0) the reference, m MD; basis text.",
                 "Frozen caller rule for one zone kind; no standard value embedded."),
    "PlugZone": ("Zone id; kind reservoir, liner_top or shallow; reference depth (>= 0) m MD.",
                 "Frozen zone record."),
    "PlugPlacementResult": ("-", "passes; defects plug_length, above_reference, below_reference; required top and base; rule."),
    "required_plug_interval": ("PlugZone; mapping of kind to PlugRule.",
                               "(top, base) m MD of the shortest interval that meets the rule, top clamped at MD 0; ValueError when reference < min_above."),
    "check_plug_placement": ("PlugZone; rule mapping; proposed top (>= 0) and base (> top) m MD.",
                             "PlugPlacementResult."),
    "flow_zone": ("PlugZone; rule mapping.", "FlowZone for screen_permanent_barriers (count, length, cover; no below-reference rule)."),
})
INVENTORY.update({
    "BarrierCriteria": ("Required barriers (positive integer); minimum plug length (> 0) and above-zone cover, m MD; basis text.",
                        "Frozen caller criteria for one flow zone; no standard value embedded."),
    "FlowZone": ("Zone id; zone top m MD; BarrierCriteria.", "Frozen zone record."),
    "PermanentBarrier": ("Barrier and zone id; top and base m MD (base > top); formation integrity and maximum pressure below, MPa at base; rock-to-rock and placement verified (bool); independence group; evidence text.",
                         "Frozen record of one complete envelope; both pressures are taken at its base."),
    "ZoneScreen": ("-", "Qualified barrier ids, their base pressure margins, rejections with defects plug_length, above_zone, formation_strength, rock_to_rock, placement; flags barrier_count, independence_not_established."),
    "PermanentScreen": ("-", "meets_screen; zone screens; global flags gas_migration, sustained_casing_pressure or their unknown forms; criteria basis; citation."),
    "screen_permanent_barriers": ("Flow zones; barriers; gas_migration and sustained_casing_pressure (bool or None, keyword).",
                                  "PermanentScreen; ValueError on duplicate or unknown ids and bad numbers."),
})
INVENTORY.update({
    "TwoBarrierCriteria": ("Required qualified envelopes per state (integer >= 1); basis text.",
                           "Frozen caller criterion; no standard value embedded."),
    "BarrierElement": ("Element name (nonempty text); verified (bool or NumPy bool).",
                       "Frozen element record; a name stands for one physical element in a state."),
    "BarrierEnvelope": ("Envelope name; one or more uniquely named BarrierElement.",
                        "Frozen envelope record."),
    "WellState": ("State name; one or more uniquely named BarrierEnvelope.",
                  "Frozen state record."),
    "WellStateResult": ("-", "passes; qualified and rejected envelopes; shared elements; defects envelope_count, shared_element; independent set."),
    "TwoBarrierResult": ("-", "passes (every state passes); per-state results; failed states; criteria."),
    "assess_well_states": ("Uniquely named WellState sequence; TwoBarrierCriteria.",
                           "TwoBarrierResult."),
})
INVENTORY.update({
    "RateBand": ("Dangerous-undetected rate low <= nominal <= high, 1/h (>= 0); basis text; optional public source record.",
                 "Frozen rate band; the bounds are sensitivity inputs, not a distribution."),
    "ProbabilityBand": ("-", "Low, nominal and high values of one dimensionless quantity."),
    "FailureEvent": ("Event id; mode leak_in_closed_position, failure_to_close or external_leak; RateBand; proof-test interval h (> 0); common-cause group; known_failed (bool).",
                     "Frozen event; one id is one failure, wherever it is used."),
    "Node": ("Node id; kind source, cavity or sink.", "Frozen graph node."),
    "LeakConnection": ("From and to node; element id; event id or None (open conduit); valve state open or closed; closure demanded (bool).",
                       "Frozen directed route; active only in the event mode its valve state allows."),
    "SinkConsequence": ("Sink id; fluid water, oil or gas; pressure MPa (>= 0); H2S mole fraction in [0, 1].",
                        "Frozen release scenario of one sink."),
    "ConsequencePolicy": ("High-pressure threshold MPa, sour threshold mole fraction, three fluid weights and two multipliers (>= 1), all > 0; basis text.",
                          "Frozen caller comparison policy; not a standard's consequence table."),
    "LeakPath": ("-", "Node ids, element ids and event ids of one minimal failure set, with its product probability band."),
    "RankedLeakRisk": ("-", "Source, sink, consequence class and weight, union probability and risk bands, minimal paths, flags, bases and citations."),
    "pfd_average": ("RateBand; proof-test interval h.", "ProbabilityBand of mean unavailability; ValueError when lambda_high * tau > 0.1."),
    "rank_leak_paths": ("Nodes, connections, events, sink consequences, policy; independence basis text (keyword); work limits.",
                        "RankedLeakRisk per source and sink, by descending nominal risk; ValueError on bad graphs."),
})
# [H] synthetic records, chosen for clean hand arithmetic; not a well, log or criterion.
INPUTS = {
    "pressure_test": {
        "times_min": [0.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0],
        "pressures_psi": [5000.0, 4990.0, 4982.0, 4976.0, 4971.0, 4967.0, 4964.0, 4962.0],
        "test_pressure": 4900.0, "hold_minutes": 30.0, "allowed_decline": 50.0,
        "sweep_hold_minutes": [10.0, 22.5, 30.0, 35.0, 40.0],
        "sweep_allowed_decline": [20.0, 30.0, 36.0, 40.0],
    },
    "cement_bond": {
        "depths_m": [2000.0 + 2.0 * k for k in range(16)],
        "bond_index": [0.5, 0.85, 0.9, 0.95, 0.6, 0.82, 0.88, 0.91,
                       0.93, 0.86, 0.84, 0.81, 0.7, 0.9, 0.92, 0.4],
        "min_bond_index": 0.8, "min_bonded_length_m": 10.0,
        "sweep_min_bond_index": [0.5, 0.8, 0.85, 0.9, 0.95],
        "sweep_min_bonded_length_m": [4.0, 10.0, 12.0, 12.5],
    },
}
# Revision B [H]: synthetic rules and depths, not a standard value or a well.
INPUTS["plug_placement"] = {
    "rules": {
        "reservoir": {"required_barriers": 2, "min_plug_length_md_m": 30.0,
                      "min_above_reference_md_m": 15.0, "min_below_reference_md_m": 0.0},
        "liner_top": {"required_barriers": 1, "min_plug_length_md_m": 30.0,
                      "min_above_reference_md_m": 15.0, "min_below_reference_md_m": 15.0},
    },
    "zones": [{"zone_id": "res-1", "kind": "reservoir", "reference_md_m": 3000.0},
              {"zone_id": "lt-1", "kind": "liner_top", "reference_md_m": 2000.0}],
    "proposed": [{"zone_id": "res-1", "top_md_m": 2960.0, "base_md_m": 3000.0},
                 {"zone_id": "lt-1", "top_md_m": 1990.0, "base_md_m": 2010.0},
                 {"zone_id": "lt-1", "top_md_m": 1985.0, "base_md_m": 2015.0}],
    "shallow_reference_md_m": 10.0,
    "shallow_feasible_reference_md_m": 20.0,
}
# Revision C [H]: synthetic envelopes and pressures, not a well or a standard value.
INPUTS["permanent"] = {
    "zone": {"zone_id": "res-1", "top_md_m": 3000.0,
             "criteria": {"required_barriers": 2, "min_plug_length_md_m": 30.0, "min_above_zone_md_m": 15.0}},
    "barriers": [
        {"barrier_id": "P1", "top_md_m": 2940.0, "base_md_m": 2990.0, "formation_integrity_at_base_mpa": 40.0,
         "maximum_pressure_below_at_base_mpa": 35.0, "rock_to_rock_verified": True, "placement_verified": True,
         "independence_group": "job-1"},
        {"barrier_id": "P2", "top_md_m": 2880.0, "base_md_m": 2920.0, "formation_integrity_at_base_mpa": 38.0,
         "maximum_pressure_below_at_base_mpa": 34.0, "rock_to_rock_verified": True, "placement_verified": True,
         "independence_group": "job-2"},
        {"barrier_id": "P3", "top_md_m": 2800.0, "base_md_m": 2820.0, "formation_integrity_at_base_mpa": 36.0,
         "maximum_pressure_below_at_base_mpa": 33.0, "rock_to_rock_verified": False, "placement_verified": True,
         "independence_group": "job-3"},
        {"barrier_id": "P4", "top_md_m": 3005.0, "base_md_m": 3050.0, "formation_integrity_at_base_mpa": 30.0,
         "maximum_pressure_below_at_base_mpa": 30.0, "rock_to_rock_verified": True, "placement_verified": True,
         "independence_group": "job-4"},
    ],
    "cases": [
        {"case": "base", "barrier_ids": ["P1", "P2", "P3", "P4"], "gas_migration": False,
         "sustained_casing_pressure": False},
        {"case": "shared_job", "barrier_ids": ["P1", "P2"], "gas_migration": False,
         "sustained_casing_pressure": False, "override": {"P2": {"independence_group": "job-1"}}},
        {"case": "one_envelope", "barrier_ids": ["P1"], "gas_migration": False,
         "sustained_casing_pressure": False},
        {"case": "gas_unknown", "barrier_ids": ["P1", "P2"], "gas_migration": None,
         "sustained_casing_pressure": False},
    ],
}
# Revision D [H]: synthetic well states, not a well, a barrier diagram or a standard value.
def _env(name, *elements):
    return {"name": name, "elements": [[n, ok] for n, ok in elements]}


INPUTS["two_barrier"] = {
    "states": [
        {"name": "production", "envelopes": [
            _env("primary", ("tubing", True), ("DHSV", True), ("production packer", True)),
            _env("secondary", ("casing", True), ("wellhead", True), ("tree master valve", True))]},
        {"name": "shut-in", "envelopes": [
            _env("primary", ("tubing", True), ("DHSV", False)),
            _env("secondary", ("casing", True), ("wellhead", True)),
            _env("tertiary", ("production packer", True), ("tree master valve", True))]},
        {"name": "injection", "envelopes": [
            _env("primary", ("tubing", True), ("packer", True)),
            _env("secondary", ("packer", True), ("casing", True)),
            _env("tertiary", ("casing", True), ("wellhead", True))]},
        {"name": "workover", "envelopes": [
            _env("primary", ("casing", True), ("wellhead", True)),
            _env("secondary", ("BOP", True), ("wellhead", True))]},
        {"name": "tripping", "envelopes": [
            _env("primary", ("mud column", True)),
            _env("secondary", ("BOP", False), ("casing", True))]},
        {"name": "suspended", "envelopes": [
            _env("primary", ("lower plug", True), ("casing", True)),
            _env("secondary", ("upper plug", True), ("casing", False))]},
    ],
    "base_required": 2,
    "sweep_required": [1, 2, 3],
}
# Revision E [H]: synthetic graph, rates and policy, not a well, a data handbook or a standard value.
# Each nominal rate is q / 500 per hour, so lambda * tau / 2 = q at a 1000 h interval; low and
# high are half and twice the nominal rate.
def _event(event_id, q, mode):
    return {"event_id": event_id, "mode": mode, "rate_low_per_hour": q / 1000,
            "rate_nominal_per_hour": q / 500, "rate_high_per_hour": q / 250,
            "proof_test_interval_h": 1000.0, "known_failed": False}


def _link(from_node, to_node, element_id, event_id, valve_state="closed", closure_demanded=False):
    return {"from_node": from_node, "to_node": to_node, "element_id": element_id,
            "event_id": event_id, "valve_state": valve_state, "closure_demanded": closure_demanded}


_LINKS = [_link("reservoir", "tubing", "DHSV", "DHSV"), _link("tubing", "surface", "master valve", "MV"),
          _link("reservoir", "a_annulus", "production packer", "PKR"),
          _link("tubing", "a_annulus", "tubing", "TUB"),
          _link("a_annulus", "surface", "annulus valve", "AV"),
          _link("a_annulus", "aquifer", "production casing", "CSG")]
INPUTS["leak_path"] = {
    "nodes": [{"node_id": "reservoir", "kind": "source"}, {"node_id": "tubing", "kind": "cavity"},
              {"node_id": "a_annulus", "kind": "cavity"}, {"node_id": "surface", "kind": "sink"},
              {"node_id": "aquifer", "kind": "sink"}],
    "events": [_event("DHSV", 0.01, "leak_in_closed_position"), _event("MV", 0.02, "leak_in_closed_position"),
               _event("PKR", 0.005, "external_leak"), _event("TUB", 0.005, "external_leak"),
               _event("AV", 0.02, "leak_in_closed_position"), _event("CSG", 0.01, "external_leak")],
    "connections": _LINKS,
    "sinks": [{"sink_id": "surface", "fluid": "gas", "pressure_mpa": 25.0, "h2s_mole_fraction": 0.0},
              {"sink_id": "aquifer", "fluid": "gas", "pressure_mpa": 8.0, "h2s_mole_fraction": 0.02}],
    "policy": {"high_pressure_mpa": 10.0, "sour_h2s_mole_fraction": 0.01, "water_weight": 1.0,
               "oil_weight": 2.0, "gas_weight": 3.0, "high_pressure_multiplier": 5.0, "sour_multiplier": 10.0},
}
LEAK_CASES = [
    {"case": "base"},
    {"case": "dhsv_known_failed", "event_overrides": {"DHSV": {"known_failed": True}}},
    {"case": "master_valve_open", "connections": _LINKS[:1] + [
        _link("tubing", "surface", "master valve", "MV", "open"),
        _link("tubing", "surface", "master valve", None, "open")] + _LINKS[2:]},
]
BASIS = "Synthetic report criterion; not a standard value"
INDEPENDENCE = "Synthetic report graph: independent events and independent random proof-test phases assumed"


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic records."""
    from digitalmodel.well.barriers import (
        CementBondCriteria, PressureTestCriteria, assess_cement_bond, assess_pressure_test,
    )

    from digitalmodel.well.barriers import (
        PlugRule, PlugZone, check_plug_placement, flow_zone, required_plug_interval,
    )

    from digitalmodel.well.barriers import (
        BarrierCriteria, FlowZone, PermanentBarrier, screen_permanent_barriers,
    )

    from digitalmodel.well.barriers import (
        BarrierElement, BarrierEnvelope, TwoBarrierCriteria, WellState, assess_well_states,
    )

    from digitalmodel.well.barriers import (
        ConsequencePolicy, FailureEvent, LeakConnection, Node, RateBand, SinkConsequence,
        rank_leak_paths,
    )

    lpi = INPUTS["leak_path"]
    lnodes = [Node(n["node_id"], n["kind"]) for n in lpi["nodes"]]
    lsinks = [SinkConsequence(**s) for s in lpi["sinks"]]
    lpolicy = ConsequencePolicy(basis=BASIS, **lpi["policy"])

    def failure(e, **changes):
        e = dict(e, **changes)
        return FailureEvent(e["event_id"], e["mode"], RateBand(
            e["rate_low_per_hour"], e["rate_nominal_per_hour"], e["rate_high_per_hour"],
            "Synthetic report rate [H]; not a data-handbook value"),
            e["proof_test_interval_h"], e.get("common_cause_group"), e["known_failed"])

    def band(b):
        return {"low": b.low, "nominal": b.nominal, "high": b.high}

    def leak_case(case, events=None):
        ev = events or [failure(e, **case.get("event_overrides", {}).get(e["event_id"], {}))
                        for e in lpi["events"]]
        rows = rank_leak_paths(
            lnodes, [LeakConnection(**c) for c in case.get("connections", lpi["connections"])],
            ev, lsinks, lpolicy, independence_basis=INDEPENDENCE)
        return dict(case, rows=[{
            "source_id": r.source_id, "sink_id": r.sink_id, "consequence_class": r.consequence_class,
            "severity_weight": r.severity_weight, "probability": band(r.probability), "risk": band(r.risk),
            "paths": [{"node_ids": list(p.node_ids), "element_ids": list(p.element_ids),
                       "event_ids": list(p.event_ids), "probability": band(p.probability)} for p in r.paths],
            "flags": list(r.flags)} for r in rows])

    def leak_refused(events):
        try:
            leak_case({"case": "refusal"}, events)
            return "accepted"
        except ValueError as exc:
            return f"ValueError: {exc}"

    leak_path = {
        "inputs": lpi,
        "cases": [leak_case(c) for c in LEAK_CASES],
        "refusals": {
            "common_cause_pair": leak_refused(
                [failure(e, common_cause_group="hydrate") if e["event_id"] in ("DHSV", "MV") else failure(e)
                 for e in lpi["events"]]),
            "rare_event_limit": leak_refused(
                [failure(e, proof_test_interval_h=10000.0) if e["event_id"] == "MV" else failure(e)
                 for e in lpi["events"]]),
        },
    }

    tbi = INPUTS["two_barrier"]
    states = [WellState(st["name"], tuple(
        BarrierEnvelope(e["name"], tuple(BarrierElement(n, ok) for n, ok in e["elements"]))
        for e in st["envelopes"])) for st in tbi["states"]]

    def barrier_run(required):
        r = assess_well_states(states, TwoBarrierCriteria(required, BASIS))
        return {"required_envelopes": required, "passes": r.passes,
                "failed_states": list(r.failed_states),
                "states": [{"state": s.state, "passes": s.passes,
                            "qualified_envelopes": list(s.qualified_envelopes),
                            "rejected_envelopes": [[n, list(f)] for n, f in s.rejected_envelopes],
                            "shared_elements": list(s.shared_elements),
                            "independent_envelopes": list(s.independent_envelopes),
                            "defects": list(s.defects)} for s in r.states]}

    def refused(make):
        try:
            make()
            return "accepted"
        except (TypeError, ValueError) as exc:
            return f"{type(exc).__name__}: {exc}"

    element = BarrierElement("casing", True)
    two_barrier = {
        "inputs": tbi,
        "sweep": [barrier_run(k) for k in tbi["sweep_required"]],
        "refusals": {
            "duplicate_envelope": refused(lambda: WellState("s", (
                BarrierEnvelope("primary", (element,)), BarrierEnvelope("primary", (element,))))),
            "required_zero": refused(lambda: TwoBarrierCriteria(0, BASIS)),
            "required_float": refused(lambda: TwoBarrierCriteria(2.0, BASIS)),
        },
    }

    pt, cb = INPUTS["pressure_test"], INPUTS["cement_bond"]
    pm = INPUTS["permanent"]
    pz = pm["zone"]
    pzone = FlowZone(pz["zone_id"], pz["top_md_m"], BarrierCriteria(
        pz["criteria"]["required_barriers"], pz["criteria"]["min_plug_length_md_m"],
        pz["criteria"]["min_above_zone_md_m"], BASIS))
    pbars = {b["barrier_id"]: b for b in pm["barriers"]}

    def envelope_case(case):
        chosen = [dict(pbars[k], **case.get("override", {}).get(k, {})) for k in case["barrier_ids"]]
        screen = screen_permanent_barriers(
            [pzone], [PermanentBarrier(zone_id=pz["zone_id"], evidence="synthetic report record [H]", **b)
                      for b in chosen],
            gas_migration=case["gas_migration"], sustained_casing_pressure=case["sustained_casing_pressure"])
        z = screen.zones[0]
        return dict(case, qualified=list(z.qualified_barriers), margins_mpa=list(z.pressure_margins_mpa),
                    rejected=[[k, list(d)] for k, d in z.rejections], flags=list(z.flags),
                    global_flags=list(screen.flags), meets_screen=screen.meets_screen)

    permanent = {"inputs": pm, "cases": [envelope_case(c) for c in pm["cases"]]}
    pp = INPUTS["plug_placement"]
    table = {k: PlugRule(r["required_barriers"], r["min_plug_length_md_m"], r["min_above_reference_md_m"],
                         r["min_below_reference_md_m"], BASIS) for k, r in pp["rules"].items()}
    zones = {z["zone_id"]: PlugZone(z["zone_id"], z["kind"], z["reference_md_m"]) for z in pp["zones"]}

    def plug(c):
        r = check_plug_placement(zones[c["zone_id"]], table, c["top_md_m"], c["base_md_m"])
        return dict(c, passes=r.passes, defects=list(r.defects),
                    required_top_md_m=r.required_top_md_m, required_base_md_m=r.required_base_md_m)

    try:
        required_plug_interval(PlugZone("res-shallow", "reservoir", pp["shallow_reference_md_m"]), table)
        refusal = "accepted"
    except ValueError as exc:
        refusal = f"ValueError: {exc}"
    fz = flow_zone(zones["res-1"], table)
    plugs = {
        "inputs": pp,
        "required": {k: list(required_plug_interval(z, table)) for k, z in zones.items()},
        "checks": [plug(c) for c in pp["proposed"]],
        "flow_zone": {"zone_id": fz.zone_id, "reference_md_m": fz.top_md_m,
                      "required_barriers": fz.criteria.required_barriers,
                      "min_plug_length_md_m": fz.criteria.min_plug_length_md_m,
                      "min_above_zone_md_m": fz.criteria.min_above_zone_md_m},
        "refusal": refusal,
        "shallow_feasible": list(required_plug_interval(
            PlugZone("res-shallow-ok", "reservoir", pp["shallow_feasible_reference_md_m"]), table)),
    }

    def pressure(hold=pt["hold_minutes"], allowed=pt["allowed_decline"]):
        r = assess_pressure_test(pt["times_min"], pt["pressures_psi"],
                                 PressureTestCriteria(pt["test_pressure"], hold, allowed, BASIS))
        return {"hold_minutes": hold, "allowed_decline": allowed, "passes": r.passes,
                "start_pressure": r.start_pressure, "end_pressure": r.end_pressure,
                "decline": r.decline, "minimum_pressure": r.minimum_pressure,
                "recorded_minutes": r.recorded_minutes, "defects": list(r.defects)}

    def bond(index=cb["min_bond_index"], length=cb["min_bonded_length_m"]):
        r = assess_cement_bond(cb["depths_m"], cb["bond_index"],
                               CementBondCriteria(index, length, BASIS))
        return {"min_bond_index": index, "min_bonded_length": length, "passes": r.passes,
                "longest_bonded_length": r.longest_bonded_length, "bonded_top": r.bonded_top,
                "bonded_base": r.bonded_base, "total_bonded_length": r.total_bonded_length,
                "logged_length": r.logged_length, "defects": list(r.defects)}

    return {
        "inputs": INPUTS,
        "pressure_worked": pressure(),
        "pressure_hold_sweep": [pressure(hold=h) for h in pt["sweep_hold_minutes"]],
        "pressure_decline_sweep": [pressure(allowed=a) for a in pt["sweep_allowed_decline"]],
        "bond_worked": bond(),
        "bond_index_sweep": [bond(index=k) for k in cb["sweep_min_bond_index"]],
        "bond_length_sweep": [bond(length=L) for L in cb["sweep_min_bonded_length_m"]],
        "plug_placement": plugs,
        "permanent": permanent,
        "two_barrier": two_barrier,
        "leak_path": leak_path,
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])}{'' if INVENTORY[n][1] == LATER else ' [S]'}</td></tr>"
        for n in names)


def outcome(row):
    return "passes" if row["passes"] else "fails: " + ", ".join(row["defects"])


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    pt, cb = data["inputs"]["pressure_test"], data["inputs"]["cement_bond"]
    pw, bw = data["pressure_worked"], data["bond_worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    record_rows = "".join(f"<tr><td>{t:.1f}</td><td>{p:.1f}</td></tr>"
                          for t, p in zip(pt["times_min"], pt["pressures_psi"]))
    log_rows = "".join(f"<tr><td>{z:.1f}</td><td>{b:.2f}</td><td>{'yes' if b >= cb['min_bond_index'] else 'no'}</td></tr>"
                       for z, b in zip(cb["depths_m"], cb["bond_index"]))
    hold_rows = "".join(
        f"<tr><td>{r['hold_minutes']:.1f}</td><td>{r['end_pressure']:.1f}</td><td>{r['decline']:.1f}</td>"
        f"<td>{r['minimum_pressure']:.1f}</td><td>{esc(outcome(r))}</td></tr>"
        for r in data["pressure_hold_sweep"])
    decline_rows = "".join(
        f"<tr><td>{r['allowed_decline']:.1f}</td><td>{r['decline']:.1f}</td><td>{esc(outcome(r))}</td></tr>"
        for r in data["pressure_decline_sweep"])

    def run(r):
        return "none" if r["bonded_top"] is None else f"{r['bonded_top']:.1f} to {r['bonded_base']:.1f}"
    index_rows = "".join(
        f"<tr><td>{r['min_bond_index']:.2f}</td><td>{esc(run(r))}</td><td>{r['longest_bonded_length']:.1f}</td>"
        f"<td>{r['total_bonded_length']:.1f}</td><td>{esc(outcome(r))}</td></tr>"
        for r in data["bond_index_sweep"])
    length_rows = "".join(
        f"<tr><td>{r['min_bonded_length']:.1f}</td><td>{r['longest_bonded_length']:.1f}</td><td>{esc(outcome(r))}</td></tr>"
        for r in data["bond_length_sweep"])
    ppl = data["plug_placement"]
    plug_rows = "".join(
        f"<tr><td>{esc(c['zone_id'])}</td><td>{c['top_md_m']:.1f} to {c['base_md_m']:.1f}</td>"
        f"<td>{c['required_top_md_m']:.1f} to {c['required_base_md_m']:.1f}</td><td>{esc(outcome(c))}</td></tr>"
        for c in ppl["checks"])
    perm = data["permanent"]
    envelope_rows = "".join(
        f"<tr><td>{esc(b['barrier_id'])}</td><td>{b['top_md_m']:.1f} to {b['base_md_m']:.1f}</td>"
        f"<td>{b['base_md_m'] - b['top_md_m']:.1f}</td>"
        f"<td>{max(0.0, min(b['base_md_m'], perm['inputs']['zone']['top_md_m']) - b['top_md_m']):.1f}</td>"
        f"<td>{b['formation_integrity_at_base_mpa']:.1f}</td><td>{b['maximum_pressure_below_at_base_mpa']:.1f}</td>"
        f"<td>{'yes' if b['rock_to_rock_verified'] else 'no'}</td><td>{esc(b['independence_group'])}</td></tr>"
        for b in perm["inputs"]["barriers"])
    case_rows = "".join(
        f"<tr><td>{esc(c['case'])}</td><td>{esc(', '.join(c['barrier_ids']))}</td>"
        f"<td>{esc(', '.join(c['qualified']) or 'none')}</td>"
        f"<td>{esc(', '.join(c['flags'] + c['global_flags']) or 'none')}</td>"
        f"<td>{'meets the screen' if c['meets_screen'] else 'held'}</td></tr>"
        for c in perm["cases"])
    tbd = data["two_barrier"]

    def envelope_text(e):
        return "; ".join(f"{n}{'' if ok else ' (unverified)'}" for n, ok in e["elements"])
    state_rows = "".join(
        f"<tr><td>{esc(st['name'])}</td><td>{esc(e['name'])}</td><td>{esc(envelope_text(e))}</td></tr>"
        for st in tbd["inputs"]["states"] for e in st["envelopes"])

    def names(items):
        return ", ".join(items) if items else "none"
    sweep_rows = "".join(
        f"<tr><td>{run['required_envelopes']}</td><td>{esc(s['state'])}</td>"
        f"<td>{esc(names(s['qualified_envelopes']))}</td>"
        f"<td>{esc(names(s['independent_envelopes']))}</td><td>{esc(names(s['shared_elements']))}</td>"
        f"<td>{esc(outcome(s))}</td></tr>"
        for run in tbd["sweep"] for s in run["states"])
    tb_base = next(r for r in tbd["sweep"] if r["required_envelopes"] == tbd["inputs"]["base_required"])
    lpd = data["leak_path"]
    lpi = lpd["inputs"]
    lcases = {c["case"]: c for c in lpd["cases"]}
    lbase = {r["sink_id"]: r for r in lcases["base"]["rows"]}
    def nominal_q(event):
        x = event["rate_nominal_per_hour"] * event["proof_test_interval_h"]
        return 1 + math.expm1(-x) / x if x else 0.0

    event_rows = "".join(
        f"<tr><td>{esc(e['event_id'])}</td><td>{esc(e['mode'])}</td>"
        f"<td>{esc(', '.join(c['element_id'] for c in lpi['connections'] if c['event_id'] == e['event_id']))}</td>"
        f"<td>{esc(', '.join(c['from_node'] + ' to ' + c['to_node'] for c in lpi['connections'] if c['event_id'] == e['event_id']))}</td>"
        f"<td>{e['rate_low_per_hour']:.1e}, {e['rate_nominal_per_hour']:.1e}, {e['rate_high_per_hour']:.1e}</td>"
        f"<td>{e['proof_test_interval_h']:.1f}</td>"
        f"<td>{nominal_q(e):.6f}</td></tr>"
        for e in lpi["events"])

    def paths_text(r):
        return "; ".join(" and ".join(p["event_ids"]) for p in r["paths"]) or "none"
    leak_rows = "".join(
        f"<tr><td>{esc(c['case'])}</td><td>{k}</td><td>{esc(r['sink_id'])}</td><td>{esc(r['consequence_class'])}</td>"
        f"<td>{r['severity_weight']:.1f}</td><td>{esc(paths_text(r))}</td>"
        f"<td>{r['probability']['low']:.4e}</td><td>{r['probability']['nominal']:.4e}</td><td>{r['probability']['high']:.4e}</td>"
        f"<td>{r['risk']['nominal']:.4e}</td></tr>"
        for c in lpd["cases"] for k, r in enumerate(c["rows"], 1))
    # Figure: the pressure record, the hold end and the test pressure.
    def xy(t, p):
        return 70 + 560 * t / 40.0, 170 - 140 * (p - 4890.0) / (5010.0 - 4890.0)
    poly = " ".join(f"{xy(t, p)[0]:.1f},{xy(t, p)[1]:.1f}" for t, p in zip(pt["times_min"], pt["pressures_psi"]))
    dots = "".join(f'<circle cx="{xy(t, p)[0]:.1f}" cy="{xy(t, p)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for t, p in zip(pt["times_min"], pt["pressures_psi"]))
    y_test = xy(0, pt["test_pressure"])[1]
    x_end = xy(pt["hold_minutes"], 0)[0]
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Pressure record against time">'
              f'<line x1="70" y1="{y_test:.1f}" x2="630" y2="{y_test:.1f}" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="640" y="{y_test + 4:.1f}">test 4900</text>'
              f'<line x1="{x_end:.1f}" y1="20" x2="{x_end:.1f}" y2="170" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="{x_end - 40:.1f}" y="15">hold end, 30 min</text>'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="195">0 min</text><text x="600" y="195">40 min</text>'
              f'<text x="5" y="35">5000 psi</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Well barriers module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Well barriers module report</h1>
<p>Pressure-test and cement-bond acceptance of barrier records against caller criteria; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic pressure record, the public API gives an end pressure of {pw['end_pressure']:.1f} psi at the 30 min hold end, a decline of {pw['decline']:.1f} psi against an allowance of {pt['allowed_decline']:.1f} psi and a minimum of {pw['minimum_pressure']:.1f} psi against a test pressure of {pt['test_pressure']:.1f} psi; the hold passes the synthetic criteria [H, S]. For the synthetic bond log, the longest bonded run is {bw['longest_bonded_length']:.1f} m ({run(bw)} m MD) against a minimum of {cb['min_bonded_length_m']:.1f} m at a bond index of {cb['min_bond_index']:.2f}; the log passes the synthetic criteria [H, S]. Every value in section 7 agrees with an independent evaluation written in the rebuild test [T].</p>
<p>Revision C: for the synthetic zone at {perm['inputs']['zone']['top_md_m']:.1f} m MD, <code>screen_permanent_barriers</code> qualifies two of four envelopes with base margins of {perm['cases'][0]['margins_mpa'][0]:.1f} and {perm['cases'][0]['margins_mpa'][1]:.1f} MPa, meets the synthetic count of two, and holds the screen for a shared independence group, a single envelope and an unknown gas-migration observation (Tables 11 and 12) [S, H].</p>
<p>Revision D: for six synthetic well states at {tbd['inputs']['base_required']} required envelopes, <code>assess_well_states</code> passes {', '.join(s['state'] for s in tb_base['states'] if s['passes'])} and fails {', '.join(tb_base['failed_states'])}; the overall result does not pass because any failed state fails it (Tables 13 and 14) [H, S]. Every state outcome at one, two and three required envelopes agrees with an independent combination search written in the rebuild test [T].</p>
<p>Revision E: for a synthetic graph of reservoir, tubing and A-annulus with surface and aquifer sinks, <code>rank_leak_paths</code> gives a nominal union probability of {lbase['surface']['probability']['nominal']:.7e} to surface (three minimal paths, two sharing the DHSV event) and {lbase['aquifer']['probability']['nominal']:.7e} to the aquifer, and ranks surface first on risk scores of {lbase['surface']['risk']['nominal']:.7e} against {lbase['aquifer']['risk']['nominal']:.7e} (Tables 15 and 16) [H, S]. Every band of every case agrees with an independent path search and inclusion-exclusion written in the rebuild test [T].</p>
<p>Times may be negative. Measured depths must be nonnegative. Both series must be finite and strictly increasing. Pressure readings must be nonnegative and bond indices must lie in [0, 1]. The bond-index threshold has no round-off allowance. Four open findings on the two checks (F1 to F4) and two on <code>two_barrier</code> (F5, F6) and one on <code>leak_path</code> (F7) are recorded in section 8. No criterion value is embedded; the module neither supplies nor checks a standard's numbers.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds six sub-modules [S]. This report covers <code>pressure_test</code> and <code>cement_bond</code>, which accept a recorded barrier test or a bond log against numbers the caller supplies, from revision B, <code>plug_placement</code>, which sets a P&amp;A plug interval per zone kind from caller rules, from revision C, <code>permanent</code>, which screens complete permanent envelopes against each zone's caller criteria, from revision D, <code>two_barrier</code>, which counts independent verified barrier envelopes per well state against a caller number, and, from revision E, <code>leak_path</code>, which ranks directed leak paths from source to sink by failure-event probability and a caller consequence weight. The package's own <a href="../../../../src/digitalmodel/well/barriers/docs/well-barrier-screening.html">screening page</a> describes all six [W].</p>
<h2 id="s3">3. Input basis</h2>
<p>All records and criteria are synthetic and chosen for clean hand arithmetic [H]. They are not a well, a log, a test procedure or a standard value. The criteria basis text is "{esc(BASIS)}".</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Test pressure</td><td>{pt['test_pressure']:.1f}</td><td>psi</td><td>[H]</td></tr>
<tr><td>Hold duration</td><td>{pt['hold_minutes']:.1f}</td><td>min</td><td>[H]</td></tr>
<tr><td>Allowed decline over the hold</td><td>{pt['allowed_decline']:.1f}</td><td>psi</td><td>[H]</td></tr>
<tr><td>Minimum bond index for a bonded sample</td><td>{cb['min_bond_index']:.2f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Minimum continuous bonded length</td><td>{cb['min_bonded_length_m']:.1f}</td><td>m</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Criteria used, with sources. The records are in Tables 4 and 5.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p><b>Pressure test.</b> The hold starts at the first reading t₀. The end pressure is linearly interpolated at t₀ + hold; later readings are ignored. Decline = start − end. The minimum covers every reading in the hold and the interpolated end. Defects: <code>below_test_pressure</code> when the minimum is below the test pressure, <code>decline</code> when the decline exceeds the allowance, <code>short_record</code> when the record ends before the hold does (the end is then the last reading) [S].</p>
<p><b>Cement bond.</b> A sample is bonded when its index is at least the minimum. A segment between consecutive samples is bonded only when both end samples are bonded. A run is an unbroken chain of bonded segments, of length base − top. The longest run decides acceptance (the shallowest on a tie); the defect is <code>bond_length</code> when it is shorter than the minimum [S].</p>
<p>Hold duration, minimum pressure, pressure decline and bonded length use a round-off allowance of 64 machine epsilons times the largest absolute limit or supplied operand, with a scale of at least one (<code>basis.short_of</code>, <code>basis.exceeds</code>). Bond indices are compared directly. An index just below the threshold leaves the sample unbonded [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<table><thead><tr><th>Time [min]</th><th>Pressure [psi]</th></tr></thead><tbody>{record_rows}</tbody></table>
<p class="caption">Table 4. Synthetic pressure record [H].</p>
<p>Pressure test: the hold end is 0 + 30 = 30 min, which falls on a reading, so the end pressure is 4964.0 psi. Decline = 5000.0 − 4964.0 = 36.0 psi ≤ 50.0 psi. The readings from 0 to 30 min fall monotonically, so the minimum is the end, 4964.0 psi ≥ 4900.0 psi. The record runs 35 min ≥ 30 min. No defect; the hold passes the synthetic criteria [H].</p>
<table><thead><tr><th>Depth [m MD]</th><th>Bond index [-]</th><th>Bonded at 0.80</th></tr></thead><tbody>{log_rows}</tbody></table>
<p class="caption">Table 5. Synthetic bond log [H].</p>
<p>Cement bond at 0.80: the bonded samples are 2002 to 2006, 2010 to 2022 and 2026 to 2028 m. The runs are 2006 − 2002 = 4.0 m, 2022 − 2010 = 12.0 m and 2028 − 2026 = 2.0 m; the total is 18.0 m of a 30.0 m log. The longest run, 12.0 m, is at least 10.0 m; the log passes the synthetic criteria [H].</p>
<p><b>Plug placement (revision B).</b> The rule can be met only when reference ≥ min_above, within round-off; otherwise the module raises ValueError. The required interval is then top = max(0, min(reference − min_above, reference + min_below − min_length)) and base = max(reference + min_below, top + min_length): the top is clamped at MD 0 and, where the clamp acts, the base extends so that the length is still min_length [S]. Reservoir rule (2 barriers, 30.0 m length, 15.0 m above, 0.0 m below) at a reference of 3000.0 m: base = 3000.0 m, top = min(2985.0, 2970.0) = 2970.0 m, so the length rule governs. Liner-top rule (1 barrier, 30.0 m length, 15.0 m above, 15.0 m below) at 2000.0 m: base = 2015.0 m, top = min(1985.0, 1985.0) = 1985.0 m. A proposed reservoir plug 2960.0 to 3000.0 m is 40.0 m long with 40.0 m above and 0.0 m below the reference and passes. A liner-top plug 1990.0 to 2010.0 m is 20.0 m long with 10.0 m above and 10.0 m below and is short on all three rules. A liner-top plug 1985.0 to 2015.0 m meets every limit exactly and passes: the limits are inclusive. For the reservoir rule at a reference of 20.0 m, 20.0 ≥ 15.0 so the rule can be met; min(20.0 − 15.0, 20.0 + 0.0 − 30.0) = min(5.0, −10.0) = −10.0 m is above MD 0, so the top is 0.0 m and the base is max(20.0, 0.0 + 30.0) = 30.0 m; the module returns {ppl['shallow_feasible'][0]:.1f} to {ppl['shallow_feasible'][1]:.1f} m, 30.0 m long with 20.0 m above and 10.0 m below the reference. At a reference of 10.0 m, 10.0 m is shallower than the 15.0 m above-minimum, no interval in the well meets the rule and the module refuses it: <code>{esc(ppl['refusal'])}</code>. <code>flow_zone</code> hands the permanent screen the zone at {ppl['flow_zone']['reference_md_m']:.1f} m with {ppl['flow_zone']['required_barriers']} barriers, {ppl['flow_zone']['min_plug_length_md_m']:.1f} m length and {ppl['flow_zone']['min_above_zone_md_m']:.1f} m cover; the screen has no below-reference rule [S, H].</p>
<table><thead><tr><th>Zone</th><th>Proposed [m MD]</th><th>Required [m MD]</th><th>Outcome</th></tr></thead><tbody>{plug_rows}</tbody></table>
<p class="caption">Table 10. Proposed plugs against the synthetic rules (revision B) [H].</p>
<p><b>Permanent envelopes (revision C).</b> <code>screen_permanent_barriers</code> takes length = base − top, cover = max(0, min(base, zone top) − top) and base margin = formation integrity − maximum pressure below, both at the base [S]. The zone top is {perm['inputs']['zone']['top_md_m']:.1f} m MD with 2 barriers, 30.0 m length and 15.0 m cover required (the revision B <code>flow_zone</code> values). P1, 2940.0 to 2990.0 m: length 50.0 m, cover min(2990.0, 3000.0) − 2940.0 = 50.0 m, margin 40.0 − 35.0 = 5.0 MPa; it qualifies. P2, 2880.0 to 2920.0 m: length 40.0 m, cover 40.0 m, margin 38.0 − 34.0 = 4.0 MPa; it qualifies. P3, 2800.0 to 2820.0 m: length 20.0 m is short of 30.0 m and rock to rock is not verified, so it is rejected for plug_length and rock_to_rock. P4, 3005.0 to 3050.0 m, sits below the zone top: cover max(0, 3000.0 − 3005.0) = 0.0 m, and 30.0 MPa integrity is not strictly above 30.0 MPa, so it is rejected for above_zone and formation_strength. Two qualified envelopes meet the count of 2, their groups differ and they do not overlap, so the base case meets the screen. With P2 put in P1's group the pair gives independence_not_established; with P1 alone the zone gives barrier_count; an unknown gas-migration observation gives gas_migration_unknown. Each variant holds the screen [S, H].</p>
<table><thead><tr><th>Barrier</th><th>Interval [m MD]</th><th>Length [m]</th><th>Cover [m]</th><th>Integrity [MPa]</th><th>Pressure below [MPa]</th><th>Rock to rock</th><th>Group</th></tr></thead><tbody>{envelope_rows}</tbody></table>
<p class="caption">Table 11. Synthetic permanent envelopes for zone res-1 (revision C) [H]. Pressures are at each envelope's base.</p>
<table><thead><tr><th>Case</th><th>Envelopes</th><th>Qualified</th><th>Flags</th><th>Outcome</th></tr></thead><tbody>{case_rows}</tbody></table>
<p class="caption">Table 12. Permanent screen cases (revision C) [S, H].</p>
<p><b>Barrier envelopes per well state (revision D).</b> In a state, an element name stands for one physical element: it counts as verified only when every occurrence of the name in the state is verified. An envelope qualifies when all its elements count as verified. A state passes when it holds at least the required number of qualified envelopes that share no element name; the module searches the sets in input order [S]. At two required envelopes, by hand: <i>production</i> has two qualified envelopes with no common name and passes. <i>Shut-in</i>: DHSV is unverified, so primary is rejected; secondary {{casing, wellhead}} and tertiary {{production packer, tree master valve}} share no name and pass. <i>Injection</i>: all three qualify; primary and secondary share packer and secondary and tertiary share casing, so the first disjoint pair in input order is primary and tertiary and the state passes, with casing and packer reported as shared. <i>Workover</i>: both envelopes qualify but share wellhead, so no disjoint pair exists: <code>shared_element</code>. <i>Tripping</i>: the BOP is unverified, so one envelope qualifies, 1 &lt; 2: <code>envelope_count</code>. <i>Suspended</i>: casing is unverified in secondary, so it is unverified in primary too and both envelopes are rejected, 0 &lt; 2: <code>envelope_count</code>. At three required envelopes, injection has three qualified envelopes but no disjoint triple, so it fails on <code>shared_element</code>; every other state has fewer than three qualified envelopes [H].</p>
<table><thead><tr><th>State</th><th>Envelope</th><th>Elements</th></tr></thead><tbody>{state_rows}</tbody></table>
<p class="caption">Table 13. Synthetic well states and their envelopes (revision D) [H]. Elements are verified unless marked.</p>
<p><b>Leak paths (revision E).</b> For unfailed events a constant failure rate is assumed, so an event is failed by time t with probability 1 − exp(−λt) [A]. Integrating that over a uniform demand time gives q = 1 − (1 − exp(−x))/x for x = λ·τ &gt; 0 and q = 0 at zero rate, a derivation [S, H]. Reference C gives only the first-order limit q ≈ λ·τ/2 of this expression; the exact expression is not attributed to it [C]. Known-failed events use q = 1 in all three bands without evaluating the rate or its cutoff. A connection is active for an external leak in any valve state, for a closed leak when its valve is closed and for a failure to close when its valve is open and closure is demanded; an eventless connection is an open conduit. Each simple path from a source to a sink gives the set of events on it; supersets are dropped, and the sink probability is the exact union of the minimal sets, so an event on two paths counts once [S]. The risk score is that probability times the consequence weight, fluid weight × pressure multiplier × sour multiplier, from the caller policy [S]. The synthetic graph has a closed DHSV from reservoir to tubing, a closed master valve from tubing to surface, the production packer from reservoir to A-annulus, a tubing leak from tubing to A-annulus, a closed annulus valve from A-annulus to surface and the production casing from A-annulus to an aquifer (Table 15) [H]. At nominal rates the DHSV, master valve and packer have x = 0.02, 0.04 and 0.01. With independent event probabilities d, m, p, t, a and c for DHSV, MV, PKR, TUB, AV and CSG, condition on DHSV failure. The surface probability is d[1 − (1 − m)(1 − a(p + t − pt))] + (1 − d)pa = {lbase['surface']['probability']['nominal']:.7g}. The aquifer probability is c[p + (1 − p)dt] = {lbase['aquifer']['probability']['nominal']:.7g}. The surface weight is 15 and the aquifer weight is 30. Table 16 gives both scores. A failed DHSV sets d = 1. An open master valve with no closure demand replaces its edge with an open conduit. Two DHSV and MV events in one common-cause group are refused (<code>{esc(lpd['refusals']['common_cause_pair'])}</code>), and so is a 10000 h master-valve interval, where λ_high·τ = 0.8 (<code>{esc(lpd['refusals']['rare_event_limit'])}</code>) [H, S].</p>
<table><thead><tr><th>Event</th><th>Mode</th><th>Element</th><th>Connection</th><th>Rate low, nominal, high [1/h]</th><th>Interval [h]</th><th>Nominal q [-]</th></tr></thead><tbody>{event_rows}</tbody></table>
<p class="caption">Table 15. Synthetic failure events and connections of the leak-path graph (revision E) [H]. Rates and intervals are not data-handbook values; sinks: surface gas at 25.0 MPa and 0.0 H2S, aquifer gas at 8.0 MPa and 0.02 H2S mole fraction.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_well_barriers_module_report.py</code> re-evaluates every sweep row with its own interpolation and run search, which do not call the module, asserts the worked values above, checks that a perturbed value fails the oracle, rebuilds the report byte for byte and checks the manifest digests [T]. <code>tests/well/barriers/test_pressure_test.py</code> and <code>tests/well/barriers/test_cement_bond.py</code> cover hand cases, refusal of bad inputs and the round-off rule [T]. Revision B: the report test repeats every required interval and every plug defect from the interval equations without calling the module, and has a negative control; written before the builder change, it failed on the revision A builder (6 failed, 4 passed). <code>tests/well/barriers/test_plug_placement.py</code> holds the module's own cases [T]. Revision C: the report test screens every case again with its own length, cover, margin, count and independence rules, without calling the module, and has a negative control; written before the builder change, it failed on the revision B builder (6 failed, 8 passed). <code>tests/well/barriers/test_permanent.py</code> holds the module's own cases [T]. Revision D: the report test evaluates every state at one, two and three required envelopes with its own search over <code>itertools.combinations</code>, which does not call the module, checks the rejected envelopes, shared names and independent sets, and has a negative control; written before the builder change, it failed on the revision C builder (5 failed, 13 passed). <code>tests/well/barriers/test_two_barrier.py</code> holds the module's own cases [T]. Revision E: the report test searches every simple path again with its own activity rules, drops supersets and takes the union by inclusion-exclusion over the minimal sets for every band and case, without calling the module, and has a negative control; written before the builder change, it failed on the revision D builder (6 failed, 16 passed). <code>tests/well/barriers/test_leak_path.py</code> holds the module's own cases [T]. Revision G: the report test's plug oracle applies the feasibility check, the MD 0 clamp and the base extension and checks the 20.0 m reference; written before the builder change, it failed on the revision F builder (5 failed, 24 passed) [T]. The comparator class is hand calculation; no field record or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<figure>{figure}<figcaption>Figure 1. Synthetic pressure record with the test pressure and the hold end dashed [H].</figcaption></figure>
<table><thead><tr><th>Hold [min]</th><th>End [psi]</th><th>Decline [psi]</th><th>Minimum [psi]</th><th>Outcome</th></tr></thead><tbody>{hold_rows}</tbody></table>
<p class="caption">Table 6. Hold-duration sweep, other criteria as the worked example. At 22.5 min the end is interpolated between the 20 and 25 min readings; at 40 min the 35 min record is short.</p>
<table><thead><tr><th>Allowed decline [psi]</th><th>Decline [psi]</th><th>Outcome</th></tr></thead><tbody>{decline_rows}</tbody></table>
<p class="caption">Table 7. Allowed-decline sweep at a 30 min hold. A decline equal to the allowance (36.0 psi) passes: the limit is inclusive.</p>
<table><thead><tr><th>Minimum index [-]</th><th>Longest run [m MD]</th><th>Longest [m]</th><th>Total bonded [m]</th><th>Outcome at 10.0 m</th></tr></thead><tbody>{index_rows}</tbody></table>
<p class="caption">Table 8. Bond-index threshold sweep.</p>
<table><thead><tr><th>Minimum length [m]</th><th>Longest run [m]</th><th>Outcome</th></tr></thead><tbody>{length_rows}</tbody></table>
<p class="caption">Table 9. Minimum-length sweep at a bond index of 0.80. A run equal to the minimum (12.0 m) passes: the limit is inclusive.</p>
<table><thead><tr><th>Required</th><th>State</th><th>Qualified</th><th>Independent set</th><th>Shared elements</th><th>Outcome</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 14. Required-envelope sweep over the six synthetic states (revision D) [H, S]. Shared elements are reported even when the state passes.</p>
<table><thead><tr><th>Case</th><th>Rank</th><th>Sink</th><th>Class</th><th>Weight</th><th>Minimal paths</th><th>q low</th><th>q nominal</th><th>q high</th><th>Risk nominal</th></tr></thead><tbody>{leak_rows}</tbody></table>
<p class="caption">Table 16. Leak-path ranking of the synthetic graph (revision E) [H, S]. Low and high are the same model at all-low and all-high rates, sensitivity bounds rather than confidence limits; the rank uses the nominal risk only.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> A rising record gives a negative decline and passes the decline check. Thermal effects on a closed volume are not separated from a leak or from a supercharged start; the stabilisation trend, volume pumped and volume bled back are not assessed [S].</li>
<li><b>F2, open.</b> The hold starts at the first reading. A record that includes the pressure-up ramp is evaluated from the ramp's first reading, so the caller must trim the record to the start of the hold [S].</li>
<li><b>F3, open.</b> A bonded sample between two unbonded samples contributes no length, and the bonded length depends on the sample spacing. How the bond index is derived from amplitude, impedance or attenuation, and its calibration, are not assessed [S].</li>
<li><b>F4, open.</b> The cement-bond check does not locate the run against a zone, a casing shoe or a required interval. Table 10 checks plug position against the zone rules separately [S, H].</li>
<li>Revision B: no defect needing a code change was found in <code>plug_placement</code>. A Boolean depth or length raises TypeError, as does a zone or rule table of the wrong type. A Boolean barrier count, an out-of-range depth or length, a missing rule and a reference shallower than the above-minimum raise ValueError [S, T]. Revision G: a shallower required top is clamped at MD 0 with the base extended to the minimum length [S, T]. Bonding, placement quality and the choice of the reference depth are not assessed by the module [S].</li>
<li>Revision C: no defect needing a code change was found in <code>permanent</code>. Duplicate zone or barrier ids, an unknown zone id, a base at or above the top, a non-positive count or length and a non-Boolean verification flag raise ValueError [S, T]. The screen takes the rock-to-rock and placement assertions as given and converts no pressure between surface and base; overlapping qualified envelopes in the same zone remain qualified, but the zone fails the independence check with <code>independence_not_established</code> [S].</li>
<li>Revision D: no defect needing a code change was found in <code>two_barrier</code>. Duplicate names, an empty state or envelope, a non-Boolean <code>verified</code> and a count of 0 raise ValueError; a criteria object of the wrong type raises TypeError, as documented [S, T].</li>
<li><b>F5, open.</b> <code>TwoBarrierCriteria</code> raises TypeError for a non-integer count (2.0, True) and ValueError for 0, a negative count or an integer too large for a float: <code>{esc(tbd['refusals']['required_float'])}</code> against <code>{esc(tbd['refusals']['required_zero'])}</code>. The module test accepts either class; a caller that catches only ValueError does not see the first case [S, T].</li>
<li><b>F6, open.</b> Element names are compared exactly, so "casing" and "Casing" are two elements and a shared casing written two ways is not detected. Whether two envelopes share a physical element that has two names, or whether an element's position makes it common to both envelopes, is not assessed [S].</li>
<li>Revision E: no defect needing a code change was found in <code>leak_path</code>. Two distinct events in one common-cause group, λ_high·τ above 0.1 for unfailed events, a connection leaving a sink, an unknown node or event and a sink without a consequence scenario raise ValueError [S, T].</li>
<li><b>F7, open.</b> A series term is the product of the per-event averages, which is exact under independent random proof-test phases. For unfailed events tested together at a common interval τ, in the small-rate limit the time average of λ₁t·λ₂t over one interval is λ₁λ₂τ²/3 against the product λ₁λ₂τ²/4, so a two-event term is understated by a factor of 4/3 and an n-event term by 2ⁿ/(n + 1), 2 for three events. The flag <code>independent_events_and_test_phases_assumed</code> names the assumption; whether a well's proof tests are synchronized is not assessed [S, H].</li>
<li>Negative pressure readings, bond indices and decline allowances are refused. Test pressure, hold duration and required bonded length must be positive. The minimum bond index must be in (0, 1]. Only time coordinates may be negative [S, T].</li>
<li>NOT_EVALUATED: any standard's test pressure, hold time, allowed decline, bond index or length; inflow (negative) tests; temperature correction; log quality control; any standard's required envelope count per well state; the barrier element acceptance criteria; any failure rate from a data handbook; an annual leak frequency, release rate or acceptance verdict, which the leak-path module does not give.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Every sub-module of the package is now covered (revision B <code>plug_placement</code>, revision C <code>permanent</code>, revision D <code>two_barrier</code>, revision E <code>leak_path</code>). F7 could be closed by an option for synchronized proof tests that integrates the product over one interval, which changes results only when it is chosen. F5 could be closed by refusing every bad count with ValueError, which changes the exception class callers see. F1 and F2 would need a decision on intended behaviour before results change: a stabilisation-trend check and a hold-start argument. Criteria values from a named standard edition, with clause locators, could be supplied as optional presets; until then the caller's basis text is the only record of where the numbers come from.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[A] Assumption stated in the text and not established by a cited source.</li>
<li>[H] Synthetic inputs and the hand arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../../src/digitalmodel/well/barriers/docs/well-barrier-screening.html">Permanent well barriers and leak-path screening</a>, the package page.</li>
<li>[T] The seven test files named in section 6.</li>
<li>[C] NUREG-0492, Fault Tree Handbook, US Nuclear Regulatory Commission, 1981: chapter VII (Boolean algebra), chapter XI pp. 12-13 and equation XI-24 as cited by the module. Formula attribution assumed pending verification against the original publication.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Well barriers module report

The [module report](index.html) reviews the pressure-test and cement-bond
acceptance checks of `src/digitalmodel/well/barriers`, works one synthetic
pressure record and one synthetic bond log by hand, and sweeps hold duration,
allowed decline, bond-index threshold and minimum bonded length. Revision B
works the plug-placement intervals of two synthetic rules by hand. Revision C
works the permanent-barrier screen for four synthetic envelopes by hand.
Revision D works the barrier-envelope count of six synthetic well states by
hand. Revision E works the leak-path ranking of one synthetic well graph by
hand. It records no defect needing a code change and seven open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_well_barriers_module_report.py --output-dir docs/reports/modules/well_barriers
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_well_barriers_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

A rebuild checks the four existing files and the exact manifest bytes before
writing. For an incomplete or edited report, choose a fresh output directory.

## Continual improvement

Compare synchronized and independent proof-test intervals for series events.
"""


def _manifest_bytes(directory, outputs, sources):
    """Bind the report file names in a directory and the source digest mapping."""
    return json_text({
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": sources,
        "artifacts": {n: hashlib.sha256((directory / n).read_bytes()).hexdigest() for n in outputs},
    }).encode("utf-8")


def _check_outputs(directory, outputs):
    """Accept a Path and report names only for a fresh or intact previous build."""
    manifest = directory / "manifest.json"
    targets = [manifest, *(directory / name for name in outputs)]
    for path in targets:
        if path.is_symlink() or (path.exists() and (not path.is_file() or path.stat().st_nlink > 1)):
            raise FileExistsError(f"Refusing to replace {path.name}")
    if not any(path.exists() for path in targets):
        return
    try:
        # Reconstruct the previous manifest independently. Source files can
        # change between builds, so use their digests recorded in the old page.
        page = (directory / "index.html").read_text(encoding="utf-8")
        sources = dict(re.findall(
            r"<li><code>([^<]+)</code>; SHA-256: <code>([0-9a-f]{64})</code></li>", page))
        if sources.keys() == set(SOURCES) and manifest.read_bytes() == _manifest_bytes(directory, outputs, sources):
            return
    except (OSError, UnicodeError):
        pass
    raise FileExistsError("Output files are unrelated, incomplete or modified. Choose a fresh directory.")


def build(output_dir):
    """Write a report to a nonblank directory path (string or path-like)."""
    if not str(output_dir).strip():
        raise ValueError("output directory must not be blank")
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    _check_outputs(output_dir, outputs)
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    sources = {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES}
    (output_dir / "manifest.json").write_bytes(_manifest_bytes(output_dir, outputs, sources))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", required=True)
    output_dir = parser.parse_args().output_dir
    if not output_dir.strip():
        parser.error("--output-dir must not be blank")
    build(output_dir)


if __name__ == "__main__":
    main()
