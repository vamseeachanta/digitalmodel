# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the thermal module report: data-centre air side, ISO 8861, subsea vessel, resistance networks, liquid cooling and cold plates (#7116)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/thermal"
OUT = "docs/reports/modules/thermal"
MODULES = ("datacenter", "iso8861", "natick", "lumped_network", "liquid_cooling", "cold_plate")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the data-centre air-side and ISO 8861 "
        "engine-room ventilation modules: code review, hand-calculated worked "
        "example and a liquid-cooling share sweep. rci counted a NaN inlet "
        "reading as inside the recommended range (four NaN readings scored "
        "RCI_HI = RCI_LO = 100 %); non-finite inlets are now refused."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds the natick subsea data-centre vessel network: inventory, "
        "hand-calculated worked example with an independent quadrature of the "
        "end-cap area, and internal-convection and current sweeps. natick "
        "accepted impossible inputs: a heat exchanger effectiveness of 1.5 gave "
        "a cold aisle of 5.98 C below a 10 C sea, a negative cap length gave a "
        "positive cap area, and a vessel shorter than its two caps lost hull "
        "area through a negative cylinder length. These inputs are now refused. "
        "So are inputs for which the lumped hull path cools the gas below the "
        "sea (an effectiveness of 1.0, a 5 kW load or an internal h of 100 "
        "W/(m2 K) gave a cold aisle below a 10 C sea), and booleans."
    ),
}, {
    "revision": "C", "date": "2026-12-25",
    "change": (
        "Adds the lumped_network resistance-network functions: inventory, the "
        "README duct and fin-array worked example checked by hand, and a "
        "Dittus-Boelter against Gnielinski sweep. lumped_network read a boolean "
        "as a number (plane_wall_resistance(True, 1, 1) gave 1.0 K/W) and "
        "returned an infinite result from finite inputs (node_temperature of "
        "1e308 C, 1e308 W and 10 K/W gave inf). Both are now refused."
    ),
}, {
    "revision": "D", "date": "2026-12-25",
    "change": (
        "Adds the liquid_cooling loop functions: inventory, a rack loop, CDU "
        "exchanger, three-branch manifold and pump worked by hand, and sweeps "
        "of facility water temperature and branch loss coefficient. "
        "liquid_cooling returned non-finite results from finite inputs "
        "(pump_power(1e200, 1e200, 1000, 0.7) gave inf W; a rise of inf K gave "
        "zero coolant flow; a 1e-100 m branch raised ZeroDivisionError). These "
        "are now refused with ValueError."
    ),
}, {
    "revision": "E", "date": "2026-12-25",
    "change": (
        "Adds the cold_plate network: inventory, the module's default 700 W "
        "bare-die cold plate worked by hand through the Shah and London channel "
        "fits, the Hausen entrance term, the fin efficiency and the Lee et al. "
        "spreading resistance, and a coolant flow sweep. cold_plate accepted "
        "impossible inputs: a source larger than the plate gave a complex "
        "spreading resistance (-0.0185j K/W), a negative aspect ratio gave "
        "fRe = 1164.667, a negative power gave a junction of -30.022 C, and zero "
        "channels or a zero film coefficient raised ZeroDivisionError. These "
        "are now refused with ValueError."
    ),
}, {
    "revision": "F", "date": "2026-12-27",
    "change": (
        "RCI requires finite, nested ranges. Return temperature and RTI require "
        "positive supply air flow. The vessel model assumes all electrical power "
        "becomes server heat. Internal convection dominates the hull resistance."
    ),
}]
SOURCES = [f"{PACKAGE}/__init__.py"] + [f"{PACKAGE}/{m}.py" for m in MODULES] + [
    "scripts/reports/build_thermal_module_report.py",
    "tests/reporting/test_thermal_module_report.py",
    "tests/thermal/test_thermal_hand_calcs.py",
    "tests/thermal/test_natick_inputs_7116.py",
    "tests/thermal/test_natick_nonfinite_6299.py",
    "tests/thermal/test_natick_overcool_7228.py",
    "tests/thermal/test_lumped_network_inputs_7116.py",
    "tests/thermal/test_liquid_cooling_inputs_7116.py",
    "tests/thermal/test_cold_plate_inputs_7116.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "datacenter.CP_AIR": ("-", "1006 J/(kg K)."),
    "datacenter.RHO_AIR": ("-", "1.19 kg/m3, about 22 C at sea level."),
    "datacenter.ASHRAE_RECOMMENDED": ("-", "Server inlet 18 to 27 C."),
    "datacenter.ASHRAE_A1_ALLOWABLE": ("-", "Server inlet 15 to 32 C."),
    "datacenter.ASHRAE_A2_ALLOWABLE": ("-", "Server inlet 10 to 35 C."),
    "datacenter.rack_mass_flow": ("Power [W]; rise [K]; cp [J/(kg K)].", "Air mass flow P / (cp dT) [kg/s]."),
    "datacenter.rci": ("Inlet temperatures [C]; recommended and allowable ranges.", "(RCI_HI, RCI_LO) [%]. Requires finite inlets and strictly nested finite ranges."),
    "datacenter.rti": ("Return, supply [C]; equipment rise [K].", "RTI [%]."),
    "datacenter.classify": ("Inlet temperature [C].", "recommended, A1 allowable, A2 allowable or outside A2."),
    "datacenter.RowDesign": ("Racks; kW per rack; liquid share; rack rise [K]; supply [C]; supply ratio.", "Rack and supply air flow, recirculation-adjusted inlet and exhaust, mixed return [C] and RTI [%] for positive supply flow."),
    "iso8861.RHO_AIR": ("-", "1.13 kg/m3 at 35 C."),
    "iso8861.CP_AIR": ("-", "1.01 kJ/(kg K)."),
    "iso8861.DT_DESIGN": ("-", "12.5 K design rise."),
    "iso8861.T_OUTSIDE_C": ("-", "35 C design outside air."),
    "iso8861.M_AD_TWO_STROKE": ("-", "0.0023 kg/(kW s) combustion air."),
    "iso8861.M_AD_FOUR_STROKE": ("-", "0.0020 kg/(kW s) combustion air."),
    "iso8861.HeatSource": ("Radiated heat [kW]; engine power [kW]; m_ad; generator kWe and efficiency; boiler.", "Heat [kW], combustion air and heat credit [kg/s]."),
    "iso8861.VentilationResult": ("-", "Combustion, heat and total air [m3/s], governing term, mixed rises [K]."),
    "iso8861.ventilation": ("Heat sources; dT [K]; rho; cp.", "VentilationResult; ValueError for non-positive dT, rho or cp."),
    "iso8861.typical_engine_room": ("-", "One 9 MW two-stroke main engine and two 1 MWe gensets (stated assumptions)."),
    "natick.SW": ("-", "Seawater about 10 C, 35 g/kg: rho 1027 kg/m3, cp 3990 J/(kg K), mu 1.39e-3 Pa s, k 0.58 W/(m K)."),
    "natick.CP_N2": ("-", "1040 J/(kg K), nitrogen."),
    "natick.spheroid_cap_area": ("Cap semi-axis a and radius b [m], 0 < a < b.", "Area of half an oblate spheroid [m2]; ValueError otherwise."),
    "natick.Vessel": ("Length, diameter, cap length, wall [m]; steel k [W/(m K)].", "Hull area [m2]; ValueError for impossible geometry."),
    "natick.h_external_axial": ("Current [m/s]; length [m]; seawater properties.", "Mean external h [W/(m2 K)], uniform-flux flat plate, laminar below Re 500000."),
    "lumped_network.ConvectionResult": ("-", "Correlation name, mean Nu, h [W/(m2 K)] and the validity checks passed; ValueError for non-finite Nu or h."),
    "lumped_network.series_resistance": ("Resistances [K/W].", "Sum [K/W]."),
    "lumped_network.parallel_resistance": ("Resistances [K/W].", "1/sum(1/R) [K/W]; 0 if any path is 0."),
    "lumped_network.plane_wall_resistance": ("Thickness [m]; k [W/(m K)]; area [m2].", "L/(k A) [K/W]."),
    "lumped_network.cylinder_resistance": ("Inner, outer radius [m]; k [W/(m K)]; length [m].", "ln(r_o/r_i)/(2 pi k L) [K/W]."),
    "lumped_network.fin_efficiency": ("Fin height, width, thickness [m]; k [W/(m K)]; h [W/(m2 K)].", "tanh(mH)/(mH) [-]; ValueError for transverse Biot >= 0.1."),
    "lumped_network.fin_array_resistance": ("Fin count; exposed base area [m2]; fin dimensions [m]; k; h.", "1/[h (A_b + N eta P H)] [K/W]."),
    "lumped_network.node_temperature": ("Ambient [C or K]; heat [W]; resistance [K/W].", "T_ambient + Q R; ValueError if not finite."),
    "lumped_network.dittus_boelter": ("Re; Pr; k [W/(m K)]; Dh [m]; length [m]; heating or cooling.", "ConvectionResult; ValueError outside Re >= 1e4, 0.6 <= Pr <= 160, L/Dh >= 10."),
    "lumped_network.gnielinski": ("Re; Pr; k [W/(m K)]; Dh [m]; length [m].", "ConvectionResult; ValueError outside 3000 <= Re <= 5e6, 0.5 <= Pr <= 2000, L/Dh >= 10."),
    "lumped_network.flat_plate_laminar": ("Re_L; Pr; k [W/(m K)]; plate length [m].", "ConvectionResult, mean over the plate; 100 < Re_L <= 5e5, Pr >= 0.6."),
    "lumped_network.flat_plate_turbulent": ("Re_L; Pr; k [W/(m K)]; plate length [m].", "ConvectionResult, mean with laminar leading edge; 5e5 <= Re_L <= 1e8, 0.6 <= Pr <= 60."),
    "liquid_cooling.GRAVITY_M_S2": ("-", "9.80665 m/s2, standard gravity."),
    "liquid_cooling.Arrangement": ("-", "counterflow or parallel."),
    "liquid_cooling.CoolantFlow": ("-", "Rise [K], mass flow [kg/s], volume flow [m3/s and L/min]."),
    "liquid_cooling.ExchangerDuty": ("-", "Arrangement, LMTD [K], UA [W/K], approach [K]."),
    "liquid_cooling.BranchSplit": ("-", "Shared head loss [m], branch flows [m3/s], max/min ratio and max deviation [-]."),
    "liquid_cooling.PumpPower": ("-", "Hydraulic and shaft power [W]."),
    "liquid_cooling.coolant_flow": ("Heat [W]; supply, return [C]; cp [J/(kg K)]; density [kg/m3].", "CoolantFlow, Q / (cp dT); ValueError for a non-positive rise or a non-finite result."),
    "liquid_cooling.log_mean_temperature_difference": ("Hot in, out; cold in, out [C]; arrangement.", "LMTD [K]; ValueError for crossflow, a non-positive end difference or a non-finite result."),
    "liquid_cooling.cdu_exchanger": ("Heat [W]; four terminal temperatures [C]; arrangement.", "ExchangerDuty, UA = Q / LMTD."),
    "liquid_cooling.branch_resistance": ("Length, diameter [m]; Darcy f; sum of K.", "r = (f L / D + K) 8 / (g pi^2 D^4) [s2/m5]; ValueError if not finite."),
    "liquid_cooling.parallel_branch_split": ("Total flow [m3/s]; branch resistances [s2/m5].", "BranchSplit, Q_i proportional to r_i^-1/2."),
    "liquid_cooling.pump_power": ("Flow [m3/s]; head [m]; density [kg/m3]; efficiency.", "PumpPower, rho g Q H and rho g Q H / eta."),
    "cold_plate.MM": ("-", "1e-3 m per mm."),
    "cold_plate.fre_rect": ("Channel aspect ratio w/h (folded to <= 1).", "Fanning fRe, Shah and London fit; ValueError for a non-positive, non-finite or non-number ratio."),
    "cold_plate.k_inf_rect": ("Channel aspect ratio w/h.", "Incremental pressure drop number K(inf), Shah and London fit."),
    "cold_plate.nu_h1_rect": ("Channel aspect ratio w/h.", "Fully developed Nu, H1 boundary condition, four walls heated, Shah and London fit."),
    "cold_plate.spreading_resistance": ("Source radius a, plate radius b, thickness t [m]; k [W/(m K)]; h [W/(m2 K)].", "(R_spread_avg, R_spread_max) [K/W], Lee et al. (1995); ValueError for a > b or a non-positive input."),
    "cold_plate.ColdPlate": ("Power [W]; flow [L/min]; inlet [C]; die, TIM, base, fin and channel dimensions [m]; channels; plate length [m]; k of Si, TIM, Cu [W/(m K)]; water rho, cp, mu, k.", "Flow (Dh, v, Re, Pr, fRe, Gz, dp), heat (Nu, h, fin efficiency, footprint h), resistances [K/W] and case, junction and outlet temperatures [C]."),
    "natick.NatickNetwork": ("IT load [W]; sea [C]; server rise [K]; HX effectiveness; seawater rise [K]; internal h [W/(m2 K)]; current [m/s]; Vessel.", "Cold and hot aisle [C], heat split between rack HX and hull [W], discharge rise [K], hull flux [W/m2]; ValueError when the cold aisle would sit at or below the sea."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "row": {"n_racks": 10, "rack_kw": 40.0, "liquid_fraction": 0.0, "rack_dt_k": 15.0,
            "supply_c": 20.0, "supply_ratio": 1.1},
    "inlets_c": [20.0, 22.0, 25.0, 28.0, 30.0, 16.0],
    "liquid_sweep": [0.0, 0.25, 0.5, 0.7, 0.8, 0.9],
    "sweep_rack_kw": 100.0,
    "natick": {"sweep_h_internal": [1.0, 3.0, 5.0, 10.0], "sweep_current_m_s": [0.1, 0.25, 0.5, 1.0]},
    "network": {"duct_w": 0.005, "duct_h": 0.025, "reynolds": 20_000.0, "prandtl": 0.70,
                "k_air": 0.026, "duct_length": 0.200, "fin_count": 10, "exposed_base_area": 0.011,
                "fin_height": 0.025, "fin_width": 0.200, "fin_thickness": 0.001, "k_fin": 200.0,
                "ambient_c": 25.0, "heat_w": 100.0, "junction_r": 0.20,
                "sweep_reynolds": [10_000.0, 20_000.0, 50_000.0, 100_000.0]},
    "liquid": {"heat_w": 40_000.0, "supply_c": 30.0, "return_c": 40.0, "cp_j_kgk": 4180.0,
               "density_kg_m3": 1000.0, "facility_in_c": 24.0, "facility_rise_k": 8.0,
               "branch_length_m": 2.0, "branch_diameter_m": 0.02, "friction_factor": 0.03,
               "branch_k": [2.0, 4.0, 8.0], "pump_efficiency": 0.5,
               "sweep_facility_in_c": [20.0, 22.0, 24.0, 26.0, 28.0],
               "sweep_k3": [4.0, 8.0, 16.0, 32.0]},
    "cold_plate": {"sweep_flow_lpm": [0.5, 1.0, 1.5, 2.0, 3.0], "f13_flow_lpm": 10.0},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.thermal import datacenter as dc
    from digitalmodel.thermal import iso8861 as iso
    from digitalmodel.thermal import natick as nt

    i = INPUTS
    row = dc.RowDesign(**i["row"])
    hi, lo = dc.rci(i["inlets_c"])
    vent = iso.ventilation(iso.typical_engine_room())
    try:
        dc.rci([float("nan")] * 4)
        f1 = "accepted"
    except ValueError as exc:
        f1 = f"ValueError: {exc}"
    return {
        "inputs": i,
        "worked": {
            "row": row.as_dict(),
            "rci_hi_pct": hi, "rci_lo_pct": lo,
            "classes": [dc.classify(t) for t in i["inlets_c"]],
            "ventilation": vent.as_dict(),
            "f1_nan_inlets": f1,
        },
        "liquid_sweep": [
            dc.RowDesign(1, i["sweep_rack_kw"], x, 15.0, 20.0, 1.1).as_dict() for x in i["liquid_sweep"]
        ],
        "natick": natick_calculation(nt, i["natick"]),
        "network": network_calculation(i["network"]),
        "liquid": liquid_calculation(i["liquid"]),
        "cold_plate": cold_plate_calculation(i["cold_plate"]),
    }


def cold_plate_calculation(i):
    """Module default cold plate, a flow sweep and the F12 and F13 records."""
    from digitalmodel.thermal import cold_plate as cp

    def refusal(fn):
        try:
            return f"accepted: {fn()!r}"
        except ValueError as exc:
            return f"ValueError: {exc}"

    sweep = []
    for q in i["sweep_flow_lpm"]:
        n = cp.ColdPlate(flow_lpm=q).network()
        sweep.append({"flow_lpm": q, "re": n["flow"]["re"], "h_w_m2k": n["heat"]["h_w_m2k"],
                      "r_ja_k_w": n["summary"]["r_ja_k_w"], "t_junction_max_c": n["summary"]["t_junction_max_c"],
                      "t_out_c": n["summary"]["t_out_c"], "dp_pa": n["summary"]["dp_pa"]})
    high = cp.ColdPlate(flow_lpm=i["f13_flow_lpm"])
    return {
        "worked": cp.ColdPlate().network(),
        "flow_sweep": sweep,
        "f12_source_larger_than_plate": refusal(lambda: cp.spreading_resistance(0.03, 0.02, 0.002, 390.0, 1e4)),
        "f12_negative_power": refusal(lambda: cp.ColdPlate(power_w=-700.0).network()),
        "f13_high_flow_re": sweep[0]["re"] * high.flow_lpm / sweep[0]["flow_lpm"],
        "f13_refusal": refusal(high.network),
    }


def liquid_calculation(i):
    """Rack loop, CDU exchanger, three-branch manifold and pump; two sweeps."""
    from digitalmodel.thermal import liquid_cooling as lc

    flow = lc.coolant_flow(i["heat_w"], i["supply_c"], i["return_c"], i["cp_j_kgk"], i["density_kg_m3"])

    def cdu(cold_in):
        return lc.cdu_exchanger(i["heat_w"], i["return_c"], i["supply_c"], cold_in,
                                cold_in + i["facility_rise_k"])

    def resistances(ks):
        return [lc.branch_resistance(i["branch_length_m"], i["branch_diameter_m"],
                                     i["friction_factor"], k) for k in ks]

    r = resistances(i["branch_k"])
    split = lc.parallel_branch_split(flow.volume_flow_m3_s, r)
    pump = lc.pump_power(flow.volume_flow_m3_s, split.head_loss_m, i["density_kg_m3"], i["pump_efficiency"])
    try:
        lc.cdu_exchanger(i["heat_w"], i["return_c"], i["supply_c"], i["facility_in_c"],
                         i["facility_in_c"] + i["facility_rise_k"], arrangement="parallel")
        parallel = "accepted"
    except ValueError as exc:
        parallel = f"ValueError: {exc}"
    try:
        lc.pump_power(1e200, 1e200, 1000.0, 0.7)
        f10 = "accepted"
    except ValueError as exc:
        f10 = f"ValueError: {exc}"
    cdu_sweep = []
    for t in i["sweep_facility_in_c"]:
        d = cdu(t)
        cdu_sweep.append({"cold_in_c": t, "lmtd_k": d.lmtd_k, "ua_w_k": d.ua_w_k, "approach_k": d.approach_k})
    k_sweep = []
    for k3 in i["sweep_k3"]:
        s3 = lc.parallel_branch_split(flow.volume_flow_m3_s, resistances(i["branch_k"][:2] + [k3]))
        k_sweep.append({"k3": k3, "head_loss_m": s3.head_loss_m, "imbalance_ratio": s3.imbalance_ratio,
                        "max_deviation": s3.max_deviation})
    d = cdu(i["facility_in_c"])
    return {
        "coolant": {"mass_flow_kg_s": flow.mass_flow_kg_s, "volume_flow_m3_s": flow.volume_flow_m3_s,
                    "volume_flow_lpm": flow.volume_flow_lpm},
        "cdu": {"lmtd_k": d.lmtd_k, "ua_w_k": d.ua_w_k, "approach_k": d.approach_k},
        "parallel_flow": parallel,
        "resistances_s2_m5": r,
        "split": {"head_loss_m": split.head_loss_m, "branch_flows_m3_s": list(split.branch_flows_m3_s),
                  "imbalance_ratio": split.imbalance_ratio, "max_deviation": split.max_deviation},
        "pump": {"hydraulic_power_w": pump.hydraulic_power_w, "shaft_power_w": pump.shaft_power_w},
        "cdu_sweep": cdu_sweep,
        "k_sweep": k_sweep,
        "f10_pump_overflow": f10,
    }


def network_calculation(i):
    """README duct and fin-array example, and the two duct correlations against Re."""
    from digitalmodel.thermal import lumped_network as net

    dh = 4 * (i["duct_w"] * i["duct_h"]) / (2 * (i["duct_w"] + i["duct_h"]))

    def sink(h):
        return net.fin_array_resistance(
            i["fin_count"], i["exposed_base_area"], i["fin_height"], i["fin_width"],
            i["fin_thickness"], i["k_fin"], h)

    flow = net.dittus_boelter(i["reynolds"], i["prandtl"], i["k_air"], dh, i["duct_length"],
                              fluid_mode="heating")
    r_sink = sink(flow.h_w_m2k)
    sweep = []
    for re_ in i["sweep_reynolds"]:
        db = net.dittus_boelter(re_, i["prandtl"], i["k_air"], dh, i["duct_length"], fluid_mode="heating")
        gn = net.gnielinski(re_, i["prandtl"], i["k_air"], dh, i["duct_length"])
        sweep.append({
            "reynolds": re_, "nu_dittus_boelter": db.nusselt, "nu_gnielinski": gn.nusselt,
            "base_c_dittus_boelter": net.node_temperature(i["ambient_c"], i["heat_w"], sink(db.h_w_m2k)),
            "base_c_gnielinski": net.node_temperature(i["ambient_c"], i["heat_w"], sink(gn.h_w_m2k)),
        })
    try:
        net.plane_wall_resistance(True, 1.0, 1.0)
        f9 = "accepted"
    except ValueError as exc:
        f9 = f"ValueError: {exc}"
    return {
        "hydraulic_diameter_m": dh,
        "nusselt": flow.nusselt, "h_w_m2k": flow.h_w_m2k, "validity": list(flow.validity),
        "fin_efficiency": net.fin_efficiency(i["fin_height"], i["fin_width"], i["fin_thickness"],
                                             i["k_fin"], flow.h_w_m2k),
        "sink_r_k_w": r_sink,
        "base_c": net.node_temperature(i["ambient_c"], i["heat_w"], r_sink),
        "junction_c": net.node_temperature(i["ambient_c"], i["heat_w"],
                                           net.series_resistance(i["junction_r"], r_sink)),
        "correlation_sweep": sweep,
        "f9_boolean_thickness": f9,
    }


def natick_calculation(nt, i):
    """Default network (published facts and the module's stated assumptions) and two sweeps."""
    try:
        nt.NatickNetwork(hx_effectiveness=1.5).solve()
        f6 = "accepted"
    except ValueError as exc:
        f6 = f"ValueError: {exc}"
    try:
        nt.NatickNetwork(hx_effectiveness=1.0).solve()
        f6_overcool = "accepted"
    except ValueError as exc:
        f6_overcool = f"ValueError: {exc}"
    return {
        "inputs": i,
        "cap_area_m2": nt.spheroid_cap_area(1.0, 1.4),
        "worked": nt.NatickNetwork().solve(),
        "h_internal_sweep": [nt.NatickNetwork(h_internal=h).solve() for h in i["sweep_h_internal"]],
        "current_sweep": [nt.NatickNetwork(current_m_s=u).solve() for u in i["sweep_current_m_s"]],
        "f6_effectiveness_1_5": f6,
        "f6_effectiveness_1_0": f6_overcool,
    }


def public_names():
    """Module-level public names of each module, read from the source."""
    names = []
    for m in MODULES:
        tree = ast.parse((ROOT / PACKAGE / f"{m}.py").read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, ast.Assign):
                found = [t.id for t in node.targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [f"{m}.{n}" for n in found if not n.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the package's module-level public names."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the package source")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    r, v = w["row"], w["ventilation"]
    nat = data["natick"]
    n = nat["worked"]
    net, ni = data["network"], i["network"]
    lq, li = data["liquid"], i["liquid"]
    cpd = data["cold_plate"]
    cw = cpd["worked"]
    cf, ch, cr, cs = cw["flow"], cw["heat"], cw["resistance_k_w"], cw["summary"]
    cp_rows = "".join(
        f"<tr><td>{q['flow_lpm']:.1f}</td><td>{q['re']:.1f}</td><td>{q['h_w_m2k']:,.0f}</td>"
        f"<td>{q['r_ja_k_w']:.5f}</td><td>{q['t_junction_max_c']:.3f}</td><td>{q['t_out_c']:.3f}</td>"
        f"<td>{q['dp_pa']:,.1f}</td></tr>" for q in cpd["flow_sweep"])
    cdu_rows = "".join(
        f"<tr><td>{q['cold_in_c']:.0f}</td><td>{q['approach_k']:.1f}</td><td>{q['lmtd_k']:.3f}</td>"
        f"<td>{q['ua_w_k']:,.0f}</td></tr>" for q in lq["cdu_sweep"])
    k_rows = "".join(
        f"<tr><td>{q['k3']:.0f}</td><td>{q['head_loss_m']:.4f}</td><td>{q['imbalance_ratio']:.4f}</td>"
        f"<td>{q['max_deviation'] * 100:.2f}</td></tr>" for q in lq["k_sweep"])
    net_rows = "".join(
        f"<tr><td>{q['reynolds']:,.0f}</td><td>{q['nu_dittus_boelter']:.2f}</td><td>{q['nu_gnielinski']:.2f}</td>"
        f"<td>{q['nu_gnielinski'] / q['nu_dittus_boelter']:.4f}</td><td>{q['base_c_dittus_boelter']:.3f}</td>"
        f"<td>{q['base_c_gnielinski']:.3f}</td></tr>" for q in net["correlation_sweep"])
    nv = n["inputs"]["vessel"]

    def natick_rows(key, label, rows):
        return "".join(
            f"<tr><td>{x:g} {label}</td><td>{q['ua_hull_w_k']:.2f}</td><td>{q['t_cold_aisle_c']:.3f}</td>"
            f"<td>{q['t_hot_aisle_c']:.3f}</td><td>{q['q_hull_w'] / 1e3:.3f}</td><td>{q['hull_share'] * 100:.3f}</td>"
            f"<td>{q['discharge_rise_k']:.4f}</td></tr>" for x, q in zip(nat["inputs"][key], rows))
    nat_head = ("<thead><tr><th>Case</th><th>UA hull [W/K]</th><th>Cold aisle [C]</th><th>Hot aisle [C]</th>"
                "<th>Hull heat [kW]</th><th>Hull share [%]</th><th>Discharge rise [K]</th></tr></thead>")
    h_rows = natick_rows("sweep_h_internal", "W/(m&sup2; K)", nat["h_internal_sweep"])
    u_rows = natick_rows("sweep_current_m_s", "m/s", nat["current_sweep"])
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    inlet_rows = "".join(
        f"<tr><td>{t:.1f}</td><td>{esc(c)}</td></tr>" for t, c in zip(i["inlets_c"], w["classes"]))
    source_rows = "".join(
        f"<tr><td>{esc(n)}</td><td>{s['heat_kw']:.3f}</td><td>{s['generator_loss_kw']:.3f}</td>"
        f"<td>{s['combustion_kg_s']:.4f}</td></tr>" for n, s in v["per_source"].items())
    sweep_rows = "".join(
        f"<tr><td>{p['liquid_fraction']:.2f}</td><td>{p['rack_air_kw']:.3f}</td><td>{p['rack_kg_s']:.4f}</td>"
        f"<td>{p['rack_m3_s']:.4f}</td><td>{p['return_c_hand']:.3f}</td></tr>" for p in data["liquid_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Thermal module report: data-centre air side, engine-room ventilation, subsea vessel, resistance networks, liquid cooling and cold plates</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Thermal module report: data-centre air side, engine-room ventilation, subsea vessel, resistance networks, liquid cooling and cold plates</h1>
<p>Rack air flow, Rack Cooling Index, Return Temperature Index, ISO 8861 engine-room ventilation air, the steady heat balance of a subsea data-centre vessel steady resistance networks with duct and plate convection, and liquid-cooling loops; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic pod (10 racks of 40 kW, all heat to air, 15 K rack rise, 20 C supply, supply ratio 1.1) each rack needs {r['rack_kg_s']:.4f} kg/s ({r['rack_m3_s']:.4f} m&sup3;/s) of air. The mixed return is {r['return_c_hand']:.3f} C and the RTI is {r['rti_hand_pct']:.3f} %, which indicates bypass air [H]. Six synthetic inlets give RCI<sub>HI</sub> {w['rci_hi_pct']:.3f} % and RCI<sub>LO</sub> {w['rci_lo_pct']:.3f} %; both are below the 90 % that the module docstring calls poor [H, S]. For the module's generic engine room the ISO 8861 supply air is {v['q_total_m3s']:.3f} m&sup3;/s, governed by {esc(v['governing'])} [H]. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: <code>rci</code> counted a NaN inlet reading as inside the recommended range, so four NaN readings scored RCI<sub>HI</sub> = RCI<sub>LO</sub> = 100 %. A missing sensor therefore read as a compliant room. Non-finite inlets are now refused. Four further findings are recorded in section 8.</p>
<p>Revision B adds <code>natick</code>. The <a href="https://www.microsoft.com/en-us/research/project/natick/facts-and-figures/">Project Natick facts</a> give 240 kW of electrical power. The IT-only load is not established. With 240 kW of assumed server heat and the other model assumptions (10 C sea, 12 K server rise, rack heat exchanger effectiveness 0.80, internal h 3 W/(m&sup2; K), 0.5 m/s current), the cold aisle is {n['t_cold_aisle_c']:.3f} C and the hull carries {n['hull_share'] * 100:.3f} % of the heat; the rack heat exchangers carry the rest [H, S]. The values agree with hand arithmetic and an independent quadrature of the end-cap area to a relative tolerance of 1e-9 [T]. This is not a validation against the 12 C cold aisle reported at deployment (<a href="https://www.datacenterknowledge.com/hyperscalers/why-microsoft-thinks-underwater-data-centers-may-cost-less">Data Center Knowledge, June 2018</a>): seven of the inputs (server rise, heat exchanger effectiveness, seawater flow, wall thickness, cap shape, internal h and current) are assumptions, and the 10 C sea and the steel conductivity are not published either. The code review found that <code>natick</code> accepted impossible inputs; an effectiveness of 1.5 gave a cold aisle of 5.98 C, below the 10 C sea. These inputs are now refused, and so are inputs for which the lumped hull path would cool the gas below the sea, such as an effectiveness of 1.0 (F6).</p>
<p>Revision C adds <code>lumped_network</code>. For the synthetic air duct and fin array of the module README (Re 20,000, Pr 0.70, 10 fins of k 200 W/(m K), 100 W), Dittus-Boelter gives h = {net['h_w_m2k']:.2f} W/(m&sup2; K), the fin array {net['sink_r_k_w']:.5f} K/W and a base {net['base_c'] - ni['ambient_c']:.3f} K above the 25 C bulk air [H, S]. The values agree with hand arithmetic to a relative tolerance of 1e-12 [T]. Gnielinski gives a Nusselt number {(1 - net['correlation_sweep'][1]['nu_gnielinski'] / net['correlation_sweep'][1]['nu_dittus_boelter']) * 100:.1f} % lower at the same Re, so the choice of correlation raises the base temperature by {net['correlation_sweep'][1]['base_c_gnielinski'] - net['correlation_sweep'][1]['base_c_dittus_boelter']:.3f} K (Table 9). The code review found that <code>lumped_network</code> read a boolean as a number and could return an infinite result from finite inputs; both are now refused (F9).</p>
<p>Revision D adds <code>liquid_cooling</code>. A synthetic 40 kW rack loop with a 10 K rise (30 to 40 C, c<sub>p</sub> 4180 J/(kg K), 1000 kg/m&sup3;) needs {lq['coolant']['mass_flow_kg_s']:.4f} kg/s ({lq['coolant']['volume_flow_lpm']:.2f} L/min). A counterflow CDU with facility water from 24 to 32 C has an LMTD of {lq['cdu']['lmtd_k']:.3f} K and needs UA = {lq['cdu']['ua_w_k']:,.1f} W/K at a {lq['cdu']['approach_k']:.1f} K approach; the same temperatures in parallel flow are refused. Three branches with loss coefficients 2, 4 and 8 share {lq['split']['head_loss_m']:.4f} m of head, and the largest branch carries {lq['split']['imbalance_ratio']:.4f} times the flow of the smallest [H]. The values agree with hand arithmetic to a relative tolerance of 1e-12 [T]. The code review found that <code>liquid_cooling</code> returned non-finite results from finite inputs; these are now refused (F10).</p>
<p>Revision E adds <code>cold_plate</code>. For the module's default bare die (700 W, 26 &times; 31 mm, 40 copper channels of 0.6 &times; 3.0 mm under a 50 mm plate, water at 1.5 L/min and 30 C) the channel flow is laminar at Re {cf['re']:.1f}, the mean channel h is {ch['h_w_m2k']:,.1f} W/(m&sup2; K), and the junction is {cs['t_junction_avg_c']:.3f} C on average and {cs['t_junction_max_c']:.3f} C at the die centre, with a {cs['dp_pa']:.1f} Pa pressure drop [H, S]. The TIM (0.10 mm at 5 W/(m K)) is the largest single resistance, {cr['tim'] / cr['junction_to_inlet'] * 100:.1f} % of R<sub>ja</sub>. The values agree with hand arithmetic from the published forms to a relative tolerance of 1e-12 [T]. The code review found that <code>cold_plate</code> accepted impossible inputs; a source larger than the plate gave a complex spreading resistance. These are now refused (F12).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds hand calculations behind the heat-transfer CFD cases: data-centre air side (<code>datacenter</code>), ISO 8861 engine-room ventilation (<code>iso8861</code>), a cold-plate resistance network, liquid cooling, a lumped resistance network and a subsea data-centre vessel [S]. This report covers the public names of all six modules, <code>datacenter</code>, <code>iso8861</code>, <code>natick</code>, <code>lumped_network</code>, <code>liquid_cooling</code> and <code>cold_plate</code>, worked examples for each and sweeps of liquid-cooling share, internal convection, current, duct Reynolds number, facility water temperature, branch loss coefficient and cold-plate coolant flow.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The code values are module constants with the source the module docstring names [S]. Their editions and clause numbers have not been checked against publisher copies and are stated as the module gives them.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Pod: racks; kW per rack; liquid share</td><td>10; 40; 0</td><td>-; kW; -</td><td>[H]</td></tr>
<tr><td>Rack rise; supply; supply ratio</td><td>15; 20; 1.1</td><td>K; C; -</td><td>[H]</td></tr>
<tr><td>Air cp; density (data centre)</td><td>1006; 1.19</td><td>J/(kg K); kg/m&sup3;</td><td>[S] module constants</td></tr>
<tr><td>Inlets</td><td>{', '.join(f'{t:.0f}' for t in i['inlets_c'])}</td><td>C</td><td>[H]</td></tr>
<tr><td>Recommended; A1 allowable; A2 allowable inlet</td><td>18 to 27; 15 to 32; 10 to 35</td><td>C</td><td>[S] ASHRAE TC 9.9 Thermal Guidelines, 5th ed., as the module docstring states</td></tr>
<tr><td>RCI and RTI definitions</td><td>-</td><td>-</td><td>[S] Herrlin, ASHRAE Transactions 111(2), 2005, and Herrlin 2007, as the module docstring states</td></tr>
<tr><td>ISO 8861 air density; cp; design rise; outside air</td><td>1.13; 1.01; 12.5; 35</td><td>kg/m&sup3;; kJ/(kg K); K; C</td><td>[S] ISO 8861:1998 design basis, as the module docstring states</td></tr>
<tr><td>Combustion air, two-stroke; four-stroke</td><td>0.0023; 0.0020</td><td>kg/(kW s)</td><td>[S] ISO 8861:1998 default without maker data, as the module docstring states</td></tr>
<tr><td>Engine room: main engine; gensets; alternator efficiency</td><td>9,000 kW; 2 x 1,000 kWe; 0.96</td><td>-</td><td>[S] <code>typical_engine_room</code>, stated assumptions</td></tr>
<tr><td>Radiated heat: main engine; genset diesel</td><td>1.2 % of MCR; 3.0 % of output</td><td>-</td><td>[S] <code>typical_engine_room</code>, stated assumptions, not maker data</td></tr>
<tr><td>Vessel length; diameter; assumed server heat</td><td>{nv['length']:.1f}; {nv['diameter']:.1f}; {n['inputs']['q_it_w'] / 1e3:.0f}</td><td>m; m; kW</td><td>[S] Project Natick Phase 2 dimensions. [H] All electrical power is assumed to become server heat.</td></tr>
<tr><td>Sea temperature</td><td>{n['inputs']['t_sw_c']:.1f}</td><td>C</td><td>[S] module default</td></tr>
<tr><td>Cap depth; wall; steel k</td><td>{nv['cap_length']:.1f}; {nv['wall_t'] * 1e3:.3f}; 45</td><td>m; mm; W/(m K)</td><td>[S] stated assumptions of the module</td></tr>
<tr><td>Server rise; HX effectiveness; seawater rise</td><td>{n['inputs']['server_rise_k']:.1f}; {n['inputs']['hx_effectiveness']:.2f}; {n['inputs']['sw_rise_k_design']:.1f}</td><td>K; -; K</td><td>[S] stated assumptions of the module</td></tr>
<tr><td>Internal h; current</td><td>{n['inputs']['h_internal']:.1f}; {n['inputs']['current_m_s']:.2f}</td><td>W/(m&sup2; K); m/s</td><td>[S] stated assumptions of the module</td></tr>
<tr><td>Seawater rho; cp; mu; k; nitrogen cp</td><td>1027; 3990; 1.39e-3; 0.58; 1040</td><td>kg/m&sup3;; J/(kg K); Pa s; W/(m K); J/(kg K)</td><td>[S] module constants, about 10 C and 35 g/kg</td></tr>
<tr><td>Local Nusselt number, uniform flux</td><td>0.0308 Re<sub>x</sub><sup>0.8</sup> Pr<sup>1/3</sup></td><td>-</td><td>[S] Incropera, Eq. 7.46, as the module docstring states; edition not named in the module</td></tr>
<tr><td>Duct width; height; length</td><td>{ni['duct_w'] * 1e3:.0f}; {ni['duct_h'] * 1e3:.0f}; {ni['duct_length'] * 1e3:.0f}</td><td>mm</td><td>[H] module README example</td></tr>
<tr><td>Duct Re; Pr; air k</td><td>{ni['reynolds']:,.0f}; {ni['prandtl']:.2f}; {ni['k_air']:.3f}</td><td>-; -; W/(m K)</td><td>[H] module README example</td></tr>
<tr><td>Fins: count; height; width; thickness; k</td><td>{ni['fin_count']}; {ni['fin_height'] * 1e3:.0f}; {ni['fin_width'] * 1e3:.0f}; {ni['fin_thickness'] * 1e3:.3f}; {ni['k_fin']:.0f}</td><td>-; mm; mm; mm; W/(m K)</td><td>[H] module README example</td></tr>
<tr><td>Exposed base area; heat; bulk air; junction-to-base resistance</td><td>{ni['exposed_base_area']:.3f}; {ni['heat_w']:.0f}; {ni['ambient_c']:.0f}; {ni['junction_r']:.2f}</td><td>m&sup2;; W; C; K/W</td><td>[H] module README example</td></tr>
<tr><td>Dittus-Boelter, Gnielinski, flat-plate correlations and their ranges</td><td>-</td><td>-</td><td>[S] <i>Fundamentals of Heat and Mass Transfer</i>, 7th ed., ch. 3, 7 and 8; plate Eq. 7.38 and Table 7.7, as the module docstring states; not checked against the publisher here</td></tr>
<tr><td>Rack loop: heat; supply; return; cp; density</td><td>{li['heat_w'] / 1e3:.0f}; {li['supply_c']:.0f}; {li['return_c']:.0f}; {li['cp_j_kgk']:.0f}; {li['density_kg_m3']:.0f}</td><td>kW; C; C; J/(kg K); kg/m&sup3;</td><td>[H] synthetic round values; the module takes fluid properties from the caller</td></tr>
<tr><td>Facility water: inlet; rise</td><td>{li['facility_in_c']:.0f}; {li['facility_rise_k']:.0f}</td><td>C; K</td><td>[H]</td></tr>
<tr><td>Branch length; diameter; Darcy f; K of the three branches; pump efficiency</td><td>{li['branch_length_m']:.1f}; {li['branch_diameter_m'] * 1e3:.0f}; {li['friction_factor']:.2f}; {', '.join(f'{k:.0f}' for k in li['branch_k'])}; {li['pump_efficiency']:.1f}</td><td>m; mm; -; -; -</td><td>[H]</td></tr>
<tr><td>Standard gravity</td><td>9.80665</td><td>m/s&sup2;</td><td>[S] module constant</td></tr>
<tr><td>Cold plate: power; flow; inlet</td><td>{cw['inputs']['power_w']:.0f}; {cw['inputs']['flow_lpm']:.1f}; {cw['inputs']['t_in_c']:.0f}</td><td>W; L/min; C</td><td>[S] <code>ColdPlate</code> defaults, not a product</td></tr>
<tr><td>Die length; width; thickness; TIM; base</td><td>{'; '.join(f'{x:.3f}' for x in cw['inputs']['die_mm'])}; {cw['inputs']['tim_mm']:.3f}; {cw['inputs']['base_mm']:.3f}</td><td>mm</td><td>[S] <code>ColdPlate</code> defaults</td></tr>
<tr><td>Fin height; channel width; fin thickness; channels; plate length; plate width</td><td>{cw['inputs']['fin_h_mm']:.3f}; {cw['inputs']['channel_w_mm']:.3f}; {cw['inputs']['fin_t_mm']:.3f}; {cw['inputs']['n_channels']}; {cw['inputs']['plate_mm'][0]:.0f}; {cw['inputs']['plate_mm'][1]:.0f}</td><td>mm; mm; mm; -; mm; mm</td><td>[S] <code>ColdPlate</code> defaults; plate width = channels &times; pitch</td></tr>
<tr><td>k of silicon; TIM; copper</td><td>{cw['inputs']['k_si']:.0f}; {cw['inputs']['k_tim']:.0f}; {cw['inputs']['k_cu']:.0f}</td><td>W/(m K)</td><td>[S] <code>ColdPlate</code> defaults</td></tr>
<tr><td>Water rho; cp; mu; k</td><td>{cw['inputs']['water']['rho']:.0f}; {cw['inputs']['water']['cp']:.0f}; {cw['inputs']['water']['mu']:.1e}; {cw['inputs']['water']['k']:.2f}</td><td>kg/m&sup3;; J/(kg K); Pa s; W/(m K)</td><td>[S] <code>ColdPlate</code> defaults; the module does not state their temperature</td></tr>
<tr><td>Rectangular-duct fRe, K(&infin;) and Nu<sub>H1</sub> fits</td><td>-</td><td>-</td><td>[S] Shah and London, <i>Laminar Flow Forced Convection in Ducts</i> (1978), as the module docstring states; not checked against the publisher here</td></tr>
<tr><td>Thermal entrance; spreading resistance</td><td>-</td><td>-</td><td>[S] Hausen mean-Nusselt form; Lee, Song, Au and Moran, ASME/JSME Thermal Engineering Conference (1995), as the module docstring states; not checked against the publisher here</td></tr>
<tr><td>LMTD and UA = Q/LMTD</td><td>-</td><td>-</td><td>[S] <i>Fundamentals of Heat and Mass Transfer</i>, 7th ed., ch. 11, as the module docstring states; not checked against the publisher here</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Rack air: m = P (1 - liquid share) / (c<sub>p</sub> &Delta;T). Supply air = racks &times; m &times; supply ratio; mixed return T<sub>s</sub> + racks &times; P<sub>air</sub> / (m<sub>supply</sub> c<sub>p</sub>); RTI = (T<sub>return</sub> - T<sub>supply</sub>) / &Delta;T<sub>equipment</sub> &times; 100 %. RCI<sub>HI</sub> = [1 - &Sigma;(T<sub>x</sub> - T<sub>max,rec</sub>) / (n (T<sub>max,all</sub> - T<sub>max,rec</sub>))] &times; 100 % over inlets above the recommended maximum; RCI<sub>LO</sub> likewise below the minimum. ISO 8861: q<sub>c</sub> = &Sigma; P m<sub>ad</sub> / &rho;; q<sub>h</sub> = max(&Sigma;&Phi; / (&rho; c &Delta;T) - [0.4 (q<sub>dp</sub> + q<sub>dg</sub>) + q<sub>b</sub>], 0); q = max(q<sub>c</sub> + q<sub>h</sub>, 1.5 q<sub>c</sub>); generator loss P<sub>el</sub> (1 - &eta;) / &eta; [S].</p>
<p>Subsea vessel: hull area = cylinder 2&pi;R(L - 2a) + two half oblate spheroids, each &pi;b&sup2;(1 + (1 - e&sup2;)/e &middot; atanh e) with e = &radic;(1 - a&sup2;/b&sup2;). External h<sub>mean</sub> = 1.2 h(L), with Nu<sub>x</sub> = 0.0308 Re<sub>x</sub><sup>0.8</sup> Pr<sup>1/3</sup>. UA = 1 / [1/(h<sub>i</sub>A) + t/(kA) + 1/(h<sub>o</sub>A)]. Gas capacity C<sub>g</sub> = Q / &Delta;T<sub>server</sub>; seawater capacity C<sub>sw</sub> = Q / &Delta;T<sub>sw,design</sub>. The balance Q = &epsilon; C<sub>min</sub> (T<sub>hot</sub> - T<sub>sw</sub>) + UA ((T<sub>ca</sub> + T<sub>hot</sub>)/2 - T<sub>sw</sub>) with T<sub>hot</sub> = T<sub>ca</sub> + Q/C<sub>g</sub> is linear in T<sub>ca</sub> and is solved directly [S].</p>
<p>Resistance network: R<sub>series</sub> = &Sigma;R<sub>i</sub>; R<sub>parallel</sub> = 1/&Sigma;(1/R<sub>i</sub>); plane wall L/(kA); cylinder ln(r<sub>o</sub>/r<sub>i</sub>)/(2&pi;kL). Fin &eta; = tanh(mH)/(mH) with m = &radic;(hP/(kA<sub>c</sub>)), P = 2(w + t), A<sub>c</sub> = wt; array R = 1/[h(A<sub>b</sub> + N&eta;PH)]; node T = T<sub>&infin;</sub> + QR. Dittus-Boelter Nu = 0.023 Re<sup>0.8</sup> Pr<sup>n</sup>, n = 0.4 heating; Gnielinski Nu = (f/8)(Re - 1000)Pr / [1 + 12.7 &radic;(f/8)(Pr<sup>2/3</sup> - 1)], f = (0.790 ln Re - 1.64)<sup>-2</sup>; h = Nu k/D<sub>h</sub> [S].</p>
<p>Liquid cooling: m = Q / (c<sub>p</sub> &Delta;T); LMTD = (&Delta;T<sub>1</sub> - &Delta;T<sub>2</sub>) / ln(&Delta;T<sub>1</sub>/&Delta;T<sub>2</sub>), with the end differences of counterflow or parallel flow, and UA = Q / LMTD; approach = T<sub>hot,out</sub> - T<sub>cold,in</sub>. Branch r = (fL/D + &Sigma;K) 8 / (g&pi;&sup2;D<sup>4</sup>), so h = rQ&sup2;; parallel branches share h, Q<sub>i</sub> = Q r<sub>i</sub><sup>-1/2</sup> / &Sigma;r<sub>j</sub><sup>-1/2</sup> and h = (Q / &Sigma;r<sub>j</sub><sup>-1/2</sup>)&sup2;. Pump hydraulic power &rho;gQH, shaft power &rho;gQH/&eta; [S].</p>
<p>Cold plate: &alpha; = w/h folded to &le; 1; fRe = 24(1 - 1.3553&alpha; + 1.9467&alpha;&sup2; - 1.7012&alpha;&sup3; + 0.9564&alpha;<sup>4</sup> - 0.2537&alpha;<sup>5</sup>); K(&infin;) = 0.6796 + 1.2197&alpha; + 3.3089&alpha;&sup2; - 9.5921&alpha;&sup3; + 8.9089&alpha;<sup>4</sup> - 2.9959&alpha;<sup>5</sup>; Nu<sub>H1</sub> = 8.235(1 - 2.0421&alpha; + 3.0853&alpha;&sup2; - 2.4765&alpha;&sup3; + 1.0578&alpha;<sup>4</sup> - 0.1861&alpha;<sup>5</sup>). &Delta;p = (4 fRe/Re &middot; L/D<sub>h</sub> + K(&infin;)) &rho;v&sup2;/2. Gz = D<sub>h</sub> Re Pr / L; Nu<sub>m</sub> = Nu<sub>H1</sub> + 0.0668 Gz / (1 + 0.04 Gz<sup>2/3</sup>). Fin &eta; = tanh(mH)/(mH), m = &radic;(2h/(k t<sub>fin</sub>)); footprint h<sub>eff</sub> = h (2H&eta; + w) / pitch. Spreading (Lee et al.): &epsilon; = a/b, &tau; = t/b, Bi = h<sub>eff</sub> b / k, &lambda; = &pi; + 1/(&radic;&pi; &epsilon;), &Phi; = (tanh &lambda;&tau; + &lambda;/Bi) / (1 + (&lambda;/Bi) tanh &lambda;&tau;), &psi;<sub>avg</sub> = &frac12;(1 - &epsilon;)<sup>3/2</sup>&Phi;, &psi;<sub>max</sub> = (1 - &epsilon;)&Phi;/&radic;&pi;, R = &psi;/(&radic;&pi; k a). R<sub>ja</sub> = R<sub>die</sub> + R<sub>TIM</sub> + R<sub>base,1D</sub> + R<sub>spread</sub> + 1/(h<sub>eff</sub>A<sub>plate</sub>) + 1/(2 m c<sub>p</sub>) [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>datacenter</code>, <code>iso8861</code>, <code>natick</code>, <code>lumped_network</code>, <code>liquid_cooling</code> and <code>cold_plate</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Pod: m = 40,000 / (1006 &times; 15) = 40,000 / 15,090 = {r['rack_kg_s']:.4f} kg/s per rack, {r['rack_m3_s']:.4f} m&sup3;/s at 1.19 kg/m&sup3;. Supply 10 &times; 2.6508 &times; 1.1 = {r['supply_kg_s']:.4f} kg/s; return 20 + 15 / 1.1 = {r['return_c_hand']:.3f} C; RTI (15 / 1.1) / 15 = 1 / 1.1 = {r['rti_hand_pct']:.3f} % [H].</p>
<p>RCI: inlets above 27 C exceed by 1 and 3 K, sum 4 K; RCI<sub>HI</sub> = (1 - 4 / (6 &times; 5)) &times; 100 = {w['rci_hi_pct']:.3f} %. The 16 C inlet is 2 K below 18 C; RCI<sub>LO</sub> = (1 - 2 / (6 &times; 3)) &times; 100 = {w['rci_lo_pct']:.3f} % [H].</p>
<table><thead><tr><th>Inlet [C]</th><th>Class</th></tr></thead><tbody>{inlet_rows}</tbody></table>
<p class="caption">Table 4. Inlet classes from the public API.</p>
<p>Engine room: main engine radiated 0.012 &times; 9,000 = 108.000 kW, combustion 9,000 &times; 0.0023 = 20.700 kg/s. Each genset engine is 1,000 / 0.96 = 1,041.667 kW: radiated 31.250 kW, alternator loss 1,000 &times; 0.04 / 0.96 = 41.667 kW, combustion 2.0833 kg/s. Heat {v['heat_kw']:.3f} kW; q<sub>c</sub> = 24.8667 / 1.13 = {v['q_combustion_m3s']:.3f} m&sup3;/s; gross heat air 253.833 / (1.13 &times; 1.01 &times; 12.5) = {v['q_heat_gross_m3s']:.3f} m&sup3;/s; deduction 0.4 &times; 24.8667 / 1.13 = {v['q_heat_deduction_m3s']:.3f} m&sup3;/s; q<sub>h</sub> = {v['q_heat_m3s']:.3f} m&sup3;/s. q<sub>c</sub> + q<sub>h</sub> = 30.996 m&sup3;/s is below 1.5 q<sub>c</sub> = {v['q_total_m3s']:.3f} m&sup3;/s, which governs [H].</p>
<table><thead><tr><th>Source</th><th>Heat [kW]</th><th>Generator loss [kW]</th><th>Combustion air [kg/s]</th></tr></thead><tbody>{source_rows}</tbody></table>
<p class="caption">Table 5. ISO 8861 heat sources of <code>typical_engine_room</code> from the public API.</p>
<p>Subsea vessel: cylinder 2&pi; &times; 1.4 &times; 10.2 = 89.724 m&sup2;; each cap (a = 1.0, b = 1.4 m, e = 0.69985) {nat['cap_area_m2']:.4f} m&sup2;; hull {nv['area_m2']:.3f} m&sup2;. Re = 0.5 &times; 12.2 &times; 1027 / 1.39e-3 = 4.5070e6, Pr = 1.39e-3 &times; 3990 / 0.58 = 9.5622, h<sub>o</sub> = {n['h_external']:.2f} W/(m&sup2; K). Resistances per unit area: 1/3 = 0.33333, 0.025/45 = 0.00056 and 1/{n['h_external']:.1f} = 0.00127 m&sup2; K/W, so internal convection governs and UA = {n['ua_hull_w_k']:.2f} W/K. C<sub>g</sub> = 240,000 / 12 = 20,000 W/K is C<sub>min</sub> (C<sub>sw</sub> = 240,000 W/K). T<sub>ca</sub> = 10 + (240,000 - 16,000 &times; 12 - UA &times; 6) / (16,000 + UA) = {n['t_cold_aisle_c']:.3f} C; T<sub>hot</sub> = {n['t_hot_aisle_c']:.3f} C; hull heat {n['q_hull_w'] / 1e3:.3f} kW; seawater discharge rise {n['discharge_rise_k']:.4f} K [H]. The test also integrates the cap area as a surface of revolution by the midpoint rule, which does not use the closed form, and checks that hull and rack heat exchanger together carry 240 kW [T].</p>
<p>Duct and fin array: D<sub>h</sub> = 4 &times; (0.005 &times; 0.025) / (2 &times; 0.030) = {net['hydraulic_diameter_m'] * 1e3:.4f} mm, L/D<sub>h</sub> = 24. Nu = 0.023 &times; 20,000<sup>0.8</sup> &times; 0.70<sup>0.4</sup> = {net['nusselt']:.2f}; h = Nu &times; 0.026 / D<sub>h</sub> = {net['h_w_m2k']:.2f} W/(m&sup2; K). Fin: P = 0.402 m, A<sub>c</sub> = 2.0e-4 m&sup2;, transverse Biot 171.69 &times; 2.0e-4 / (200 &times; 0.402) = 4.3e-4, mH = 1.0385, &eta; = {net['fin_efficiency']:.4f}. Effective area 0.011 + 10 &times; {net['fin_efficiency']:.4f} &times; 0.01005 = 0.08622 m&sup2;; R = 1 / ({net['h_w_m2k']:.2f} &times; 0.08622) = {net['sink_r_k_w']:.5f} K/W. Base 25 + 100 &times; R = {net['base_c']:.3f} C; with the 0.20 K/W junction-to-base resistance in series, junction {net['junction_c']:.3f} C [H]. The base is referred to bulk air; a comparison against inlet temperature also includes downstream warming of the air.</p>
<p>Liquid loop: m = 40,000 / (4180 &times; 10) = {lq['coolant']['mass_flow_kg_s']:.6f} kg/s, {lq['coolant']['volume_flow_m3_s'] * 1e3:.6f} L/s = {lq['coolant']['volume_flow_lpm']:.3f} L/min. CDU counterflow, hot 40 to 30 C, cold 24 to 32 C: end differences 40 - 32 = 8 K and 30 - 24 = 6 K; LMTD = 2 / ln(8/6) = 2 / 0.287682 = {lq['cdu']['lmtd_k']:.4f} K; UA = 40,000 / {lq['cdu']['lmtd_k']:.4f} = {lq['cdu']['ua_w_k']:.2f} W/K; approach 30 - 24 = {lq['cdu']['approach_k']:.1f} K. In parallel flow the outlet end difference is 30 - 32 = -2 K, which is refused [H].</p>
<p>Manifold: fL/D = 0.03 &times; 2 / 0.02 = 3; g&pi;&sup2;D<sup>4</sup> = 9.80665 &times; 9.869604 &times; 1.6e-7 = 1.548572e-5; r = (3 + K) &times; 8 / 1.548572e-5 = {', '.join(f'{x:,.0f}' for x in lq['resistances_s2_m5'])} s&sup2;/m<sup>5</sup> for K = 2, 4, 8. &Sigma;r<sup>-1/2</sup> = {sum(x ** -0.5 for x in lq['resistances_s2_m5']):.6e}; h = ({lq['coolant']['volume_flow_m3_s']:.6e} / {sum(x ** -0.5 for x in lq['resistances_s2_m5']):.6e})&sup2; = {lq['split']['head_loss_m']:.4f} m; flows {', '.join(f'{x * 6e4:.3f}' for x in lq['split']['branch_flows_m3_s'])} L/min; max/min = &radic;(11/5) = {lq['split']['imbalance_ratio']:.4f}. Pump at that head: 1000 &times; 9.80665 &times; {lq['coolant']['volume_flow_m3_s']:.6e} &times; {lq['split']['head_loss_m']:.4f} = {lq['pump']['hydraulic_power_w']:.3f} W hydraulic, {lq['pump']['shaft_power_w']:.3f} W shaft at &eta; 0.5. The head covers the branches only; headers, the cold plates and the CDU are not modelled [H].</p>
<p>Cold plate: &alpha; = 0.6/3.0 = 0.2; D<sub>h</sub> = 4 &times; 1.8 / 7.2 = {cf['dh_mm']:.3f} mm; v = 2.5e-5 / (40 &times; 1.8e-6) = {cf['v_m_s']:.6f} m/s; Re = 995 &times; v &times; 0.001 / 7.5e-4 = {cf['re']:.3f}; Pr = {cf['pr']:.4f}. fRe = {cf['fRe']:.4f}; &Delta;p = {cf['dp_fully_developed_pa']:.2f} Pa fully developed plus the K(&infin;) entry term, {cf['dp_with_entry_pa']:.2f} Pa. Nu<sub>H1</sub> = {ch['nu_fd_h1']:.4f}; Gz = {cf['graetz']:.3f}; Nu<sub>m</sub> = {ch['nu_mean_hausen']:.4f}; h = {ch['h_w_m2k']:,.2f} W/(m&sup2; K). Fin &eta; = {ch['fin_eff']:.4f}; h<sub>eff</sub> = h (6.0 &eta; + 0.6) / 1.0 = {ch['h_eff_footprint_w_m2k']:,.1f} W/(m&sup2; K) over the plate. Resistances [K/W]: die {cr['die']:.6f}, TIM {cr['tim']:.6f}, base 1-D {cr['base_1d']:.6f}, spreading {cr['spreading_avg']:.6f} (centre {cr['spreading_max']:.6f}), convection {cr['convection']:.6f}, half caloric {cr['caloric_half']:.6f}; R<sub>ja</sub> = {cr['junction_to_inlet']:.6f}. Junction 30 + 700 &times; R<sub>ja</sub> = {cs['t_junction_avg_c']:.3f} C; at the die centre {cs['t_junction_max_c']:.3f} C; outlet {cs['t_out_c']:.3f} C [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/thermal/test_thermal_hand_calcs.py</code> asserts the rack flow, RCI, RTI, classes and the ISO 8861 flows by hand, and the F1 refusal. <code>tests/thermal/test_lumped_network_inputs_7116.py</code> asserts the F9 refusals and <code>tests/thermal/test_liquid_cooling_inputs_7116.py</code> the F10 refusals and <code>tests/thermal/test_cold_plate_inputs_7116.py</code> the F12 refusals. <code>tests/reporting/test_thermal_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on synthetic inputs and module constants; no measured room data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Liquid share [-]</th><th>Air heat [kW]</th><th>Air flow [kg/s]</th><th>Air flow [m&sup3;/s]</th><th>Return [C]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Air side of one 100 kW rack against the share of heat taken by direct liquid cooling (15 K rise, 20 C supply, supply ratio 1.1).</p>
<table>{nat_head}<tbody>{h_rows}</tbody></table>
<p class="caption">Table 7. Subsea vessel against internal hull-side convection coefficient; other inputs as the worked example.</p>
<table>{nat_head}<tbody>{u_rows}</tbody></table>
<p class="caption">Table 8. Subsea vessel against near-bed current; other inputs as the worked example.</p>
<table><thead><tr><th>Re [-]</th><th>Nu, Dittus-Boelter</th><th>Nu, Gnielinski</th><th>Ratio G/DB</th><th>Base, Dittus-Boelter [C]</th><th>Base, Gnielinski [C]</th></tr></thead><tbody>{net_rows}</tbody></table>
<p class="caption">Table 9. Duct Nusselt number and fin-array base temperature from the two smooth-duct correlations against Reynolds number; other inputs as the worked example.</p>
<table><thead><tr><th>Facility inlet [C]</th><th>Approach [K]</th><th>LMTD [K]</th><th>Required UA [W/K]</th></tr></thead><tbody>{cdu_rows}</tbody></table>
<p class="caption">Table 10. CDU counterflow exchanger for the 40 kW loop (hot 40 to 30 C) against facility water inlet temperature, with an 8 K facility rise.</p>
<table><thead><tr><th>K of branch 3 [-]</th><th>Shared head [m]</th><th>Max/min flow [-]</th><th>Max deviation from mean [%]</th></tr></thead><tbody>{k_rows}</tbody></table>
<p class="caption">Table 11. Three-branch manifold for the 40 kW loop against the loss coefficient of the third branch (branches 1 and 2 at K = 2 and 4).</p>
<table><thead><tr><th>Flow [L/min]</th><th>Re [-]</th><th>h [W/(m&sup2; K)]</th><th>R<sub>ja</sub> [K/W]</th><th>Junction, centre [C]</th><th>Outlet [C]</th><th>&Delta;p [Pa]</th></tr></thead><tbody>{cp_rows}</tbody></table>
<p class="caption">Table 12. Default 700 W cold plate against coolant flow; other inputs as the worked example.</p>
<p>From {cpd['flow_sweep'][0]['flow_lpm']:.1f} to {cpd['flow_sweep'][-1]['flow_lpm']:.1f} L/min the centre junction falls from {cpd['flow_sweep'][0]['t_junction_max_c']:.3f} to {cpd['flow_sweep'][-1]['t_junction_max_c']:.3f} C while the pressure drop rises from {cpd['flow_sweep'][0]['dp_pa']:,.1f} to {cpd['flow_sweep'][-1]['dp_pa']:,.1f} Pa. The die, TIM and 1-D base resistances do not depend on the flow, so a sixfold flow lowers R<sub>ja</sub> by only {(1 - cpd['flow_sweep'][-1]['r_ja_k_w'] / cpd['flow_sweep'][0]['r_ja_k_w']) * 100:.1f} % (Table 12). The whole range stays laminar (Re below {cpd['flow_sweep'][-1]['re']:.0f}).</p>
<p>Gnielinski gives a Nusselt number 5.7 % (Re 10,000) to 10.4 % (Re 100,000) below Dittus-Boelter at Pr 0.70, which raises the base temperature by 0.20 to 0.55 K for this 100 W sink. Neither correlation is a measurement; the spread is a model-form uncertainty for the comparison with CFD, not an error of either function.</p>
<p>Warmer facility water narrows the approach, and the required UA rises faster than the approach falls: from 20 to 28 C the approach falls from 10 to 2 K and the UA rises by a factor of {lq['cdu_sweep'][-1]['ua_w_k'] / lq['cdu_sweep'][0]['ua_w_k']:.2f} (Table 10). A third branch at K = 32 instead of 4 raises the max/min flow ratio from {lq['k_sweep'][0]['imbalance_ratio']:.3f} to {lq['k_sweep'][-1]['imbalance_ratio']:.3f} (Table 11). The split uses a constant friction factor and leaves header losses out, so it is the branch-resistance part of the imbalance only.</p>
<p>Internal convection dominates at 0.33333 m&sup2; K/W. Across the current sweep, steel has the smallest resistance (0.00056 m&sup2; K/W). The external film contributes only 0.00127 m&sup2; K/W at 0.5 m/s, so changes in current have little effect on total resistance. At 10 W/(m&sup2; K) the hull carries {nat['h_internal_sweep'][-1]['hull_share'] * 100:.3f} % of the 240 kW, so the cold aisle depends mainly on the rack heat exchanger effectiveness and the server rise, both assumed.</p>
<p>The air flow falls in proportion to the air share of the heat: at a liquid share of 0.8 a 100 kW rack needs the air of a 20 kW rack. At positive air flow the return temperature stays constant because supply ratio and rack rise are fixed. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>rci([nan, nan, nan, nan])</code> returned (100.0, 100.0): a NaN fails both range comparisons and counted as inside. It now raises <code>{esc(w['f1_nan_inlets'])}</code> [S, T].</li>
<li><b>F2, open.</b> With combustion air ducted to the turbochargers, the module's own energy balance gives a room rise of {v['rise_exhaust_ducted_combustion_k']:.3f} K for the generic engine room, above the {v['rise_design_k']:.1f} K design rise; with room air drawn by the engines it gives {v['rise_mixed_room_air_combustion_k']:.3f} K. The result reports both rises but flags neither [S].</li>
<li><b>F3, open.</b> <code>RowDesign</code> requires positive supply air flow for return temperature and RTI. A fully liquid-cooled row has no air return and raises ValueError for these results. A negative liquid share is still unchecked [S, T].</li>
<li><b>F4, partly fixed.</b> <code>HeatSource</code> checks generator efficiency in (0, 1] and requires combustion demand for powered engines. Negative radiated heat is not refused [S].</li>
<li><b>F5, open.</b> The ASHRAE ranges, the RCI and RTI definitions and the ISO 8861 clause numbers and design values are stated as the module docstrings give them; they are not checked against publisher copies here [S].</li>
<li><b>F6, fixed.</b> <code>natick</code> accepted impossible inputs. An effectiveness of 1.5 gave a cold aisle of 5.98 C below a 10 C sea; a negative cap length gave a positive cap area of 10.049 m&sup2;; a 1.5 m vessel with 1.0 m caps lost hull area through a negative cylinder length; NaN inputs gave NaN temperatures and a zero internal h divided by zero. They now raise <code>{esc(nat['f6_effectiveness_1_5'])}</code> and similar messages [S, T]. The after-merge read found that the check still accepted an effectiveness of 1.0, and that the lumped hull path cools the gas below the sea whenever e C<sub>min</sub>/C<sub>g</sub> + UA/(2 C<sub>g</sub>) &ge; 1: with a 10 C sea, e = 1.0 gave a cold aisle of 9.903 C, a 5 kW load 8.539 C and an internal h of 100 W/(m&sup2; K) 9.695 C. These now raise <code>{esc(nat['f6_effectiveness_1_0'])}</code>; booleans are refused as well [S, T].</li>
<li><b>F7, open.</b> The seawater flow is sized from the design rise with all heat to the rack exchangers, then reused while part of the heat leaves through the hull; the computed discharge rise is therefore slightly below the design rise. The hull path uses the mean gas temperature and a single internal coefficient for the whole hull [S].</li>
<li><b>F8, fixed.</b> <code>wake_mixed_rise</code> checks finite heat and positive finite area and speed [S].</li>
<li><b>F9, fixed.</b> <code>lumped_network</code> read a boolean as a number: <code>plane_wall_resistance(True, 1, 1)</code> gave 1.0 K/W and <code>node_temperature(True, 1, 1)</code> gave 2.0. Finite inputs could also give an infinite result: <code>node_temperature(1e308, 1e308, 10)</code> returned inf and <code>flat_plate_turbulent</code> returned h = inf for k = 1e308 W/(m K) and L = 1e-308 m. Both now raise, for example <code>{esc(net['f9_boolean_thickness'])}</code> [S, T].</li>
<li><b>F10, fixed.</b> <code>liquid_cooling</code> returned non-finite results from finite inputs: <code>coolant_flow(1e308, 20, 30, 1e-3, 1000)</code> gave an infinite mass flow, a supply of -1e308 C and a return of 1e308 C gave an infinite rise and zero flow, <code>cdu_exchanger</code> gave UA = inf for terminal differences near 1e-300 K, <code>pump_power(1e200, 1e200, 1000, 0.7)</code> gave inf W, and <code>branch_resistance</code> gave inf for D = 1e-80 m and raised ZeroDivisionError for D = 1e-100 m. They now raise, for example <code>{esc(lq['f10_pump_overflow'])}</code> [S, T].</li>
<li><b>F11, open.</b> <code>coolant_flow</code> and <code>pump_power</code> take fluid properties and efficiency from the caller with no range check against the coolant; a glycol mix needs the caller to supply its own c<sub>p</sub> and density at the loop temperature [S].</li>
<li><b>F12, fixed.</b> <code>cold_plate</code> accepted impossible inputs: <code>spreading_resistance(0.03, 0.02, 0.002, 390, 1e4)</code> (source larger than the plate) returned a complex average resistance, -0.0185j K/W; <code>fre_rect(-0.5)</code> gave 1164.667; <code>ColdPlate(power_w=-700)</code> gave a junction of -30.022 C; zero channels or a zero film coefficient raised ZeroDivisionError, a negative flow raised TypeError, and a die longer than the plate was accepted. They now raise <code>{esc(cpd['f12_source_larger_than_plate'])}</code> and the like [S, T].</li>
<li><b>F13, partly fixed.</b> <code>ColdPlate</code> refuses flow outside the laminar range ({esc(cpd['f13_refusal'])}). For example, at {i['cold_plate']['f13_flow_lpm']:.0f} L/min the channel Re is {cpd['f13_high_flow_re']:.0f}, above the usual laminar limit of about 2300. The Hausen increment is the circular-tube, constant-wall-temperature form added to the rectangular-duct H1 number, a model-form approximation, and the water properties have no stated temperature [S].</li>
<li>NOT_EVALUATED: header losses and a flow-dependent friction factor in <code>liquid_cooling</code>; crossflow and multipass exchanger correction factors; transient warm-up and failure cases of the vessel; biofouling of the hull and heat exchangers; humidity and dew point; air distribution and recirculation in a room; engine-room heat from maker data; class-society ventilation rules.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F4 are small input checks with a test each and are recommended as follow-up issues. F2 is recommended as a flag in <code>VentilationResult</code> when a computed rise exceeds the design rise. F11 is recommended as a documented coolant-property table with a source. F13 is recommended as a citation check of the Hausen form against Shah and London. A calibration of <code>natick</code> against published operating temperatures would need the assumed inputs to be replaced by measured or maker values first. A ventilation design should use maker heat-radiation data, not the generic percentages.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and docstrings; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Thermal module report: data-centre air side, engine-room ventilation, subsea vessel, resistance networks, liquid cooling and cold plates

The [module report](index.html) reviews all six modules in `{PACKAGE}`:
`datacenter`, `iso8861`, `natick`, `lumped_network`, `liquid_cooling` and
`cold_plate`. It works a rack pod, the Rack Cooling Index, the ISO 8861
ventilation of a generic engine room, the heat balance of a subsea
data-centre vessel, a duct and fin-array network, a liquid-cooling loop and a
700 W bare-die cold plate by hand, and sweeps the liquid-cooling share, the
internal hull-side convection, the current, the duct Reynolds number, the
facility water temperature, a branch loss coefficient and the cold-plate
coolant flow. It records five fixed defects (`rci` counted NaN inlets as
compliant; `natick` accepted impossible inputs; `lumped_network` read booleans
as numbers and could return infinite results; `liquid_cooling` could return
non-finite results; `cold_plate` gave a complex spreading resistance and
accepted negative inputs) and eight open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_thermal_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_thermal_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
