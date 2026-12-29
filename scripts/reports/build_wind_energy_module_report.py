# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the wind_energy module report, physics layers (#7852)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/wind_energy"
OUT = "docs/reports/modules/wind_energy"
MODULES = ("atmosphere.py", "resource.py", "power_curve.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report on the three physics layers (atmosphere, resource, "
        "power_curve): code review, hand-calculated worked example and a shear "
        "exponent sweep of annual energy. air_density returned NaN for a NaN "
        "temperature or pressure, an infinite density for an infinite pressure and "
        "read True as 1 degC; it now refuses them. sector_index put a NaN direction "
        "of an array in sector 4 of 12 with only a RuntimeWarning; it now raises "
        "ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "Correct sector 7 and reject speeds outside the joint table and invalid Weibull parameters. "
        "Integrate within the turbine table and count hours with positive interpolated power."
    ),
}, {
    "revision": "C", "date": "2026-12-29",
    "change": (
        "Expand the moments bracket and solve the positive likelihood root. "
        "Integrate power in log speed so narrow wind distributions retain their probability."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py", *MODULES)] + [
    f"{PACKAGE}/workflow.py",
    "tests/wind_energy/test_workflow.py",
    "src/digitalmodel/common/validate.py",
    "scripts/reports/build_wind_energy_module_report.py",
    "tests/reporting/test_wind_energy_module_report.py",
    "tests/wind_energy/test_physics_input_checks_7852.py",
    "tests/wind_energy/test_physics_layers.py",
    "tests/wind_energy/test_operating_limits.py",
    "tests/wind_energy/test_power_curve_density_6019.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "R_DRY_AIR": ("-", "Gas constant of dry air, 287.05 J/(kg K)."),
    "RHO_STANDARD": ("-", "Sea-level density 1.225 kg/m3 (ISO 2533)."),
    "air_density": ("Temperature [degC]; pressure [hPa].", "Dry-air density [kg/m3], ideal gas law."),
    "air_density_at_height": ("Surface density [kg/m3]; height [m]; surface temperature [degC].", "Density at height [kg/m3], lapse rate 0.0065 K/m."),
    "power_law": ("Speed at reference height [m/s]; reference and target height [m]; alpha [-].", "Speed at target height [m/s]."),
    "log_law": ("Speed [m/s]; reference and target height [m]; roughness length z0 [m].", "Speed at target height [m/s], neutral log profile."),
    "extrapolate": ("As power_law or log_law; method 'power' or 'log'.", "Speed at target height [m/s]."),
    "Weibull": ("Shape k [-]; scale A [m/s].", "Mean [m/s], pdf [s/m], cdf [-] and a scaled copy."),
    "fit_weibull_moments": ("Speed series [m/s].", "Weibull matching the mean and population standard deviation."),
    "fit_weibull_mle": ("Speed series [m/s]; zero speeds dropped.", "Maximum likelihood Weibull."),
    "sector_index": ("Direction [deg]; sector count.", "Sector number, sector 0 centred on north."),
    "sector_frequencies": ("Direction series [deg]; sector count; missing records dropped.", "Fraction of records per sector."),
    "joint_frequency": ("Paired speed [m/s] and direction [deg]; speed bin edges [m/s]; sector count.", "Joint frequency table [sector, speed bin]."),
    "HOURS_PER_YEAR": ("-", "8760 h."),
    "DATA_DIR": ("-", "Folder of the packaged turbine tables."),
    "PowerCurve": ("Speed [m/s], power [kW] and Ct [-] tables; rotor diameter and hub height [m]; rated power [kW]; reference density [kg/m3].", "Power [kW], Ct, thrust [kN], curve at site density, annual energy [MWh]."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a site, turbine or record.
INPUTS = {
    "air": {"temperature_c": 15.0, "pressure_hpa": 1013.25, "cold_temperature_c": 5.0,
            "cold_pressure_hpa": 1000.0, "hub_height_m": 150.0},
    "profile": {"u_ref_ms": 10.0, "z_ref_m": 10.0, "z_m": 150.0, "alpha": 0.14, "z0_m": 0.0002},
    "speeds_ms": [4.0, 6.0, 8.0, 10.0, 12.0],
    "directions_deg": [0.0, 14.9, 15.0, 200.0, 345.0, None],
    "joint": {"speed_ms": [3.0, 7.0, 12.0, 7.0], "direction_deg": [0.0, 90.0, 90.0, 180.0],
              "speed_edges_ms": [0.0, 5.0, 10.0, 15.0], "n_sectors": 4},
    "curve": {"wind_speed_ms": [3.0, 5.0, 10.0, 15.0, 25.0],
              "power_kw": [0.0, 200.0, 1500.0, 2000.0, 2000.0],
              "ct": [0.8, 0.8, 0.7, 0.3, 0.1], "rotor_diameter_m": 80.0, "hub_height_m": 80.0},
    "curve_speed_ms": 7.5, "site_density_kg_m3": 1.1,
    "series_ms": [2.0, 7.5, 10.0, 30.0],
    "weibull_10m": {"k": 2.0, "A_ms": 8.0},
    "sweep_alpha": [0.08, 0.11, 0.14, 0.20],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def rounded(value):
    """Round floats to 12 significant digits, so the last-bit platform spread does not reach the bytes."""
    if isinstance(value, float):
        return float(f"{value:.12g}")
    if isinstance(value, dict):
        return {k: rounded(v) for k, v in value.items()}
    if isinstance(value, list):
        return [rounded(v) for v in value]
    return value


def calculate():
    """Call the public API on the synthetic inputs (floats to 12 significant digits)."""
    return rounded(_calculate())


def _calculate():
    from digitalmodel.wind_energy import atmosphere, resource
    from digitalmodel.wind_energy.power_curve import PowerCurve

    i = INPUTS
    air, pro, cur, jt = i["air"], i["profile"], i["curve"], i["joint"]
    rho = atmosphere.air_density(air["temperature_c"], air["pressure_hpa"])
    mom = resource.fit_weibull_moments(i["speeds_ms"])
    mle = resource.fit_weibull_mle(i["speeds_ms"])
    directions = [float("nan") if d is None else d for d in i["directions_deg"]]
    pc = PowerCurve(cur["wind_speed_ms"], cur["power_kw"], cur["ct"],
                    cur["rotor_diameter_m"], cur["hub_height_m"])
    site = pc.at_density(i["site_density_kg_m3"])
    u = i["curve_speed_ms"]
    w10 = resource.Weibull(i["weibull_10m"]["k"], i["weibull_10m"]["A_ms"])
    return {
        "inputs": i,
        "air_density_kg_m3": rho,
        "air_density_cold_kg_m3": atmosphere.air_density(air["cold_temperature_c"], air["cold_pressure_hpa"]),
        "air_density_at_hub_kg_m3": atmosphere.air_density_at_height(1.225, air["hub_height_m"], air["temperature_c"]),
        "power_law_ms": float(atmosphere.power_law(pro["u_ref_ms"], pro["z_ref_m"], pro["z_m"], pro["alpha"])),
        "log_law_ms": float(atmosphere.log_law(pro["u_ref_ms"], pro["z_ref_m"], pro["z_m"], pro["z0_m"])),
        "weibull_moments": {"k": mom.k, "A_ms": float(mom.A), "mean_ms": float(mom.mean)},
        "weibull_mle": {"k": float(mle.k), "A_ms": float(mle.A), "mean_ms": float(mle.mean)},
        "sector_frequencies": resource.sector_frequencies(directions).tolist(),
        "joint_frequency": resource.joint_frequency(
            jt["speed_ms"], jt["direction_deg"], jt["speed_edges_ms"], jt["n_sectors"]).tolist(),
        "curve": {
            "cut_in_ms": pc.cut_in, "cut_out_ms": pc.cut_out, "rated_kw": pc.rated_kw,
            "rotor_area_m2": pc.rotor_area_m2,
            "power_kw": float(pc.power(u)), "ct": float(pc.thrust_coefficient(u)),
            "thrust_kn": float(pc.thrust_kn(u)),
            "power_below_listed_cut_in_kw": float(pc.power(4.0)),
            "site_power_at_10_kw": float(site.power(10.0)),
            "aep_series_mwh": pc.aep_mwh_from_series(i["series_ms"]),
            "aep_weibull_hub_mwh": pc.aep_mwh_from_weibull(w10),
        },
        "shear_sweep": [
            {"alpha": a, "scale_factor": (cur["hub_height_m"] / pro["z_ref_m"]) ** a,
             "hub_A_ms": float(w10.scaled((cur["hub_height_m"] / pro["z_ref_m"]) ** a).A),
             "aep_mwh": pc.aep_mwh_from_weibull(w10.scaled((cur["hub_height_m"] / pro["z_ref_m"]) ** a))}
            for a in i["sweep_alpha"]],
    }


def inventory_rows():
    """Bind the inventory to the public top-level names of the three modules."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, ast.Assign):
                found = [t.id for t in node.targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [(module, n) for n in found if not n.startswith("_")]
    if {n for _, n in names} != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the modules")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, c = data["inputs"], data["curve"]
    mom, mle = data["weibull_moments"], data["weibull_mle"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    joint_rows = "".join(
        f"<tr><td>{k}</td>" + "".join(f"<td>{v:.3f}</td>" for v in row) + "</tr>"
        for k, row in enumerate(data["joint_frequency"]))
    sweep = data["shear_sweep"]
    sweep_rows = "".join(
        f"<tr><td>{p['alpha']:.2f}</td><td>{p['scale_factor']:.4f}</td><td>{p['hub_A_ms']:.3f}</td>"
        f"<td>{p['aep_mwh']:.1f}</td><td>{100.0 * (p['aep_mwh'] / sweep[2]['aep_mwh'] - 1.0):+.1f}</td></tr>"
        for p in sweep)
    curve = i["curve"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Wind energy module report: physics layers</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Wind energy module report: physics layers</h1>
<p>Air density and wind shear, wind statistics (Weibull fits, direction sectors, joint table) and the turbine power curve with annual energy; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic five-point turbine table (2000 kW, 80 m rotor) and a 10 m Weibull of k = 2, A = 8 m/s, the public API gives {c['aep_weibull_hub_mwh']:.1f} MWh per year with the Weibull applied unchanged at hub height; carried to the 80 m hub with a power-law exponent of 0.14 it gives {sweep[2]['aep_mwh']:.1f} MWh, and the exponent range 0.08 to 0.20 moves that from {100.0 * (sweep[0]['aep_mwh'] / sweep[2]['aep_mwh'] - 1.0):+.1f} % to {100.0 * (sweep[-1]['aep_mwh'] / sweep[2]['aep_mwh'] - 1.0):+.1f} % [H, S]. The shear exponent is a site input; the module does not supply one. Density, profiles, Weibull moments, sector counts, power, thrust and the series energy agree with the hand arithmetic of section 5 to a relative 1e-9 or better (results are stored to 12 significant digits); the Weibull energy integral agrees with an adaptive quadrature to a relative 1e-5 [T].</p>
<p>The code review found two defects, now fixed: <code>air_density</code> returned NaN for a NaN temperature or pressure (and read True as 1 &deg;C), and <code>sector_index</code> put a NaN direction of an array into sector 4 of 12. Four further findings are recorded in section 8. The package's other nine modules are outside this report and are listed in section 9.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds twelve modules that chain site metocean and turbine data to farm energy yield and cost [S]. This report covers the three physics layers that every later layer imports: <code>atmosphere</code> (density and vertical profile), <code>resource</code> (wind statistics) and <code>power_curve</code> (turbine power, thrust and energy). It inventories their public names, works one example by hand and sweeps the shear exponent.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a site record or a turbine specification.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Air temperature; pressure (second case)</td><td>15; 1013.25 (5; 1000)</td><td>&deg;C; hPa</td><td>[H]</td></tr>
<tr><td>Gas constant; lapse rate; g</td><td>287.05; 0.0065; 9.80665</td><td>J/(kg K); K/m; m/s&sup2;</td><td>module constants [S]</td></tr>
<tr><td>Profile: U at 10 m; target height; alpha; z0</td><td>10; 150; 0.14; 0.0002</td><td>m/s; m; -; m</td><td>[H]</td></tr>
<tr><td>Speed series for the fits</td><td>{", ".join(f"{v:g}" for v in i['speeds_ms'])}</td><td>m/s</td><td>[H]</td></tr>
<tr><td>Directions (last one missing)</td><td>0, 14.9, 15, 200, 345, NaN</td><td>deg</td><td>[H]</td></tr>
<tr><td>Turbine speeds</td><td>{", ".join(f"{v:g}" for v in curve['wind_speed_ms'])}</td><td>m/s</td><td>[H]</td></tr>
<tr><td>Turbine power</td><td>{", ".join(f"{v:g}" for v in curve['power_kw'])}</td><td>kW</td><td>[H]</td></tr>
<tr><td>Turbine Ct</td><td>{", ".join(f"{v:g}" for v in curve['ct'])}</td><td>-</td><td>[H]</td></tr>
<tr><td>Rotor diameter; hub height; site density</td><td>80; 80; 1.1</td><td>m; m; kg/m&sup3;</td><td>[H]</td></tr>
<tr><td>Energy series; Weibull at 10 m</td><td>2, 7.5, 10, 30; k = 2, A = 8</td><td>m/s; -, m/s</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Density &rho; = p / (R T) with T in kelvin; with height, &rho;(z) = &rho;0 (1 - L z / T0)^(g / (R L) - 1). Power law U(z) = U_ref (z / z_ref)^&alpha;; log law U(z) = U_ref ln(z / z0) / ln(z_ref / z0). The moments fit solves &Gamma;(1 + 2/k) / &Gamma;(1 + 1/k)&sup2; - 1 = cv&sup2; by bisection, expanding the initial interval [0.2, 20] until it brackets the root. Then A = mean / &Gamma;(1 + 1/k). The likelihood fit solves &Sigma;u^k ln u / &Sigma;u^k - 1/k - mean(ln u) = 0 with Brent’s method and scaled weights, then A = mean(u^k)^(1/k). Sector 0 spans &plusmn;half a sector width about north. Power is linear in the table and zero outside it; thrust = 0.5 &rho; A Ct U&sup2;; the site curve maps speed by (&rho; / &rho;_ref)^(1/3). Annual energy is mean power times 8760 h [S].</p>
<p>For a Weibull distribution, set z = k ln(u/A). Mean power is the integral of P(A exp(z/k)) exp(z &minus; exp(z)) over the transformed turbine table. Adaptive quadrature splits at the table knots and limits z to [&minus;40, 4]. The omitted tail probability is below 5 &times; 10<sup>&minus;18</sup>. The former speed step <code>du</code> remains a finite positive input for compatibility and has no effect on the result [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public top-level names of <code>atmosphere</code>, <code>resource</code> and <code>power_curve</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Density: 101325 / (287.05 x 288.15) = {data['air_density_kg_m3']:.5f} kg/m&sup3;; 100000 / (287.05 x 278.15) = {data['air_density_cold_kg_m3']:.5f} kg/m&sup3;. At 150 m: exponent 9.80665 / (287.05 x 0.0065) - 1 = 4.25588, 1.225 x (1 - 0.0065 x 150 / 288.15)^4.25588 = {data['air_density_at_hub_kg_m3']:.5f} kg/m&sup3; [H].</p>
<p>Profiles: 10 x 15^0.14 = {data['power_law_ms']:.4f} m/s; 10 x ln(750000) / ln(50000) = {data['log_law_ms']:.4f} m/s [H].</p>
<p>Fits: the series has mean 8 m/s and population variance 8 m&sup2;/s&sup2;, cv = 0.35355. The moments fit gives k = {mom['k']:.4f}, A = {mom['A_ms']:.4f} m/s, and reproduces mean 8 and variance A&sup2; &Gamma;(1 + 2/k) - 64 = 8 to a relative 1e-9. The likelihood fit gives k = {mle['k']:.4f}, A = {mle['A_ms']:.4f} m/s; both of its first-order conditions are zero at that point [H, T].</p>
<p>Sectors (12 sectors of 30&deg;): 0, 14.9 and 345&deg; fall in sector 0, 15&deg; opens sector 1 and 200&deg; is sector 7 [195&deg;, 225&deg;); the NaN record is dropped, so the frequencies are 3/5, 1/5 and 1/5. Joint table (4 sectors, bins 0-5-10-15 m/s): (0&deg;, 3), (90&deg;, 7), (90&deg;, 12) and (180&deg;, 7) each carry 1/4 [H]. The final bin includes 15 m/s. Speeds outside the edges are refused.</p>
<p>Power curve: at 7.5 m/s, power 200 + 2.5 / 5 x 1300 = {c['power_kw']:.1f} kW and Ct = 0.75; rotor area &pi; x 80&sup2; / 4 = {c['rotor_area_m2']:.3f} m&sup2;, thrust 0.5 x 1.225 x 5026.548 x 0.75 x 7.5&sup2; / 1000 = {c['thrust_kn']:.3f} kN. Series energy: powers 0, 850, 1500 and 0 kW (30 m/s is beyond cut-out) average 587.5 kW, x 8760 h = {c['aep_series_mwh']:.1f} MWh. At 1.1 kg/m&sup3; the site curve at 10 m/s equals the reference curve at 10 x (1.1 / 1.225)^(1/3) = 9.6475 m/s: {c['site_power_at_10_kw']:.3f} kW [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/wind_energy/test_physics_layers.py</code> and <code>test_power_curve_density_6019.py</code> assert the density, profiles, fits and the density-corrected curve; <code>test_physics_input_checks_7852.py</code> asserts the two fixes. <code>test_operating_limits.py</code> checks the fits, the rated energy limit, a linear ramp and cut-out. <code>tests/reporting/test_wind_energy_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, integrates the Weibull energy with an adaptive quadrature over the table segments, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic and an independent quadrature; no measured turbine output or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Sector</th><th>0-5 m/s</th><th>5-10 m/s</th><th>10-15 m/s</th></tr></thead><tbody>{joint_rows}</tbody></table>
<p class="caption">Table 4. Joint frequency table of the four paired records.</p>
<table><thead><tr><th>Alpha [-]</th><th>Scale factor (80/10)^alpha</th><th>Hub A [m/s]</th><th>Annual energy [MWh]</th><th>Change from alpha 0.14 [%]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Shear-exponent sweep: the 10 m Weibull scaled to the 80 m hub, shape kept.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps API outputs to 12 significant digits.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>air_density</code> compared NaN with zero, which is false, so a NaN temperature or pressure returned NaN, an infinite pressure returned an infinite density and True was read as 1 &deg;C (1.2876 kg/m&sup3;). Both inputs now pass the shared finite-scalar check [S, T].</li>
<li><b>F2, fixed.</b> <code>sector_index</code> checked a scalar direction only; a NaN in an array cast to a large negative integer and landed in sector 4 of 12 with a RuntimeWarning. Directions now pass the shared finite-values check; <code>sector_frequencies</code> and <code>joint_frequency</code> still drop missing records before the call [S, T].</li>
<li><b>F3, running hours corrected.</b> <code>PowerCurve.cut_in</code> is the first table speed with positive power, not where power starts: for this table it is {c['cut_in_ms']:.1f} m/s while <code>power(4.0)</code> is {c['power_below_listed_cut_in_kw']:.1f} kW. The foundation check counts positive interpolated power, so two hours at 4 m/s give two running hours before availability losses. The thrust grid still starts at the first positive table point [S].</li>
<li><b>F4, fixed.</b> Both fits require finite nonnegative real speeds. The moments fit requires nonzero variance and can return k above 20. The likelihood fit requires two distinct positive speeds after dropping zeros [S, T].</li>
<li><b>F5, fixed.</b> <code>aep_mwh_from_weibull</code> avoids sampling the speed density directly. For 30 and 60 readings at 15 m/s with one reading reduced to 14.9 m/s, the generic 3 MW turbine gives 3 &times; 8760 = 26,280 MWh in both cases to the displayed precision. At k = 0.8 and A = 8 m/s the example gives 5060.338 MWh [T]. At k = 2, the stored result differs from direct integration in speed by a relative {abs(data.get('aep_quadrature_relative_error', 0.0)):.1e} for this table [S, T].</li>
<li><b>F6, partly fixed.</b> <code>Weibull</code> requires finite positive k and A. The remaining gap is that <code>extrapolate</code> raises KeyError rather than ValueError when alpha or z0 is missing [S].</li>
<li>NOT_EVALUATED: a site shear exponent or roughness length, stability correction of the profiles, humidity in the density, turbulence and power-curve uncertainty, wake losses and availability; those belong to the site and to the later layers.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Review the thrust grid for F3 and the remaining input check in F6. Follow-up reports are recommended for the other modules of the package: <code>wake</code> with <code>wake_validation</code>, <code>waves</code>, <code>monopile</code> with <code>monopile_checks</code> and <code>fixed_support_cases</code>, <code>jacket_frames</code>, <code>installation</code>, <code>costing</code> with <code>evidence</code>, and <code>workflow</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below. The module docstrings name IEC 61400-1, IEC 61400-3-1, DNV-RP-C205 section 2.3, IEC 61400-12-1 and ISO 2533 as the basis; no clause value from them is checked in this report.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


def quadrature_energy_mwh(data):
    """Independent annual energy: adaptive quadrature over each table segment."""
    from scipy.integrate import quad

    from digitalmodel.wind_energy.resource import Weibull

    cur, w = data["inputs"]["curve"], data["inputs"]["weibull_10m"]
    dist = Weibull(w["k"], w["A_ms"])
    x, p = cur["wind_speed_ms"], cur["power_kw"]
    total = 0.0
    for a, b, pa, pb in zip(x[:-1], x[1:], p[:-1], p[1:]):
        total += quad(lambda v: (pa + (pb - pa) * (v - a) / (b - a)) * float(dist.pdf(v)),
                      a, b, epsabs=0.0, epsrel=1e-12)[0]
    return total * 8760.0 / 1000.0


README = f"""# Wind energy module report: physics layers

The [module report](index.html) reviews the three physics layers of
`{PACKAGE}` (`atmosphere`, `resource`, `power_curve`), works one synthetic
example by hand (density, shear profiles, Weibull fits, sectors, power,
thrust and annual energy) and sweeps the shear exponent. Revision B corrects the sector limits,
Weibull integration and running hours and checks the speed range and
Weibull parameters. Revision C updates both fits and integrates energy in log speed.
Section 8 records the remaining limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_wind_energy_module_report.py --output-dir {OUT}
```

The builder uses the standard library, SciPy and the public package. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_wind_energy_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    data["aep_quadrature_mwh"] = quadrature_energy_mwh(data)
    data["aep_quadrature_relative_error"] = data["curve"]["aep_weibull_hub_mwh"] / data["aep_quadrature_mwh"] - 1.0
    data = rounded({**data, "aep_quadrature_relative_error": float(f"{data['aep_quadrature_relative_error']:.2g}")})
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
