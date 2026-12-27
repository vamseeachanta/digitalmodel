# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea/umbilicals module report (#7870) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver or standard table is used.
The core covered is ``umbilical_sizing``; the other modules are inventoried only.
"""
import html
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/subsea/umbilicals"
SPEC = kit.ReportSpec(
    slug="umbilicals",
    title="Umbilicals module analysis: cross-section build-up and pressure screen",
    subtitle=("Mass, signed weight and outer diameter of a straight umbilical section, and burst "
              "and collapse differentials against supplied limits; draft for technical review"),
    package=PACKAGE,
    reviewed_revision="8e4e608bad4349b46b8ed649ee9acd420868db93",
    builder="scripts/reports/build_umbilicals_module_report.py",
    report_test="tests/reporting/test_umbilicals_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "umbilical_sizing", "chemical_flow", "lay_analysis")]
            + ["tests/subsea/umbilicals/test_umbilical_sizing.py",
               "tests/subsea/umbilicals/test_umbilical_sizing_review_7870.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7870: public API inventory, a synthetic six-element "
              "section and a pressure screen at 1000 m checked by hand, depth and sheath sweeps, "
              "fix F1 (a bool or a non-number is refused as a quantity; True had passed as 1 Pa, "
              "1 m or a unit fraction) and open findings F2 to F5."},
    {"revision": "B", "date": "2026-12-27",
     "change": "Calculate pressure differences with signed floating-point values and withhold delivery feasibility in transition."}],
    readme_intro=("reviews the cross-section and pressure core of\n"
                  "`src/digitalmodel/subsea/umbilicals` (`umbilical_sizing`), works one synthetic\n"
                  "section and one pressure case by hand, sweeps water depth and sheath\n"
                  "thickness, and records fix F1 and open findings F2 to F5. `chemical_flow`\n"
                  "and `lay_analysis` are inventoried only. All inputs are synthetic; API 17E\n"
                  "conformance is `NOT_EVALUATED`."),
    inventory_modules=[],
)
G = 9.80665  # [N] standard gravity, exact
# [H] synthetic inputs chosen for clean hand arithmetic; not a product, rating or design.
INPUTS = {
    "elements": [
        {"name": "hp", "kind": "steel_tube", "count": 4, "outer_diameter": 0.020,
         "inner_diameter": 0.016, "wall_density": 8000.0, "contents_density": 1000.0,
         "burst_limit_Pa": 50.0e6, "collapse_limit_Pa": 20.0e6},
        {"name": "lp", "kind": "thermoplastic_hose", "count": 2, "outer_diameter": 0.030,
         "inner_diameter": 0.020, "wall_density": 1200.0, "contents_density": 1000.0,
         "burst_limit_Pa": 20.0e6, "collapse_limit_Pa": None},
    ],
    "core_diameter": 0.100, "filler_density": 950.0,
    "armour": {"thickness": 0.004, "density": 8000.0, "material_fraction": 0.8},
    "sheath": {"thickness": 0.006, "density": 950.0, "material_fraction": 1.0},
    "water_density": 1025.0, "gravity": G,
    "water_depth": 1000.0, "internal_pressures_Pa": {"hp": 30.0e6, "lp": 5.0e6},
    "sweep_depth_m": [0.0, 500.0, 1000.0, 2000.0, 3000.0],
    "sweep_sheath_m": [0.004, 0.006, 0.008, 0.010],
}


def _section(api, sheath_thickness=None):
    i = INPUTS
    elements = tuple(_element(api, e) for e in i["elements"])
    sheath = dict(i["sheath"])
    if sheath_thickness is not None:
        sheath["thickness"] = sheath_thickness
    return elements, api.UmbilicalSection(
        elements, i["core_diameter"], i["filler_density"],
        (api.RadialBuildLayer(**i["armour"]),), api.RadialBuildLayer(**sheath))


def _element(api, e):
    def limit(value, what):
        return None if value is None else api.QualifiedLimit(
            value, f"synthetic {what} limit [H], not a rating")

    keys = ("name", "kind", "count", "outer_diameter", "inner_diameter", "wall_density",
            "contents_density")
    return api.FunctionalElement(**{k: e[k] for k in keys},
                                 burst_limit=limit(e["burst_limit_Pa"], "burst"),
                                 collapse_limit=limit(e["collapse_limit_Pa"], "collapse"))


def _sizing(result):
    return {"outer_diameter_m": result.outer_diameter,
            "element_count": result.functional_element_count,
            "filler_area_m2": result.filler_area, "mass_kg_m": result.mass_per_length,
            "weight_in_air_N_m": result.weight_in_air,
            "weight_in_water_N_m": result.weight_in_water,
            "packing_status": result.packing.status,
            "standard_status": result.standard_qualification.status}


def _check(c):
    return {"status": c.status, "demand_Pa": c.demand, "allowable_Pa": c.allowable,
            "utilisation": c.utilisation}


def _pressure(result):
    return {"external_pressure_Pa": result.external_pressure, "status": result.status,
            "elements": {e.name: {"burst": _check(e.burst), "collapse": _check(e.collapse)}
                         for e in result.elements}}


def calculate(scratch):
    """Call the public API on the synthetic inputs."""
    kit.check_scratch(scratch)
    import digitalmodel.subsea.umbilicals as api

    i = INPUTS
    env = {"water_density": i["water_density"], "gravity": i["gravity"]}
    elements, section = _section(api)
    data = {
        "inputs": i,
        "sizing": _sizing(api.size_umbilical(section, **env)),
        "pressure": _pressure(api.check_pressure(
            elements, i["internal_pressures_Pa"], water_depth=i["water_depth"], **env)),
        "depth_sweep": [_pressure(api.check_pressure(
            elements, i["internal_pressures_Pa"], water_depth=d, **env))
            for d in i["sweep_depth_m"]],
        "sheath_sweep": [_sizing(api.size_umbilical(_section(api, t)[1], **env))
                         for t in i["sweep_sheath_m"]],
    }
    refused = []
    for value in (True, "5"):
        try:
            api.QualifiedLimit(value, "probe")
        except ValueError:
            refused.append(repr(value))
    data["f1_refused_limit_values"] = refused
    return kit.canonical(data)


def _f(value, digits):
    return "–" if value is None else f"{value:.{digits}f}"


def sections(data):
    i, s, p = data["inputs"], data["sizing"], data["pressure"]
    hp, lp = p["elements"]["hp"], p["elements"]["lp"]
    mm = lambda v: f"{v * 1000:.3f}"  # noqa: E731
    element_rows = [
        (html.escape(e["name"]), html.escape(e["kind"]), str(e["count"]), mm(e["outer_diameter"]),
         mm(e["inner_diameter"]), f"{e['wall_density']:.0f}", f"{e['contents_density']:.0f}",
         f"{e['burst_limit_Pa'] / 1e6:.1f}",
         "none" if e["collapse_limit_Pa"] is None else f"{e['collapse_limit_Pa'] / 1e6:.1f}")
        for e in i["elements"]]
    a, sh = i["armour"], i["sheath"]
    depth_rows = [
        (f"{d:.0f}", f"{r['external_pressure_Pa'] / 1e6:.4f}",
         f"{r['elements']['hp']['burst']['demand_Pa'] / 1e6:.4f}",
         _f(r["elements"]["hp"]["burst"]["utilisation"], 4),
         f"{r['elements']['hp']['collapse']['demand_Pa'] / 1e6:.4f}",
         f"{r['elements']['lp']['collapse']['demand_Pa'] / 1e6:.4f}",
         r["elements"]["lp"]["collapse"]["status"], r["status"])
        for d, r in zip(i["sweep_depth_m"], data["depth_sweep"])]
    sheath_rows = [
        (mm(t), mm(r["outer_diameter_m"]), f"{r['mass_kg_m']:.4f}",
         f"{r['weight_in_air_N_m']:.3f}", f"{r['weight_in_water_N_m']:.3f}")
        for t, r in zip(i["sweep_sheath_m"], data["sheath_sweep"])]
    s1 = (f"<p>For the synthetic section of four steel tubes and two thermoplastic hoses in a "
          f"100.000 mm core, one armour layer and a sheath, <code>size_umbilical</code> gives an "
          f"outer diameter of {mm(s['outer_diameter_m'])} mm, a mass of {s['mass_kg_m']:.4f} kg/m "
          f"and a weight in water of {s['weight_in_water_N_m']:.3f} N/m with g = 9.80665 m/s² and "
          f"water of 1025 kg/m³ [H, S]. At 1000 m the external pressure is "
          f"{p['external_pressure_Pa'] / 1e6:.4f} MPa; the steel tubes at 30 MPa internal give a "
          f"burst differential of {hp['burst']['demand_Pa'] / 1e6:.4f} MPa, a utilisation of "
          f"{hp['burst']['utilisation']:.4f} of the supplied 50 MPa limit [H, S]. Every value "
          f"matches the hand calculation of section 5 to a relative tolerance of 1e-12 [T].</p>"
          f"<p>The overall pressure status is {p['status']}: the hoses have no supplied collapse "
          f"limit, and API 17E clause mapping is not implemented, so no case can reach PASS. "
          f"The code review fixed one defect (F1: a bool was accepted as a quantity) and records "
          f"four open findings in section 8. This report covers <code>umbilical_sizing</code>; "
          f"<code>chemical_flow</code>, <code>lay_analysis</code>, <code>cable_cases</code> and "
          f"<code>umbilical_catalogue</code> are listed for follow-up reports.</p>")
    s2 = (f"<p>The package {kit.source_link(PACKAGE + '/__init__.py', PACKAGE)} models subsea "
          f"umbilicals: cross-section build-up and pressure screening "
          f"({kit.source_link(PACKAGE + '/umbilical_sizing.py', 'umbilical_sizing')}), chemical "
          f"injection hydraulics ({kit.source_link(PACKAGE + '/chemical_flow.py', 'chemical_flow')}) "
          f"and static lay catenaries ({kit.source_link(PACKAGE + '/lay_analysis.py', 'lay_analysis')}) "
          f"[S]. The catalogue and power-cable case generators of #7296 are outside "
          f"<code>__all__</code>. The scope here is the straight-element cross-section and the "
          f"burst and collapse differential screen.</p>")
    s3 = (kit.table(("Element", "Kind", "Count", "OD [mm]", "ID [mm]", "Wall ρ [kg/m³]",
                     "Contents ρ [kg/m³]", "Burst limit [MPa]", "Collapse limit [MPa]"),
                    element_rows, "Table 2. Functional elements; all values synthetic [H].")
          + kit.table(("Number", "Value", "Unit", "Source"), kit.number_rows([
              ("Core envelope diameter", i["core_diameter"] * 1000, "mm", "[H]"),
              ("Filler density", i["filler_density"], "kg/m³", "[H]"),
              ("Armour thickness", a["thickness"] * 1000, "mm", "[H]"),
              ("Armour density; occupied fraction", f"{a['density']:.0f}; {a['material_fraction']:.1f}",
               "kg/m³; -", "[H]"),
              ("Sheath thickness", sh["thickness"] * 1000, "mm", "[H]"),
              ("Sheath density", sh["density"], "kg/m³", "[H]"),
              ("Water density", i["water_density"], "kg/m³", "[H]"),
              ("Gravity", "9.80665", "m/s²", "[G]"),
              ("Water depth", i["water_depth"], "m", "[H]"),
              ("Internal gauge pressure hp; lp", "30.0; 5.0", "MPa", "[H]"),
          ]), "Table 3. Section, environment and pressure inputs."))
    s4 = ("<p>Circle geometry: A = πD²/4 and a wall annulus π(D<sub>o</sub>² − D<sub>i</sub>²)/4. "
          "Filler area = core area − Σ n πD<sub>o</sub>²/4. Mass per length m = Σ ρA over filler, "
          "element walls and contents, and each layer at its occupied fraction; a layer of "
          "thickness t takes the diameter from D to D + 2t. Weight in air m g; weight in water "
          "(m − ρ<sub>w</sub> π OD²/4) g with a sealed sheath (Archimedes). External gauge pressure "
          "ρ<sub>w</sub> g h. Burst demand max(p<sub>i</sub> − p<sub>e</sub>, 0), collapse demand "
          "max(p<sub>e</sub> − p<sub>i</sub>, 0), each divided by its supplied limit; a missing "
          "limit gives NOT_EVALUATED [S, O].</p>"
          + kit.inventory(PACKAGE, [
              ("umbilical_sizing", "m, kg/m³, Pa, m/s² → m, m², kg/m, N/m, Pa; status per check"),
              ("chemical_flow", "m, m³/s, kg/m³, Pa·s, Pa → m/s, -, Pa (inventory only)"),
              ("lay_analysis", "m, N/m, N → m, N (inventory only)")])
          + '<p class="caption">Table 4. Public functions and classes, read from source.</p>')
    s5 = ("<p>Areas (π factored out). Core 0.1²/4 = 0.0025π m². Elements 4 × 0.02²/4 + "
          "2 × 0.03²/4 = 0.00085π m². Filler 0.00165π = "
          f"{s['filler_area_m2']:.6e} m² [H].</p>"
          "<p>Mass (π factored out). Filler 0.00165 × 950 = 1.5675π. Steel tubes 4 × (0.000144 × "
          "8000 + 0.000256 × 1000)/4 = 1.408π. Hoses 2 × (0.0005 × 1200 + 0.0004 × 1000)/4 = 0.5π. "
          "Armour, 100.000 to 108.000 mm: 0.001664/4 × 8000 × 0.8 = 2.6624π. Sheath, 108.000 to "
          "120.000 mm: 0.002736/4 × 950 = 0.6498π. Total 6.7877π = "
          f"{s['mass_kg_m']:.4f} kg/m [H].</p>"
          "<p>Displaced water 0.12²/4 × 1025 = 3.69π kg/m; net 3.0977π kg/m; weight in water "
          f"3.0977π × 9.80665 = {s['weight_in_water_N_m']:.3f} N/m; weight in air "
          f"{s['weight_in_air_N_m']:.3f} N/m [H].</p>"
          f"<p>Pressure at 1000 m: 1025 × 9.80665 × 1000 = {p['external_pressure_Pa']:.2f} Pa. "
          f"Steel tubes: burst 30 000 000 − {p['external_pressure_Pa']:.2f} = "
          f"{hp['burst']['demand_Pa']:.2f} Pa, / 50 MPa = {hp['burst']['utilisation']:.6f}; "
          f"collapse demand 0. Hoses: burst 0; collapse {lp['collapse']['demand_Pa']:.2f} Pa with "
          f"no supplied limit, so {lp['collapse']['status']} [H].</p>")
    s6 = (f"<p>{kit.source_link(SPEC.report_test)} asserts the section 5 values from closed forms "
          "written with numbers, checks the depth sweep against ρ<sub>w</sub> g h, and rebuilds the "
          "report byte for byte with a manifest check [T]. "
          f"{kit.source_link('tests/subsea/umbilicals/test_umbilical_sizing.py')} holds the module's "
          f"own hand checks, and {kit.source_link('tests/subsea/umbilicals/test_umbilical_sizing_review_7870.py')} "
          "holds fix F1. The comparator class is closed-form hand calculation; no measured or "
          "cross-solver comparison exists for this module.</p>")
    s7 = (kit.table(("Depth [m]", "p_e [MPa]", "hp burst demand [MPa]", "hp burst utilisation",
                     "hp collapse demand [MPa]", "lp collapse demand [MPa]", "lp collapse", "Overall"),
                    depth_rows, "Table 5. Depth sweep at the worked internal pressures.")
          + kit.table(("Sheath [mm]", "OD [mm]", "Mass [kg/m]", "Weight in air [N/m]",
                       "Weight in water [N/m]"), sheath_rows,
                      "Table 6. Sheath thickness sweep, other inputs as the worked example.")
          + "<p>Displayed values are rounded; results.json keeps 13 significant digits.</p>")
    s8 = ("<ul>"
          "<li><b>F1, fixed.</b> The shared input guard used <code>math.isfinite</code> only, so a "
          "bool passed as a number: <code>QualifiedLimit(True, ...)</code> was a 1 Pa allowable, "
          "<code>water_depth=True</code> was 1 m and an occupied fraction of True was unity. A "
          "string raised TypeError instead of ValueError. Bools and non-numbers now raise "
          f"ValueError; refused in this run: {html.escape(', '.join(data['f1_refused_limit_values']))} [S, T].</li>"
          "<li><b>F2, open.</b> Internal pressures must be nonnegative gauge values, so a line "
          "below atmospheric pressure (drained or under vacuum) cannot be screened for collapse. "
          "Whether to admit gauge values down to −1 atm is a decision on intended use.</li>"
          "<li><b>F3, open.</b> Packing returns NOT_EVALUATED always: only the area balance is "
          "checked, so a set of elements that fits by area may not fit as circles in the core.</li>"
          "<li><b>F4, open.</b> The armour void is sealed and massless and the sheath is sealed, so "
          "the weight in water applies to an intact section only. A flooded armour annulus is "
          "NOT_EVALUATED.</li>"
          "<li><b>F5, open.</b> <code>standard_qualification</code> is NOT_EVALUATED in every result: "
          "no API 17E / ISO 13628-5 clause is implemented, and every limit is a caller input [S].</li>"
          "<li>NOT_EVALUATED: helical lay length and lay angle, ovality, tolerances, temperature and "
          "ageing allowances, axial and bending loads, crush, fatigue and any code acceptance "
          "check.</li></ul>")
    s9 = ("<p>F2 needs a decision on the pressure datum. F3 could be closed with a circle-packing "
          "check against the core envelope. Follow-up reports are recommended for "
          "<code>chemical_flow</code> (Darcy-Weisbach delivery), <code>lay_analysis</code> "
          "(static catenary lay) and the #7296 catalogue and cable-case generators.</p>")
    s10 = ("<ul><li>[H] Synthetic inputs and the arithmetic of section 5.</li>"
           "<li>[G] <a href=\"https://physics.nist.gov/cgi-bin/cuu/Value?gn\">NIST, standard "
           "acceleration of gravity</a>, 9.80665 m/s² (exact).</li>"
           "<li>[O] <a href=\"https://openstax.org/books/university-physics-volume-1/pages/14-4-archimedes-principle-and-buoyancy\">"
           "OpenStax, University Physics Volume 1 (2016), sections 14.1 and 14.4</a>, the basis "
           "cited by the module.</li>"
           "<li>[S] Module source; digests below.</li><li>[T] The test files named in section 6.</li></ul>")
    return [s1, s2, s3, s4, s5, s6, s7, s8, s9, s10]


def build(scratch, output_dir):
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
