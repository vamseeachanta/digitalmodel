# Deckhand MCP sensitivity map

**The 27 class calculations now have [two-point results](sensitivity-map.yaml).**
Of 185 numeric inputs varied separately, 170 changed at least one result, 3 left every
tracked result unchanged and 12 lacked a supported comparison. The [ten-step sweeps](sensitivity/README.md)
cover the other 12 calculations in the following groups.

- pipeline stability and protection — `stability_weight`, `cathodic_protection_anode_design`
- fatigue, floating response and foundations — `sn_fatigue_life`, `semisub_heave`, `semisub_stability`, `mudmat_bearing_capacity`
- installation and weather — `jtube_pull_in`, `scatter_workability`, `weather_window`
- wells, production and cash flows — `casing_kick_tolerance`, `decline_and_eur`, `cash_flow_value`

[Machine-readable map](sensitivity-map.yaml) · [Calculation index](#calculation-index) ·
[Offshore routing](#offshore-routing) · [Change review](#change-review)

## How to report sensitivity

- **Class** permits “sensitivity based on past experience for this class” when a reviewer
  can identify comparable cases with the same geometry, service, method and load regime.
  Past-case evidence here is **not established**. Report the measured response for the
  stated example. Attribution to experience requires comparable records.
  Escalate to a sweep if credible variation could change the decision, governing branch or validity.
- **Sweep** means varying all material uncertain inputs over justified project ranges and valid
  categorical choices. Preserve dependencies such as coincident loads and compatible soil properties.
  Run the baseline, bounds and interior cases around switches or peaks. Retain the controlling inputs,
  result range, verdict changes, warnings and unsolved cases. Unsupported bounds are **not established**.
- Check code and edition separately for each applicable service. Hold physical inputs fixed when
  comparing methods and identify changes in factors, limits and outputs. Do not rank unlike
  limit states or average verdicts. A failed validity check calls for a different model.

## Two-point results

The 20 December 2026 run used synthetic cases. The local replay on 21 December
includes the corrected tonne-force conversion from #5497. In each class entry, `two_point.case`
gives the inputs and `baseline` names the outputs and units. Each `change_pct` pair
gives the signed result changes for **−10% then +10%** on the named input. All other
inputs stay fixed. Dotted names select one field within a block. A percentage input
moves by a tenth of its value. For example, a 10% tolerance becomes 9% and 11%.

- Reducing the example wall by 10% raised collapse utilisation by 26.039096%.
  Increasing it by 10% lowered utilisation by 17.348471%. The same wall changes
  moved the buckle arrestor pressure limit by −22.342747% and +25.702074%.
- A 10% decrease and increase in current speed changed drag by −19% and +21%.
  The same pair applies to berthing energy versus approach speed.
- Tensile strength did not govern containment or required wall at these points.
  Defect capacity stayed fixed when temperature changed with a fixed strength reduction.
- The ten calendar-year inputs left the index coverage at both ends. The riser
  count and operating quote lacked reference ranges. Those results are **not established**.
  For three other quotes only the converted index was available. The scope tool rounds
  the unit values before the sweep computes percentages.

These examples describe local responses. The steps do not define project ranges,
approved factors or the response to simultaneous changes.

### Reproduce the run

The YAML `class_sweep` block pins both source revisions. In the Python 3.12 test
environment, the [script](../../scripts/sensitivity/class_sweep.py) checks the
25 digitalmodel cases with the first command. For all 27, set `WED` to the
[worldenergydata checkout](https://github.com/vamseeachanta/worldenergydata/tree/db0787dad0b769fb30ffe77b70ea690d7067702e)
with its public cost data and run the second command.

```sh
PYTHONPATH=src python scripts/sensitivity/class_sweep.py --digitalmodel-only
PYTHONPATH="src:$WED/packages/worldenergydata-core/src:$WED/packages/worldenergydata-cost/src" python scripts/sensitivity/class_sweep.py
```

Append `--write` to the full run to update the results and run date. Check the
source revisions and summary when refreshing the examples.

## Calculation index

The [website inventory](https://github.com/vamseeachanta/aceengineer-website/tree/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/docs/mcp/tools) and
[tool registry](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/catalog.js) at `4bb065f1b` contain 42 tools.
The 3 exclusions are `bsee_lease_history`, `bsee_production_lookup` (public records) and
`code_values_needed` (input checklist). Open tool proposals are outside the snapshot.

Each tool links to its website port at the inventory revision. The YAML separates calculation inputs from context and lists
the port’s Python functions. 36 calculations point to
[digitalmodel](https://github.com/vamseeachanta/digitalmodel/tree/d28bf0239fae441a7765cf08872ff8d55380aed7/src/digitalmodel) at `d28bf0239`.
The three marked WED name worldenergydata functions in the ports. Their Python parity is
**not established** here. The [port contract](../../tests/contracts/mcp_ported_functions.yaml)
covers a subset. Intact GM for a trimmed semisubmersible differs in basis between these revisions.

OD means outside diameter, SMYS and SMTS are minimum yield and tensile strengths, MAOP is
maximum allowable operating pressure and GM is metacentric height. KG and LCG locate the
centre of gravity vertically and longitudinally.

Read the topics against [offshore routing](#offshore-routing). The method column describes
only the implemented calculation. The last column points to [other Python methods](#other-python-methods)
or a reference for review. A missing alternative or unverified edition is **not established**.
Supplying [code values](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/docs/mcp/CODE_VALUES.md)
to the fatigue, containment or anode tool keeps its equations unchanged.

### Pipe pressure and strength

| Tool and topics | Implemented method | Inputs driving the result | Sensitivity and reason | Other basis |
|---|---|---|---|---|
| [`pipe_burst`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/pipe-burst.js)<br>`pressure` | API RP 1111. 2009 burst and optional internal pressure check. | Wall relative to OD and the sum of yield and tensile strengths drive burst. Net pressure, pressure type and design factor drive utilisation. | Class. Both wall branches increase with wall at fixed OD. Check both sides if the diameter to wall ratio crosses 15. | `line`, `riser` |
| [`pipe_pressure_containment_dnv`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/pipe-pressure-containment-dnv.js)<br>`pressure` | DNV-OS-F101. 2013 containment factors. The ST label in function descriptions does not establish a 2021 check. | Fabrication tolerance and corrosion reduce wall. OD, weaker derated strength, safety class and supplied factors set MAOP. Design pressure sets demand. | Class. For one class and strength branch, less effective wall lowers capacity. Recheck the test constraint and strength crossover separately. | `line`, `riser` |
| [`pipe_wall_thickness`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/pipe-wall-thickness.js)<br>`pressure` | ASME B31.1, ASME B31.3, ASME B31.4, ASME B31.8. Straight pipe under internal pressure. Editions not established. Separate power, process, liquid and gas service. | Pressure, OD and allowance increase required wall. B31.1 and B31.3 use stress, weld, joint, Y and mill inputs with a tensile bound. B31.4 and B31.8 use yield, design and joint factors, plus temperature for gas. | Class. Each fixed block gives a direct pressure trend. Review each applicable block. The largest nominal wall cannot select the legal scope. | `line` |
| [`pipe_collapse`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/pipe-collapse.js)<br>`pipe` | API RP 1111. 2009 elastic and yield interaction, with optional external check. | Wall relative to OD governs elastic resistance with modulus and Poisson ratio, and yield resistance with SMYS. Manufacturing and depth affect the check. | Class. Capacity rises with wall on both branches. Check the elastic to yield crossover and the actual manufacturing category. | `line`, `interaction` |
| [`ovality_collapse`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/ovality-collapse.js)<br>`pipe` | Code basis not established. EPRG 2022 equation 3 interaction root. DNV-ST-F101 qualification is not established. | Out-of-roundness couples elastic stiffness and yield. OD, wall, modulus, Poisson ratio and SMYS set the limiting pressures. | Class. At fixed geometry and material the physical root falls with ovality. Bound it against the round-pipe case. | `line`, `interaction` Reference only, DNV-ST-F101 |
| [`propagating_buckle`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/propagating-buckle.js)<br>`pipe` | API RP 1111. 2009 propagation and arrestor screen. | Wall to OD ratio drives propagation resistance by a power law. Yield scales it. Density and depth raise external head. | Class. Resistance and hydrostatic demand move predictably. Bracket the arrestor threshold separately from buckle initiation. | `line`, `interaction` |
| [`pipe_bending_external_pressure`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/pipe-bending-external-pressure.js)<br>`pipe` | API RP 1111. 2009 external pressure and bending interaction. | Bending strain and net external pressure consume capacity. OD, wall, yield, ovality, fabrication and load condition set the limit. | Class. For one condition the strain and pressure contributions add. Bound both in the same physical load case. | `interaction`, `riser` |
| [`pipe_combined_loading`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/pipe-combined-loading.js)<br>`pressure` | API RP 1111. 2009 internal differential and effective tension, zero bending moment. | Net internal pressure relative to burst and absolute tension relative to yield compete. OD, wall, strengths and load category set the scales. | Class. Both normalised magnitudes increase utilisation on this branch. Evaluate coincident loads and refer pressure reversal to the external check. | `interaction`, `riser` |
| [`slay_strain`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/slay-strain.js)<br>`pipe` | API RP 1111. Geometry alone or the optional 2009 installation check. | OD and bend radii set strain. Depth at each bend, wall, yield, ovality, manufacture, amplification and safety factor govern the optional check. | Class. Smaller radius increases strain at either bend. Check both locations at their own depths. Sweep if the lay configuration changes the radii and depths together. | `interaction` |
| [`corrosion_capacity`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/corrosion-capacity.js)<br>`integrity` | DNV-RP-F101. 2010 Part B single-defect failure pressure under internal pressure. | Depth relative to wall and length relative to pipe size reduce resistance. OD, wall and temperature-adjusted tensile strength set intact capacity. | Class. Greater isolated loss lowers capacity. Bound inspection errors on depth and length together. Interacting defects need a separate method. | `loss` |

### Pipeline environment and integrity

| Tool and topics | Implemented method | Inputs driving the result | Sensitivity and reason | Other basis |
|---|---|---|---|---|
| [`thermal_growth`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/thermal-growth.js)<br>`pipe` | Code basis not established. Unrestrained uniform thermal expansion. | Length and expansion coefficient scale signed temperature change. | Class. The product gives direction directly. Restraint, soil reaction and buckling require a different model. | not established |
| [`submerged_pipe_weight`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/submerged-pipe-weight.js)<br>`support` | DNV-RP-F109. 2010 amended 2011, single coating. | OD and wall set steel and contents areas. Coating thickness changes displacement as well as mass. Steel, coating, fill and water densities set net weight. | Class. Each area contribution has a known sign at fixed density contrast. Check empty and flooded states and bracket neutral buoyancy. | not established |
| [`morison_pipe_loads`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/morison-pipe-loads.js)<br>`support` | Code basis not established. Morison drag and inertia plus separate quadratic lift. | Coated diameter, water density and coefficients scale loads. Signed velocity drives quadratic drag, acceleration drives inertia and speed drives lift. | Class. For one simultaneous velocity and acceleration pair the terms are explicit. Sweep wave phase if cancellation or peak timing is at issue. | not established |
| [`stability_weight`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/stability-weight.js)<br>`support` | DNV-RP-F109. 2010 amended 2011 absolute lateral and vertical stability. | Submerged weight, horizontal and lift peaks, friction, safety factor and passive resistance set competing margins. | **Sweep**. Sweep credible joint force and soil cases including loss of passive resistance. Low friction amplifies lateral demand and uplift can take control. | not established |
| [`cathodic_protection_anode_design`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/anode-design.js)<br>`structure`, `support` | DNV-RP-B401. Aluminium in seawater. 2005 and 2010 bases, 2017 and 2021 value tables only. All use 2010 depletion geometry. | Edition selects the reference tables. Supplied values change the comparison. Area, phase current densities and coating breakdown drive demand. Life, capacity, utilisation and anode mass control inventory. Resistivity, voltage and anode shape control current output. | **Sweep**. Sweep coating ageing, demand, resistivity, life and feasible anode sizes together. Rounded count can switch between mass, initial output and depleted output. | `cp` |

### Structures and hydrodynamics

| Tool and topics | Implemented method | Inputs driving the result | Sensitivity and reason | Other basis |
|---|---|---|---|---|
| [`sn_fatigue_life`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/sn-fatigue-life.js)<br>`structure` | DNV-RP-C203. 2011 welded-detail curves and cumulative damage. | Stress ranges and cycle counts, detail, environment, thickness and curve values set damage. Block duration and design life set repetitions. Allowable damage sets the verdict. | **Sweep**. Sweep credible spectra, thickness and applicable curves. High ranges can dominate a sparse tail and bins can cross a curve knee. | `fatigue` |
| [`current_drag`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/current-drag.js)<br>`metocean` | DNV-RP-C205. Morison drag with optional 2010 steady coefficient from roughness. | Speed enters quadratically. Diameter, density and supplied or roughness-derived drag coefficient scale force. Viscosity affects Reynolds validity. | Class. With a valid coefficient branch, speed has a known effect. Recheck flow regime and roughness branch before transferring the trend. | `current` |
| [`seabed_pressure`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/seabed-pressure.js)<br>`pipe` | Code basis not established. Static uniform fluid column. | Density, gravity and height multiply to give pressure rise. Surface pressure sets the absolute reference when supplied on that basis. | Class. Each multiplier acts directly. Preserve the pressure datum when subtracting from internal pressure. | not established |
| [`wave_number`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/wave-number.js)<br>`metocean` | Code basis not established. Linear gravity wave dispersion. | Period sets frequency. Depth and gravity set the corresponding wave number. | Class. The positive root is unique and falls with increasing period or depth. Depth has little influence in the deep-water limit. | not established |
| [`tank_sloshing_period`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/tank-sloshing-period.js)<br>`tank` | API STD 650. 2007 Annex E circular tank period only. Applicability to an offshore tank is not established. | Diameter sets the period scale and fill depth relative to diameter controls the shallow-fill correction. | Class. Period falls towards a limit as fill increases. Sweep fill against excitation periods for resonance screening. | not established |
| [`semisub_heave`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/semisub-heave.js)<br>`floating`, `metocean` | Code basis not established. Linear heave oscillator and Froude–Krylov excitation. | Member faces, positions and waterplane set forcing and restoring stiffness. Mass and added mass move resonance. Damping, heading and depth shape response. | **Sweep**. Sweep loading, hydrodynamic assumptions, geometry and headings across the period response. Cancellation and resonance can move between samples. Flag withheld undamped values. | not established |
| [`semisub_stability`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/semisub-stability.js)<br>`floating` | Code basis not established. Box hydrostatics, ballast and flooding. Web intact GM uses level trim, Python uses the solved waterplane. Trimmed intact results can differ. | Pontoon layout, column dimensions and draft set buoyancy and inertia. Weight, KG, LCG, tank geometry and usable fractions, flooded boxes and permeability shift equilibrium. | **Sweep**. Sweep loading and centres with each tank outage and damage case. Free surfaces, trim and loss of equilibrium can change the worst case. | not established |
| [`mooring_catenary`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/mooring-catenary.js)<br>`mooring` | Code basis not established. Uniform inextensible line with horizontal touchdown. | Horizontal tension relative to submerged line weight and vertical rise set suspended arc, reach and fairlead load. Total length limits touchdown feasibility. | Class. For this fixed contact state the shape follows directly. A shorter line than the suspended arc invalidates the assumed touchdown. | `strength` |
| [`mudmat_bearing_capacity`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/mudmat-bearing-capacity.js)<br>`foundation` | Code basis not established. Brinch Hansen type effective area and sliding. DNV-RP-C212 is cited only. Edition not established. | Footprint, embedment, unit weight, drainage, strength and interface friction set resistance. Vertical and horizontal load, moment and axis change contact and sliding. | **Sweep**. Sweep compatible soil and load sets by drainage state. Eccentricity shrinks contact and extra vertical load can help sliding while worsening bearing. | Reference only, DNV-RP-C212 |
| [`pile_axial_capacity_clay`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/pile-axial-capacity-clay.js)<br>`foundation` | API RP 2GEO. Single-layer alpha method and compression tip check. Edition not established. | OD and embedment set shaft area. Undrained strength and effective overburden set adhesion. Bearing factor, tip condition and wall set base resistance. | Class. For fixed clay and tip state the shaft and tip trends are explicit. Check both tip bounds when plugging is uncertain. | Reference only, ISO 19901-4 |

### Marine operations

| Tool and topics | Implemented method | Inputs driving the result | Sensitivity and reason | Other basis |
|---|---|---|---|---|
| [`berthing_energy`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/berthing-energy.js)<br>`berth` | PIANC WG33. 2002 cited for berthing energy. Edition verification not established. | Normal approach speed enters squared. Displacement and mass, eccentricity and softness coefficients multiply demand. Rated fender energy sets the comparator. | Class. At fixed berthing geometry speed has a predictable quadratic effect. Check the approach envelope and fender rating. | not established |
| [`bollard_pull_required`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/bollard-pull-required.js)<br>`pull` | DNV-OS-C301, DNV-RP-H103. 2012 wind and 2011 drag and drift references for a stationary head tow. Edition verification not established. Verify the force conversion for nonstandard gravity. | Wind areas and coefficients, current area and drag, beam and reflection scale squared wind speed, current speed and wave height terms. Efficiency divides required pull. Gravity affects force conversion. | Class. Aligned contributions add. Compare the terms at coincident conditions and bound efficiency. Recheck units when changing gravity. | not established |
| [`towline_load`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/towline-load.js)<br>`tow` | DNV-ST-N001. Table 11-18 towline branch. Python cites 2023. MCP edition verification not established. | Continuous bollard pull and area category set the required minimum breaking load. Selected strength sets the verdict. | Class. The requirement is piecewise and increases within each area class. Check factor breakpoints and the agreed area. | `gear` |
| [`snapback_energy`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/snapback-energy.js)<br>`tow` | Code basis not established. Linear spring energy only. | Energy grows with load squared, line length and elongation at break and falls with breaking strength at fixed load. | Class. The elastic proxy has a direct trend at fixed rope type. It cannot locate a recoil zone or represent nonlinear rope behaviour. | not established |
| [`sling_tension`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/sling-tension.js)<br>`lift` | Code basis not established. Two identical legs and a centred static load. | Total force scales both leg forces. Increasing inclination from vertical reduces the vertical share of each unit of tension. | Class. The geometric amplification is explicit. Check the largest credible angle. Unequal sharing or dynamics require another model. | not established |
| [`jtube_pull_in`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/jtube-pull-in.js)<br>`pipe` | Code basis not established. Sliding string equilibrium with optional bending stress comparison. | Segment order, radii and angles, line lengths and submerged weights, friction and back tension set pull. Clearance, stiffness, diameters and allowable govern bending. | **Sweep**. Sweep installation stages and plausible friction, tension and clearance combinations. Contact can switch walls and the worst bend can move. | not established |
| [`scatter_workability`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/scatter-workability.js)<br>`operations` | Code basis not established. Occurrence share in a wave scatter diagram. | Wave height and peak period bins, their joint counts and the height limit or limit curve determine included weight. | **Sweep**. Sweep supported limits and representative scatter tables. A small shift can include an entire occupied bin. Duration cannot be recovered. | Reference only, DNV-ST-N001, DNV-RP-H103 |
| [`weather_window`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/weather-window.js)<br>`operations` | Code basis not established. Time series persistence. DNVGL-ST-N001 is cited for context. A code criterion is not established. | Ordered wave heights, sample interval and height limit define runs. Required duration removes short runs. Target workability affects the verdict. | **Sweep**. Sweep representative records and allowed limits and durations. One exceedance can split a usable run and erase both shorter windows. | Reference only, DNV-ST-N001, DNV-RP-H103 |

### Wells, production and economics

| Tool and topics | Implemented method | Inputs driving the result | Sensitivity and reason | Other basis |
|---|---|---|---|---|
| [`casing_kick_tolerance`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/casing-kick-tolerance.js)<br>`well` | Code basis not established. Static single bubble in a vertical well. | Shoe and bottom depths, pore and fracture gradients, trip margin, kick intensity and influx density set available height. Annulus diameters scale volume. Kick margin and minimum volume gate the verdict. | **Sweep**. Sweep plausible paired pressure profiles, shoe depths and influx cases. Tolerance can fall to zero or fail a separate shoe margin. | not established |
| [`decline_and_eur`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/decline-eur.js)<br>`forecast` | Code basis not established. Arps exponential or harmonic fit. | Dated monthly rates determine fitted decline and produced volume. Model, economic limit and month cap govern the forecast tail. | **Sweep**. Refit alternate credible histories and both supported models. The tail can dominate recovery or be truncated by the horizon. | not established |
| [`cash_flow_value`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/cash-flow-value.js) (WED)<br>`economics` | Code basis not established. Periodic NPV, real IRR roots and simple payback. | Signed flows and their timing set roots and payback. Period convention converts the discount rate for NPV. | **Sweep**. Sweep timing, signed flow scenarios and discount rates. Sign reversals can create several roots and payback can disappear. | not established |
| [`cost_escalation_factor`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/cost-escalation-factor.js) (WED)<br>`economics` | Code basis not established. Equal-weight BLS producer index comparison. | Base and target years select index ratios. The amount scales the converted result only. | Class. The year pair fixes the factor. Compare supported pairs explicitly because the historical series need not be monotone. | not established |
| [`cost_scope_crosscheck`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/cost-scope-crosscheck.js) (WED)<br>`economics` | Code basis not established. Reference distributions from published records and index adjustments. | Development type selects project peers. Quantities, quote scope, units and money year affect comparisons. Some elements use their own reference pool. | Class. For a fixed cohort and scope the observation moves against fixed bounds. Rebuild the comparison if the cohort changes. Flag missing ranges. | not established |
| [`wind_lcoe`](https://github.com/vamseeachanta/aceengineer-website/blob/4bb065f1b7c84ce78b3cd12e5f7b4f28ba84a848/mcp-server/tools/wind-lcoe.js)<br>`economics` | Code basis not established. NREL fixed charge rate method. | Capital intensity times fixed charge rate plus annual operating intensity forms the numerator. Net annual energy divides it. | Class. Each cost term is linear at fixed financing and energy. A lower yield raises the result inversely. | not established |

## Other Python methods

These are selected comparisons or follow-on checks outside the named port. Match the limit state
and required inputs first. See the [codes register](codes-register.md) and YAML for module paths.

| Key | Code families in digitalmodel | Scope and limits |
|---|---|---|
| `line` | ISO 13623, PD 8010-2, ASME B31.4, ASME B31.8, API RP 1111, DNV-OS-F101 | Separate pipe pressure, collapse and propagation strategies. The register lists ISO 13623 (2017), PD 8010-2 (2015), B31.4 (2019), B31.8 (2020), API RP 1111 (2015) and DNV-OS-F101 (2013). Match fluid, design format, resistance and load factors. A hoop check does not return an unfactored burst pressure. |
| `riser` | API RP 2RD, API STD 2RD, DNV-ST-F201 | Riser strategies only. Separate working stress and factored design. F201 covers containment and combined loading here. The register labels RP 2RD as 1998. Equivalence of this implementation to that RP (US2) is not established. |
| `interaction` | DNV-OS-F101, DNV-ST-F101 | OS 2013 propagation method. The DNV-type collapse and combined checks do not establish ST 2021 qualification. |
| `loss` | ASME B31G | Original and modified metal-loss methods, 2012 basis. Check flow stress, defect representation and the criterion before comparing. |
| `cp` | DNV-RP-F103, ISO 15589-2 | Pipeline anodes only. F103 supports 2010 and 2019 with 2021 an alias. ISO uses 2004. Rebuild the coating and joint inputs. |
| `fatigue` | API RP 2A-WSD, BS 7608 | Other welded-detail curves. Select comparable details, environment and thickness treatment separately. |
| `current` | API RP 2A-WSD, ISO 19901-1, ISO 19902 | Reference drag comparisons use specified profiles and coefficients. Check site profile and regime before comparison. |
| `strength` | API RP 2SK, DNV-OS-E301 | Line strength checks require independent design tensions, condition and capacity. A catenary is only a static shape. |
| `gear` | DNVGL-RU-SHIP, DNV ship rules, ABS | Ship gear factors with separate service assumptions. Check classification scope before comparing to a marine operation. |

## Offshore routing

Select only the topics that describe the asset in service. For example, a steel line under
internal pressure follows `pressure`. Use `support` for pipeline protection and `structure`
for structural anodes. Follow each ID to the jurisdiction table. These entries identify
review work. No match means **not established** from the pages read. It gives no exemption.
A code named by a regulator has no demonstrated implementation in the tool unless the method
column identifies the same check and a reviewer confirms scope and edition.

| Topic | Asset or decision | US | CA | UK | NO | BR |
|---|---|---|---|---|---|---|
| `pressure` | Internal pressure and wall | US1, US2, US3 | CA1 | UK1 | NO1, NO2 | BR1 |
| `pipe` | Rigid line and installation loads | US2, US3, US11 | CA1 | UK1 | NO1, NO2 | BR1 |
| `support` | Subsea support, protection and stability | US3, US11 | CA1 | UK1 | NO1 | BR1 |
| `integrity` | Pipeline metal loss | US3, US11 | CA1 | UK2 | NO10 | BR1 |
| `structure` | Platform structure | US4 | CA7 | UK3 | NO3 | BR2 |
| `foundation` | Platform foundations | US5 | CA7 | UK3 | NO3 | BR2 |
| `metocean` | Platform environmental actions | US10 | CA7 | UK3 | NO3 | BR2 |
| `floating` | Floating platform | US4 | CA2 | UK3 | NO3, NO4 | BR2 |
| `mooring` | Platform stationkeeping | US6 | CA3 | UK3 | NO5 | BR2 |
| `lift` | Offshore lifting | US8 | CA5 | UK5 | NO7 | BR2, BR4 |
| `pull` | Tug capability | US9 | CA6, CA8 | UK6 | NO8 | BR5 |
| `tow` | Towline and recoil | US9 | CA8 | UK6 | NO8 | not established |
| `operations` | Marine weather limits | US12 | CA8 | UK7 | NO9 | BR2 |
| `well` | Casing seat and well control | US7 | CA4 | UK4 | NO6 | BR3 |
| `tank` | Tank period | not established | not established | not established | not established | not established |
| `berth` | Berth equipment | not established | not established | not established | not established | not established |
| `forecast` | Production forecast | not established | not established | not established | not established | not established |
| `economics` | Economic comparisons | not established | not established | not established | not established | not established |

Regulatory source pages and relevant provisions were read **21 December 2026 UTC**.
The YAML records the address and date for each. **Required** identifies a duty in the cited
instrument within its scope. **Guidance** reports the regulator’s guidance, which can describe
binding duties. **Scope** flags a boundary or procedure. Check current amendments, local
conditions and approvals before design. Code editions without a cited basis are **not established**.

### United States

Federal oil and gas on the Outer Continental Shelf. Interior Order 3451 transferred BSEE and BOEM functions to the Marine Minerals Administration (MMA) and retained existing rules. BSEE appears in transition documents. Check 30 CFR 250.198 for incorporated editions. Separate transportation lines and vessel duties. See [interior](https://www.doi.gov/mma-reunification), [order](https://edit.doi.gov/sites/default/files/document_secretarys_orders/so-marine-minerals-administration_final_508.pdf), [ibr](https://www.bsee.gov/what-we-do/offshore-regulatory-programs/regulations-standards), [proposal](https://www.govinfo.gov/content/pkg/FR-2026-11-24/html/2026-23859.htm).

| ID | Regulator and status | Instrument | Cited codes and known editions | Scope | Sources |
|---|---|---|---|---|---|
| US1 | DOI MMA (BSEE) · required | 30 CFR 250.1002(a),(c) | ANSI B31.8 (2003) | DOI steel line design pressure uses specified B31.8 provisions including joint and temperature factors. The November notice identifies the existing edition as 2003. Check all MAOP constraints separately. | [pipe](https://www.ecfr.gov/current/title-30/chapter-II/subchapter-B/part-250/subpart-J/section-250.1002), [proposal](https://www.govinfo.gov/content/pkg/FR-2026-11-24/html/2026-23859.htm) |
| US2 | DOI MMA (BSEE) · required | 30 CFR 250.1002(b)(5) | API RP 2RD (1998 with 2009 errata) | Only for pipeline risers of tension leg and other floating platforms. Check RP versus STD before choosing a strategy. | [pipe](https://www.ecfr.gov/current/title-30/chapter-II/subchapter-B/part-250/subpart-J/section-250.1002), [platform](https://www.govinfo.gov/content/pkg/FR-2026-06-10/html/2026-11648.htm) |
| US3 | DOT PHMSA · scope | Transportation pipelines | 49 CFR Part 192, 49 CFR Part 195 | Check jurisdiction and product first. Gas and hazardous liquid have separate rules. An individual design code for this route is not established. | [dot](https://primis.phmsa.dot.gov/stakeholder-comms/factsheets/fsoffshorepipelines/) |
| US4 | DOI MMA (BSEE) · required | 30 CFR 250.901(a),(d) | API RP 2A-WSD (2014), API RP 2FPS (2011) | Apply the platform table by type. 2FPS concerns floating systems. Check the selected component and lifecycle stage. | [platform](https://www.govinfo.gov/content/pkg/FR-2026-06-10/html/2026-11648.htm) |
| US5 | DOI MMA (BSEE) · required | 30 CFR 250.901(a),(d) | API RP 2GEO (2011 with 2014 addendum) | Platform foundations within the applicability table. The amendment took effect 10 August 2026. | [platform](https://www.govinfo.gov/content/pkg/FR-2026-06-10/html/2026-11648.htm) |
| US6 | DOI MMA (BSEE) · required | 30 CFR 250.901(a),(d) | API RP 2SK (2005 with 2008 addendum), API RP 2SM (2014), API RP 2MIM (2019) | Floating platform stationkeeping, synthetic lines and integrity management respectively. Static shape alone cannot check them. | [platform](https://www.govinfo.gov/content/pkg/FR-2026-06-10/html/2026-11648.htm) |
| US7 | DOI MMA (BSEE) · required | 30 CFR 250.414(c) | not established | Drilling prognosis and pressure margin. A prescribed bubble model is not established. | [drill](https://www.govinfo.gov/content/pkg/CFR-2025-title30-vol2/xhtml/CFR-2025-title30-vol2-sec250-414.html) |
| US8 | DOI MMA (BSEE) · required | 30 CFR 250.108(a) | API RP 2D (2007) | Fixed-platform crane operation. A sling force check alone does not cover operation or hardware. | [crane](https://www.govinfo.gov/content/pkg/CFR-2025-title30-vol2/pdf/CFR-2025-title30-vol2-part250.pdf#page=18), [platform](https://www.govinfo.gov/content/pkg/FR-2026-06-10/html/2026-11648.htm) |
| US9 | United States Coast Guard · guidance | USCG guide citing 33 CFR 164.74(a)(1) | not established | For covered astern tows check service loads and line suitability. The cited guide is for uninspected vessels. Verify current vessel applicability. | [uscg](https://www.dco.uscg.mil/Portals/9/DCO%20Documents/5p/CG-5PC/CG-CVC/CVC1/towing/guidance/UTV_Guidebook_change_3.pdf#page=65) |
| US10 | DOI MMA (BSEE) · required | 30 CFR 250.901(a),(d) | API RP 2MET (2021) | Platform metocean basis where applicable. The reference concerns metocean conditions. A prescribed wave solver is not established. | [platform](https://www.govinfo.gov/content/pkg/FR-2026-06-10/html/2026-11648.htm) |
| US11 | DOI MMA (BSEE) · required | 30 CFR 250.1002(e),(f) | not established | External coating, cathodic protection and environmental hazard duties on DOI lines. A specific calculation standard for those duties is not established. | [pipe](https://www.ecfr.gov/current/title-30/chapter-II/subchapter-B/part-250/subpart-J/section-250.1002) |
| US12 | DOI MMA (BSEE) · required | 30 CFR 250.1913(a) | not established | SEMS operating procedures cover emergency operations and weather-related evacuation. A wave-height cutoff is not established. | [sems](https://www.govinfo.gov/content/pkg/CFR-2025-title30-vol2/xhtml/CFR-2025-title30-vol2-part250.html) |

### Canada

Accord areas only for CA1–CA5 and CA7–CA8. C-NLOER covers Newfoundland and Labrador, CNSOER covers Nova Scotia. Check Canada Energy Regulator jurisdiction elsewhere. Extension of these codes to other waters is not established. See [nl](https://www.cnloer.ca/), [ns](https://cnsoer.ca/regulatory-framework/legislation-and-regulatory-instruments), [cer](https://cer-rec.gc.ca/en/about/north-offshore/what-we-regulate.html).

| ID | Regulator and status | Instrument | Cited codes and known editions | Scope | Sources |
|---|---|---|---|---|---|
| CA1 | C-NLOER or CNSOER · required | SOR/2024-25 and SOR/2024-26 s. 168(1) | CSA Z662 | Offshore pipeline provisions across design, construction, installation, operations and maintenance. Verify the asset boundary. | [nlframe](https://laws-lois.justice.gc.ca/PDF/SOR-2024-25.pdf), [nsframe](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2024-26/FullText.html?txthl=development) |
| CA2 | C-NLOER or CNSOER · required | SOR/2024-25 and SOR/2024-26 ss. 142(3), 144(2) | IMO MODU Code, IMO IS Code Part B | Applicable stability and motion provisions for floating platforms. MODU provisions also govern ballast and bilge systems. | [nlframe](https://laws-lois.justice.gc.ca/PDF/SOR-2024-25.pdf), [nsframe](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2024-26/FullText.html?txthl=development) |
| CA3 | C-NLOER or CNSOER · required | SOR/2024-25 and SOR/2024-26 s. 147 | not established | Analysis, model tests and redundancy for floating platform mooring. A single catenary cannot demonstrate these. | [nlframe](https://laws-lois.justice.gc.ca/PDF/SOR-2024-25.pdf), [nsframe](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2024-26/FullText.html?txthl=development) |
| CA4 | C-NLOER or CNSOER · required | SOR/2024-25 and SOR/2024-26 s. 69(3) | not established | Casing depth must provide adequate kick tolerance and well control. A specific formula is not established. | [nlframe](https://laws-lois.justice.gc.ca/PDF/SOR-2024-25.pdf), [nsframe](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2024-26/FullText.html?txthl=development) |
| CA5 | C-NLOER or CNSOER · required | SOR/2021-247 and SOR/2021-248 s. 125 | ASME B30.9, ASME B30.10, ASME B30.20, ASME B30.26 | Check the applicable sling, hook, lifting device and hardware provisions within the offshore workplace scope. | [nllift](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2021-247/section-125.html?txthl=design), [nslift](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2021-248/section-125.html?txthl=asme) |
| CA6 | Transport Canada · guidance | TP 15491E question 8 | not established | Bollard pull suitability for tugs within the small vessel programme. Confirm vessel scope before using the guidance. | [tug](https://tc.canada.ca/sites/default/files/2024-06/TP15491E.pdf#page=13) |
| CA7 | C-NLOER or CNSOER · required | SOR/2024-25 and SOR/2024-26 s. 104 | not established | Installation design needs site-specific physical and environmental criteria including combined conditions. A calculation code is not established. | [nlframe](https://laws-lois.justice.gc.ca/PDF/SOR-2024-25.pdf), [nsframe](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2024-26/FullText.html?txthl=development) |
| CA8 | C-NLOER or CNSOER · required | SOR/2024-25 and SOR/2024-26 s. 121(2) | not established | Transportation and positioning risk assessment covers tow gear limits and forecasting. For floating platforms check the issuing class society’s plan rules. | [nlframe](https://laws-lois.justice.gc.ca/PDF/SOR-2024-25.pdf), [nsframe](https://laws-lois.justice.gc.ca/eng/regulations/SOR-2024-26/FullText.html?txthl=development) |

### United Kingdom

Health and Safety Executive (HSE) offshore safety guidance. Check the dutyholder’s demonstration of risk reduction and equivalent safety. Maritime and Coastguard Agency (MCA) guidance concerns vessel operations. See [ukpipe](https://www.hse.gov.uk/pipelines/resources/pipelinestandards.htm), [ukstruct](https://www.hse.gov.uk/offshore/structuralintegrity.htm), [mca](https://www.gov.uk/government/publications/mgn-592-mf-anchoring-mooring-towing-or-hauling-equipment/mgn-592-mf-amendment-2-anchoring-mooring-towing-or-hauling-equipment-on-all-vessels).

| ID | Regulator and status | Instrument | Cited codes and known editions | Scope | Sources |
|---|---|---|---|---|---|
| UK1 | HSE · guidance | Pipelines Safety Regulations 1996, HSE subsea list | PD 8010-2, DNV-OS-F101 | Examples of good practice for subsea lines. Retain the OS designation on this dated list. A substitution by a later ST edition needs review. | [ukpipe](https://www.hse.gov.uk/pipelines/resources/pipelinestandards.htm) |
| UK2 | HSE · guidance | HSE pipeline defect assessment list | ASME B31G, DNV-RP-F101, API RP 579 | Defect assessment choices. Match defect mechanism and assessment level. The older API designation is as listed by HSE. | [ukpipe](https://www.hse.gov.uk/pipelines/resources/pipelinestandards.htm) |
| UK3 | HSE · guidance | Offshore structural integrity | ISO 19900 series | Design and reassessment of installations. Check gaps against relevant ISO provisions when using another basis. The particular part for each screen is not established by this page. | [ukstruct](https://www.hse.gov.uk/offshore/structuralintegrity.htm) |
| UK4 | HSE · guidance | DCR 1996, HSE L84 | not established | Well design and control duties. Selection of the static kick model is not established. | [ukwell](https://www.hse.gov.uk/pubns/priced/l84.pdf) |
| UK5 | HSE · guidance | Offshore mechanical handling inspection guide | LOLER 1998 | Lifting equipment and operations within scope. The regulation sets duties beyond equal-load statics. | [uklift](https://www.hse.gov.uk/offshore/assets/docs/ed-mechanical-handling-and-crane-operations.pdf) |
| UK6 | MCA · guidance | MGN 592 (M+F) Amendment 2 | IACS UR A2, IACS Rec 10 | Vessel towing and mooring equipment references. Consider the line lead and snap-back exposure separately from stored energy. | [mca](https://www.gov.uk/government/publications/mgn-592-mf-anchoring-mooring-towing-or-hauling-equipment/mgn-592-mf-amendment-2-anchoring-mooring-towing-or-hauling-equipment-on-all-vessels) |
| UK7 | HSE · guidance | Offshore Marine Operations Inspection Guide | not established | Check adverse weather policy and cessation criteria. A required percentage or wave limit is not established. | [ukops](https://www.hse.gov.uk/offshore/assets/docs/ed-offshore-inspection-guide-marine-operations.pdf#page=13) |

### Norway

Norwegian Ocean Industry Authority (Havtil) guidance for petroleum facilities and activities. Follow the relevant facility and service category. Norwegian Maritime Authority (NMA) vessel and mobile unit rules have their own scope. See [loads](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/III/11/?expandGuideline=true&hideParagraph=true), [nma](https://www.sdir.no/siteassets/engelske-forskrifter-pdf/4-december-2015-no.-1392-towing-arrangement-and-transit-of-mobile-offshore-units.pdf).

| ID | Regulator and status | Instrument | Cited codes and known editions | Scope | Sources |
|---|---|---|---|---|---|
| NO1 | Havtil · guidance | Facilities §11 | ISO 13623, DNV-ST-F101 | Steel pipeline loads, effects, resistance and combinations. Review ISO chapter 6 and DNV sections 3–5. A method for a particular defect is not established here. | [loads](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/III/11/?expandGuideline=true&hideParagraph=true) |
| NO2 | Havtil · guidance | Facilities §11 | DNV-ST-F201, API Spec 17J, NORSOK L-002 | Separate branches for catenary metallic risers, flexible systems and production plant piping respectively. Do not transfer rigid pipe checks to flexible pipe. | [loads](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/III/11/?expandGuideline=true&hideParagraph=true) |
| NO3 | Havtil · guidance | Facilities §§11, 56 | NORSOK N-001, NORSOK N-003, NORSOK N-004 | Load-bearing structures and their actions. Check independent verification and the facility type. | [loads](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/III/11/?expandGuideline=true&hideParagraph=true), [structure](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/X/56/?expandGuideline=true&hideParagraph=true) |
| NO4 | Havtil · guidance | Facilities §62 | NMA mobile facilities stability regulations | Buoyancy, subdivision and stability. The guideline points to sections 8–51. | [stability](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/XII/62/) |
| NO5 | Havtil · guidance | Facilities §63 | NMA anchoring regulations 09, NORSOK N-001 | Anchoring and positioning. Review NMA sections 6–17 and N-001 chapters 7.9–7.10. | [anchor](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/XII/63/?expandGuideline=true&hideParagraph=true) |
| NO6 | Havtil · guidance | Facilities §§48, 11 | NORSOK D-010, NORSOK D-001 | D-010 for barriers. Check equipment loads separately under §11. A specific kick volume method is not established. | [barrier](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/VIII/48/), [loads](https://www.havtil.no/en/regulations/all-acts/the-facilities-regulations3/III/11/?expandGuideline=true&hideParagraph=true) |
| NO7 | Havtil · guidance | Activities §92 | NORSOK R-003 | Lifting operations. Check the entire operation and gear. | [lift](https://www.havtil.no/en/regulations/all-acts/the-activities-regulations3/XVIII/92/?expandGuideline=true&hideParagraph=false) |
| NO8 | NMA · required | Regulation No. 1392 of 4 December 2015 | not established | Towing arrangements and transit of covered mobile offshore units. Check force and towing arrangement provisions and exclusions. | [nma](https://www.sdir.no/siteassets/engelske-forskrifter-pdf/4-december-2015-no.-1392-towing-arrangement-and-transit-of-mobile-offshore-units.pdf) |
| NO9 | Havtil · required | Activities §27 | not established | Critical work is limited by engineering and risk assessment restrictions. A workability formula is not established. | [critical](https://www.havtil.no/en/regulations/all-acts/the-activities-regulations3/VI/27/?expandGuideline=true&hideParagraph=false) |
| NO10 | Havtil · required | Activities §50 | not established | Inspection of hazardous pipeline failure modes. A metal-loss resistance equation is not established. | [monitor](https://www.havtil.no/en/regulations/all-acts/the-activities-regulations3/IX/50/) |

### Brazil

ANP regulates operational safety of offshore petroleum facilities, subsea systems and wells. Check labour and maritime requirements separately. See [sgss](https://www.gov.br/anp/pt-br/assuntos/exploracao-e-producao-de-oleo-e-gas/seguranca-operacional/gerenciamento-de-seguranca-operacional-de-sistemas-submarinos-sgss), [sgso](https://www.gov.br/anp/pt-br/assuntos/exploracao-e-producao-de-oleo-e-gas/seguranca-operacional/gerenciamento-de-seguranca-operacional-sgso), [sgip](https://www.gov.br/anp/pt-br/assuntos/exploracao-e-producao-de-oleo-e-gas/seguranca-operacional/sistema-de-gerenciamento-da-integridade-de-pocos-sgip).

| ID | Regulator and status | Instrument | Cited codes and known editions | Scope | Sources |
|---|---|---|---|---|---|
| BR1 | ANP · required | Resolution 41/2015, SGSS 20.2.1–2 | not established | For covered subsea systems identify the principal recognised design standard and justify compatible provisions for gaps. A single prescribed API, DNV, ISO or ASME calculation code is not established. | [sgss](https://www.gov.br/anp/pt-br/assuntos/exploracao-e-producao-de-oleo-e-gas/seguranca-operacional/gerenciamento-de-seguranca-operacional-de-sistemas-submarinos-sgss), [subsea](https://www.gov.br/anp/pt-br/assuntos/exploracao-e-producao-de-oleo-e-gas/seguranca-operacional/arq/regulamento_tecnico-sgss.pdf) |
| BR2 | ANP · required | Resolution 43/2007, SGSO | not established | Operational safety management for offshore drilling and production installations. A calculation standard is not established on the overview. | [sgso](https://www.gov.br/anp/pt-br/assuntos/exploracao-e-producao-de-oleo-e-gas/seguranca-operacional/gerenciamento-de-seguranca-operacional-sgso) |
| BR3 | ANP · required | Resolution 46/2016, SGIP | not established | Well integrity management. A kick volume formula is not established on the overview. | [sgip](https://www.gov.br/anp/pt-br/assuntos/exploracao-e-producao-de-oleo-e-gas/seguranca-operacional/sistema-de-gerenciamento-da-integridade-de-pocos-sgip) |
| BR4 | Ministry of Labour and Employment · required | NR-37 item 37.20.1 | NR-37, NR-12 | Covered platform cargo handling equipment. Check applicable national and international technical standards in the stated order. | [nr37](https://www.gov.br/trabalho-e-emprego/pt-br/assuntos/inspecao-do-trabalho/seguranca-e-saude-no-trabalho/ctpp-nrs/nr-37-atualizada-2023.pdf) |
| BR5 | Navy DPC · scope | Tug static pull survey | NORMAM-201 | Chapter 3 for open-water tug survey. The survey establishes available pull. Required tow force needs a separate calculation. | [dpc](https://www.marinha.mil.br/dpc/carta-de-servicos/autoriza%C3%A7%C3%A3o-para-vistoria-de-tra%C3%A7%C3%A3o-est%C3%A1tica-para-rebocadores) |

## Change review

1. Find the revised address under `sources` in the YAML. Check the effective date, asset boundary
   and incorporated edition. Keep proposals under `watch`. A regulator rename alone need not
   change a formula.
2. Locate the affected `rules` by source ID. Update the instrument, status, codes and topics.
   Match the union of old and new topics to `tools`. Check each affected port, its Python
   functions, any `other_python` modules, supplied factors and report wording.
3. Compare the previous and proposed basis on the same applicable cases, including both sides
   of each governing switch. If the formula changes, update the engine, port and parity cases
   together. Recheck [contract coverage](../../tests/contracts/test_mcp_ported_functions.py),
   rerun the selected sweeps and update both maps and the dates read.

For example, the [November proposal](https://www.govinfo.gov/content/pkg/FR-2026-11-24/html/2026-23859.htm)
would change the B31.8 reference from 2003 to 2022. It remains on watch. Start with
`US1` and run this lookup from the repository root in the Python test environment.

```python
from pathlib import Path
import yaml

mapping = yaml.safe_load(Path("docs/domains/sensitivity-map.yaml").read_text())
rule = mapping["rules"]["US1"]
for name, tool in mapping["tools"].items():
    if set(rule["topics"]).intersection(tool["topics"]):
        print(name, tool["port"], *tool["functions"])
```

The result includes `pipe_wall_thickness`, `pipe_burst`, `pipe_combined_loading` and
`pipe_pressure_containment_dnv`. Check the B31.8 joint and temperature inputs in the
wall tool first. Its ASME edition is not established. Check the other three for how
they label pressure limits. The proposal alone gives no basis to change API or DNV equations.
