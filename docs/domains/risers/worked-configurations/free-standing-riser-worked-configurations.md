# Free-standing risers · static worked configurations

## Summary

The two single-line offset risers (SLORs) and the bundle tower each have a pinned base, a submerged buoyancy can and a free-hanging jumper. Each nominal diameter is checked with the can intact and with one compartment flooded. All physical inputs and limits are generic assumptions. The [results file](free-standing-riser-results.json) retains both calculations.

| Case | Can | Base tension (kN) | Factor | Inclination (deg) | Nominal checks |
| --- | --- | --- | --- | --- | --- |
| hybrid-slor-1500m | intact | 1166.043 | 0.921919 | 1.62266 | pass |
| hybrid-slor-1500m | damaged | 748.415 | 0.591726 | 2.11304 | pass |
| hybrid-slor-2500m | intact | 1649.692 | 0.637858 | 1.92305 | pass |
| hybrid-slor-2500m | damaged | 937.908 | 0.362645 | 2.53587 | pass |
| hybrid-bundle-2000m | intact | 2796.013 | 0.471567 | 2.43774 | pass |
| hybrid-bundle-2000m | damaged | 1390.998 | 0.234601 | 3.22264 | pass |

Table A. A pass requires all five physical criteria and independent agreement for every listed quantity. Tables 1a to 3a give the limits and comparator values.

For hybrid-bundle-2000m in the damaged state, the 7.2 m can gives a base tension factor of 0.14615 (comparator 0.14615), below the assumed minimum of 0.2.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-12-14 | Initial static worked configurations to show buoyancy, tension and jumper screening for SLOR and bundle towers. |
| 1 | 2026-12-14 | Stated the static simplifications and fixed base-tension decimals to make the limits and precision explicit. |

Table D. Report revision history.

## Criteria and inputs

| Criterion | Limit | Basis |
| --- | --- | --- |
| Base effective tension (N) | > 0 | Positive effective tension required by issue 3949 |
| Base tension factor (1) | >= 0.2 | Example minimum base tension as a fraction of submerged tower weight (assumed) |
| Inclination in current (deg) | <= 4 | Example maximum tilt from vertical (assumed) |
| Minimum jumper radius (m) | >= 100 | Example static jumper MBR (assumed) |
| Can top depth (m) | >= 100 | Example minimum depth of the can crown (assumed) |

Table B. The physical limits apply to both states. Each linked YAML supplies the value, unit, status and source of each numeric input.

| Case | Lines | Weight per line (N/m) | Current (m/s) | Drag width (m) | Can diameter (m) | Height (m) | Dry mass (kg) | Compartments | Jumper (N/m) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| hybrid-slor-1500m | 1 | 930 | 0.4 | 0.32 | 4.6 | 20 | 90000 | 8 | 300 |
| hybrid-slor-2500m | 1 | 1110 | 0.45 | 0.38 | 5.6 | 23 | 145000 | 8 | 360 |
| hybrid-bundle-2000m | 3 | 1080 | 0.5 | 0.9 | 7.4 | 26 | 245000 | 8 | 950 |

Table C. Assumed loads and dimensions for the nominal configurations. Line and jumper weights include contents and displacement.

## Static balance

Depth increases downwards. For water depth d and upright tower length L, the gooseneck at the can underside is at d − L. Can top depth is d − L − h for cylinder height h. The vertical, pin-connected can transfers its net lift through the gooseneck. With diameter D, structural mass m and f of N equal compartments flooded, displacement is V = πD²h/4. Archimedes uplift less structural and ballast weights gives U = g(ρV − m − ρVf/N). This idealisation assigns all gross volume to the compartments.

The jumper has span X, rise Z to the hang-off, arc length S and submerged weight w per metre. For scale a and vertex x₀ the elevation above the gooseneck is y(x) = a[cosh((x − x₀)/a) − cosh(x₀/a)]. Integrating the arc gives 2a sinh(X/2a) = √(S² − Z²). Bisection sets the scale in this closed form and x₀ = X/2 − a atanh(Z/S). The can carries H = wa towards the host and P = H sinh(x₀/a) downwards. The minimum of R(x) = a cosh²((x − x₀)/a) occurs at the vertex or the nearest endpoint.

For n identical lines of submerged weight p per metre, tower weight W = npL. The vertical effective tension at distance s below the can is T(s) = U − P − nps. The factor is T(L)/W. A bundle uses one equivalent drag width B and one equivalent jumper. Uniform current v towards the host gives total tower drag F = ρ Cᴅ B v² L/2. Can and jumper drag are omitted.

At inclination α from vertical, a horizontal load at distance r from the base has moment arm r cos α. A vertical load has arm r sin α. Distributed drag and weight act at L/2. Equating moments gives (HL + FL/2) cos α = [(U − P)L − WL/2] sin α. Thus tan α = (H + F/2)/(U − P − W/2). A nonpositive restoring coefficient leaves inclination unestablished. The screen holds span, rise and tension at the upright geometry. It does not iterate the tower displacement against the jumper load. The tower is a rigid straight column; its bending and the projection of drag onto the tilted axis are neglected.

## Independent comparisons and diameter steps

The [math-only comparator](../../../../scripts/riser_capability/free_standing_riser_comparator.py) uses the unflooded volume, sums individual line weights and reconstructs tension upwards from the base. It inverts X = 2a asinh(√(S² − Z²)/(2a)), finds P from the signed arc to the vertex and checks radius from the squared tension. The restoring moment coefficient is T(L)L + WL/2. Removing drag leaves HL as the sole overturning coefficient for the zero-current check.

The numerical criterion is absolute difference divided by max(1, absolute comparator) in the listed units, evaluated before rounding. The tolerance in each input is assumed for numerical agreement. A disagreement leaves the quantity unestablished. Each diameter step holds structural mass, height, compartment count and all line loads fixed. Percentage change is 100 × (stepped factor / nominal factor − 1) for the same ballast state. The sensitivity tables assess the factor alone.

## hybrid-slor-1500m

[Input YAML](../../../../examples/workflows/riser-worked-configurations/hybrid-slor-1500m.yml) · [Elevation SVG](figures/hybrid-slor-1500m.svg)

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 760 450" role="img" aria-label="hybrid-slor-1500m elevation">
  <title>SLOR at 1500 m water depth</title>
  <g fill="none" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round">
    <path d="M20 56H740 M20 408H740" opacity=".65"/>
    <path d="M32 56V408 M26 62L32 56L38 62 M26 402L32 408L38 402"/>
    <path d="M526 36H708L686 69H548Z M584 36V14H638V36 M572 69V74" stroke-width="2.5"/>
    <path d="M184 114H240V194H184Z M170 114H105 M170 194H105" stroke-width="2"/>
    <path d="M184 124h56 M184 134h56 M184 144h56 M184 154h56 M184 164h56 M184 174h56 M184 184h56" stroke-width="1"/>
    <path d="M212 194V394" stroke-width="3"/>
    <polyline points="212.00,194.00 223.25,200.00 234.50,205.31 245.75,209.97 257.00,213.99 268.25,217.41 279.50,220.24 290.75,222.50 302.00,224.20 313.25,225.34 324.50,225.95 335.75,226.01 347.00,225.54 358.25,224.52 369.50,222.95 380.75,220.82 392.00,218.13 403.25,214.85 414.50,210.97 425.75,206.46 437.00,201.30 448.25,195.47 459.50,188.92 470.75,181.63 482.00,173.55 493.25,164.63 504.50,154.83 515.75,144.09 527.00,132.35 538.25,119.55 549.50,105.61 560.75,90.45 572.00,74.00" stroke-width="3"/>
    <path d="M186 408L212 394L238 408Z M163 408H261 M171 416L179 408 M191 416L199 408 M211 416L219 408 M231 416L239 408 M251 416L259 408"/>
    <path d="M122 288H180L171 283 M180 288L171 293 M122 310H180L171 305 M180 310L171 315"/>
    <path d="M212 107V73L207 82 M212 73L217 82 M247 155H315 M232 317H307" />
    <g fill="currentColor"><circle cx="212" cy="194" r="4"/><circle cx="572" cy="74" r="4"/><circle cx="212" cy="394" r="4"/></g>
  </g>
  <g fill="currentColor" font-family="sans-serif" font-size="15">
    <text x="24" y="34">Sea surface</text><text x="656" y="26" font-weight="bold">Host</text>
    <text x="588" y="96">Hang-off · 10 m</text>
    <text x="227" y="96">Uplift</text><text x="177" y="103" text-anchor="end">Can top</text>
    <text x="325" y="151" font-weight="bold">Buoyancy can</text>
    <text x="325" y="171">Ø 4.6 × 20 m</text>
    <text x="178" y="215" text-anchor="end">Gooseneck</text>
    <text x="407" y="269" font-weight="bold">Flexible jumper</text>
    <text x="407" y="290">250 m span · 340 m arc</text>
    <text x="111" y="271">Current</text><text x="316" y="322" font-weight="bold">SLOR tower · 1360 m</text>
    <text x="248" y="393">Pinned base</text><text x="25" y="435">Seabed</text>
    <text x="57" y="243" transform="rotate(-90 57 243)" text-anchor="middle">1500 m water depth</text>
    <text x="738" y="435" text-anchor="end">Upright reference · not to scale</text>
  </g>
</svg>

Figure 1. Intact upright arrangement. Flooding adds seawater mass at unchanged dimensions.

| Quantity | Limit | Intact | Comparator | Status | One flooded | Comparator | Status |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Can net uplift (N) | Agreement | 2.45843e+06 | 2.45843e+06 | pass | 2.0408e+06 | 2.0408e+06 | pass |
| Tower submerged weight (N) | Agreement | 1.2648e+06 | 1.2648e+06 | pass | 1.2648e+06 | 1.2648e+06 | pass |
| Jumper horizontal load (N) | Agreement | 31319.3 | 31319.3 | pass | 31319.3 | 31319.3 | pass |
| Jumper downward load (N) | Agreement | 27586.2 | 27586.2 | pass | 27586.2 | 27586.2 | pass |
| Tower drag (N) | Agreement | 39255 | 39255 | pass | 39255 | 39255 | pass |
| Top effective tension (N) | Agreement | 2.43084e+06 | 2.43084e+06 | pass | 2.01321e+06 | 2.01321e+06 | pass |
| Midpoint effective tension (N) | Agreement | 1.79844e+06 | 1.79844e+06 | pass | 1.38081e+06 | 1.38081e+06 | pass |
| Base effective tension (N) | > 0 | 1.16604e+06 | 1.16604e+06 | pass | 748415 | 748415 | pass |
| Base tension factor (1) | >= 0.2 | 0.921919 | 0.921919 | pass | 0.591726 | 0.591726 | pass |
| Zero-current inclination (deg) | Agreement | 0.997688 | 0.997688 | pass | 1.29935 | 1.29935 | pass |
| Inclination in current (deg) | <= 4 | 1.62266 | 1.62266 | pass | 2.11304 | 2.11304 | pass |
| Minimum jumper radius (m) | >= 100 | 104.398 | 104.398 | pass | 104.398 | 104.398 | pass |
| Can top depth (m) | >= 100 | 120 | 120 | pass | 120 | 120 | pass |

Table 1a. Nominal diameter. Each row requires numerical agreement ≤ 1e-09. Physical limits use the units in the first column and the bases in the criteria table.

| State | Diameter (m) | Factor | Comparator | Factor ≥ 0.2 | Change (%) | Comparator (%) | Agreement |
| --- | --- | --- | --- | --- | --- | --- | --- |
| intact | 4.4 | 0.697213 | 0.697213 | pass | -24.4 | -24.4 | pass |
| intact | 4.6 | 0.921919 | 0.921919 | pass | 0.0 | 0.0 | pass |
| intact | 4.8 | 1.15661 | 1.15661 | pass | 25.5 | 25.5 | pass |
| damaged | 4.4 | 0.395108 | 0.395108 | pass | -33.2 | -33.2 | pass |
| damaged | 4.6 | 0.591726 | 0.591726 | pass | 0.0 | 0.0 | pass |
| damaged | 4.8 | 0.797082 | 0.797082 | pass | 34.7 | 34.7 | pass |

Table 1b. Base tension factor sensitivity. Both comparisons require agreement ≤ 1e-09.

## hybrid-slor-2500m

[Input YAML](../../../../examples/workflows/riser-worked-configurations/hybrid-slor-2500m.yml) · [Elevation SVG](figures/hybrid-slor-2500m.svg)

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 760 450" role="img" aria-label="hybrid-slor-2500m elevation">
  <title>SLOR at 2500 m water depth</title>
  <g fill="none" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round">
    <path d="M20 56H740 M20 408H740" opacity=".65"/>
    <path d="M32 56V408 M26 62L32 56L38 62 M26 402L32 408L38 402"/>
    <path d="M526 36H708L686 69H548Z M584 36V14H638V36 M572 69V74" stroke-width="2.5"/>
    <path d="M184 114H240V194H184Z M170 114H105 M170 194H105" stroke-width="2"/>
    <path d="M184 124h56 M184 134h56 M184 144h56 M184 154h56 M184 164h56 M184 174h56 M184 184h56" stroke-width="1"/>
    <path d="M212 194V394" stroke-width="3"/>
    <polyline points="212.00,194.00 223.25,198.99 234.50,203.38 245.75,207.21 257.00,210.48 268.25,213.22 279.50,215.44 290.75,217.15 302.00,218.36 313.25,219.07 324.50,219.28 335.75,219.01 347.00,218.24 358.25,216.97 369.50,215.21 380.75,212.93 392.00,210.12 403.25,206.78 414.50,202.89 425.75,198.43 437.00,193.37 448.25,187.69 459.50,181.37 470.75,174.37 482.00,166.66 493.25,158.20 504.50,148.94 515.75,138.86 527.00,127.88 538.25,115.97 549.50,103.07 560.75,89.10 572.00,74.00" stroke-width="3"/>
    <path d="M186 408L212 394L238 408Z M163 408H261 M171 416L179 408 M191 416L199 408 M211 416L219 408 M231 416L239 408 M251 416L259 408"/>
    <path d="M122 288H180L171 283 M180 288L171 293 M122 310H180L171 305 M180 310L171 315"/>
    <path d="M212 107V73L207 82 M212 73L217 82 M247 155H315 M232 317H307" />
    <g fill="currentColor"><circle cx="212" cy="194" r="4"/><circle cx="572" cy="74" r="4"/><circle cx="212" cy="394" r="4"/></g>
  </g>
  <g fill="currentColor" font-family="sans-serif" font-size="15">
    <text x="24" y="34">Sea surface</text><text x="656" y="26" font-weight="bold">Host</text>
    <text x="588" y="96">Hang-off · 10 m</text>
    <text x="227" y="96">Uplift</text><text x="177" y="103" text-anchor="end">Can top</text>
    <text x="325" y="151" font-weight="bold">Buoyancy can</text>
    <text x="325" y="171">Ø 5.6 × 23 m</text>
    <text x="178" y="215" text-anchor="end">Gooseneck</text>
    <text x="407" y="269" font-weight="bold">Flexible jumper</text>
    <text x="407" y="290">300 m span · 400 m arc</text>
    <text x="111" y="271">Current</text><text x="316" y="322" font-weight="bold">SLOR tower · 2330 m</text>
    <text x="248" y="393">Pinned base</text><text x="25" y="435">Seabed</text>
    <text x="57" y="243" transform="rotate(-90 57 243)" text-anchor="middle">2500 m water depth</text>
    <text x="738" y="435" text-anchor="end">Upright reference · not to scale</text>
  </g>
</svg>

Figure 2. Intact upright arrangement. Flooding adds seawater mass at unchanged dimensions.

| Quantity | Limit | Intact | Comparator | Status | One flooded | Comparator | Status |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Can net uplift (N) | Agreement | 4.27231e+06 | 4.27231e+06 | pass | 3.56052e+06 | 3.56052e+06 | pass |
| Tower submerged weight (N) | Agreement | 2.5863e+06 | 2.5863e+06 | pass | 2.5863e+06 | 2.5863e+06 | pass |
| Jumper horizontal load (N) | Agreement | 48271.2 | 48271.2 | pass | 48271.2 | 48271.2 | pass |
| Jumper downward load (N) | Agreement | 36317.1 | 36317.1 | pass | 36317.1 | 36317.1 | pass |
| Tower drag (N) | Agreement | 101077 | 101077 | pass | 101077 | 101077 | pass |
| Top effective tension (N) | Agreement | 4.23599e+06 | 4.23599e+06 | pass | 3.52421e+06 | 3.52421e+06 | pass |
| Midpoint effective tension (N) | Agreement | 2.94284e+06 | 2.94284e+06 | pass | 2.23106e+06 | 2.23106e+06 | pass |
| Base effective tension (N) | > 0 | 1.64969e+06 | 1.64969e+06 | pass | 937908 | 937908 | pass |
| Base tension factor (1) | >= 0.2 | 0.637858 | 0.637858 | pass | 0.362645 | 0.362645 | pass |
| Zero-current inclination (deg) | Agreement | 0.939735 | 0.939735 | pass | 1.23946 | 1.23946 | pass |
| Inclination in current (deg) | <= 4 | 1.92305 | 1.92305 | pass | 2.53587 | 2.53587 | pass |
| Minimum jumper radius (m) | >= 100 | 134.087 | 134.087 | pass | 134.087 | 134.087 | pass |
| Can top depth (m) | >= 100 | 147 | 147 | pass | 147 | 147 | pass |

Table 2a. Nominal diameter. Each row requires numerical agreement ≤ 1e-09. Physical limits use the units in the first column and the bases in the criteria table.

| State | Diameter (m) | Factor | Comparator | Factor ≥ 0.2 | Change (%) | Comparator (%) | Agreement |
| --- | --- | --- | --- | --- | --- | --- | --- |
| intact | 5.4 | 0.483402 | 0.483402 | pass | -24.2 | -24.2 | pass |
| intact | 5.6 | 0.637858 | 0.637858 | pass | 0.0 | 0.0 | pass |
| intact | 5.8 | 0.797931 | 0.797931 | pass | 25.1 | 25.1 | pass |
| damaged | 5.4 | 0.227495 | 0.227495 | pass | -37.3 | -37.3 | pass |
| damaged | 5.6 | 0.362645 | 0.362645 | pass | 0.0 | 0.0 | pass |
| damaged | 5.8 | 0.502709 | 0.502709 | pass | 38.6 | 38.6 | pass |

Table 2b. Base tension factor sensitivity. Both comparisons require agreement ≤ 1e-09.

## hybrid-bundle-2000m

[Input YAML](../../../../examples/workflows/riser-worked-configurations/hybrid-bundle-2000m.yml) · [Elevation SVG](figures/hybrid-bundle-2000m.svg)

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 760 450" role="img" aria-label="hybrid-bundle-2000m elevation">
  <title>Bundle at 2000 m water depth</title>
  <g fill="none" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round">
    <path d="M20 56H740 M20 408H740" opacity=".65"/>
    <path d="M32 56V408 M26 62L32 56L38 62 M26 402L32 408L38 402"/>
    <path d="M526 36H708L686 69H548Z M584 36V14H638V36 M572 69V74" stroke-width="2.5"/>
    <path d="M184 114H240V194H184Z M170 114H105 M170 194H105" stroke-width="2"/>
    <path d="M184 124h56 M184 134h56 M184 144h56 M184 154h56 M184 164h56 M184 174h56 M184 184h56" stroke-width="1"/>
    <path d="M204 194V394 M212 194V394 M220 194V394" stroke-width="3"/>
    <polyline points="212.00,194.00 223.25,200.16 234.50,205.62 245.75,210.41 257.00,214.57 268.25,218.10 279.50,221.03 290.75,223.37 302.00,225.15 313.25,226.36 324.50,227.01 335.75,227.11 347.00,226.66 358.25,225.66 369.50,224.10 380.75,221.96 392.00,219.25 403.25,215.94 414.50,212.03 425.75,207.47 437.00,202.26 448.25,196.37 459.50,189.75 470.75,182.38 482.00,174.22 493.25,165.22 504.50,155.33 515.75,144.50 527.00,132.67 538.25,119.78 549.50,105.76 560.75,90.52 572.00,74.00" stroke-width="3"/>
    <path d="M186 408L212 394L238 408Z M163 408H261 M171 416L179 408 M191 416L199 408 M211 416L219 408 M231 416L239 408 M251 416L259 408"/>
    <path d="M122 288H180L171 283 M180 288L171 293 M122 310H180L171 305 M180 310L171 315"/>
    <path d="M212 107V73L207 82 M212 73L217 82 M247 155H315 M232 317H307" />
    <g fill="currentColor"><circle cx="212" cy="194" r="4"/><circle cx="572" cy="74" r="4"/><circle cx="212" cy="394" r="4"/></g>
  </g>
  <g fill="currentColor" font-family="sans-serif" font-size="15">
    <text x="24" y="34">Sea surface</text><text x="656" y="26" font-weight="bold">Host</text>
    <text x="588" y="96">Hang-off · 10 m</text>
    <text x="227" y="96">Uplift</text><text x="177" y="103" text-anchor="end">Can top</text>
    <text x="325" y="151" font-weight="bold">Buoyancy can</text>
    <text x="325" y="171">Ø 7.4 × 26 m</text>
    <text x="178" y="215" text-anchor="end">Gooseneck</text>
    <text x="407" y="269" font-weight="bold">Flexible jumper</text>
    <text x="407" y="290">320 m span · 430 m arc</text>
    <text x="111" y="271">Current</text><text x="316" y="322" font-weight="bold">Bundle tower · 1830 m</text>
    <text x="248" y="393">Pinned base</text><text x="25" y="435">Seabed</text>
    <text x="57" y="243" transform="rotate(-90 57 243)" text-anchor="middle">2000 m water depth</text>
    <text x="738" y="435" text-anchor="end">Upright reference · not to scale</text>
  </g>
</svg>

Figure 3. Intact upright arrangement. Flooding adds seawater mass at unchanged dimensions.

| Quantity | Limit | Intact | Comparator | Status | One flooded | Comparator | Status |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Can net uplift (N) | Agreement | 8.8375e+06 | 8.8375e+06 | pass | 7.43248e+06 | 7.43248e+06 | pass |
| Tower submerged weight (N) | Agreement | 5.9292e+06 | 5.9292e+06 | pass | 5.9292e+06 | 5.9292e+06 | pass |
| Jumper horizontal load (N) | Agreement | 129180 | 129180 | pass | 129180 | 129180 | pass |
| Jumper downward load (N) | Agreement | 112284 | 112284 | pass | 112284 | 112284 | pass |
| Tower drag (N) | Agreement | 232124 | 232124 | pass | 232124 | 232124 | pass |
| Top effective tension (N) | Agreement | 8.72521e+06 | 8.72521e+06 | pass | 7.3202e+06 | 7.3202e+06 | pass |
| Midpoint effective tension (N) | Agreement | 5.76061e+06 | 5.76061e+06 | pass | 4.3556e+06 | 4.3556e+06 | pass |
| Base effective tension (N) | > 0 | 2.79601e+06 | 2.79601e+06 | pass | 1.391e+06 | 1.391e+06 | pass |
| Base tension factor (1) | >= 0.2 | 0.471567 | 0.471567 | pass | 0.234601 | 0.234601 | pass |
| Zero-current inclination (deg) | Agreement | 1.28463 | 1.28463 | pass | 1.6988 | 1.6988 | pass |
| Inclination in current (deg) | <= 4 | 2.43774 | 2.43774 | pass | 3.22264 | 3.22264 | pass |
| Minimum jumper radius (m) | >= 100 | 135.979 | 135.979 | pass | 135.979 | 135.979 | pass |
| Can top depth (m) | >= 100 | 144 | 144 | pass | 144 | 144 | pass |

Table 3a. Nominal diameter. Each row requires numerical agreement ≤ 1e-09. Physical limits use the units in the first column and the bases in the criteria table.

| State | Diameter (m) | Factor | Comparator | Factor ≥ 0.2 | Change (%) | Comparator (%) | Agreement |
| --- | --- | --- | --- | --- | --- | --- | --- |
| intact | 7.2 | 0.37048 | 0.37048 | pass | -21.4 | -21.4 | pass |
| intact | 7.4 | 0.471567 | 0.471567 | pass | 0.0 | 0.0 | pass |
| intact | 7.6 | 0.575423 | 0.575423 | pass | 22.0 | 22.0 | pass |
| damaged | 7.2 | 0.14615 | 0.14615 | violation | -37.7 | -37.7 | pass |
| damaged | 7.4 | 0.234601 | 0.234601 | pass | 0.0 | 0.0 | pass |
| damaged | 7.6 | 0.325476 | 0.325476 | pass | 38.7 | 38.7 | pass |

Table 3b. Base tension factor sensitivity. Both comparisons require agreement ≤ 1e-09.

## What is not established

- Static simplifications retain the upright jumper geometry, one-way inclination and a rigid tower; bending, drag projection onto the tilted axis, and can and jumper drag are omitted.
- Dynamic response is not established without wave and host motion histories and a coupled dynamic model.
- VIV of the tower is not established without modal properties, current profiles and a vortex-induced vibration analysis.
- Can-tether fatigue is not established without local stress cycles, connection details and fatigue curves.
- Installation is not established without deployment load cases, handling limits and installation sequence analysis.

## Reproduce appendix

Run from the repository root. The check compares the JSON, this report and all three elevation files byte for byte without writing them.

```bash
PYTHONPATH=src uv run python scripts/riser_capability/build_free_standing_riser_worked_configurations.py
PYTHONPATH=src uv run python scripts/riser_capability/build_free_standing_riser_worked_configurations.py --check
PYTHONPATH=src uv run python -m pytest tests/subsea/riser/test_free_standing_riser.py tests/riser_capability/test_free_standing_riser_worked_configurations.py -q
PYTHONPATH=src uv run python scripts/enforcement/check-engineering-register.py docs/domains/risers/worked-configurations/free-standing-riser-worked-configurations.md
```

## Run-it-yourself prompt

> Rebuild the three generic riser cases and run the checks above. For the bundle with one flooded compartment, calculate the retained dry volume, base tension and factor by hand. Compare both diameter steps with the nominal factor and the input limit. Explain which evidence is still missing for dynamic response, VIV, fatigue and installation.
