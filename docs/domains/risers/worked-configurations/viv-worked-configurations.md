# Riser VIV screening under three assumed currents

27 of 27 runs escalate. Between 4 and 37 distinct modes lock in per run.
None of the inputs supplies a unit modal stress amplitude. The greatest final-mode Vr is
0.965274, below the workflow coverage limit of 1.
The [JSON results](viv-results.json) give the modal records and the workflow's reasons for every tension and profile.

Changing tension can move a mode out of lock-in even as its frequency rises.
The highest excited frequency then moves to a different mode. Each table tracks the mode number as well as the frequency.
With lock-in and no modal stress supplied, escalation is certain. Escalation alone does not distinguish the cases; mode counts and frequencies do.

**Fatigue damage from VIV is not established.** Escalation leaves the damage rate null. Establishing a screening rate requires modal stress and a workflow calculation with a cited S-N curve. The default curve selection alone supplies no damage evidence. In-line fatigue remains unassessed.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-12-14 | Initial worked VIV screens and independent comparisons. |
| 1 | 2026-12-14 | Clarified mass convention, SCR scope and load provenance to make assumptions explicit. |
| 2 | 2026-12-14 | Extended the lower-span frequency limitation to the drilling riser because its effective tension also decreases with depth. |
| 3 | 2026-12-15 | Quantified the lower-span tension limitation with conditional static estimates and explicit added-mass assumptions. |
| 4 | 2026-12-15 | Clarified the added-mass assumption and modal-coverage limit; selected vertical estimates by case identity. |
| 5 | 2026-12-15 | Stated that decreasing tension raises locked-mode counts and required both vertical cases for the static estimates. |

## Inputs and scope

Each case uses one uniform pinned span. The assumed constant effective tension equals the top tension, including in the ±20 % sensitivity specified by #3952. This omits tension variation, joints and end flexibility. The 1500 m SCR uses only an assumed 300 m straight upper segment with the worked zero-offset top load. The curved span and touchdown are excluded.
For the drilling riser and the TTR, constant top-tension modes give an upper bound on frequency for the lower span when effective tension decreases under submerged weight. The uniform tension sensitivity does not represent that spatial variation.
Mode counts and the "last mode Vr below 1" coverage check hold for the constant-tension model only, because lower frequencies raise Vr.
The published locked-mode counts are low for the two vertical cases when tension decreases along the span; modal coverage must be reassessed.
The drilling-riser label is an interpretation of a catalogue pipe-section row; the catalogue does not classify that row as a drilling riser.

The mass ratio m* includes added mass because this example uses the same assumed total inertial mass as the frequency calculation; the conventional VIV mass ratio excludes added mass. This convention affects the A/D estimate and its escalation criterion, but not the frequencies or lock-in flags. Separate structural and contents masses are not established here.

For an illustrative static balance only, take added-mass coefficient C_A = 1.0 (assumed; the potential-flow value for a circular cylinder in unbounded fluid), seawater density 1025 kg/m³ and gravity 9.81 m/s². With no buoyancy modules and a vertical span, subtract added mass from total inertial mass before applying buoyancy: T_bottom = T_top − [m_total − (C_A + 1)ρπD²/4]gL, where D is OD and ρ is seawater density. The coefficient is not established by the workflow inputs; a different coefficient changes these estimates.
These conditional estimates are not additional workflow inputs or a variable-tension solution. They show why the uniform ±20 % tension sensitivity does not cover the spatial variation.

| Case | Tension loss (MN) | Estimated bottom tension (MN) |
| --- | --- | --- |
| Drilling riser | 4.4 | 1.6 |
| Top-tensioned riser (TTR) | 1.9 | 1.1 |

Table 1a. Conditional static estimates for the vertical cases, without buoyancy modules.


Current stations are fractions of each span: for the 300 m SCR segment, the linear profile reaches 0.05 m/s at 300 m along the span and the slab steps at 75 m. These stations differ from those of the 1500 m cases.
The full current speed is assumed normal to the straight pinned SCR segment; the hang-off inclination does not reduce normal velocity.

| Case | Water depth (m) | Span (m) | OD (m) | Wall (mm) | Mass incl. contents and added mass (kg/m) | Base T (kN) | Modes checked |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Drilling riser | 1524 | 1524 | 0.5334 | 22.225 | 750 | 6000.000 | 26 |
| Top-tensioned riser (TTR) | 1500 | 1500 | 0.2731 | 25.400 | 250 | 3000.000 | 40 |
| Steel catenary riser (SCR), straight upper section | 1500 | 300 | 0.27305 | 21.438 | 230 | 2422.840 | 10 |

Table 1. Depth and section dimensions come from the [catalogue](../../../../data/riser_database/config_catalog.csv) and [worked SCR](scr-slwr-results.json). Mass includes contents and added mass. Masses, modal counts and the drilling and TTR loads are assumed for this example. Each input lists units, status and source.

The uniform profile holds 0.22 m/s throughout. The linearly sheared profile falls
from 0.30 to 0.05 m/s. The slab steps from 0.36
to 0.12 m/s at 25% of the span. All speeds and stations are assumed for #3952. No regional metocean claim is made. The router uses speed extrema only, so two profiles with the same extrema produce identical screening results.

## Criteria and independent comparisons

The dimensionless reduced-velocity bands come from [`src/digitalmodel/viv_screening/workflow.py:23-24`](../../../../src/digitalmodel/viv_screening/workflow.py#L23-L24). A mode locks in when its Vr = U/(fₙD) interval intersects **[4, 8] cross-flow (CF)** or **[1, 3.5] in-line (IL)**, endpoints included ([lines 69–90](../../../../src/digitalmodel/viv_screening/workflow.py#L69-L90)). A mode flagged in both directions counts once. These are implemented screening criteria. No independent standard limit is asserted.

The [workflow escalation tests](../../../../src/digitalmodel/viv_screening/workflow.py#L119-L144) are T1 for lock-in without modal stress, T2 for cross-flow A/D > 0.8, T3 for at least three unique locked modes, T4 for last-mode Vr high ≥ 1 and T5 for Reynolds number outside [300, 10⁷]. The amplitude criterion uses the workflow's rounded A/D. The tests reconstruct it from the parabolic
[response curve](../../../../src/digitalmodel/orcaflex/viv_screening.py#L352-L369) and check the reasons against
the modal results. Physical response is not established because spatial forcing and modal stresses are absent.

The builder runs `digitalmodel.viv_screening.workflow.router` using the repository's Python code.
No licensed solver is required. The independent calculation uses only `math` and the inputs. With k = nπ/L and I = π(OD⁴ − ID⁴)/64, the tensioned string gives fₛ = (n / 2L) √(T / m). The pinned-beam comparator combines fₛ and k²√(EI/m)/(2π) in quadrature. Its frequency converts both bands to current-speed windows for an independent intersection check. All 684 beam frequencies and Vr endpoints agree within 1e-09 relative (assumed allowance for CSV rounding). All direction flags match exactly.

String dominance uses EI k²/T ≤ 0.10 (assumed for this comparison). The frequency increase √(1 + 0.10) − 1 is below 5 %, the assumed comparison limit. The largest absolute difference among 645 qualifying mode records is 4.815 %. The tables show Δf = 100 × (beam/string − 1). Outside that range only the pinned-beam comparator applies.

## Drilling riser in 1524 m

Workflow inputs for [uniform](../../../../examples/workflows/riser-worked-configurations/viv-drilling-1524m-uniform.yml), [linear](../../../../examples/workflows/riser-worked-configurations/viv-drilling-1524m-linear.yml), [slab](../../../../examples/workflows/riser-worked-configurations/viv-drilling-1524m-slab.yml).

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1040 415" role="img" aria-labelledby="viv-drilling-1524m-title viv-drilling-1524m-desc">
<title id="viv-drilling-1524m-title">Drilling riser · 1524 m water depth</title>
<desc id="viv-drilling-1524m-desc">Depth below the top increases downwards. Each current is beside the normalised envelope of the lowest cross-flow mode at base tension.</desc>
<g fill="currentColor" font-family="sans-serif" font-size="16" text-anchor="middle">
<text x="520" y="26" font-size="21" font-weight="bold">Drilling riser · 1524 m water depth</text>
<text x="46" y="90">Depth (m)</text>
<text x="80" y="117" text-anchor="end">0</text>
<path d="M90 112H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="177" text-anchor="end">381</text>
<path d="M90 172H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="237" text-anchor="end">762</text>
<path d="M90 232H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="297" text-anchor="end">1143</text>
<path d="M90 292H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="357" text-anchor="end">1524</text>
<path d="M90 352H1010" stroke="currentColor" opacity=".23"/>
<g transform="translate(115 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Uniform</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 2</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="66,0 66,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,5.00 13.46,10.00 19.90,15.00 26.00,20.00 31.66,25.00 36.77,30.00 41.25,35.00 45.03,40.00 48.04,45.00 50.23,50.00 51.56,55.00 52.00,60.00 51.56,65.00 50.23,70.00 48.04,75.00 45.03,80.00 41.25,85.00 36.77,90.00 31.66,95.00 26.00,100.00 19.90,105.00 13.46,110.00 6.79,115.00 0.00,120.00 6.79,125.00 13.46,130.00 19.90,135.00 26.00,140.00 31.66,145.00 36.77,150.00 41.25,155.00 45.03,160.00 48.04,165.00 50.23,170.00 51.56,175.00 52.00,180.00 51.56,185.00 50.23,190.00 48.04,195.00 45.03,200.00 41.25,205.00 36.77,210.00 31.66,215.00 26.00,220.00 19.90,225.00 13.46,230.00 6.79,235.00 0.00,240.00 -0.00,240.00 -6.79,235.00 -13.46,230.00 -19.90,225.00 -26.00,220.00 -31.66,215.00 -36.77,210.00 -41.25,205.00 -45.03,200.00 -48.04,195.00 -50.23,190.00 -51.56,185.00 -52.00,180.00 -51.56,175.00 -50.23,170.00 -48.04,165.00 -45.03,160.00 -41.25,155.00 -36.77,150.00 -31.66,145.00 -26.00,140.00 -19.90,135.00 -13.46,130.00 -6.79,125.00 -0.00,120.00 -6.79,115.00 -13.46,110.00 -19.90,105.00 -26.00,100.00 -31.66,95.00 -36.77,90.00 -41.25,85.00 -45.03,80.00 -48.04,75.00 -50.23,70.00 -51.56,65.00 -52.00,60.00 -51.56,55.00 -50.23,50.00 -48.04,45.00 -45.03,40.00 -41.25,35.00 -36.77,30.00 -31.66,25.00 -26.00,20.00 -19.90,15.00 -13.46,10.00 -6.79,5.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="66" y="263">0.22</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<g transform="translate(425 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Linear</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 1</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="90,0 15,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,10.00 13.46,20.00 19.90,30.00 26.00,40.00 31.66,50.00 36.77,60.00 41.25,70.00 45.03,80.00 48.04,90.00 50.23,100.00 51.56,110.00 52.00,120.00 51.56,130.00 50.23,140.00 48.04,150.00 45.03,160.00 41.25,170.00 36.77,180.00 31.66,190.00 26.00,200.00 19.90,210.00 13.46,220.00 6.79,230.00 0.00,240.00 -0.00,240.00 -6.79,230.00 -13.46,220.00 -19.90,210.00 -26.00,200.00 -31.66,190.00 -36.77,180.00 -41.25,170.00 -45.03,160.00 -48.04,150.00 -50.23,140.00 -51.56,130.00 -52.00,120.00 -51.56,110.00 -50.23,100.00 -48.04,90.00 -45.03,80.00 -41.25,70.00 -36.77,60.00 -31.66,50.00 -26.00,40.00 -19.90,30.00 -13.46,20.00 -6.79,10.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="15" y="263">0.05</text>
<text x="90" y="263">0.30</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<g transform="translate(735 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Slab</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 1</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="108,0 108,60 36,60 36,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,10.00 13.46,20.00 19.90,30.00 26.00,40.00 31.66,50.00 36.77,60.00 41.25,70.00 45.03,80.00 48.04,90.00 50.23,100.00 51.56,110.00 52.00,120.00 51.56,130.00 50.23,140.00 48.04,150.00 45.03,160.00 41.25,170.00 36.77,180.00 31.66,190.00 26.00,200.00 19.90,210.00 13.46,220.00 6.79,230.00 0.00,240.00 -0.00,240.00 -6.79,230.00 -13.46,220.00 -19.90,210.00 -26.00,200.00 -31.66,190.00 -36.77,180.00 -41.25,170.00 -45.03,160.00 -48.04,150.00 -50.23,140.00 -51.56,130.00 -52.00,120.00 -51.56,110.00 -50.23,100.00 -48.04,90.00 -45.03,80.00 -41.25,70.00 -36.77,60.00 -31.66,50.00 -26.00,40.00 -19.90,30.00 -13.46,20.00 -6.79,10.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="36" y="263">0.12</text>
<text x="108" y="263">0.36</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<text x="520" y="403">Base tension · assumed current and normalised pinned mode envelope (1)</text>
</g>
</svg>

[Figure viv-drilling-1524m](figures/viv-drilling-1524m.svg). Depth runs down the 1524 m span. Each envelope shows ±|sin(nπz/L)| for the lowest cross-flow lock-in mode at base tension. These analytical shapes illustrate the pinned boundary assumption. The router does not predict spatial response.

| Profile | ΔT (%) | T (kN) | Excited | Δcount (%) | Highest n | Highest Hz | ΔHz (%) | Peak A/D | Escalation |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| uniform | +0 | 6000.000 | 11 | +0.00 | 13 | 0.386962 | +0.00 | 0.7300 | T1, T3 |
| uniform | -20 | 4800.000 | 13 | +18.18 | 15 | 0.403069 | +4.16 | 0.8446 | T1, T2, T3 |
| uniform | +20 | 7200.000 | 11 | +0.00 | 12 | 0.389689 | +0.70 | 0.9479 | T1, T2, T3 |
| linear | +0 | 6000.000 | 18 | +0.00 | 18 | 0.542659 | +0.00 | 0.9902 | T1, T2, T3 |
| linear | -20 | 4800.000 | 20 | +11.11 | 20 | 0.546944 | +0.79 | 0.9902 | T1, T2, T3 |
| linear | +20 | 7200.000 | 17 | -5.56 | 17 | 0.557628 | +2.76 | 0.9902 | T1, T2, T3 |
| slab | +0 | 6000.000 | 22 | +0.00 | 22 | 0.671803 | +0.00 | 0.9902 | T1, T2, T3 |
| slab | -20 | 4800.000 | 23 | +4.55 | 24 | 0.667623 | -0.62 | 0.9902 | T1, T2, T3 |
| slab | +20 | 7200.000 | 20 | -9.09 | 20 | 0.661004 | -1.61 | 0.9902 | T1, T2, T3 |

Table viv-drilling-1524m-1. Unique locked modes and their highest frequency. Each percentage uses 100 × (value/base − 1) with the same profile. Escalation applies to the whole run.

| n | Beam (Hz) | String (Hz) | Δf (%) | String dominated | Uniform Vr | Linear Vr | Slab Vr |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | 0.029347 | 0.029345 | 0.009 | yes | 14.054 – | 3.194–19.165 CF+IL | 7.666–22.998 CF |
| 2 | 0.058710 | 0.058689 | 0.034 | yes | 7.025 CF | 1.597–9.580 CF+IL | 3.832–11.496 CF |
| 3 | 0.088102 | 0.088034 | 0.077 | yes | 4.681 CF | 1.064–6.384 CF+IL | 2.554–7.661 CF+IL |
| 4 | 0.117540 | 0.117379 | 0.137 | yes | 3.509 – | 0.798–4.785 CF+IL | 1.914–5.742 CF+IL |
| 5 | 0.147037 | 0.146724 | 0.214 | yes | 2.805 IL | 0.638–3.825 IL | 1.530–4.590 CF+IL |
| 6 | 0.176610 | 0.176068 | 0.308 | yes | 2.335 IL | 0.531–3.185 IL | 1.274–3.821 IL |
| 7 | 0.206273 | 0.205413 | 0.419 | yes | 2.000 IL | 0.454–2.727 IL | 1.091–3.272 IL |
| 8 | 0.236041 | 0.234758 | 0.546 | yes | 1.747 IL | 0.397–2.383 IL | 0.953–2.859 IL |
| 9 | 0.265928 | 0.264103 | 0.691 | yes | 1.551 IL | 0.352–2.115 IL | 0.846–2.538 IL |
| 10 | 0.295949 | 0.293447 | 0.853 | yes | 1.394 IL | 0.317–1.900 IL | 0.760–2.281 IL |
| 11 | 0.326119 | 0.322792 | 1.031 | yes | 1.265 IL | 0.287–1.725 IL | 0.690–2.070 IL |
| 12 | 0.356452 | 0.352137 | 1.225 | yes | 1.157 IL | 0.263–1.578 IL | 0.631–1.893 IL |
| 13 | 0.386962 | 0.381481 | 1.437 | yes | 1.066 IL | 0.242–1.453 IL | 0.581–1.744 IL |
| 14 | 0.417663 | 0.410826 | 1.664 | yes | 0.988 – | 0.224–1.347 IL | 0.539–1.616 IL |
| 15 | 0.448570 | 0.440171 | 1.908 | yes | 0.919 – | 0.209–1.254 IL | 0.502–1.505 IL |
| 16 | 0.479696 | 0.469516 | 2.168 | yes | 0.860 – | 0.195–1.172 IL | 0.469–1.407 IL |
| 17 | 0.511054 | 0.498860 | 2.444 | yes | 0.807 – | 0.183–1.101 IL | 0.440–1.321 IL |
| 18 | 0.542659 | 0.528205 | 2.736 | yes | 0.760 – | 0.173–1.036 IL | 0.415–1.244 IL |
| 19 | 0.574524 | 0.557550 | 3.044 | yes | 0.718 – | 0.163–0.979 – | 0.392–1.175 IL |
| 20 | 0.606660 | 0.586894 | 3.368 | yes | 0.680 – | 0.155–0.927 – | 0.371–1.113 IL |
| 21 | 0.639083 | 0.616239 | 3.707 | yes | 0.645 – | 0.147–0.880 – | 0.352–1.056 IL |
| 22 | 0.671803 | 0.645584 | 4.061 | yes | 0.614 – | 0.140–0.837 – | 0.335–1.005 IL |
| 23 | 0.704834 | 0.674929 | 4.431 | yes | 0.585 – | 0.133–0.798 – | 0.319–0.958 – |
| 24 | 0.738187 | 0.704273 | 4.815 | yes | 0.559 – | 0.127–0.762 – | 0.305–0.914 – |
| 25 | 0.771876 | 0.733618 | 5.215 | no | 0.534 – | 0.121–0.729 – | 0.291–0.874 – |
| 26 | 0.805911 | 0.762963 | 5.629 | no | 0.512 – | 0.116–0.698 – | 0.279–0.837 – |

Table viv-drilling-1524m-2. Base tension. The flags follow the full-precision Vr interval. A dash means neither band intersects. Both sensitivity steps are in the JSON.

## Top-tensioned riser (TTR) in 1500 m

Workflow inputs for [uniform](../../../../examples/workflows/riser-worked-configurations/viv-ttr-1500m-uniform.yml), [linear](../../../../examples/workflows/riser-worked-configurations/viv-ttr-1500m-linear.yml), [slab](../../../../examples/workflows/riser-worked-configurations/viv-ttr-1500m-slab.yml).

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1040 415" role="img" aria-labelledby="viv-ttr-1500m-title viv-ttr-1500m-desc">
<title id="viv-ttr-1500m-title">Top-tensioned riser (TTR) · 1500 m water depth</title>
<desc id="viv-ttr-1500m-desc">Depth below the top increases downwards. Each current is beside the normalised envelope of the lowest cross-flow mode at base tension.</desc>
<g fill="currentColor" font-family="sans-serif" font-size="16" text-anchor="middle">
<text x="520" y="26" font-size="21" font-weight="bold">Top-tensioned riser (TTR) · 1500 m water depth</text>
<text x="46" y="90">Depth (m)</text>
<text x="80" y="117" text-anchor="end">0</text>
<path d="M90 112H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="177" text-anchor="end">375</text>
<path d="M90 172H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="237" text-anchor="end">750</text>
<path d="M90 232H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="297" text-anchor="end">1125</text>
<path d="M90 292H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="357" text-anchor="end">1500</text>
<path d="M90 352H1010" stroke="currentColor" opacity=".23"/>
<g transform="translate(115 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Uniform</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 3</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="66,0 66,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,3.33 13.46,6.67 19.90,10.00 26.00,13.33 31.66,16.67 36.77,20.00 41.25,23.33 45.03,26.67 48.04,30.00 50.23,33.33 51.56,36.67 52.00,40.00 51.56,43.33 50.23,46.67 48.04,50.00 45.03,53.33 41.25,56.67 36.77,60.00 31.66,63.33 26.00,66.67 19.90,70.00 13.46,73.33 6.79,76.67 0.00,80.00 6.79,83.33 13.46,86.67 19.90,90.00 26.00,93.33 31.66,96.67 36.77,100.00 41.25,103.33 45.03,106.67 48.04,110.00 50.23,113.33 51.56,116.67 52.00,120.00 51.56,123.33 50.23,126.67 48.04,130.00 45.03,133.33 41.25,136.67 36.77,140.00 31.66,143.33 26.00,146.67 19.90,150.00 13.46,153.33 6.79,156.67 0.00,160.00 6.79,163.33 13.46,166.67 19.90,170.00 26.00,173.33 31.66,176.67 36.77,180.00 41.25,183.33 45.03,186.67 48.04,190.00 50.23,193.33 51.56,196.67 52.00,200.00 51.56,203.33 50.23,206.67 48.04,210.00 45.03,213.33 41.25,216.67 36.77,220.00 31.66,223.33 26.00,226.67 19.90,230.00 13.46,233.33 6.79,236.67 0.00,240.00 -0.00,240.00 -6.79,236.67 -13.46,233.33 -19.90,230.00 -26.00,226.67 -31.66,223.33 -36.77,220.00 -41.25,216.67 -45.03,213.33 -48.04,210.00 -50.23,206.67 -51.56,203.33 -52.00,200.00 -51.56,196.67 -50.23,193.33 -48.04,190.00 -45.03,186.67 -41.25,183.33 -36.77,180.00 -31.66,176.67 -26.00,173.33 -19.90,170.00 -13.46,166.67 -6.79,163.33 -0.00,160.00 -6.79,156.67 -13.46,153.33 -19.90,150.00 -26.00,146.67 -31.66,143.33 -36.77,140.00 -41.25,136.67 -45.03,133.33 -48.04,130.00 -50.23,126.67 -51.56,123.33 -52.00,120.00 -51.56,116.67 -50.23,113.33 -48.04,110.00 -45.03,106.67 -41.25,103.33 -36.77,100.00 -31.66,96.67 -26.00,93.33 -19.90,90.00 -13.46,86.67 -6.79,83.33 -0.00,80.00 -6.79,76.67 -13.46,73.33 -19.90,70.00 -26.00,66.67 -31.66,63.33 -36.77,60.00 -41.25,56.67 -45.03,53.33 -48.04,50.00 -50.23,46.67 -51.56,43.33 -52.00,40.00 -51.56,36.67 -50.23,33.33 -48.04,30.00 -45.03,26.67 -41.25,23.33 -36.77,20.00 -31.66,16.67 -26.00,13.33 -19.90,10.00 -13.46,6.67 -6.79,3.33 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="66" y="263">0.22</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<g transform="translate(425 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Linear</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 1</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="90,0 15,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,10.00 13.46,20.00 19.90,30.00 26.00,40.00 31.66,50.00 36.77,60.00 41.25,70.00 45.03,80.00 48.04,90.00 50.23,100.00 51.56,110.00 52.00,120.00 51.56,130.00 50.23,140.00 48.04,150.00 45.03,160.00 41.25,170.00 36.77,180.00 31.66,190.00 26.00,200.00 19.90,210.00 13.46,220.00 6.79,230.00 0.00,240.00 -0.00,240.00 -6.79,230.00 -13.46,220.00 -19.90,210.00 -26.00,200.00 -31.66,190.00 -36.77,180.00 -41.25,170.00 -45.03,160.00 -48.04,150.00 -50.23,140.00 -51.56,130.00 -52.00,120.00 -51.56,110.00 -50.23,100.00 -48.04,90.00 -45.03,80.00 -41.25,70.00 -36.77,60.00 -31.66,50.00 -26.00,40.00 -19.90,30.00 -13.46,20.00 -6.79,10.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="15" y="263">0.05</text>
<text x="90" y="263">0.30</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<g transform="translate(735 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Slab</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 2</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="108,0 108,60 36,60 36,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,5.00 13.46,10.00 19.90,15.00 26.00,20.00 31.66,25.00 36.77,30.00 41.25,35.00 45.03,40.00 48.04,45.00 50.23,50.00 51.56,55.00 52.00,60.00 51.56,65.00 50.23,70.00 48.04,75.00 45.03,80.00 41.25,85.00 36.77,90.00 31.66,95.00 26.00,100.00 19.90,105.00 13.46,110.00 6.79,115.00 0.00,120.00 6.79,125.00 13.46,130.00 19.90,135.00 26.00,140.00 31.66,145.00 36.77,150.00 41.25,155.00 45.03,160.00 48.04,165.00 50.23,170.00 51.56,175.00 52.00,180.00 51.56,185.00 50.23,190.00 48.04,195.00 45.03,200.00 41.25,205.00 36.77,210.00 31.66,215.00 26.00,220.00 19.90,225.00 13.46,230.00 6.79,235.00 0.00,240.00 -0.00,240.00 -6.79,235.00 -13.46,230.00 -19.90,225.00 -26.00,220.00 -31.66,215.00 -36.77,210.00 -41.25,205.00 -45.03,200.00 -48.04,195.00 -50.23,190.00 -51.56,185.00 -52.00,180.00 -51.56,175.00 -50.23,170.00 -48.04,165.00 -45.03,160.00 -41.25,155.00 -36.77,150.00 -31.66,145.00 -26.00,140.00 -19.90,135.00 -13.46,130.00 -6.79,125.00 -0.00,120.00 -6.79,115.00 -13.46,110.00 -19.90,105.00 -26.00,100.00 -31.66,95.00 -36.77,90.00 -41.25,85.00 -45.03,80.00 -48.04,75.00 -50.23,70.00 -51.56,65.00 -52.00,60.00 -51.56,55.00 -50.23,50.00 -48.04,45.00 -45.03,40.00 -41.25,35.00 -36.77,30.00 -31.66,25.00 -26.00,20.00 -19.90,15.00 -13.46,10.00 -6.79,5.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="36" y="263">0.12</text>
<text x="108" y="263">0.36</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<text x="520" y="403">Base tension · assumed current and normalised pinned mode envelope (1)</text>
</g>
</svg>

[Figure viv-ttr-1500m](figures/viv-ttr-1500m.svg). Depth runs down the 1500 m span. Each envelope shows ±|sin(nπz/L)| for the lowest cross-flow lock-in mode at base tension. These analytical shapes illustrate the pinned boundary assumption. The router does not predict spatial response.

| Profile | ΔT (%) | T (kN) | Excited | Δcount (%) | Highest n | Highest Hz | ΔHz (%) | Peak A/D | Escalation |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| uniform | +0 | 3000.000 | 18 | +0.00 | 21 | 0.774611 | +0.00 | 0.9291 | T1, T2, T3 |
| uniform | -20 | 2400.000 | 20 | +11.11 | 24 | 0.796812 | +2.87 | 0.9810 | T1, T2, T3 |
| uniform | +20 | 3600.000 | 17 | -5.56 | 19 | 0.765282 | -1.20 | 0.8625 | T1, T2, T3 |
| linear | +0 | 3000.000 | 29 | +0.00 | 29 | 1.079378 | +0.00 | 0.9876 | T1, T2, T3 |
| linear | -20 | 2400.000 | 32 | +10.34 | 32 | 1.075680 | -0.34 | 0.9876 | T1, T2, T3 |
| linear | +20 | 3600.000 | 27 | -6.90 | 27 | 1.095104 | +1.46 | 0.9876 | T1, T2, T3 |
| slab | +0 | 3000.000 | 34 | +0.00 | 35 | 1.313811 | +0.00 | 0.9876 | T1, T2, T3 |
| slab | -20 | 2400.000 | 37 | +8.82 | 38 | 1.291962 | -1.66 | 0.9876 | T1, T2, T3 |
| slab | +20 | 3600.000 | 31 | -8.82 | 32 | 1.305075 | -0.66 | 0.9876 | T1, T2, T3 |

Table viv-ttr-1500m-1. Unique locked modes and their highest frequency. Each percentage uses 100 × (value/base − 1) with the same profile. Escalation applies to the whole run.

| n | Beam (Hz) | String (Hz) | Δf (%) | String dominated | Uniform Vr | Linear Vr | Slab Vr |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | 0.036516 | 0.036515 | 0.002 | yes | 22.061 – | 5.014–30.083 CF | 12.033–36.100 – |
| 2 | 0.073036 | 0.073030 | 0.009 | yes | 11.030 – | 2.507–15.040 CF+IL | 6.016–18.049 CF |
| 3 | 0.109567 | 0.109545 | 0.021 | yes | 7.352 CF | 1.671–10.026 CF+IL | 4.010–12.031 CF |
| 4 | 0.146114 | 0.146059 | 0.037 | yes | 5.513 CF | 1.253–7.518 CF+IL | 3.007–9.022 CF+IL |
| 5 | 0.182680 | 0.182574 | 0.058 | yes | 4.410 CF | 1.002–6.013 CF+IL | 2.405–7.216 CF+IL |
| 6 | 0.219272 | 0.219089 | 0.083 | yes | 3.674 – | 0.835–5.010 CF+IL | 2.004–6.012 CF+IL |
| 7 | 0.255894 | 0.255604 | 0.114 | yes | 3.148 IL | 0.715–4.293 CF+IL | 1.717–5.151 CF+IL |
| 8 | 0.292552 | 0.292119 | 0.148 | yes | 2.754 IL | 0.626–3.755 IL | 1.502–4.506 CF+IL |
| 9 | 0.329250 | 0.328634 | 0.188 | yes | 2.447 IL | 0.556–3.336 IL | 1.335–4.004 CF+IL |
| 10 | 0.365994 | 0.365148 | 0.232 | yes | 2.201 IL | 0.500–3.001 IL | 1.201–3.602 IL |
| 11 | 0.402788 | 0.401663 | 0.280 | yes | 2.000 IL | 0.455–2.727 IL | 1.091–3.273 IL |
| 12 | 0.439638 | 0.438178 | 0.333 | yes | 1.832 IL | 0.416–2.499 IL | 0.999–2.998 IL |
| 13 | 0.476549 | 0.474693 | 0.391 | yes | 1.690 IL | 0.384–2.305 IL | 0.922–2.766 IL |
| 14 | 0.513525 | 0.511208 | 0.453 | yes | 1.569 IL | 0.357–2.139 IL | 0.856–2.567 IL |
| 15 | 0.550572 | 0.547723 | 0.520 | yes | 1.463 IL | 0.333–1.995 IL | 0.798–2.394 IL |
| 16 | 0.587694 | 0.584237 | 0.592 | yes | 1.371 IL | 0.312–1.869 IL | 0.748–2.243 IL |
| 17 | 0.624897 | 0.620752 | 0.668 | yes | 1.289 IL | 0.293–1.758 IL | 0.703–2.109 IL |
| 18 | 0.662185 | 0.657267 | 0.748 | yes | 1.217 IL | 0.276–1.659 IL | 0.664–1.991 IL |
| 19 | 0.699564 | 0.693782 | 0.833 | yes | 1.152 IL | 0.262–1.570 IL | 0.628–1.884 IL |
| 20 | 0.737038 | 0.730297 | 0.923 | yes | 1.093 IL | 0.248–1.490 IL | 0.596–1.789 IL |
| 21 | 0.774611 | 0.766812 | 1.017 | yes | 1.040 IL | 0.236–1.418 IL | 0.567–1.702 IL |
| 22 | 0.812290 | 0.803326 | 1.116 | yes | 0.992 – | 0.225–1.352 IL | 0.541–1.623 IL |
| 23 | 0.850078 | 0.839841 | 1.219 | yes | 0.948 – | 0.215–1.292 IL | 0.517–1.551 IL |
| 24 | 0.887981 | 0.876356 | 1.326 | yes | 0.907 – | 0.206–1.237 IL | 0.495–1.484 IL |
| 25 | 0.926003 | 0.912871 | 1.439 | yes | 0.870 – | 0.198–1.186 IL | 0.475–1.424 IL |
| 26 | 0.964149 | 0.949386 | 1.555 | yes | 0.836 – | 0.190–1.139 IL | 0.456–1.367 IL |
| 27 | 1.002424 | 0.985901 | 1.676 | yes | 0.804 – | 0.183–1.096 IL | 0.438–1.315 IL |
| 28 | 1.040832 | 1.022415 | 1.801 | yes | 0.774 – | 0.176–1.055 IL | 0.422–1.266 IL |
| 29 | 1.079378 | 1.058930 | 1.931 | yes | 0.746 – | 0.170–1.018 IL | 0.407–1.221 IL |
| 30 | 1.118067 | 1.095445 | 2.065 | yes | 0.720 – | 0.164–0.982 – | 0.393–1.179 IL |
| 31 | 1.156903 | 1.131960 | 2.204 | yes | 0.696 – | 0.158–0.950 – | 0.380–1.139 IL |
| 32 | 1.195891 | 1.168475 | 2.346 | yes | 0.674 – | 0.153–0.919 – | 0.367–1.102 IL |
| 33 | 1.235035 | 1.204990 | 2.493 | yes | 0.652 – | 0.148–0.889 – | 0.356–1.067 IL |
| 34 | 1.274341 | 1.241504 | 2.645 | yes | 0.632 – | 0.144–0.862 – | 0.345–1.034 IL |
| 35 | 1.313811 | 1.278019 | 2.801 | yes | 0.613 – | 0.139–0.836 – | 0.334–1.003 IL |
| 36 | 1.353452 | 1.314534 | 2.961 | yes | 0.595 – | 0.135–0.812 – | 0.325–0.974 – |
| 37 | 1.393266 | 1.351049 | 3.125 | yes | 0.578 – | 0.131–0.788 – | 0.315–0.946 – |
| 38 | 1.433260 | 1.387564 | 3.293 | yes | 0.562 – | 0.128–0.766 – | 0.307–0.920 – |
| 39 | 1.473436 | 1.424079 | 3.466 | yes | 0.547 – | 0.124–0.746 – | 0.298–0.895 – |
| 40 | 1.513800 | 1.460593 | 3.643 | yes | 0.532 – | 0.121–0.726 – | 0.290–0.871 – |

Table viv-ttr-1500m-2. Base tension. The flags follow the full-precision Vr interval. A dash means neither band intersects. Both sensitivity steps are in the JSON.

## Steel catenary riser (SCR), straight upper section in 1500 m

Workflow inputs for [uniform](../../../../examples/workflows/riser-worked-configurations/viv-scr-1500m-uniform.yml), [linear](../../../../examples/workflows/riser-worked-configurations/viv-scr-1500m-linear.yml), [slab](../../../../examples/workflows/riser-worked-configurations/viv-scr-1500m-slab.yml).

<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1040 415" role="img" aria-labelledby="viv-scr-1500m-title viv-scr-1500m-desc">
<title id="viv-scr-1500m-title">Steel catenary riser (SCR), straight upper section · 1500 m water depth</title>
<desc id="viv-scr-1500m-desc">Depth below the top increases downwards. Each current is beside the normalised envelope of the lowest cross-flow mode at base tension.</desc>
<g fill="currentColor" font-family="sans-serif" font-size="16" text-anchor="middle">
<text x="520" y="26" font-size="21" font-weight="bold">Steel catenary riser (SCR), straight upper section · 1500 m water depth</text>
<text x="46" y="90">Depth (m)</text>
<text x="80" y="117" text-anchor="end">0</text>
<path d="M90 112H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="177" text-anchor="end">75</text>
<path d="M90 172H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="237" text-anchor="end">150</text>
<path d="M90 232H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="297" text-anchor="end">225</text>
<path d="M90 292H1010" stroke="currentColor" opacity=".23"/>
<text x="80" y="357" text-anchor="end">300</text>
<path d="M90 352H1010" stroke="currentColor" opacity=".23"/>
<g transform="translate(115 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Uniform</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 1</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="66,0 66,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,10.00 13.46,20.00 19.90,30.00 26.00,40.00 31.66,50.00 36.77,60.00 41.25,70.00 45.03,80.00 48.04,90.00 50.23,100.00 51.56,110.00 52.00,120.00 51.56,130.00 50.23,140.00 48.04,150.00 45.03,160.00 41.25,170.00 36.77,180.00 31.66,190.00 26.00,200.00 19.90,210.00 13.46,220.00 6.79,230.00 0.00,240.00 -0.00,240.00 -6.79,230.00 -13.46,220.00 -19.90,210.00 -26.00,200.00 -31.66,190.00 -36.77,180.00 -41.25,170.00 -45.03,160.00 -48.04,150.00 -50.23,140.00 -51.56,130.00 -52.00,120.00 -51.56,110.00 -50.23,100.00 -48.04,90.00 -45.03,80.00 -41.25,70.00 -36.77,60.00 -31.66,50.00 -26.00,40.00 -19.90,30.00 -13.46,20.00 -6.79,10.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="66" y="263">0.22</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<g transform="translate(425 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Linear</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 1</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="90,0 15,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,10.00 13.46,20.00 19.90,30.00 26.00,40.00 31.66,50.00 36.77,60.00 41.25,70.00 45.03,80.00 48.04,90.00 50.23,100.00 51.56,110.00 52.00,120.00 51.56,130.00 50.23,140.00 48.04,150.00 45.03,160.00 41.25,170.00 36.77,180.00 31.66,190.00 26.00,200.00 19.90,210.00 13.46,220.00 6.79,230.00 0.00,240.00 -0.00,240.00 -6.79,230.00 -13.46,220.00 -19.90,210.00 -26.00,200.00 -31.66,190.00 -36.77,180.00 -41.25,170.00 -45.03,160.00 -48.04,150.00 -50.23,140.00 -51.56,130.00 -52.00,120.00 -51.56,110.00 -50.23,100.00 -48.04,90.00 -45.03,80.00 -41.25,70.00 -36.77,60.00 -31.66,50.00 -26.00,40.00 -19.90,30.00 -13.46,20.00 -6.79,10.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="15" y="263">0.05</text>
<text x="90" y="263">0.30</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<g transform="translate(735 112)">
<text x="124" y="-52" font-size="18" font-weight="bold">Slab</text>
<text x="54" y="-21">Speed (m/s)</text>
<text x="210" y="-21">CF mode 1</text>
<g stroke="currentColor" fill="none">
<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>
<polyline stroke-width="3" points="108,0 108,60 36,60 36,240"/>
<polygon transform="translate(210 0)" stroke-width="2" points="0.00,0.00 6.79,10.00 13.46,20.00 19.90,30.00 26.00,40.00 31.66,50.00 36.77,60.00 41.25,70.00 45.03,80.00 48.04,90.00 50.23,100.00 51.56,110.00 52.00,120.00 51.56,130.00 50.23,140.00 48.04,150.00 45.03,160.00 41.25,170.00 36.77,180.00 31.66,190.00 26.00,200.00 19.90,210.00 13.46,220.00 6.79,230.00 0.00,240.00 -0.00,240.00 -6.79,230.00 -13.46,220.00 -19.90,210.00 -26.00,200.00 -31.66,190.00 -36.77,180.00 -41.25,170.00 -45.03,160.00 -48.04,150.00 -50.23,140.00 -51.56,130.00 -52.00,120.00 -51.56,110.00 -50.23,100.00 -48.04,90.00 -45.03,80.00 -41.25,70.00 -36.77,60.00 -31.66,50.00 -26.00,40.00 -19.90,30.00 -13.46,20.00 -6.79,10.00 -0.00,0.00"/>
</g>
<text x="-8" text-anchor="end" y="263">0</text>
<text x="36" y="263">0.12</text>
<text x="108" y="263">0.36</text>
<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>
</g>
<text x="520" y="403">Base tension · assumed current and normalised pinned mode envelope (1)</text>
</g>
</svg>

[Figure viv-scr-1500m](figures/viv-scr-1500m.svg). Depth runs down the 300 m span. Each envelope shows ±|sin(nπz/L)| for the lowest cross-flow lock-in mode at base tension. These analytical shapes illustrate the pinned boundary assumption. The router does not predict spatial response.

| Profile | ΔT (%) | T (kN) | Excited | Δcount (%) | Highest n | Highest Hz | ΔHz (%) | Peak A/D | Escalation |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| uniform | +0 | 2422.840 | 4 | +0.00 | 4 | 0.691131 | +0.00 | 0.5755 | T1, T3 |
| uniform | -20 | 1938.272 | 5 | +25.00 | 5 | 0.779982 | +12.86 | 0.8539 | T1, T2, T3 |
| uniform | +20 | 2907.408 | 4 | +0.00 | 4 | 0.755843 | +9.36 | 0.2722 | T1, T3 |
| linear | +0 | 2422.840 | 6 | +0.00 | 6 | 1.049477 | +0.00 | 0.9886 | T1, T2, T3 |
| linear | -20 | 1938.272 | 6 | +0.00 | 6 | 0.943780 | -10.07 | 0.9886 | T1, T2, T3 |
| linear | +20 | 2907.408 | 5 | -16.67 | 5 | 0.949203 | -9.55 | 0.9837 | T1, T2, T3 |
| slab | +0 | 2422.840 | 7 | +0.00 | 7 | 1.233985 | +0.00 | 0.9886 | T1, T2, T3 |
| slab | -20 | 1938.272 | 8 | +14.29 | 8 | 1.284470 | +4.09 | 0.9886 | T1, T2, T3 |
| slab | +20 | 2907.408 | 6 | -14.29 | 6 | 1.145462 | -7.17 | 0.9886 | T1, T2, T3 |

Table viv-scr-1500m-1. Unique locked modes and their highest frequency. Each percentage uses 100 × (value/base − 1) with the same profile. Escalation applies to the whole run.

| n | Beam (Hz) | String (Hz) | Δf (%) | String dominated | Uniform Vr | Linear Vr | Slab Vr |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | 0.171168 | 0.171060 | 0.063 | yes | 4.707 CF | 1.070–6.419 CF+IL | 2.568–7.703 CF+IL |
| 2 | 0.342984 | 0.342119 | 0.253 | yes | 2.349 IL | 0.534–3.203 IL | 1.281–3.844 IL |
| 3 | 0.516093 | 0.513179 | 0.568 | yes | 1.561 IL | 0.355–2.129 IL | 0.852–2.555 IL |
| 4 | 0.691131 | 0.684238 | 1.007 | yes | 1.166 IL | 0.265–1.590 IL | 0.636–1.908 IL |
| 5 | 0.868723 | 0.855298 | 1.570 | yes | 0.927 – | 0.211–1.265 IL | 0.506–1.518 IL |
| 6 | 1.049477 | 1.026357 | 2.253 | yes | 0.768 – | 0.174–1.047 IL | 0.419–1.256 IL |
| 7 | 1.233985 | 1.197417 | 3.054 | yes | 0.653 – | 0.148–0.890 – | 0.356–1.068 IL |
| 8 | 1.422817 | 1.368476 | 3.971 | yes | 0.566 – | 0.129–0.772 – | 0.309–0.927 – |
| 9 | 1.616520 | 1.539536 | 5.000 | no | 0.498 – | 0.113–0.680 – | 0.272–0.816 – |
| 10 | 1.815614 | 1.710595 | 6.139 | no | 0.444 – | 0.101–0.605 – | 0.242–0.726 – |

Table viv-scr-1500m-2. Base tension. The flags follow the full-precision Vr interval. A dash means neither band intersects. Both sensitivity steps are in the JSON.

## Reproduce appendix

Run from the repository root with the Python workflow dependencies available. The builder generates nine standalone inputs and reads the router's temporary CSVs. The check compares all generated files byte for byte.

```bash
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_viv_worked_configurations.py
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_viv_worked_configurations.py --check
PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_riser_viv_worked_configurations.py -q
uv run python scripts/enforcement/check-engineering-register.py docs/domains/risers/worked-configurations/viv-worked-configurations.md
```

## Run-it-yourself prompt

> Regenerate the worked VIV screens with the commands above. For the TTR slab profile, reconstruct each lock-in interval from the beam frequency and diameter. Count the union of the two directions at all three tensions, check both percentage changes and explain which evidence is missing for fatigue damage.
