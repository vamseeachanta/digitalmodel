# Mooring wind basis: 1 m2 comparison

Use 583.6 N for the normalized steady MEG4 30 s reference and 550.9 N for
API RP 2SK Method 1. The same one-hour mean gives 665.6 N under the UFC
non-hurricane conversion. These are wind-basis comparisons, not complete
mooring design loads. Capacity, allowable load, margin and governing jurisdiction
are not established; project geometry, resistance and design criteria are missing.

Reference study, revision 1, 21 December 2026, issue #5003 extending #4974.

## Basis and method

The input is exactly 60 kn as a 30 s mean at 10 m, the published OCIMF
ship mooring criterion. With 1 kn = 0.514444 m/s it is 30.86664 m/s. Inverting the
existing Froya model gives 24.822786 m/s = 48.251678 kn (48.252 kn rounded).
Calculations retain full precision. At 10 m:

```
Iu = 0.06 (1 + 0.043 U0)
U(t) = U0 [1 - 0.41 Iu ln(t/3600)]
F = 0.5 rho U(t)^2 Cf A
```

Density is 1.225 kg/m3, projected area is 1 m2 and Cf is 1.0 for every row.
The module reuses `wind.averaging` and `wind.loads`; the BS speed factor
0.85 becomes a force factor 0.7225 after conversion to 3 s. All other force
factors are 1. The BS period shown in the machine table is the precursor 3 s;
the resulting design speed is its one-minute rule. PIANC is a 30 to 60 s
range, with both endpoints retained. MEG4 has no intrinsic conversion;
Froya is the study's external bridge. The UFC ratios act on the common
one-hour mean, so its 30 s result differs from the original 60 kn input.

## Forces and steps

<!-- generated:mooring -->
| Basis | Speed (m/s) | Hour base (N) | Averaging step (N) | Code factor step (N) | Force (N) |
| --- | ---: | ---: | ---: | ---: | ---: |
| One-hour mean | 24.823 | 377.4 | 0.0 | 0.0 | 377.4 |
| BS 6349-1 (2000) | 28.707 | 377.4 | 321.2 | -193.9 | 504.8 |
| API RP 2SK (2005) Method 1 | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| PIANC WG 153B (2022), 60 s | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| PIANC WG 153B (2022), 30 s | 30.867 | 377.4 | 206.2 | 0.0 | 583.6 |
| OCIMF MEG4 (2018) | 30.867 | 377.4 | 206.2 | 0.0 | 583.6 |
| UFC (2016), non hurricane | 32.965 | 377.4 | 288.2 | 0.0 | 665.6 |
| UFC (2016), hurricane | 35.160 | 377.4 | 379.8 | 0.0 | 757.2 |
| DNV-RP-C205 (2010), global | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| ISO 19901-1 (2005), local | 33.773 | 377.4 | 321.2 | 0.0 | 698.6 |
| ISO 19901-1 (2005), global minute | 29.992 | 377.4 | 173.5 | 0.0 | 550.9 |
| ISO 19901-1 (2005), global hour | 24.823 | 377.4 | 0.0 | 0.0 | 377.4 |
| API RP 2A-WSD, component | 33.773 | 377.4 | 321.2 | 0.0 | 698.6 |
| UFC (2016) Figure 3-5, 3 s speed step | 37.745 | 377.4 | 495.2 | 0.0 | 872.6 |
<!-- /generated:mooring -->

Table 1. Forces and additive steps. The steps sum to the final force.
[Full precision CSV](mooring-wind-basis.csv).

![Waterfall from the hour mean](figures/mooring-waterfall.svg)

Figure 1. Floating increments from the hour-mean force; the BS code factor
is a reduction. Table 1 is the accessible table view.

![Forces grouped by application](figures/mooring-forces.svg)

Figure 2. Mooring rows grouped together; global and component actions remain
separate. Table 1 is the table view. The onshore row is a speed step only.

## Source evidence and discrepancies

The mooring register entries were read from held copies on 19 December 2026.
The table gives values and locators only.

<!-- generated:sources -->
| Basis | Edition and locator |
| --- | ---: |
| One-hour mean | DNV-RP-C205 Environmental conditions and environmental loads (October 2010), 2.3.2.12, p. 16-17 |
| BS 6349-1 (2000) | BS 6349-1 (2000), 34 p100 |
| API RP 2SK (2005) Method 1 | API RP 2SK (2005), 3.3 p15; Appendix B B.2.1 p59 |
| PIANC WG 153B (2022), 60 s | PIANC WG 153B (2022), 7.3 p7-152 |
| PIANC WG 153B (2022), 30 s | PIANC WG 153B (2022), 7.3 p7-152 |
| OCIMF MEG4 (2018) | OCIMF Mooring Equipment Guidelines (4 (2018)), 3.2.2 p49-50; 9.3.4.1 p208 |
| UFC (2016), non hurricane | UFC 4-159-03 (2016 change), Figure 3-5 |
| UFC (2016), hurricane | UFC 4-159-03 (2016 change), Figure 3-5 |
| DNV-RP-C205 (2010), global | DNV-RP-C205 Environmental conditions and environmental loads (October 2010), 2.1.1 p14; 5.2.1 p47 |
| ISO 19901-1 (2005), local | ISO 19901-1 Petroleum and natural gas industries - Specific requirements for offshore structures - Part 1 Metocean design and operating considerations (2005), 7.2 p18; A.7.2 p37 |
| ISO 19901-1 (2005), global minute | ISO 19901-1 Petroleum and natural gas industries - Specific requirements for offshore structures - Part 1 Metocean design and operating considerations (2005), 7.2 p18; A.7.2 p37 |
| ISO 19901-1 (2005), global hour | ISO 19901-1 Petroleum and natural gas industries - Specific requirements for offshore structures - Part 1 Metocean design and operating considerations (2005), 7.2 p18; A.7.2 p37 |
| API RP 2A-WSD, component | API RP 2A-WSD Planning, Designing and Constructing Fixed Offshore Platforms - Working Stress Design (21st edition with Errata and Supplements 1-3 (2000-2007)), 2.3.2.b.3, p. 19 |
| UFC (2016) Figure 3-5, 3 s speed step | UFC 4-159-03 (2016 change), Figure 3-5 |
<!-- /generated:sources -->

Table 2. Editions and locators; value-only transcription.

- MEG4 native density is 1.28 kg/m3 (2018, Appendix A p234), compared with
  1.225 here. Existing DNV density 1.226, API 1.2198 and UFC 1.221 are retained.
- DNV's existing lookup member row uses 3 s borrowed from API. The confirmed
  sustained global basis is 60 s (2010, 2.1.1 p14, 5.2.1 p47). Both remain
  labelled; the global evidence does not establish a DNV local component period.
- UFC's registered 2020 period is 30 s (3-6 p36; Table 3-9 p27), agreeing with
  the supplied 2016 period. The 2016 Figure 3-5 readings are V3600/V30 =
  0.753 non-hurricane and 0.706 hurricane, V3/V30 = 1.145 and 1.175.
  The existing register had no corresponding curve ratios. Whether those
  ratios changed in 2020 is not established; the 2020 figure needs checking.
- ISO 2005 A.3 and A.4 p38 now supply the 10 m conversion. Only the supplied
  10 m formula is confirmed; the model rejects other heights. Zero height
  terms in its adapter disable untranscribed profile coefficients.
- The 3 s speed step comes from UFC Figure 3-5: 1.145 / 0.753 = 1.5206, or 872.6 N.
  The registered ASCE 7-02 curve (C6-2, p298) reads 1.521, or 873.1 N. The two agree
  within 0.1%, inside the reading error of the curve. The row is an onshore speed step
  only. It carries no exposure, directionality or gust-effect factor.

## Steady against spectrum wind

API RP 2SK (2005), 3.3 p15 and B.2.1 p59, separates Method 1 steady
one-minute wind from Method 2 one-hour mean plus spectrum. This example uses
its NPD option. The older API RP 2A (1993) spectrum is a different formulation.
The equations are independently available in
[OrcaFlex Wind spectra](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Windspectra.htm).
At 10 m, one-sided PSD S has units (m/s)^2/Hz:

```
S(f) = 320 (U0/10)^2 / [1 + f_reduced^0.468]^[5/(3 x 0.468)]
f_reduced = 172 f (U0/10)^(-0.75)
```

NumPy PCG64 seeds 0 to 9 generate 3600 s records at dt = 0.5 s using
random phases and fixed amplitudes sqrt(2 S df), df = 1/3600 Hz. DC and
Nyquist bins are zero. Frequencies run from 1/3600 to below 1 Hz; this includes
a low-frequency extrapolation beyond the commonly cited 40 min range.
Each record therefore has exactly the specified mean and discrete spectral
variance. No normalization to Froya gust targets, clipping or spatial averaging
is applied. Rolling rectangular means use all complete windows without wrapping.
Peak force is the sampled instantaneous quasi-static force, not a 3 s mean
force or a dynamic response. Cutoffs and sampling affect it; no continuous-time
extreme or return-period load is established from ten realizations.

<!-- generated:spectrum -->
| Metric | Mean across seeds | Sample SD | Minimum | Maximum |
| --- | ---: | ---: | ---: | ---: |
| mean_m_s | 24.823 | 0.000 | 24.823 | 24.823 |
| max_30s_m_s | 30.990 | 0.765 | 29.966 | 32.065 |
| max_3s_m_s | 34.821 | 1.105 | 33.572 | 37.459 |
| peak_N | 837.750 | 39.145 | 782.634 | 891.450 |
| peak_over_steady | 1.436 | 0.067 | 1.341 | 1.528 |
<!-- /generated:spectrum -->

Table 3. Between-seed scatter. Speeds in m/s, peak in N, ratio dimensionless.
[Per-seed results](mooring-spectrum-seeds.csv). The steady 30 s comparator is
30.866640 m/s and 583.559 N. Random largest 30 s means need not equal that
conversion-model value. The peak ratio is only a comparison to steady force.

Conversions and stationary spectra are not valid for squalls (ISO 19901-1:2005
A.7.3 Note 3; DNV-RP-C205:2010 2.3.2.18). A structure's dynamic response is
outside this page. Coherence, aerodynamic admittance and mooring response
are not evaluated.

## How a project uses this

A project keeps its site wind, areas, coefficients and results in its own input
and result files, and cites this page and the module version. Generic methods
remain here. The synthetic example contains no project information. Wind is
in m/s at 10 m; averaging period in seconds, density in kg/m3 and area in m2.

```sh
python -m digitalmodel.wind.mooring_report --input examples/wind/mooring-site.json
python -m digitalmodel.wind.mooring_report --write
```

The command prints the installed digitalmodel version and comparison. Replace
the example values with the site's inputs; no implicit height conversion is
made. Positive finite site winds are accepted, subject to the conversion
model's engineering applicability. `digitalmodel.code_sensitivity` registers
`wind_basis`; it compares steady nominal global/mooring forces without a
capacity verdict. Spectrum peaks and local component actions are excluded
from that steady-code spread.

## Verification

The tests invert the 30 s formula by hand, compute each force from the source
factors and check each to 0.05 N. The spectrum tests check the one-sided PSD,
the variance, seed reproducibility and the moving maxima. The tables on this
page are regenerated by script and checked against the engine.

## Continual improvement

1. Read UFC Figure 3-5 in the 2020 edition and compare it with the 2016 ratios.
2. Check spectral bandwidth and sampling convergence against measured site wind;
   ten seeds illustrate scatter and do not establish design extremes.
3. Add combined wind, wave and current loads for #5003.
4. Add river, tidal and loop-current flow for #5003.
5. Add a dynamic check on a unit member for #5003.
6. Add the MCP lookup tool for #5003 with Python parity checks.
