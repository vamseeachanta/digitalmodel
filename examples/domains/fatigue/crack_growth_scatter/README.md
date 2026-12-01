# Crack growth scatter and the inspection interval of a riser girth weld

Example study for `digitalmodel.fatigue.crack_growth`. One girth weld of a steel catenary riser in seawater is simulated 50,000 times. The initial flaw depth, the Paris constant C and the stress range differ from weld to weld. The study gives the spread of the life from the initial flaw to the critical crack depth, compares a lognormal and a Weibull fit in the tail, and takes the inspection interval at the median, B10 and B1 percentiles of its distribution over the simulated welds.

Status: a method example on a representative weld. The inputs marked ASSUMED are not project data and are not confirmed against the standards; the result is not an assessment of any riser.

## Result

| Level | Life, simulated welds (years) | Lognormal fit (years) | Weibull fit (years) | Inspection interval (years) |
|---|---|---|---|---|
| Median (B50) | 75.7 | 73.7 | 84.4 | 7.0 |
| B10 | 21.2 | 21.9 | 15.1 | 2.9 |
| B1 | 7.9 | 8.1 | 1.8 | 1.5 |

- B10 and B1 of a life or an interval are the values that 10 % and 1 % of the simulated welds fall below. The life column is the life from the initial flaw to the critical depth; the interval column is the percentile of the interval, which is set on the life from the detectable depth to the critical depth.
- The lognormal fit is within 3.6 % of the sample at the three levels. The Weibull fit is about 28 % below the sample at B10 and about 78 % below it at B1.
- Set on B10, the first inspection lands 4.1 years (about 58 %) earlier than on the median; set on B1, 5.5 years (about 79 %) earlier.
- Share of welds whose life from the detectable to the critical depth is shorter than the interval: about 15 % on the median basis, about 1.0 % on B10, about 0.05 % on B1.

![Life distribution of the simulated welds with the two fits](outputs/life_distribution.png)

## The detail and its inputs

A girth weld is used because one dimension (the wall thickness) and one stress (the stress range across the weld) describe it. The environment is seawater with free corrosion: no credit is taken for the protection system, and the mean constants of BS 7910:2019 for this environment are quoted in a public TWI technical note.

| Row | Item | Value | Unit | Status |
|---|---|---|---|---|
| I01 | Outside diameter | 273.1 | mm | standard pipe size NPS 10 |
| I02 | Wall thickness | 25.4 | mm | ASSUMED |
| I03 | Critical crack depth (half the wall) | 12.7 | mm | ASSUMED |
| I04 | Paris A, mean curve (mm/cycle, N/mm^3/2) | 5.37e-14 | - | BS 7910:2019 value as quoted by TWI; ASSUMED until confirmed |
| I05 | Paris m | 3.42 | - | BS 7910:2019 value as quoted by TWI; ASSUMED until confirmed |
| I06 | Paris C, median (m/cycle, MPa sqrt(m)) | 7.243931e-12 | - | converted from I04 and I05 |
| I07 | Standard deviation of log10 C | 0.2528 | - | ASSUMED |
| I08 | Threshold DeltaK credited | 0.0 | MPa sqrt(m) | none credited |
| I09 | Geometry factor Y (constant) | 1.12 | - | module 'surface' option; ASSUMED constant |
| I10 | Equivalent stress range, median | 15.0 | MPa | ASSUMED |
| I11 | Stress range coefficient of variation | 0.1 | - | ASSUMED |
| I12 | Stress cycles per year | 5.000e+06 | 1/year | ASSUMED |
| I13 | POD curve X0 | 0.4 | mm | ASSUMED |
| I14 | POD curve b | 1.43 | - | ASSUMED |
| I15 | Initial flaw depth, lower bound | 0.1 | mm | ASSUMED |
| I16 | Initial flaw depth, upper bound | 3.0 | mm | ASSUMED |
| I17 | Initial flaw depth, median of the truncated curve | 0.4400 | mm | derived from I13 to I16 |
| I18 | Detectable depth in service | 3.0 | mm | ASSUMED |
| I19 | Safety factor on the detectable life | 2.0 | - | default of inspection_interval() |
| I20 | Monte Carlo samples | 50000 | - | set for this study |
| I21 | Random seed | 20261201 | - | set for this study |
| I22 | Samples of each sensitivity run | 10000 | - | set for this study |
| I25 | Samples of a sensitivity run for an input that scales every life by one factor | 1000 | - | set for this study |
| I23 | POD at the lower bound | 0.1211 | - | derived |
| I24 | POD at the upper bound | 0.9469 | - | derived |

What ASSUMED means for each group:

- Geometry (I01 to I03): a 10 inch nominal pipe with a 25.4 mm wall; critical depth taken as half the wall. The outside diameter is context only and does not enter the calculation; the choice of this pipe is ASSUMED, and the status column of I01 names the standard size it is. A project sets the critical depth by fracture assessment to BS 7910:2019.
- Paris constants (I04, I05): BS 7910:2019, free corrosion in a marine environment, R >= 0.5, stage A, mean curve, as quoted in Table 1 of the TWI note. C is lognormal with its median on that mean curve (the mean of log10 C). The standard itself was not read for this study, so the values stay ASSUMED until they are checked against it. The same note gives the stage A upper limit as 1,098 N/mm^3/2; DeltaK at the median stress range and the critical depth is 106 N/mm^3/2.
- Scatter of C (I07): standard deviation of log10 C of 0.2528 (0.58 as a standard deviation of ln C). The value is not taken from a source read for this study. For other crack growth curves of steel, Tables K.1 and K.2 of BS 7910:2013+A1:2015, as cited in Table 8.4 of the BSEE report in the references, give a standard deviation of ln A of 0.55 to 0.74 (0.24 to 0.32 in log10); the ASSUMED value lies within that range, which is context and not a source for the free corrosion curve.
- Threshold (I08): ASSUMED, none credited. The stress range is an equivalent range of a variable history; a threshold check needs the history.
- Y (I09): constant 1.12, the `surface` option of `stress_intensity_factor`. No depth dependence and no weld-toe magnification.
- Stress range (I10 to I12): equivalent constant-amplitude range (exponent m) with a lognormal uncertainty (the lognormal form is ASSUMED), and the cycles per year. Not from a riser analysis.
- Probability of detection (I13 to I16): curve `POD(a) = 1 - 1/(1 + (a/X0)^b)` of the fabrication inspection. The curve form, X0 and b are not taken from a source read for this study; DNV-RP-C210 could not be read. The initial depth is sampled with the curve used as a cumulative distribution function, truncated to the two bounds: it is the depth at which the fabrication inspection would first find the flaw. An initial crack size modelled by the probability of detection of the inspection method is described in Table 8.5 of the BSEE report.
- Detectable depth in service (I18) and safety factor (I19): the inputs of `inspection_interval`.

## Method

1. `DeltaK = Y * dS * sqrt(pi * a)` and `da/dN = C * DeltaK^m`.
2. Random numbers are drawn once in the parent process (seed 20261201); results do not depend on the number of worker processes.
3. For each weld, `inspection_interval()` integrates the growth from the initial depth to the critical depth (total life) and from the detectable depth to the critical depth (detectable life). Cycles are converted to years at 5.0e6 cycles per year. The interval of a weld is its detectable life divided by the safety factor. The median, B10 and B1 intervals are percentiles of the 50,000 intervals.
4. `inspection_interval()` fixes Y at 1.12. Another Y is applied through the product Y times stress range, which is exact for equation 1.
5. A flaw already deeper than the detectable depth is detectable from the start. This applies only in the sensitivity runs that move one of the two depths.
6. Lognormal and two-parameter Weibull fits by maximum likelihood on all lives.
7. ASSUMED: the first in-service inspection is taken one interval after start-up.

The script does not reimplement the integration. Every life comes from the three functions of `crack_growth.py`.

## Checks

Comparator class: closed-form. For constant Y and m not equal to 2:

    N = (a_i^(1 - m/2) - a_c^(1 - m/2)) / ((m/2 - 1) * C * (Y * dS * sqrt(pi))^m)

The tolerances were fixed before the first run.

| Check | Result | Tolerance | Verdict |
|---|---|---|---|
| Base case life, `paris_law_life` against the closed form | 0.0016 % | 0.1 % | PASS |
| Largest difference over the 50,000 Monte Carlo lives | 0.031 % | 0.5 % | PASS |

The closed form checks the integration. It does not check the inputs or the constant Y model: a wrong constant gives the same agreement.

Second comparator, added after the run (class: closed-form; no tolerance was fixed for it in advance). In this model the life from the detectable depth to the critical depth is lognormal exactly, with a standard deviation of ln(life) of 0.675: the two depths are fixed, and C and the stress range are lognormal. The interval percentiles therefore have a closed form: 7.02, 2.96 and 1.46 years at the median, B10 and B1, against 7.0, 2.9 and 1.5 years from the sample. The differences are −0.3 %, −0.7 % and +1.3 %; the standard error of a percentile of 50,000 welds is 0.4 %, 0.5 % and 1.1 %. The last printed digit of the B10 and B1 intervals lies within that sampling noise. The sample values are kept as the result.

Sample size:

| Simulated welds | Median (years) | B10 (years) | B1 (years) | B1, 95 % range low | B1, 95 % range high |
|---|---|---|---|---|---|
| 500 | 86.1 | 21.3 | 9.0 | 5.5 | 9.9 |
| 1,000 | 80.6 | 21.3 | 8.5 | 5.5 | 9.7 |
| 2,000 | 79.2 | 21.1 | 7.6 | 6.5 | 8.3 |
| 5,000 | 76.1 | 21.5 | 7.9 | 7.3 | 8.4 |
| 10,000 | 75.4 | 21.2 | 8.0 | 7.4 | 8.5 |
| 20,000 | 75.6 | 21.1 | 7.9 | 7.5 | 8.2 |
| 50,000 | 75.7 | 21.2 | 7.9 | 7.7 | 8.1 |

## Sensitivity

Each input is changed by −5 %, −1 %, +1 % and +5 %, one at a time, with the same random numbers. A run has 10,000 welds; 1,000 welds for the six inputs that multiply every life, or every interval, by one factor (the percent change is then the same for any sample). For the detectable depth this is exact for an increase; for a decrease, the welds with an initial flaw between the lowered depth and 3.0 mm are detectable from the start (at the 5 % decrease: 3 of the 1,000 welds of that run; about 0.5 % of welds in the model). The percentiles of the sensitivity runs are Harrell-Davis estimates: a plain sample percentile follows one weld, so its response to a 1 % change in a scatter input is that weld's response. The main results above use plain sample percentiles of the 50,000 welds. Change in percent against the base case:

| Input | B10 life: −5 % | −1 % | +1 % | +5 % | B10 interval: −5 % | −1 % | +1 % | +5 % |
|---|---|---|---|---|---|---|---|---|
| Equivalent stress range, median | +19.2 | +3.5 | −3.3 | −15.4 | +19.2 | +3.5 | −3.3 | −15.4 |
| Stress range coefficient of variation | +0.8 | +0.2 | −0.2 | −0.8 | +0.9 | +0.2 | −0.2 | −1.0 |
| Paris C, median | +5.3 | +1.0 | −1.0 | −4.8 | +5.3 | +1.0 | −1.0 | −4.8 |
| Standard deviation of log10 C | +2.4 | +0.5 | −0.5 | −2.2 | +3.5 | +0.7 | −0.7 | −3.5 |
| Paris m (C held in MPa sqrt(m) and m/cycle) | +7.9 | +1.5 | −1.4 | −7.0 | +15.5 | +2.9 | −2.8 | −13.5 |
| Geometry factor Y | +19.2 | +3.5 | −3.3 | −15.4 | +19.2 | +3.5 | −3.3 | −15.4 |
| POD curve X0 | +2.5 | +0.5 | −0.5 | −2.3 | 0.0 | 0.0 | 0.0 | 0.0 |
| POD curve b | −2.0 | −0.4 | +0.4 | +2.1 | 0.0 | 0.0 | 0.0 | 0.0 |
| Initial flaw depth, lower bound | +0.6 | +0.1 | −0.1 | −0.5 | 0.0 | 0.0 | 0.0 | 0.0 |
| Initial flaw depth, upper bound | +1.5 | +0.3 | −0.3 | −1.4 | 0.0 | 0.0 | 0.0 | 0.0 |
| Detectable depth in service | 0.0 | 0.0 | 0.0 | 0.0 | +5.8 | +1.1 | −1.1 | −5.3 |
| Wall thickness (critical depth is half of it) | −0.8 | −0.2 | +0.2 | +0.7 | −2.1 | −0.4 | +0.4 | +1.9 |
| Stress cycles per year | +5.3 | +1.0 | −1.0 | −4.8 | +5.3 | +1.0 | −1.0 | −4.8 |
| Safety factor on the detectable life | 0.0 | 0.0 | 0.0 | 0.0 | +5.3 | +1.0 | −1.0 | −4.8 |

Sensitivity factors (percent change in the output for a 1 % change in the input; first value for the decrease, second for the increase). The two decimals are rounded from the changes at full precision, not from the three decimals of `outputs/sensitivity.csv`:

| Input | B10 life | B10 interval |
|---|---|---|
| Equivalent stress range, median | −3.50, −3.35 | −3.50, −3.35 |
| Stress range coefficient of variation | −0.17, −0.17 | −0.18, −0.17 |
| Paris C, median | −1.01, −0.99 | −1.01, −0.99 |
| Standard deviation of log10 C | −0.48, −0.46 | −0.72, −0.71 |
| Paris m (C held in MPa sqrt(m) and m/cycle) | −1.49, −1.43 | −2.92, −2.82 |
| Geometry factor Y | −3.50, −3.35 | −3.50, −3.35 |
| POD curve X0 | −0.48, −0.48 | 0.00, 0.00 |
| POD curve b | +0.41, +0.41 | 0.00, 0.00 |
| Initial flaw depth, lower bound | −0.11, −0.11 | 0.00, 0.00 |
| Initial flaw depth, upper bound | −0.28, −0.27 | 0.00, 0.00 |
| Detectable depth in service | 0.00, 0.00 | −1.12, −1.10 |
| Wall thickness (critical depth is half of it) | +0.16, +0.15 | +0.40, +0.39 |
| Stress cycles per year | −1.01, −0.99 | −1.01, −0.99 |
| Safety factor on the detectable life | 0.00, 0.00 | −1.01, −0.99 |

The exponent m is changed with C held at its value in m/cycle with DeltaK in MPa sqrt(m), so its factor depends on that choice of units. `outputs/sensitivity.csv` also holds the median and B1 results.

## Limits

- Constant Y, no weld-toe magnification, one crack growing in depth only.
- One equivalent stress range; no threshold; no load sequence effects.
- Single-slope law (stage A); valid below the stage A limit quoted above.
- Inputs marked ASSUMED are to be replaced with project values and confirmed against the standards, starting with the stress range, the geometry factor Y and the crack growth constants.

## How to run

    uv run --with numpy==2.2.6 --with scipy==1.15.3 --with pandas==2.2.3 --with matplotlib==3.10.3 python crack_growth_scatter.py

The published run used Python 3.11.15 and the `crack_growth.py` of digitalmodel commit 510db8275. The run evaluates 405,000 welds; it took 1024 s on 30 worker processes. To run against a copy of the module outside an installed package, set `FCG_MODULE_PATH` as the script header says.

## Files

- `crack_growth_scatter.py`: the study.
- `outputs/inputs.csv`: inputs with their status.
- `outputs/life_fits.csv`, `outputs/fit_parameters.csv`, `outputs/life_quantiles.csv`: lives and fits.
- `outputs/inspection_decision.csv`: intervals on the median, B10 and B1.
- `outputs/closed_form_check.csv`, `outputs/convergence.csv`: checks.
- `outputs/sensitivity.csv`, `outputs/sensitivity_reference.csv`: sensitivity runs.
- `outputs/sample_first_1000.csv`: the first 1,000 simulated welds.
- `outputs/life_distribution.png`, `outputs/run_log.txt`: figure and run record.

## References

A clause or table number is given only where a source read for this study states it.

1. BSI, BS 7910:2019, Guide to methods for assessing the acceptability of flaws in metallic structures. Cited by title and edition; not read for this study.
2. DNV, DNV-RP-C203, Fatigue design of offshore steel structures, April 2010: Section 6, Fatigue analysis based on fracture mechanics. https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-04/RP-C203.pdf (read 1 Dec 2026). Later editions were not read.
3. DNV, DNV-RP-C210, Probabilistic methods for planning of inspection for fatigue cracks in offshore structures, Edition 2019-09, amended 2025-10. Cited by title and edition; not read for this study.
4. Johnston, C., Technical note: Fatigue crack growth rate of modern grade S355 steel, TWI Ltd, Table 1. https://www.twi-global.com/technical-knowledge/published-papers/fatigue-crack-growth-rate-of-modern-grade-s355-steel (read 1 Dec 2026).
5. Energo Engineering for the Bureau of Safety and Environmental Enforcement (BSEE), Integrity Management Process of Tension Leg Platforms, Final Report, BSEE Project Number E17PC00018, September 2018: Table 8.4 and Table 8.5. https://www.bsee.gov/sites/bsee.gov/files/research-reports/792aa.pdf (read 1 Dec 2026).
