# Wind force on 1 m²: lookup table for checking a design answer

Issue #4974, phase 3 (method of #5003). For a design wind speed `U` stated as a mean over a given period at
10 m, the wind force on 1 m² at 10 m with a shape coefficient of 1 is

```
F = K x 0.5 x 1.225 x U^2   (N on 1 m2)        e.g. U = 30 m/s: 0.5 x 1.225 x 30^2 = 551 N, so F = 551 K N
```

`K` carries the code's averaging period, air density, gust factor and the profile value at 10 m. Table 1 gives
its range by code and by the averaging period the wind is stated as. A design force on a member of area `A`
and shape coefficient `C` near 10 m should fall within `C A` times that range; a force outside it points to a
wind taken at the wrong averaging period, a gust factor applied twice or left out, or a wrong coefficient.

<!-- generated:lookup -->
| Code basis | Setting | K, wind stated as 3 s mean | K, wind stated as 1 min mean | K, wind stated as 10 min mean | K, wind stated as 1 h mean |
| --- | ---: | ---: | ---: | ---: | ---: |
| EN 1991-1-4, category II | onshore | 1.18 | 1.75 | 2.40 | 2.72 |
| EN 1991-1-4, category 0 | offshore | 1.82 to 2.11 | 2.36 to 2.56 | 3.05 | 3.57 to 3.95 |
| ASCE 7-02, exposure C | onshore | 0.85 | 1.26 | 1.74 | 1.97 |
| UFC 4-159-03 (mooring) | both | 0.76 to 0.86 | 1.05 to 1.13 | 1.26 to 1.55 | 1.48 to 1.87 |
| API RP 2A-WSD, member | offshore | 1.00 | 1.22 to 1.33 | 1.47 to 1.78 | 1.75 to 2.39 |
| API RP 2A-WSD, global, with waves, dynamic | offshore | 0.76 to 0.82 | 1.00 | 1.19 to 1.31 | 1.40 to 1.73 |
| API RP 2A-WSD, global, with waves, static | offshore | 0.48 to 0.60 | 0.62 to 0.72 | 0.78 to 0.85 | 1.00 |
| DNV-RP-C205, member | offshore | 1.00 | 1.23 to 1.34 | 1.48 to 1.79 | 1.76 to 2.40 |
<!-- /generated:lookup -->

Table 1: `K` = force on 1 m² at 10 m with shape coefficient 1, over `0.5 x 1.225 x U^2`. The range covers
the averaging models used in the code's setting (onshore: Durst curve; offshore: Froya with DNV and API
coefficients; mooring: all three) and design speeds of 20, 30, 40 and 50 m/s. A single value means the
models and speeds give the same `K`. Values per row with the force at 30 m/s:
[wind-force-1m2-lookup.csv](wind-force-1m2-lookup.csv).

## Basis of each row

| Row | Force on 1 m² | Averaging period of the code |
| --- | --- | --- |
| EN 1991-1-4, category II and 0 | peak velocity pressure `qp(10 m) = (1 + 7 Iv) 0.5 rho (cr vb)^2`, `cs cd = 1`, rho = 1.25 | 10 min (vb) |
| ASCE 7-02, exposure C | `0.613 Kz V^2 x G`, rigid `G = 0.85`, Kz at 10 m | 3 s (V) |
| UFC 4-159-03 | `0.5 rho U^2`, rho = 1.221; the ship profile sits in `Cyw` | 30 s |
| API RP 2A-WSD | `0.5 rho U^2`, rho = 1.2198, by load type (2.3.2.b.3) | 3 s member; 1 min or 1 h global with waves |
| DNV-RP-C205 | `0.5 rho U^2`, rho = 1.226 | 3 s, taken from API; the DNV clause on the period was not read |

Table 2: what each row includes. Every number comes from the register
(`src/digitalmodel/wind/data/wind_basis_register.yml`) with its clause and page. Code:
`digitalmodel.wind.spread.lookup_table`.

## Worked check

A 1 m² flat plate on an offshore platform at 10 m, 40 m/s 1 h mean, API member basis (3 s), `C = 1.5`.
Table 1 gives `K` = 1.75 to 2.39, so `F = 1.5 x 0.5 x 1.225 x 40^2 x (1.75 to 2.39) = 2.57 to 3.51 kN`. The
range is wide because the Froya turbulence intensity, and with it the gust ratio, rises with the speed:
`K` = 1.75 at 20 m/s and 2.17 at 40 m/s, so at 40 m/s the force is about 3.2 kN. A design value of 1.46 kN
(the 1 h speed used directly, `K` = 1.2198 / 1.225 = 0.996) is outside the range, because the 3 s conversion
was left out.

## Factor ranges in the benchmark structures

<!-- generated:factor_ranges -->
| Step | Steel stack, along-wind | Pipe-rack bay | Moored ship, beam wind | Jacket topsides block |
| --- | ---: | ---: | ---: | ---: |
| Averaging conversion | 1.00 to 2.04 | 1.00 to 2.04 | 0.57 to 1.00 | 1.00 to 2.22 |
| Height profile | 1.09 to 1.37 | 0.77 to 0.91 | 1.00 | 1.16 to 1.31 |
| Air density | 1.00 to 1.02 | 1.00 to 1.02 | 1.00 | 1.00 |
| Gust factor | 0.87 to 1.91 | 0.85 to 2.51 | 1.00 | 1.00 |
| Shape coefficient | 0.50 to 0.70 | 0.83 to 1.20 | 0.83 | 0.96 to 1.50 |
| Dynamic factor | 1.00 to 1.28 | 1.00 | 1.00 | 1.00 |
| Shielding | 1.00 | 0.97 to 1.00 | 1.00 | 1.00 |
<!-- /generated:factor_ranges -->

Table 3: lowest and highest multiplier of each step over all runs of the phase 3 spread study
([spread-study.md](spread-study.md)). A design calculation whose step falls far outside these ranges for a
similar structure should be checked.

## Limits

- `K` is for 10 m. Above 10 m multiply by the code's profile factor; Table 3 gives the ranges for the benchmark
  heights.
- No dynamic factor, size factor below 1, shielding or load factor is included. `cs cd = 1` for EN assumes a
  small, stiff element.
- Onshore rows are for open country (EN category II, ASCE exposure C). EN category 0 is the sea or coastal
  area exposed to the open sea. ASCE exposure D is not in the register, so there is no ASCE offshore row.
- API RP 2MET and NORSOK N-003 values are not transcribed; for global platform loads the API rows
  stand in for API / ISO (BOEMRE TA&R 677).
- The table is a check on a design answer, not a design value. Older editions apply: ASCE 7-02, DNV-RP-C205
  October 2010, API RP 2A-WSD 21st edition.

## Mooring comparison at a common one-hour mean

The [mooring wind basis report](mooring-wind-basis.md) extends the lookup with
held-copy evidence supplied on 19 December 2026. It holds rho = 1.225 kg/m3
and Cf = 1, unlike Table 1's native densities and factors. The reference is
60 kn at 30 s, converted by Froya to 48.251678 kn at one hour.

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

Table 4. Normalized reference forces and additive steps, N. The expanded CSV
includes rows labelled `normalized mooring` at 30 m/s, with the stated period
explicit. These K values use Froya for the common hour mean and each code's
own subsequent step; they are not Table 1 model ranges.

DNV global 60 s is now confirmed; Table 2's 3 s member assumption remains
an API-derived assumption. ISO 2005 conversion is confirmed at 10 m only.
UFC 2016 ratios are distinct from the retained 2020 entry. The UFC
3 s row is an onshore speed step only and agrees with the ASCE 7-02 curve within 0.1%.
See the report for both values, sources, spectrum limits and source gaps.
