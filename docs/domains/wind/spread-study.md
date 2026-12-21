# Spread study: how far one structure's wind force moves between bases

Issue #4974, phase 3. Each phase 2 benchmark structure ([benchmark-structures.md](benchmark-structures.md))
is run through every code basis that phase 2 applies to it, and each code basis through every
averaging-period model with register coefficients: the Durst curve (ASCE 7-02 Figure C6-2, onshore) and the
Froya profile with DNV-RP-C205 2.3.2.12 and with API 2INT-MET 4.1.1 coefficients (offshore). That gives 51
runs over the four structures.

The force moves by a factor of 1.8 to 2.3 on every structure. On the stack and the pipe rack the gust factor
is the largest single step, but it largely cancels against the averaging conversion: EN 1991-1-4 carries the
gust in its factor 1 + 7 Iv, the other codes carry it in a 3 s or 5 s speed. On the topsides the averaging
period and the shape coefficient hold about half the gap each. On the ship only the averaging period changes.
The two Froya coefficient sets give the same forces: they differ only in `c1`, which acts on the height
term, and the conversion is made at the 10 m reference height. The Durst curve differs from them by up to
30 % where the conversion is from 10 min to a few seconds.

<!-- generated:summary -->
| Structure | Runs | Min (kN) | Median (kN) | Max (kN) | Max/min | Models in their own setting: min / median / max (kN) | Largest jump (share) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Steel stack, along-wind | 12 | 39.4 | 66.1 | 88.6 | 2.25 | 51.3 / 76.2 / 88.6 | gust factor (80 %) |
| Pipe-rack bay | 12 | 17.9 | 24.0 | 35.0 | 1.95 | 23.4 / 30.1 / 35.0 | gust factor (138 %) |
| Moored ship, beam wind | 9 | 794 | 1323 | 1401 | 1.76 | 794 / 1323 / 1401 | averaging conversion (100 %) |
| Jacket topsides block | 18 | 586 | 847 | 1271 | 2.17 | 586 / 847 / 1271 | averaging conversion (58 %) |
<!-- /generated:summary -->

Table 1: force over all runs and over the runs whose averaging model is used in its own setting (Durst
onshore, Froya offshore, all three for the ship). The last column gives the step with the largest share of
the gap between the highest and the lowest run.

All forces are nominal wind forces before load factors. Geometry, masses and design winds are the phase 2
inputs; they do not describe a real project. The results compare bases; they are not design values.

## Method

Code: `digitalmodel.wind.spread` (runner) and `digitalmodel.wind.spread_report` (tables, CSV files and
figures; `python -m digitalmodel.wind.spread_report` regenerates this page and
[verification-lookup.md](verification-lookup.md)). Each run goes element by element through the phase 1
runner, and the force is written as

```
F = F0 x [averaging conversion] x [height profile] x [air density] x [gust factor]
       x [shape coefficient] x [dynamic factor] x [shielding]
F0 = sum of 0.5 rho0 U_design^2 A,  rho0 = 1.225 kg/m3
```

| Step | Multiplier |
| --- | --- |
| Averaging conversion | `(U_ref / U_design)^2`: the stated speed converted to the averaging period of the basis, at 10 m |
| Height profile | `(U_z / U_ref)^2` with the code profile |
| Air density | `rho / rho0` |
| Gust factor | EN `1 + 7 Iv` and `cs` (Expression 6.2); ASCE rigid `G`, or `Gf` with R = 0 (Eq. 6-8) |
| Shape coefficient | force or shape coefficient of the code |
| Dynamic factor | EN `cd` (Expression 6.3); ASCE `Gf` over its R = 0 value |
| Shielding | shielding factor (pipe rack, DNV Table 5-1) |

Table 2: the steps. The product of the multipliers is the runner force; the code checks this for every
element of every run.

Rules of the crossing:

- Only the averaging conversion of the stated speed changes with the model. The code's profile, coefficients
  and gust factors keep the phase 2 evaluation, so each step's change between two runs belongs to that step.
  A basis whose phase 2 profile came from its Froya model keeps that Froya height ratio when another model
  converts the period.
- The run that phase 2 paired with each code is marked `*`; it reproduces the phase 2 force to 1e-9.
- A model used outside the setting it was calibrated for (Durst offshore, Froya onshore) is marked `†`.
  Those runs are kept, because design offices do make that choice, and Table 1 also gives the statistics
  without them.
- The share of a step is `ln(m_high / m_low) / ln(F_max / F_min)` between the highest and the lowest run. Shares
  sum to 100 %; a negative share means that step narrows the gap. Where two runs tie on force, the phase 2
  pairing is reported.

## Factor ranges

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

Table 3: lowest and highest multiplier of each step over all runs of each structure. The same table is in
[verification-lookup.md](verification-lookup.md).

## 1. Steel stack, along-wind

![1. Steel stack, along-wind: force of every run and the share of each step](figures/spread-stack.png)

<!-- generated:stack_forces -->
| Code basis | Averaging period | Durst curve (kN) | Froya, DNV (kN) | Froya, API (kN) |
| --- | ---: | ---: | ---: | ---: |
| EN 1991-1-4 | 10 min | 88.6* | 88.6 † | 88.6 † |
| ASCE 7-02 | 3 s | 86.1* | 66.1 † | 66.1 † |
| DNV-RP-C205 | 5 s | 66.3 | 50.9* † | 50.9 † |
| API RP 2A-WSD | 5 s | 51.3 | 39.4 † | 39.4* † |
<!-- /generated:stack_forces -->

Table: force of each run (kN). `*` phase 2 pairing; `†` model outside its setting. Run data:
[figures/spread-stack.csv](figures/spread-stack.csv).

<!-- generated:stack_steps -->
| Step | Lowest multiplier | Highest multiplier | Range (max/min) | Highest run: EN 1991-1-4, Durst curve | Lowest run: API RP 2A-WSD, Froya, API | Share of the max/min gap |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Averaging conversion | 1.00 | 2.04 | 2.04 | 1.00 | 1.50 | -50 % |
| Height profile | 1.09 | 1.37 | 1.25 | 1.37 | 1.09 | 27 % |
| Air density | 1.00 | 1.02 | 1.02 | 1.02 | 1.00 | 3 % |
| Gust factor | 0.87 | 1.91 | 2.19 | 1.91 | 1.00 | 80 % |
| Shape coefficient | 0.50 | 0.70 | 1.40 | 0.54 | 0.50 | 9 % |
| Dynamic factor | 1.00 | 1.28 | 1.28 | 1.28 | 1.00 | 31 % |
| Shielding | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
<!-- /generated:stack_steps -->

Table: step multipliers over all runs, and of the highest and the lowest run.

EN 1991-1-4 gives the same force with every model: the design wind is stated as a 10 min mean and EN
uses the 10 min mean, so no conversion is made. The other three codes convert to 3 s or 5 s, and the Durst
curve gives a larger gust ratio than the Froya models (2.04 against 1.56 on force for 10 min to 3 s), so their
forces rise by about 30 % with the Durst curve. With the Durst curve on every code (the onshore model, in its
own setting) the spread falls from 2.25 to 1.73.

The EN gust factor (1 + 7 Iv, times cs) and the averaging conversion of the other codes are two ways of
carrying the same gust; between the highest and lowest runs they offset (+80 % and -50 %). Together they hold
30 % of the gap. The resonant part of EN cs cd (cd = 1.28) holds another 31 %.

## 2. Pipe-rack bay

![2. Pipe-rack bay: force of every run and the share of each step](figures/spread-pipe-rack.png)

<!-- generated:pipe_rack_forces -->
| Code basis | Averaging period | Durst curve (kN) | Froya, DNV (kN) | Froya, API (kN) |
| --- | ---: | ---: | ---: | ---: |
| EN 1991-1-4 | 10 min | 35.0* | 35.0 † | 35.0 † |
| ASCE 7-02 | 3 s | 29.1* | 22.3 † | 22.3 † |
| DNV-RP-C205 | 5 s | 31.2 | 24.0* † | 24.0 † |
| API RP 2A-WSD | 5 s | 23.4 | 17.9 † | 17.9* † |
<!-- /generated:pipe_rack_forces -->

Table: force of each run (kN). `*` phase 2 pairing; `†` model outside its setting. Run data:
[figures/spread-pipe-rack.csv](figures/spread-pipe-rack.csv).

<!-- generated:pipe_rack_steps -->
| Step | Lowest multiplier | Highest multiplier | Range (max/min) | Highest run: EN 1991-1-4, Durst curve | Lowest run: API RP 2A-WSD, Froya, API | Share of the max/min gap |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Averaging conversion | 1.00 | 2.04 | 2.04 | 1.00 | 1.50 | -61 % |
| Height profile | 0.77 | 0.91 | 1.17 | 0.77 | 0.91 | -24 % |
| Air density | 1.00 | 1.02 | 1.02 | 1.02 | 1.00 | 4 % |
| Gust factor | 0.85 | 2.51 | 2.95 | 2.51 | 1.00 | 138 % |
| Shape coefficient | 0.83 | 1.20 | 1.45 | 1.10 | 0.83 | 43 % |
| Dynamic factor | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
| Shielding | 0.97 | 1.00 | 1.03 | 1.00 | 1.00 | 0 % |
<!-- /generated:pipe_rack_steps -->

Table: step multipliers over all runs, and of the highest and the lowest run.

The pattern is the stack's: the gust factor (EN 1 + 7 Iv) and the averaging conversion offset, and together
they hold 77 % of the gap. The shape coefficient holds 43 %: the EN sharp-edged coefficient of 2.0 and
the cylinder coefficients against the API values of 1.5 and 0.5. The rack is below 15 m, so EN cs cd = 1 and no
dynamic factor applies. Shielding here is the DNV Table 5-1 rule only; the choice of shielding rule (factor
3.4 to 4.0, phase 2) is larger than any step in this table.

## 3. Moored ship, beam wind

![3. Moored ship, beam wind: force of every run and the share of each step](figures/spread-ship.png)

<!-- generated:ship_forces -->
| Code basis | Averaging period | Durst curve (kN) | Froya, DNV (kN) | Froya, API (kN) |
| --- | ---: | ---: | ---: | ---: |
| 30 s (MEG4, UFC) | 30 s | 1401 | 1401 | 1401 |
| 1 min | 1 min | 1237 | 1323 | 1323 |
| 1 h | 1 h | 794 | 906 | 906 |
<!-- /generated:ship_forces -->

Table: force of each run (kN). `*` phase 2 pairing; `†` model outside its setting. Run data:
[figures/spread-ship.csv](figures/spread-ship.csv).

<!-- generated:ship_steps -->
| Step | Lowest multiplier | Highest multiplier | Range (max/min) | Highest run: 30 s (MEG4, UFC), Durst curve | Lowest run: 1 h, Durst curve | Share of the max/min gap |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Averaging conversion | 0.57 | 1.00 | 1.76 | 1.00 | 0.57 | 100 % |
| Height profile | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
| Air density | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
| Gust factor | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
| Shape coefficient | 0.83 | 0.83 | 1.00 | 0.83 | 0.83 | 0 % |
| Dynamic factor | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
| Shielding | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
<!-- /generated:ship_steps -->

Table: step multipliers over all runs, and of the highest and the lowest run.

The code basis of the ship is the averaging period the 60 kn wind is taken as. All three models give the
same 30 s force, because 30 s is the stated period. Converting to 1 h lowers the force by 35 % (Froya) to
43 % (Durst). The spread is all averaging conversion by construction.

## 4. Jacket topsides block

![4. Jacket topsides block: force of every run and the share of each step](figures/spread-topsides.png)

<!-- generated:topsides_forces -->
| Code basis | Averaging period | Durst curve (kN) | Froya, DNV (kN) | Froya, API (kN) |
| --- | ---: | ---: | ---: | ---: |
| API / ISO, 1 h static | 1 h | 586 † | 586 | 586* |
| API / ISO, 1 min dynamic | 1 min | 842 † | 847 | 847* |
| NORSOK N-003, 1 min | 1 min | 842 † | 847 | 847* |
| DNV-RP-C205, 1 min | 1 min | 811 † | 816* | 816 |
| API, 5 s gust | 5 s | 1158 † | 1029 | 1029* |
| API, 1 min, sides of buildings | 1 min | 1262 † | 1271 | 1271* |
<!-- /generated:topsides_forces -->

Table: force of each run (kN). `*` phase 2 pairing; `†` model outside its setting. Run data:
[figures/spread-topsides.csv](figures/spread-topsides.csv).

<!-- generated:topsides_steps -->
| Step | Lowest multiplier | Highest multiplier | Range (max/min) | Highest run: API, 1 min, sides of buildings, Froya, API | Lowest run: API / ISO, 1 h static, Froya, API | Share of the max/min gap |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Averaging conversion | 1.00 | 2.22 | 2.22 | 1.57 | 1.00 | 58 % |
| Height profile | 1.16 | 1.31 | 1.12 | 1.21 | 1.31 | -11 % |
| Air density | 1.00 | 1.00 | 1.01 | 1.00 | 1.00 | 0 % |
| Gust factor | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
| Shape coefficient | 0.96 | 1.50 | 1.56 | 1.50 | 1.00 | 52 % |
| Dynamic factor | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
| Shielding | 1.00 | 1.00 | 1.00 | 1.00 | 1.00 | 0 % |
<!-- /generated:topsides_steps -->

Table: step multipliers over all runs, and of the highest and the lowest run.

The Durst curve is outside its setting here (marked †) but changes the 1 min forces by less than 1 %; it
raises the 5 s gust case by 13 %. The averaging period (1 h, 1 min or 5 s) holds 58 % of the gap and the
shape coefficient (1.0 for the overall area, 1.5 for sides of buildings, DNV block 0.96) holds 52 %.
The height profile narrows the gap (-11 %), because the Froya profile rises faster for a 1 h mean than for
a 1 min mean.

## Limits

- The averaging models are the three with register coefficients. ISO 19901-1:2005 conversion at 10 m is now transcribed in the mooring extension;
  this historical spread retains its original model set. API RP 2MET remains empty, and the Durst curve is read from a printed figure (reading error
  about 0.005 on the ratio).
- The code coefficients keep the phase 2 evaluation; for EN 1991-1-4 that includes the Reynolds number and
  the aerodynamic damping at the Durst-converted 10 min speed. With the 10 min design winds used here, the
  EN runs do not change with the model.
- The turbine tower named in #4974 is not a phase 2 structure yet, so it is not in this study.
- The phase 2 limits apply: older editions of ASCE 7 and DNV-RP-C205, ISO and NORSOK rows resting on the
  BOEMRE TA&R 677 comparison, and made-up geometry and design winds.
