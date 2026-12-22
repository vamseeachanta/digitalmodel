# Wind domain notes

The USWTDB API map visualisation example notebook (about 8 MB) is kept outside this repository in the data store under digitalmodel/docs/domains/wind/, with its size and checksum in the store manifest.

## Wind-load module (`src/digitalmodel/wind/`, issue #4974)

The package converts a design wind between averaging periods, moves it between
heights, turns it into a pressure and a force, checks a circular cylinder for
vortex shedding, and runs one structure through several wind bases so that the
spread between codes is visible. Tests: `tests/wind/`.

### Source rule

No code coefficient is built into the code. Each number comes from one of:

- the register `src/digitalmodel/wind/data/wind_basis_register.yml`, where each
  entry names its document, edition and locator (clause, table or equation); or
- a caller input, whose source is then the caller's responsibility.

A register entry holds a value only when its locator is `confirmed` against
the document. An entry with no value, or with an unconfirmed locator, raises
`MissingCodeValue` naming where the number is to be read. The loader rejects a
value entered against an unconfirmed locator.

**State.** Phase 1 entered no value, because its session could not reach the
documents. Phase 2 entered values from the public copies of DNV-RP-C205 (October
2010), EN 1991-1-4:2005+A1:2010, ASCE 7-02, API Bulletin 2INT-MET (2007), API RP
2A-WSD (21st edition) and UFC 4-159-03 (12 March 2020; the 30 s period is re-cited to the Digital
UFC of 12/04/2026, 3-7.1, and the chapter 4 force values are not established in that edition, which
moved them to UFS 4-159-03, not public). Each entry gives its clause or table
and page. These are not all current editions; the register names the copy that was
read. Entries for API RP 2MET and the original Durst paper stay `null`,
because the documents are not held.

### Method

**Averaging periods.** Labels `3 s`, `10 s`, `30 s`, `1 min`, `10 min` and `1 h`
map to seconds. Two model families are implemented:

| Model | Class | Depends on speed | Depends on height | Register keys |
|---|---|---|---|---|
| Froya-type offshore profile (DNV-RP-C205, ISO 19901-1, API RP 2MET) | `FroyaTypeModel` | yes | yes | `froya.dnv.*`, `froya.api2int.coefficients`, `froya.iso.coefficients`, `froya.api.coefficients` |
| Durst-type gust curve (onshore) | `GustCurveModel` | no | no | `durst.curve`, `durst.asce7.curve` |

Table: averaging-period conversion models and the register keys that hold their numbers.

The Froya-type form, with reference speed `U0` averaged over `t_ref` at
`z_ref`:

```
U(t, z) = U0 [1 + C ln(z/z_ref)] [1 - a I_U(z) ln(t/t_ref)]
C       = c0 (1 + c1 U0)^c2
I_U(z)  = i0 (1 + i1 U0) (z/z_ref)^(-i2)
```

A conversion from period `t1` to `t2` solves for `U0` by bisection and
re-evaluates at `t2`. The form matches DNV-RP-C205 2.3.2.12 and API Bulletin 2INT-MET
4.1.1. The gust curve is a table of
`U_t / U_ref` against `t`, interpolated linearly in `ln t`, with no
extrapolation outside the tabulated range. `compare_conversions` converts one
speed by every model and reports the max/min spread for each target period.

**Height profiles.** Power law `U(z) = U_ref (z/z_ref)^alpha` and neutral log law
`U(z) = U_ref ln(z/z0) / ln(z_ref/z0)`, both from
`digitalmodel.wind_energy.atmosphere`. The exponent or the roughness length is
an input or a register entry (`profile.*`); register tables are indexed by
terrain or category with `item=`.

**Pressure and force.** Velocity pressure `q = 0.5 rho U^2` (Bernoulli) and
`F = (product of code factors) C q A`, with air density, force coefficient,
area and factors as inputs. DNV-RP-C205 gives its wind load in this form in 5.2.1
and 5.3.1. Code factors enter as named factors. Force coefficients and height
profiles of the codes are in `coefficients.py`; the along-wind gust response
factors (EN 1991-1-4 Annex B, ASCE 7-02 6.5.8) are in `gust.py`.

**Vortex shedding (circular cylinder).**

| Quantity | Expression |
|---|---|
| Shedding frequency | `f_s = St U / D` (definition of the Strouhal number) |
| Critical wind speed | `U_cr = f_n D / St` |
| Reduced velocity | `Vr = U / (f_n D)` |
| Scruton number | `Sc = 2 m_e delta / (rho D^2)` |
| Logarithmic decrement from damping ratio | `delta = 2 pi zeta / sqrt(1 - zeta^2)` |
| Lock-in flag | `Vr` inside the lock-in band and `Sc` below the Scruton limit (if one is given and, when a minimum Reynolds number is given, `Re_on = Vr_low f_n D^2 / nu` reaches it) |

Table: vortex-shedding quantities. The Strouhal number, the lock-in band and the Scruton limit are inputs or register entries.

With `delta = 2 pi zeta` (first order in `zeta`) the Scruton number equals the
offshore stability-parameter form `4 pi m_e zeta / (rho D^2)`.

The existing `digitalmodel.orcaflex.viv_screening.strouhal_number` is not
reused: its fixed Strouhal values carry no locator that could be confirmed.

**Cross-wind response.** `crosswind.py` gives the amplitude and base loads of a
cantilevered stack at vortex resonance by both approaches of EN 1991-1-4 Annex E.

**Comparison runner.** `compare_bases(bases, design, structure)` applies each
`WindBasis` (averaging period and model, profile, air density, force
coefficient, factors, Strouhal number, lock-in band, Scruton limit) to one
`CylinderStructure` and one `DesignWind`. Steps per basis: convert the design
speed to the basis period at the design height; move to the structure height
with the basis profile (a Froya-type model with no profile uses its own height
term); compute pressure and force; run the vortex check. The returned table
gives, for each column, the minimum, the maximum, the rows that hold them and
the max/min ratio; `to_markdown()` prints it.

### Benchmark structures (phase 2)

[benchmark-structures.md](benchmark-structures.md) runs a steel stack, a pipe-rack
bay, a moored ship and a jacket topsides block through several bases. It gives
the force per basis, the max/min spread and the step that causes most of it.
Code: `benchmarks.py` and `benchmark_report.py`.

### Spread study and 1 m² lookup (phase 3)

[spread-study.md](spread-study.md) runs every code basis of each benchmark structure with every
averaging-period model (Durst curve, Froya with DNV and API coefficients): 51 runs. For each structure it gives
min, median and max, a table and a chart, and the step behind the largest jump (averaging conversion, height
profile, air density, gust factor, shape coefficient, dynamic factor, shielding).
[verification-lookup.md](verification-lookup.md) gives the force on 1 m² by code and by the averaging period
the wind is stated in, onshore and offshore, for checking a design answer
([wind-force-1m2-lookup.csv](wind-force-1m2-lookup.csv)). Code: `spread.py` and `spread_report.py`.

### Tests

`tests/wind/test_wind_phase1.py` holds hand calculations with illustrative
coefficients. `tests/wind/test_wind_benchmarks.py` reproduces printed examples of ASCE 7-02,
EN 1991-1-4 Annex D and UFC 4-159-03, adds hand calculations with the register
values, and checks that the tables on the benchmark page match the code.
`tests/wind/test_wind_spread.py` checks the spread runner: phase 2 pairings reproduce the phase 2
forces, the steps multiply to the force, the EN `cs cd` and ASCE `Gf` splits, hand calculations of the
lookup table, and that the phase 3 pages match the code.

### Next steps

1. Complete the ISO 19901-1 height profile, API RP 2MET and the current ASCE/SEI 7 and DNV-RP-C205
   editions from licensed copies.
2. Add a turbine tower (IEC 61400-1) as the fifth benchmark structure.
3. Record the wind basis of each job and check each against the 1 m² lookup table.

### Mooring extension (#5003)

[mooring-wind-basis.md](mooring-wind-basis.md) adds confirmed mooring periods,
ISO 2005 conversion at 10 m, force-step charts, a seeded NPD spectrum study,
a site input command and the `wind_basis` code-sensitivity entry.

It also sets out what each code asks for, by clause: reference speed, what is held steady,
gust spectrum, dynamic analysis and squalls. The records are in
`src/digitalmodel/wind/data/mooring_code_methods.yml`. The same command writes the
[HTML edition](mooring-wind-basis.html), which shows the code summary on each code name.
Run `python -m digitalmodel.wind.mooring_report --write` after any change.

### Loads as pressure (#5003)

[loads-as-pressure.md](loads-as-pressure.md) follows wind and current from speed to pressure to
force for MEG4, PIANC, BS 6349-1, UFC, API RP 2SK, DNV-RP-C205/OS-E301, ISO 19901-1 and API RP 2A,
on a generic ship, barge, dolphin and offshore mooring. It adds the UFC current method (checked
against UFC Table 4-6), water densities and the DNV current profile to the register, and a study of
which step moves the force most. The per-code records are in
`src/digitalmodel/wind/data/pressure_chain_codes.yml`. Run
`python -m digitalmodel.wind.pressure_report --write` after any change.
