# Wind domain notes

The USWTDB API map visualisation example notebook (about 8 MB) is kept outside this repository in the data store under digitalmodel/docs/domains/wind/, with its size and checksum in the store manifest.

## Wind-load module (`src/digitalmodel/wind/`, issue #4974 phase 1)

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

**State at creation (19 Dec 2026).** The source documents (DNV-RP-C205 from
the DNV download site, and the other documents listed in the register) could
not be retrieved in the session that wrote the package, because the session's
network policy blocked those hosts. Every register value is therefore `null`
and every locator is `unconfirmed`: section titles are given, clause, table and
equation numbers are not. The code values are not established until each
entry is transcribed from its document. Until then every code number is a
caller input.

### Method

**Averaging periods.** Labels `3 s`, `10 s`, `30 s`, `1 min`, `10 min` and `1 h`
map to seconds. Two model families are implemented:

| Model | Class | Depends on speed | Depends on height | Register keys |
|---|---|---|---|---|
| Froya-type offshore profile (DNV-RP-C205, ISO 19901-1, API RP 2MET) | `FroyaTypeModel` | yes | yes | `froya.dnv.*`, `froya.iso.coefficients`, `froya.api.coefficients` |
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
re-evaluates at `t2`. The form shall be checked against the cited clause when
the coefficients are transcribed. The gust curve is a table of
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
area and factors as inputs. DNV-RP-C205 gives its wind load in this form in its
section "Wind loads"; the clause number is not cited because the document was
not available. Factor chains from purchased codes (exposure, gust effect,
importance, directionality) are not implemented; they enter as named factors.

**Vortex shedding (circular cylinder).**

| Quantity | Expression |
|---|---|
| Shedding frequency | `f_s = St U / D` (definition of the Strouhal number) |
| Critical wind speed | `U_cr = f_n D / St` |
| Reduced velocity | `Vr = U / (f_n D)` |
| Scruton number | `Sc = 2 m_e delta / (rho D^2)` |
| Logarithmic decrement from damping ratio | `delta = 2 pi zeta / sqrt(1 - zeta^2)` |
| Lock-in flag | `Vr` inside the lock-in band and `Sc` below the Scruton limit (if one is given) |

Table: vortex-shedding quantities. The Strouhal number, the lock-in band and the Scruton limit are inputs or register entries.

With `delta = 2 pi zeta` (first order in `zeta`) the Scruton number equals the
offshore stability-parameter form `4 pi m_e zeta / (rho D^2)`.

The existing `digitalmodel.orcaflex.viv_screening.strouhal_number` is not
reused: its fixed Strouhal values carry no locator that could be confirmed.

**Comparison runner.** `compare_bases(bases, design, structure)` applies each
`WindBasis` (averaging period and model, profile, air density, force
coefficient, factors, Strouhal number, lock-in band, Scruton limit) to one
`CylinderStructure` and one `DesignWind`. Steps per basis: convert the design
speed to the basis period at the design height; move to the structure height
with the basis profile (a Froya-type model with no profile uses its own height
term); compute pressure and force; run the vortex check. The returned table
gives, for each column, the minimum, the maximum, the rows that hold them and
the max/min ratio; `to_markdown()` prints it.

### Tests

No public worked example was retrievable for this change. Every test is a hand
calculation written out in `tests/wind/test_wind_phase1.py`, using illustrative
coefficients that are labelled as such and are not code values. When a register
entry is transcribed, a test reproducing a worked example or a hand calculation
from the same clause is recommended in the same change.

### Next steps

1. Transcribe the register entries from DNV-RP-C205 (free download from DNV),
   recording the edition and the clause, table and equation numbers.
2. Add the ISO 19901-1, API RP 2MET, ASCE/SEI 7 and EN 1991-1-4 entries from
   licensed copies.
3. Later phases of #4974: benchmark structures across every applicable code,
   a record of each job's wind basis, and the spread study.
