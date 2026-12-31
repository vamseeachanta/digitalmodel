# Independent MCP check, marine tools

**100 of 108 cases passed on 14 tools at website revision `c6f946f`.** The recorded run had 23 failed fields in 8 cases. Four findings concerned the website port and one concerned digitalmodel. These results describe the saved responses. The gravity and heave differences are below 1% and agree at screening precision, though they exceed the tighter replay limits.

- **`bollard_pull_required` (website #511).** `gravity_m_s2` scales wind and current but not wave drift, the reverse of the module.
- **`semisub_stability` (website #512).** The port lacks the module's rounding snap at the ballast boundary. Tanks filled exactly by the ballast keep a free-surface correction, so transverse GM reads 0.474 m low and longitudinal GM reads 1.003 m low.
- **`semisub_stability` (website #513).** A hull 930 t heavier than its displacement is reported as having sufficient ballast, with a +930 t margin.
- **`semisub_heave` (website #514).** The added-mass term uses the pressure factor cosh k(z+h)/cosh kh where the module uses the vertical-acceleration factor sinh k(z+h)/sinh kh. In 1000 m water the RAO reads low by 1.01e-6 at 27 s, rising to 4.88e-6 at 30 s, in both ring cases (8 fields).
- **`semisub_stability` in digitalmodel (#6198), and so also the tool.** The captured trim was −12.263 m, 8.9 % low in magnitude. PR #6491 corrected the module to use the longitudinal free-surface correction. Its trim now matches the independent −13.460 m.

[Cases and calculations](cases.py) · [Results by field](results.csv) · [Live responses](capture.json) · [Sources](sources.md)

Live run on 23 December 2026 against `https://www.aceengineer.com/api/mcp`. All 98 results record website revision `c6f946f914a353106bfc9ce883aae396c6fa74b7`. The 10 refusals carry no revision field. The tools covered are mooring_catenary, berthing_energy, bollard_pull_required, towline_load, sling_tension, snapback_energy, current_drag, wave_number, weather_window, scatter_workability, semisub_heave, semisub_stability, stability_weight and tank_sloshing_period. Each has 7 to 10 cases, spread over typical, limit, non-linear and unusual inputs. `semisub_heave` and `semisub_stability` had no cases before.

## Reproduce

Python 3.11 or later, standard library only:

```sh
python3 -B benchmarks/mcp_independent_check/marine/check.py            # replay, no network
python3 -B benchmarks/mcp_independent_check/marine/check.py --strict   # also fail on the findings
python3 -B benchmarks/mcp_independent_check/marine/check.py --live https://www.aceengineer.com/api/mcp
```

The replay rebuilds the case table from `capture.json` and requires it to equal `results.csv`. The case values are the same on Python 3.11 and 3.12: sums of floats that set a reference use `math.fsum`, because Python 3.12 changed how `sum()` rounds floats. `--live` sends one JSON-RPC POST per case, at most 150 a minute, and rewrites both files.

`tests/benchmarks/test_mcp_marine_independent_check.py` runs the replay, then runs each digitalmodel function the tools are ported from on the same cases. It also sends those functions NaN and NumPy integer (int32, int64) inputs, which JSON cannot carry to the tool, and zero inputs. Every expected field must come back from the module, except fields only the port returns, which the test lists. All compared module fields now match, including flooded trim.

## How a case is judged

- Every expected value is computed in `cases.py` from a closed form or a published worked example, never from digitalmodel or the port.
- Each case states its units, a relative tolerance and its basis.
- Closed forms use 1e-9 relative tolerance, and iterative heave solutions and the semisub hydrostatics 1e-6. Cases with wind and published examples use 0.2 to 0.5 %, because of the spread in air density and printed rounding. The sloshing cross-check against linear theory uses 1 %. Each case states its own tolerance.
- A tolerance is relative to its reference: a field passes when |returned − expected| ≤ tolerance × |expected|, with no absolute allowance, however small the reference. Only a zero reference, which has no scale, takes an absolute tolerance, `ZERO_ABS` = 1e-12 in the field's units. The module-parity test uses the same rule. In the CSV, `difference` and `tolerance` are in the field's units for a zero reference and relative for other numeric references.
- Booleans, labels and nulls must match exactly.
- A `refuse` case passes only when the tool's own refusal (`Input refused.`) names the invalid input as a whole identifier. An HTTP, JSON-RPC or tool-not-listed error fails the case in the replay, and `--live` aborts without writing. A warning case passes when a returned warning contains the stated text.
- `semisub_heave` cases check the period grid and all 26 responses from 5 to 30 s.
- Relative differences below 1e-12 are written as 0. They are the last bits of the platform's maths library, and the smallest tolerance is 1e-9.
- A coefficient or rule confirmed by only one source is marked "assumed". This applies to the API 650 sloshing coefficients, the DNV-RP-C205 roughness curve, the towline 40 t and 100 t breakpoints with the 2.0 plateau above 100 t, the bridle-leg rule and the air density.

## Stated units and defaults against the code

| Tool | Stated | Code | Agrees |
|---|---|---|---|
| mooring_catenary | kg/m converted with g = 9.81 | `CatenaryAnalyzer.g = 9.81` | yes. 9.81 is 0.034 % above standard gravity |
| berthing_energy | Cm 1.5, Ce 0.7, Cs 1 | same defaults | yes (`defaults_stated`) |
| bollard_pull_required | g default 9.80665 | `GRAVITY_M_S2 = 9.80665` | default yes. A non-default g is misapplied (#511). Air 1.22 kg/m³ against 1.222 in the cited DNV-OS-C301 B101 (0.16 %) |
| towline_load | tonnes-force, 9.80665 kN | same | yes |
| sling_tension | kN | unit-free | yes |
| snapback_energy | elongation in percent | fraction, default 0.20 | yes, the tool converts |
| current_drag | ρ 1025 kg/m³, ν 1.19e-6 m²/s | `RHO_SEAWATER`, `NU_SEAWATER` | yes. Warns below Re 10⁶ |
| wave_number | g default 9.80665 | `wavenumber(..., gravity=9.80665)` | yes |
| weather_window | step required, 0.5 h multiples | module default 3 h | yes, the tool takes no default |
| scatter_workability | inclusive Hs limit | `within_limit` | The capture holds endpoint limits beyond the supplied period range. The module rejects populated bins outside that range. The replay checks refusal and reproduces 58.62069 % with explicit outer limits. The capture warns on a zero total and both return 0 %. |
| stability_weight | passive resistance default 0 | `F_R_N_m = 0.0` | yes |
| tank_sloshing_period | m, s | m, s | yes |
| semisub_heave | 1.025 t/m³, g 9.80665 | `RHO_SEAWATER_T_M3`, `G` | yes |
| semisub_stability | 1.025 t/m³ | `RHO_SEAWATER_T_M3` | yes |

Other observations, not counted as errors:
- The #514 heave error is already 2.4e-7 relative at 25 s, within the 1e-6 tolerance; it passes the tolerance below 27 s.
- The live `mooring_catenary` takes different input names from the 19 December capture in the parent folder. These cases use the names listed at this revision.

Screening result. Verify with a qualified engineer before use.
