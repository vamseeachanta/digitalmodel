# Selecting a mooring analysis method

WRK-5062 · [Literature, formulae and applicability](mooring-analysis-literature.md)

Use the nonlinear grounded catenary for offset sweeps and its local surge
stiffness for small oscillations about equilibrium. Keep the dynamic line
extremes and fatigue spectrum as separate inputs. The spread example below
shows why a single stiffness cannot represent the full offset range.

## Method comparison

| Method | Accuracy and limitation | Inputs beyond geometry | Computational cost |
|---|---|---|---|
| Grounded catenary at specified pull | Exact within the uniform, inextensible, frictionless model. Ends at lift-off. | Submerged weight, horizontal or top tension | Closed form per line |
| Quasi-static spread at prescribed position | Resolves nonlinear line geometry and changes of bearing. Omits stretch, drag and inertia. | Weight, anchor and fairlead coordinates, surge, sway, yaw | One bracketed scalar root per line per position |
| Linear surge in the frequency domain | Exact steady response for the linear oscillator. Loses accuracy as stiffness varies. | Tangent at equilibrium, mass with added mass, damping, excitation amplitude and frequency | One evaluation per frequency after the static solve |
| Elastic static equilibrium | Captures extension. Contact and friction depend on the selected solver. | Axial rigidity, line sections, boundary conditions and external loads | Iterations per equilibrium position |
| Coupled time-domain line dynamics | Can resolve drag, inertia and snap loads. Results depend on hydrodynamics, discretization and sampling. | Vessel model, line mass and drag, contact law, metocean histories | Time steps × line nodes × realizations, plus convergence checks |
| Studless chain T-N or S-N damage | Exact sum for supplied bins and selected curve. Excludes bending, scatter in service exposure and load sequence effects. | Counted dynamic ranges and ORQ reference strength or effective diameter | One term per bin |

Table 1. Relative work and sources of error for a given layout. Cost describes
operations, independent of hardware. [Davidson and Ringwood (2017), §§3–4](https://doi.org/10.3390/en10050666)
compare the physical effects represented by different mooring models.

## Selection and fallback

1. **Geometry and restoring force.** For a uniform line on a level bed,
   [CatenaryAnalyzer](../../../src/digitalmodel/subsea/mooring_analysis/catenary.py)
   converts pretension to reach. For known positions,
   [MooringDesigner.surge_restoring](../../../src/digitalmodel/subsea/mooring_analysis/designer.py)
   returns the signed vessel force, surge tangent and individual fairlead
   tensions. The geometry sets the tension. The stored line pretension does
   not add an extra force. Mean equilibrium requires balancing external loads
   separately. Slack, mixed weights and lift-off beyond the grounded branch
   raise errors. For fully suspended lines use the
   [elastic endpoint solver](../../../src/digitalmodel/marine_ops/marine_analysis/catenary/solver.py)
   after checking bed clearance. For coupled static equilibrium use the
   [MoorPy system model](../../../src/digitalmodel/marine_ops/fowt_quasi_static/mooring.py)
   with the appropriate line and seabed properties.
2. **Dynamic response.** Use `harmonic_surge` in
   [screening.py](../../../src/digitalmodel/subsea/mooring_analysis/screening.py)
   for low-frequency sensitivity. Check that both extrema retain contact
   and compare restoring forces against the nonlinear solution. For coupled
   motions, line dynamics, loss transients or wave-frequency fatigue, use
   measured loads or a validated time-domain solver such as
   [MoorDyn](https://doi.org/10.1016/j.oceaneng.2015.05.035). Check time-step
   and mesh convergence and the stability of extrema across realizations.
3. **Sizing and fatigue.** Select the project edition and analysis type
   before screening. Use `api_2sk_strength` for the specified maximum or
   `dnv_e301_strength` for permanent time-domain characteristic components
   (July 2021 edition). Use `dnv_e301_2010_strength` for the October 2010
   edition, mean and dynamic tension, with dynamic or quasi-static analysis.
   A replacement line needs a new solve. Use `api_studless_damage` or
   `dnv_studless_damage` for the corresponding fatigue basis. For a measured
   record the [rainflow counter](../../../src/digitalmodel/fatigue/rainflow.py)
   can supply ranges and counts before exposure weighting. If design loads,
   strengths or curve applicability are unknown, record the missing evidence
   and leave that check unevaluated.

## Worked four-line spread

Run from the repository root in the project test environment.

```bash
python examples/subsea/mooring_analysis/mooring_study.py
python -m pytest tests/subsea/mooring_analysis/test_mooring_screening.py
```

The [example](../../../examples/subsea/mooring_analysis/mooring_study.py)
uses the submerged mass from the Vryhof chart on p. 142. All other choices
are illustrative. Four 600 m lines of 76.000 mm chain meet at the origin.
Anchors lie on the cardinal axes on a level bed 100 m below the fairleads.
With 110 kg/m and a top tension of 100 tonne-force, the module's gravity
convention gives $w=1.0791$ kN/m, $T=981$ kN and $H=873.09$ kN.
The suspended length is 414.510 m. Its horizontal projection of 398.234 m
plus 185.490 m on the bed sets the unrounded anchor radius to about 583.725 m.

The opposing forces cancel at the origin. Two inline tangents of
111.227 kN/m and two transverse contributions of 1.496 kN/m give
225.446 kN/m. With 20,000 t displacement and 5,000 t added mass, the
undamped period is 66.165 s. A 100 kN harmonic force at 80 s with 12%
critical damping gives 1.189 m amplitude. The static limit is 0.444 m.

![Fairlead tensions against offset and surge amplitude against forcing period](../../../examples/subsea/mooring_analysis/mooring_study.png)

Figure 1. West tension rises as the vessel moves east. The north and south
curves coincide. The motion peak near the natural period makes the response
sensitive to the specified damping.

| Positive excursion | Nonlinear restoring force | Linear estimate | Difference relative to nonlinear magnitude |
|---|---:|---:|---:|
| 1.189 m | −270.839 kN | −267.994 kN | 1.05% |
| 5.000 m | −1,371.232 kN | −1,127.231 kN | 17.79% |

Table 2. The forces use unrounded excursions. Symmetry reverses both signs
for negative offsets. The larger discrepancy supports using the nonlinear
sweep for the ±5 m case.

### Strength and fatigue examples

The first row uses the largest tension in 101 positions from −5 to +5 m.
The remaining rows use a separate synthetic dynamic maximum of 2,500 kN
and an illustrative permanent class 2 time-domain load split.

| Check | Demand input | Required strength boundary | Available | Utilization and limit |
|---|---|---:|---:|---|
| API RP 2SK (2005) §7.2 Table 5, intact quasi-static | 1,961.838 kN | 3,923.677 kN | MBS 5,000 kN | 0.7847 ≤ 1 |
| API RP 2SK (2005) §7.2 Table 5, intact dynamic | 2,500 kN | 4,166.667 kN | MBS 5,000 kN | 0.8333 ≤ 1 |
| DNV-OS-E301 (2021) Ch.2 Sec.2 [4.2] Table 1, ULS | 981 kN pretension and 1,519 kN environmental | 4,063.300 kN | Characteristic capacity 4,800 kN | 0.8465 < 1 |

Table 3. Each comparison covers one selected criterion. Project extremes,
anchor resistance and damaged response remain unestablished.

A separate synthetic annual spectrum has 300,000 cycles at 60 kN, 25,000 at
180 kN and 1,000 at 360 kN full range. API §6.2.1 Table 3 with 4,000 kN
ORQ reference strength gives annual damage 0.012720 and nominal life
78.61 years, above the §7.5 minimum of 60 years for 20 years of service.
The DNV Table 4 curve with 74.000 mm fatigue diameter gives annual damage
0.006737 and 20-year damage 0.13474 before bending and safety factors.
The two estimates use different strength bases and cannot be averaged.

## Verification and work archive

The [numerical tests](../../../tests/subsea/mooring_analysis/test_mooring_screening.py)
use Vryhof's equations evaluated independently at a point on the chart,
a finite difference of the spread force, the static and resonant oscillator
limits, row-by-row strength boundaries and hand-counted damage. These
comparisons verify equations. Field performance needs measured data.

Issue [#203](https://github.com/vamseeachanta/digitalmodel/issues/203) assigned
no separate child numbers. The three work items are archived here under
WRK-5062.

| Completed work | Evidence |
|---|---|
| Literature gathering | [Sources, derivations and limits](mooring-analysis-literature.md) |
| Method assessment and selection | [Comparison](#method-comparison) and [selection](#selection-and-fallback) |
| Python implementation and verification | [Worked spread](#worked-four-line-spread) and numerical tests above |

Table 4. WRK-5062 completion record.
