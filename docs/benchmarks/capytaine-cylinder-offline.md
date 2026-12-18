# Cylinder benchmark for Capytaine, from recorded results

Capytaine 3.0.0 agrees with the held reference for a floating circular cylinder of
radius 1 m and draft 0.5 m in water of infinite depth. All four screening criteria pass.

| Metric | Result | Limit |
| --- | --- | --- |
| Surge added mass, correlation | 0.99992 | > 0.95 |
| Heave added mass, correlation | 1.00000 | > 0.95 |
| Heave damping, correlation | 0.99985 | > 0.90 |
| Heave added mass, relative error at 0.5 rad/s | 2.2 % | < 20 % |

The run used the held mesh (1,024 panels) at ten frequencies from 0.5 to 5.0 rad/s. The
largest differences in the three coefficients were 2.2 to 2.5 % of the reference maximum.

## What this does and does not show

- The reference is the entry `OrcaWave (.owd)` in
  `docs/domains/orcawave/L00_validation_wamit/2.1/benchmark/hydro_data.yml`. It is
  OrcaWave output for a WAMIT validation geometry, not a WAMIT solution.
- The limits are this repository's screening tolerances. They do not come from a standard.
- A correlation says nothing about size. Only heave added mass has a size criterion, and
  only at one frequency.
- One mesh was run, so mesh convergence is not shown.
- The reference file does not state matrix units. Tonnes and kN.s/m are this
  repository's reading of it.

## Compare your own results

No solver is needed for the comparison.

```python
from pathlib import Path
from digitalmodel.hydrodynamics.capytaine.cylinder_benchmark import (
    CASE, DOFS, UNITS, compare_cylinder_coefficients, load_cylinder_reference)
from digitalmodel.hydrodynamics.capytaine.cylinder_benchmark_report import (
    write_cylinder_report)

reference = load_cylinder_reference(Path(
    "docs/domains/orcawave/L00_validation_wamit/2.1/benchmark/hydro_data.yml"))
computed = {
    "omegas": omegas,            # rad/s, rising, within 0.1 to 5.0, including 0.5
    "added_mass": added_mass,    # kg, kg.m and kg.m2, one 6 x 6 matrix per frequency
    "damping": damping,          # N.s/m and so on, same shape
    "units": UNITS, "dofs": DOFS, "case": CASE,  # state these only if they are true
    "source": "Capytaine 3.0.0", "kind": "native",
}
result = compare_cylinder_coefficients(computed, reference)
write_cylinder_report(result, Path("cylinder-report"))
```

A metric is `NOT_EVALUATED`, never `PASS`, when the units, motions or case are missing or
different, when a frequency lies outside the reference range, or when a value is missing,
constant or zero where the metric needs more. The overall status is `PASS` only when all
four metrics pass.
