# Code-spread report

This builder is the calculation-report template for every `code_sensitivity` module; see
[Calculation report template](../reporting/calculation-report-template.md) for the layout,
the FEA capacity section and the r3 padeye case (sketch and solved FEA).

`digitalmodel.code_sensitivity.report.render_report(result)` returns one self-contained
HTML string; `write_report(result, path)` writes only that file as UTF-8 with LF.
It consumes the existing result without rerunning or changing calculations.

The summary contains resolved inputs, the chosen result and basis, other code values,
ratios and differing steps, a conclusion and blank Prepared / Checked / Approved / Date
cells. There is no API to populate sign-off. The appendix contains every exposed step,
step values, differences, basis, function, warnings, exclusions and the module's spread
note. Working is limited to the steps exposed by the existing runners.

## Number style

Every number the template prints goes through `report.fmt_number`: four significant
figures, no exponent and no trailing zeros. A whole number longer than four digits keeps
all its integer digits (2064417.6987 prints as 2064418). A value that is not 1 never prints
as 1: digits are added, up to 12 significant figures, until it differs, so a ratio is never
rounded onto its limit (1.00004 prints as 1.00004). Integers and text print as they are,
NaN prints as nan, and a missing value reads "not established". r2 printed raw floats in the
appendix, such as 2.294427190999916 and 1260.4665216477138; r4 prints 2.2944 and 1260.5, and
r5 prints 2.294 and 1260. Utilisations
written by a module's own text use `reporting.display.format_ratio` (three decimals, more
if the value would otherwise read as the limit). This is display only: verdicts use the
unrounded values, and the result JSON keeps full precision. A solver deck shown in the
appendix is the verbatim file, so its numbers are not reformatted.

The renderer is the existing `digitalmodel.reporting.ReportRenderer`. The standard
Jinja2 engine and adapters are now lazy imports; Jinja2 is unavailable in the test
environment and is not required by this builder. No template engine was added.

## Reproduce the 40 t example

```python
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

result = code_sensitivity("lifting_padeye", {
    "gross_mass_t": 40.0, "plate_thickness_mm": 50.0,
    "pin_diameter_mm": 80.0, "hole_diameter_mm": 82.0,
    "outer_radius_mm": 100.0, "yield_strength_mpa": 355.0,
}, "DNVGL-ST-N001 (2016-06)")
write_report(result, "docs/domains/lifting/code-spread-40t.html", revision="r2")
```

The committed r5 page also passes the sketch, the solved FEA (linear and elastic-plastic),
the pictures and the improvement list; run `examples/code_sensitivity/padeye_spread.py` to
rebuild it.

The [example HTML](code-spread-40t.html) accompanies the [worked calculation](code-spread.md).
Print A4 at 100% with browser headers and footers disabled. The answer, summary and
sign-off are on page 1; capacity by codes and FEA starts on page 2; the appendix follows.
A headless Edge print of r3 gave seven A4 pages with the answer, sketch and sign-off on page 1.
A headless Edge print of r4 gave nine A4 pages: the answer, sketch and sign-off on page 1, and
the code-spread bar chart at the top of page 2.
Headless Edge print checks of the r2 template covered the padeye, berth line and
free-span VIV examples (r1 checks covered the dynamic factor, wind basis and pressure
containment cases). Arbitrarily long caller-supplied catalogue descriptions or future
module layouts need a new print check.

## Explicit unusual-input rule

An input is flagged when it lies outside an inclusive numeric test interval, or is
absent from a discrete set of tested values or catalogue sizes. Missing evidence is
flagged separately as coverage not established. Flags are attention markers, not
validity or code-acceptance decisions. Individually covered inputs do not establish
coverage of all combinations.

Built-in references cite `tests/code_sensitivity/test_lifting_codes.py` and
`test_wind_basis.py`. Padeye coverage is the one worked geometry and 40 t mass;
dynamic-factor mass coverage spans the tested 40–300 t endpoints. Other modules
currently flag coverage as not established. No standard-size catalogue has been
established for these built-ins: the report says so instead of calling test values
standard sizes.

Pass `references={input_name: InputReference(values, source, catalogue=True)}` to
supply a documented numeric catalogue in the same units as the module input.
`source` should identify public evidence. The summary identifies an exact match,
neighbouring sizes or a value beyond the catalogue; the appendix records the source.
Caller references override built-in references. The builder does not fetch or certify
catalogues. Reference names must match resolved input names.

Tests cover inclusive boundaries, single-case coverage, missing evidence, catalogue
neighbours, invalid references, escaping, unavailable rows, undefined ratios,
unchanged results and blank sign-off. Four existing fatigue tests require the absent
optional `pylife` dependency; no dependencies were installed.
