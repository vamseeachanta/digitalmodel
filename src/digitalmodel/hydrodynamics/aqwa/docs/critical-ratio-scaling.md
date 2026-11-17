# Critical-ratio coefficient scaling

The existing `AqwaRAOs.get_additional_damping` method computes the nonnegative
linear coefficient addition required to reach a target percentage of critical.
The regression patterns are derived from a legacy engineering workbook; all
public test inputs are neutral illustrative examples.

Inputs are current critical percentage, the current absolute coefficient, and
target critical percentage. Both percentages use the same percent scale.
For rotational motion the absolute coefficient is in N m s/rad; translational
use requires N s/m throughout. The caller resolves the degree of freedom and
units before calling. `percent_unit="percent"` makes the scale explicit,
including targets below one percent.

The critical coefficient is the absolute coefficient divided by the current
critical fraction. The target coefficient is that critical coefficient times
the target fraction. Their difference is the required signed adjustment.
The existing method returns the greater of that difference and zero, rounded
to one decimal place in the coefficient's units. Thus a lower target requests
no positive addition; the method does not compute a coefficient removal.
Signed, unrounded source expressions can differ from this established behavior.

The existing diffraction unit converters supply angular frequency, cycle
frequency and period conversions: omega = 2 pi f and T = 1/f. A coefficient
per degree/second is pi/180 times the coefficient per radian/second, so equal
physical angular rates produce equal torque. This coefficient transformation
uses the linear factor in `degrees_to_radians`; it is not a conversion of a
torque into an angle.

Current critical percentage must be positive. Absolute coefficient and target
percentage must be nonnegative. All three inputs must be finite. The method
rejects an implicit target between zero and one unless percent is explicit.
The frequency converters themselves do not validate the physical domain;
their caller must supply finite, positive periods and frequencies.

No standard or clause is stated in the source for this ratio-scaling method.
OCIMF is named for separate environmental-loading content: clause not stated
in source. No clause, tabulated constant or standard compliance is inferred.

Input gaps include the provenance and governing condition of measured or
solver-derived critical percentages and absolute coefficients, the choice of
target, and conflicting rotational/translational unit labels in some source
expressions. These remain caller-supplied inputs without inferred defaults.
An unrelated yaw expression lacks a current critical percentage and combines
dimensionally incompatible terms; it is excluded pending clarification.

The tests execute the original pure method's syntax tree with its real math
dependency and load the existing conversion module directly. This isolates
the calculation from eager solver and plotting imports without copying its
formula or mocking dependencies. It does not verify ordinary package imports,
workflow routing, solver execution, resonance selection, or the physical
validity of supplied coefficients. Environmental coefficients, component
tables, geometry, polynomial fits and formatted solver records remain outside
this regression scope. No production implementation is added or changed.
