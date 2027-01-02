# Power module report: microgrid droop control

The [module report](index.html) reviews `microgrid/droop_control` in `src/digitalmodel/power`.
It works the droop curves by hand, shares an island load between two
generators and recommends droop settings for a target split. It also sweeps
the island load to the total rating and beyond. It records six corrected findings
and F7, the no-load frequency setting (revision G) and isochronous
saturation (revision H).

Revision C reviews `analysis/load_flow`: a lossless two-bus load flow is solved in
closed form from 1 pu to past the 5 pu transfer limit. It records two fixed
input faults (F8: a branch end not in the network or on one bus; F9:
non-finite numbers) and one open finding (F10). The other power sub-packages
are not covered yet.

Revision D reviews `microgrid/bess_controller`: the SOC derating limits are worked by hand
at ten SOC values, with a clamp-then-step example. It records two fixed input
faults (F11: invalid constructor numbers; F12: NaN requests and invalid time
steps) and one open finding (F13: `update_soc` clamps without reporting the
energy beyond the limit). Revision E fixes F13: `update_soc` now returns the
energy actually delivered in kWh.

Revision F fixes F10 except PV reactive limits: a non-converged load flow
returns no bus or branch values, and each bus result reports `v_status`
against its voltage limits.

Revision G fixes F7 except isochronous saturation: a droop governor takes an
optional no-load frequency setting (`no_load_freq_hz`), so a droop unit can
carry load at nominal frequency.

Revision H completes F7 with isochronous saturation. Above the sum of
isochronous capacity and droop output at nominal frequency, droop units
carry additional load up to their ratings at a lower frequency (700 kW at
57.9 Hz for a 500 kW isochronous and a 1000 kW, 5 % droop unit at 1200 kW)
instead of being reported as unserved.

The ninth revision reviews `protection/fault_current` against the IAEI July/August 2018 worked
example: 1804.220 A full load, 0.973 % source impedance and 26,835 A at the
480 V bus (26,845 A published from rounded intermediates); 31,378 A on an
infinite bus. No code change; F14 (the rating check does not use
`within_limit`) is open.

Revision J fixes F14: the interrupting-rating check uses `within_limit`, so a
rating equal to the computed fault current within 1e-9 relative is satisfied.
The reported margin is unchanged.

Revision N: a rating between the equal-angle estimate and the infinite-bus
bound is unresolved, because the utility angle is unknown. The assumed
30,000 A rating lies between 26,835 A and 31,378 A, so the check reports null;
the margin is unchanged.

Revision L reviews `microgrid/island_detector`: a four-sample least-squares ROCOF of
-0.95 Hz/s and a 350 to 10 degree vector shift of 20 degrees are worked by
hand. It fixes F15 (ROCOF from time and frequency lists of unequal length) and
F16 (a NaN sample or angle, or equal timestamps, read as no trip); both are
now refused with ValueError.

Revision M reviews `protection/relay_coordination`: a very-inverse grading case is worked by
hand (0.689081 s downstream, 2.616167 s upstream at 2000 A). It fixes F17 (a
negative or NaN required margin, which passed a pair whose upstream relay
trips first) and F18 (NaN, infinite or negative differential settings and a
non-positive instantaneous pickup were stored); both are now refused with
ValueError.

Revision O reviews `protection/arc_flash`: the Lee case at 34.5 kV, 20 kA, 0.1 s and
914.4 mm is worked by hand (176.765 J/cm2, boundary 5425.60 mm) and agrees
with the Inshaw and Wilson (2004) cal/cm2 form to 1e-4. F19 is open: the Lee
interface accepts a working distance below 305 mm. The IEEE 1584-2018 VCB path
is not evaluated.

Revision P reviews `commissioning/test_sequence_validator`: the FAT sequence with one subsystem
(six chained steps) and the inclusive FAT-001 limit of 100 MOhm are worked by
hand; 0.1 GOhm passes at the limit and a stated pass at 99.9 MOhm becomes a
fail with a critical punch item. Revision U closes F20 by rejecting duplicate
results before counting steps. Each prerequisite must pass and its entire
timestamp period must end by the dependent step's start. Two date-only
entries on the same day leave the dependent step unrun.

Revision Q reviews `microgrid/microgrid_ems`: the merit-order dispatch of a PV, BESS and
diesel fleet is worked by hand (600 kW as 300, 50 and 250 kW grid-connected;
300, 20 and 280 kW islanded) and one islanded cycle at 900 kW leaves 180 kW
unserved. It fixes F21 (a NaN, infinite, negative or boolean load was taken;
NaN was dispatched to every asset). Revision U closes F22 by applying each
battery rating and sharing one discharge limit across the fleet.

Revision R reviews `protocols/iec61850_goose`: the SCL structure of one publisher is
worked by hand (appID 0x1, two FCDA entries) with three binding cases. It
fixes F24 (a subscriber input the dataset does not carry passed
`validate_binding`). F23 is open: retransmission times are not checked.

Revision S reviews `datacenter/topology` and `datacenter/validator`: a three-component path
is worked by hand (cascaded efficiency 0.3, effective capacity 30 kVA
against a propagated 80 kVA), with SPOF cases and local tier levels. It
fixes F25 (a component listed twice in one path was reported as shared by
two paths).

Revision T reviews `datacenter/critical_power_capacity`: an N+1 screen of four 500 kW modules
derated 0.8 at and over its limit, and the capacity-outage table of three
500 kW units at q 0.02 (LOLP 0.001184 at 900 kW), both worked by hand. No
defect found.

Revision V reviews `npv`, `irr` and `payback_year` of `datacenter/campus_economics`: the
flows -100, 60 and 60 USD million give a mid-year NPV of 3.939928 at 10 %,
an IRR of 0.130662 and a payback of 2.667 years, all worked by hand. F26 is
open: a cash history that is never negative gets no payback instead of 0.

Revision W reviews `cash_flows` and `breakeven_revenue` of `datacenter/campus_economics` for
one synthetic 10 MW block: the yearly capital, revenue, power, other cost and
tax (-17.6, -9.4, 5.224 and 4.024 USD million) and a break-even revenue of
10.206476 USD million per MW a year at 10 %, all worked by hand.

Revision X reviews `sensitivity` of `datacenter/campus_economics` and the delay and
later-generation paths of `cash_flows` on the same block, all worked by hand.
F27 is open: with one IT generation the later-contracts row equals the base
case. F28 is open: a one-year IT life makes `sensitivity` refuse the case.

Revision Y reviews `load_inputs`, `base_case`, `run` and `main` of
`datacenter/campus_economics` on a synthetic table: the landlord, LNG terminal and late-2026
cases and the revenue scan, all worked by hand. It repeats the arithmetic in
the notes of the cited table copy and the LNG pre-tax NPV of that copy in
closed form. It fixes F29: a non-numeric value or a list for a single-valued
input is now refused by name.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_power_module_report.py --output-dir docs/reports/modules/power
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_power_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
