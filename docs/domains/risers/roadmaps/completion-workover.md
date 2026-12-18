# Completion and workover riser

## Notepad

**Design question.** How do pressure, offset and top tension change
stress-joint bending and loads at the emergency disconnect package?
Keep the open-water string and a landing string inside a drilling riser
as separate cases.

**Starting point.** The [open-water model](../../../../src/digitalmodel/drilling_riser/global_model/open_water.py)
provides tension, period and release references. The [worked-case builder](../../../../scripts/riser_capability/build_cwo_riser_worked_configurations.py)
checks the tension chain independently. It names ISO 13628-7 and API RP 17G
without adopting edition-specific criteria.

**Gap.** The tension report omits offset bending and release dynamics.
The [pipe buckling screen](../../../../src/digitalmodel/riser/effective_tension.py)
requires supplied wall force and pressures for a landing string.

## Next three steps

1. Turn the [synthetic test case](../../../../tests/riser_capability/test_cwo_riser_worked_configurations.py) into a reusable input and report the connector tension balance.
2. Add offset bending and vary top tension. Compare stress-joint moments with an independent beam solution.
3. Check the released string against the weight reference and publish connector load and stroke histories.

[All riser road maps](README.md)
