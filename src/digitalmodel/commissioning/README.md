# commissioning

Commissioning script generation and energization readiness gates (screening).
Engine of the planned Deckhand tools `commissioning_script_generator` and
`energization_readiness_check` (issue #8066).

## What it gives

`commissioning_script_generator(equipment_list, system_type, phase)` returns a
checklist for one system and one phase, each item carrying its pass criterion,
its witness and hold flags, the trend logs it needs, and the key of the process
source it comes from. `energization_readiness_check(...)` returns ready or not
ready with an explicit gap list.

```python
from digitalmodel.commissioning.commissioning_script import (
    commissioning_script_generator,
    energization_readiness_check,
)

script = commissioning_script_generator(
    [{"tag": "CH-01", "kind": "chiller"}, {"tag": "P-01", "kind": "pump"}],
    "chilled_water_plant",
    "functional",
)
script["trend_logs"]      # ['command state', 'flow', 'kW', ...]
script["hold_points"]     # item ids that stop the work until witnessed

verdict = energization_readiness_check(
    equipment_type="switchgear",
    test_records_present=["insulation_resistance", "contact_resistance",
                          "protective_device_settings"],
    grounding_resistance_ohm=None,
    grounding_limit_ohm=5.0,
    protection_settings_set=True,
    as_builts=True,
)
verdict["ready"]  # False
verdict["gaps"]   # names the missing grounding_system_resistance record
```

## Method basis

- ASHRAE Guideline 0 commissioning-process structure, cited by phase and
  activity name (Construction Phase: prefunctional checklists, functional
  performance testing, issues log, systems manual, training; Occupancy and
  Operations Phase: deferred and seasonal testing).
- ASHRAE Guideline 1.1 HVAC&R technical requirements, cited by title: static
  checks before start-up, then performance under load.
- NETA Acceptance Testing Specification categories cited **by name**: visual
  and mechanical inspection; insulation resistance, contact resistance,
  protective-device settings and grounding-system resistance; system function
  tests.
- NFPA 70E electrically-safe-work-condition and boundary concepts for the
  safety gates, cited by concept name.

Clause and section numbers are edition dependent and are not held in this
module; items name the phase, activity or category instead.

## Limits

- The output is a generated checklist and a gate list, never a sign-off or an
  energization authorization: `generated_not_signed_off` is always `True`.
- No acceptance values are built in. Insulation-resistance minima, contact-
  resistance limits, relay settings and the grounding acceptance limit are
  project and equipment data supplied by the caller with their own source. The
  grounding gate reads `not established` when either the measurement or the
  limit is absent.
- Equipment kinds the module does not hold produce a warning and the generic
  mechanical or electrical item set, so an unknown tag stays visible.

## Tests

`tests/commissioning/test_commissioning_script_8066.py`.
