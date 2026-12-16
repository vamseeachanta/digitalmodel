# Top-tensioned production riser (TTR)

## Notepad

**Design question.** Which top tension keeps the lower end in tension
without exhausting stroke under heave and offset? Include production
fluid weight, internal pressure, thermal expansion and keel contact.

**Starting point.** [Preliminary sizing](../../../../src/digitalmodel/orcaflex/riser_config.py)
estimates tension and stroke and cites API RP 2RD and DNV-OS-F201.
The [four-tensioner example](../../orcaflex/library/typed/riser_top_tensioned/spec.yml)
includes spring geometry and a hand balance. The [load-case screen](../../../../src/digitalmodel/subsea/riser/riser_case_screening.py)
supports API STD 2RD and DNV-ST-F201.

**Gap.** The initial spring setting changes at equilibrium. The example
does not establish production stroke demand or keel-joint loads.

## Next three steps

1. Reproduce the example and verify that top minus bottom effective tension equals the sum of submerged and above-water weights.
2. Sweep pressure, temperature, heave and offset. Compare stroke and minimum tension with one tensioner unavailable.
3. Benchmark keel reactions and stroke extrema against a dynamic model. Publish a tension versus stroke chart.

[All riser road maps](README.md)
