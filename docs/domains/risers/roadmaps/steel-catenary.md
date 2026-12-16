# Steel catenary riser (SCR)

## Notepad

**Design question.** As the host moves, how far does the touchdown point
travel and where is the largest bending stress range? Track hang-off angle,
effective tension and curvature alongside pipe weight and pressure.

**Starting point.** The [static solver](../../../../src/digitalmodel/riser_configuration_screen/static.py)
moves touchdown on a frictionless bed. Three [worked SCRs](../worked-configurations/scr-slwr-worked-configurations.md)
cover near, far and cross offsets. The [1,000 m wall study](../worked-configurations/code-check-scr-1000m.md)
uses API STD 2RD. The [touchdown fatigue calculation](../../../../src/digitalmodel/riser_fatigue/touchdown.py)
cites DNV-RP-C203 and DNV-OS-F201.

**Gap.** The static cases omit soil resistance and cyclic loading. Fatigue
needs stress ranges that the static solver does not produce.

## Next three steps

1. Reproduce the 1,000 m case and check top tension and touchdown radius against the closed-form catenary.
2. Add seabed stiffness and cyclic motion. Check that the frictionless static limit recovers the baseline.
3. Compare touchdown stress histories with an independent line model and publish damage by distance along the pipe.

[All riser road maps](README.md)
