# Steel lazy wave riser (SLWR)

## Notepad

**Design question.** Which buoyancy length, position and uplift keep the
sag bend clear of the seabed and the hog bend within its curvature limit
as the host moves? Track top tension and touchdown travel too.

**Starting point.** The [static solver](../../../../src/digitalmodel/riser_configuration_screen/static.py)
keeps buoyancy fixed to the same pipe sections across offsets.
Three [worked SLWRs](../worked-configurations/scr-slwr-worked-configurations.md)
compare candidate layouts. The [buoyancy ranking](../../../../src/digitalmodel/riser_fatigue/buoyancy_screening.py)
needs supplied responses. The [fatigue module](../../../../src/digitalmodel/riser_fatigue/touchdown.py)
cites DNV-RP-C203 and DNV-OS-F201.

**Gap.** The worked force check takes horizontal tension from the solution.
Curvature changes alone cannot establish fatigue damage.

## Next three steps

1. Independently solve the suspended geometry of the 1,500 m case and compare horizontal tension and bend radii.
2. Replace the continuous uplift with discrete modules. Repeat near, far and cross offsets with reduced buoyancy.
3. Compare two layouts under the same motions and publish clearance, curvature and fatigue rankings side by side.

[All riser road maps](README.md)
