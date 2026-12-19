# Drilling riser road map

Publish the simplified screen first. Paths below start in
[src/digitalmodel](../../../../src/digitalmodel/). Keep assumed limits
visible and report missing checks as **not evaluated**. The envelope cites
API RP 16Q and API STD 2RD. The event models cite API RP 16Q and ISO 13624-1.

[Simplified envelopes by operation](../operations-envelope/README.md) cover stages 1,
3 and 4 at screening level for one generic riser in 1,500 m and 3,000 m of water.

## 1. Connected drilling in increasing sea states

- **Inputs.** Use one generic stack, depth, mud weight and operating top
  tension with all tensioners working. Fix offset, current, heading and
  peak period. Step significant wave height (Hs) from calm through rougher
  seas. Supply angle and heave response amplitude operators and limits.
- **Exists.** [Generic preparation](../../orcaflex/library/campaigns/generic-drilling-riser/preparation-report.md)
  uses `drilling_riser/generic_campaign.py` for offset and current only.
  `drilling_riser/generic_tension.py` estimates minimum tension.
  `drilling_riser/envelope.py` adds linear wave effects to angle and stroke
  in `drilling` mode. Its default stress calculation stays static.
- **Build.** Check the fixed setting against minimum tension for the chosen
  mud weight. Sweep Hs with explicit motion inputs. Require results for
  flex-joint angle, stroke, stress, moonpool clearance and wellhead moment
  before marking a pass.
- **Test.** Reproduce the calm static case. Hand-check angle and stroke
  increments at two heights against each response coefficient multiplied
  by Hs. Add missing-input and exact-limit cases to [the envelope tests](../../../../tests/drilling_riser/test_envelope.py).
- **Publish.** A screening article with an operating window chart. Plot
  utilisation against Hs in metres, mark unity and label the governing
  check. Mark the last pass and first exceedance. If the sweep finds no
  crossing, report only what the tested range shows.

## 2. Full connected matrix

- **Inputs.** Vary mud weight, tension, offset, heading and sea state.
  Include tensioner failure and a blowout preventer (BOP) on a tree.
- **Exists.** `drilling_riser/campaign.py` varies loads and removes failed
  lines. `drilling_riser/postprocess/checks.py` evaluates case demands.
- **Build.** Generate the public matrix with distinct tree geometry,
  connector capacities and intact or failed tensioner settings. Keep the
  stage 1 case as a reference.
- **Test.** Verify case counts and reproduce the reference screen. Check
  surviving tension by hand and tree reactions by force balance.
- **Publish.** A connected limits report by stack, mud weight and tension.

## 3. Hang-off and disconnect

- **Inputs.** Hard and soft supports, suspended package weight, heave,
  release time, available stroke and anti-recoil response.
- **Exists.** `drilling_riser/global_model/hang_off.py` builds suspended
  models. `drilling_riser/global_model/events.py` schedules recoil forces.
- **Build.** Add separate hard and soft hang-off summaries. For disconnect,
  extract stroke, separation and peak tension from release through rebound.
- **Test.** Compare tension with suspended weight at rest and initial recoil
  acceleration with a force balance. Halve the time step and compare peaks.
- **Publish.** A hang-off comparison with disconnect time histories.

## 4. Drift-off, drive-off and weak-point analysis

- **Inputs.** Initial position, wind, waves, current, loss of thrust or
  unintended thrust, disconnect delays and component capacity curves.
- **Exists.** `drilling_riser/drift_off.py` screens time to limit.
  `drilling_riser/global_model/events.py` generates prescribed trajectories.
- **Build.** Compare coincident tension and bending with each capacity
  curve. Report which limit is reached first and whether release
  completes before that crossing.
- **Test.** Replay the [constructed drift benchmark](../../../../tests/drilling_riser/test_drift_off_constructed_benchmark.py).
  Check a known weak point and compare drive-off timing with an independent
  coupled simulation.
- **Publish.** An excursion report showing the limiting component and time margin.

## 5. Fatigue and vortex-induced vibration (VIV)

- **Inputs.** Sea-state exposure, current profiles, modes, stress histories,
  stress concentration factors, S–N curves and design fatigue factors.
- **Exists.** `drilling_riser/global_model/fatigue_channels.py` counts wave
  cycles. `viv_screening/workflow.py` screens lock-in.
  `riser_fatigue/workflow.py` computes combined damage from supplied ranges.
- **Build.** Match histories and VIV stress ranges by station, units and
  exposure. Keep both contributions traceable.
- **Test.** Hand-check a single stress bin and doubled exposure. Compare
  the leading VIV mode and stress range with an independent VIV solution.
- **Publish.** A fatigue report with separate and combined damage by station.

[All riser road maps](README.md)
