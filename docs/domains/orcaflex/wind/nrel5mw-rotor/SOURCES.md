# NREL 5 MW steady rotor performance (derived)

`rotor_performance.yml` is written by
`scripts/fowt/derive_nrel5mw_rotor_performance.py` (part of #7307). The OC4
operating cases in `digitalmodel.floating_wind.platform_cases` take their steady
rotor thrust from it.

**Comparator class: none.** The table is a derivation from published input
surfaces, not a published steady-state table. No independent steady-state
table of the NREL 5 MW turbine was read for it, so agreement with one is not
established. The tests in
`tests/floating_wind/test_nrel5mw_rotor_performance_7307.py` assert internal
invariants only: rated electrical power held above rated wind speed and never
exceeded, rotor speed within the controller limits, region 2 at the controller
tip-speed ratio and fine pitch, pitch rising above rated, peak thrust at rated,
and a power coefficient below the Betz limit.

## Sources

Retrieved 2026-12-25 from `https://raw.githubusercontent.com/<repository>/<revision>/<path>`,
HTTP 200. The script checks each file's SHA-256 against the pinned value before
parsing it, and the digests are also recorded in `rotor_performance.yml`.

1. NREL/ROSCO, tag `v2.10.2`, Apache License 2.0:
   - `Examples/Test_Cases/NREL-5MW/Cp_Ct_Cq.NREL5MW.txt`: power and thrust
     coefficient surfaces, 26 tip-speed ratios (2.0 to 14.5) by 36 pitch angles
     (-5 to 30 degree), written by the ROSCO toolbox;
   - `Examples/Test_Cases/NREL-5MW/DISCON.IN`: `VS_RtPwr` 5.0e6 W,
     `PC_RefSpd` 122.90967 rad/s, `VS_MinOMSpd` 34.64286 rad/s, `VS_TSRopt` 7.5,
     `PC_FinePit` 0 rad, `VS_GenEff` 94.4 %, `WE_BladeRadius` 63.0 m,
     `WE_GearboxRatio` 97.0 and `WE_RhoAir` 1.225 kg/m³.
2. OpenFAST/r-test at `dd5feaaaa500ba7283140107806300d551cff0a7`, Apache
   License 2.0: `glue-codes/openfast/5MW_OC4Semi_Linear/NRELOffshrBsline5MW_OC4DeepCwindSemi_ElastoDyn.dat`
   (the file and digest that `scripts/fowt/extract_oc4_generator_data.py` pins):
   `TowerHt`, `Twr2Shft`, `OverHang` and `ShftTilt` for the hub position;
   `TipRad` and `GBRatio`, which the script requires to equal the ROSCO radius
   and gearbox ratio.

## Method

- Region 2: rotor speed = `VS_TSRopt` × wind speed / radius, bounded by the
  minimum and rated rotor speeds; pitch at `PC_FinePit`.
- Above rated: rotor speed at rated, and the pitch that gives rated electrical
  power, found by bisection on the Cp surface.
- Rated wind speed: the speed at which the Cp surface at rated rotor speed and
  fine pitch gives rated electrical power (derived 11.45 m/s).
- Thrust = ½ ρ π R² V² Ct(λ, β); electrical power = ½ ρ π R² V³ Cp(λ, β) × `VS_GenEff`.
  Both surfaces are interpolated bilinearly, without extrapolation.
- ROSCO's peak-shaving minimum-pitch table (`PS_Mode` 1, `PS_BldPitchMin`) is not
  applied. The OC4 r-test cases run the baseline controller, which has no peak
  shaving. With peak shaving, thrust near rated would be lower than this table
  gives.
- Wind speeds 3 to 25 m/s every 1 m/s, plus the rated speed. Values are written
  at nine significant figures; this is a serialization convention, not an
  accuracy statement.

## To regenerate

Download the three files into one folder under their base names, then run:

    python scripts/fowt/derive_nrel5mw_rotor_performance.py <raw_dir> docs/domains/orcaflex/wind/nrel5mw-rotor/rotor_performance.yml

## Limits

- Steady, uniform inflow on a rigid rotor. Turbulence, shear, tilt, yaw error and
  platform motion are not included.
- The table applies only to the OC4 row's operating cases. The OC3-Hywind, ITI
  barge and MIT/NREL TLP rows have no OrcaFlex builder, so their cases still
  report thrust as not established.
