# Tug toolkit module knowledge pack

| Header | Value |
|---|---|
| Package | `src/digitalmodel/tug` |
| Baseline code pin | `09089a121a16069c4b657d1a320a630a23ab1dd5` |
| Status | DRAFT; implementation inventory and synthetic arithmetic only |
| Analysis family | EC |
| Import route | `digitalmodel.tug.<submodule>` |

Summary: the package provides bollard-pull and escort estimates, sampled girting
checks, fender geometry and energy screens, towline calculations, and duty-cycle
energy and emissions estimates. The example establishes explicitly parameterized
speed-factor arithmetic. Engineering qualification of the coefficients, rule
criteria and operating envelopes is NOT_EVALUATED.

### Revision history

| Revision | Date | What changed and why |
|---|---|---|
| Initial | 2026-10-28 | Record public interfaces, independent speed arithmetic and qualification gaps so callers can distinguish code behavior from design evidence. |
| QA command | 2026-10-28 | Declare the YAML dependency needed for test collection and distinguish recorded failures from environment-dependent missing imports. |
| Static tow demand (#4676) | 2026-12-14 | Added the barge cross-check, reflection coefficients and two-leg bridle equilibrium. |
| Towline class rules (#5121) | 2026-12-19 | Replaced the flat class factors, which understated the DNV minimum, with cited rules; LR is refused. |
| Jackup wet tow (#4702) | 2026-12-20 | Compare transit, recovery after one line parts and continuous forecast cover. |
| UFC beam coefficients (#7718) | 2026-12-25 | Beam wind and current coefficients from UFC 4-159-03 (2020) as inputs for `tug_push_alongside`. |
| ROM 3.1 beam coefficients (#7718) | 2026-12-25 | Beam wind and current coefficients from ROM 3.1-99 Tables 4.1 to 4.3, with the spread against UFC 4-159-03. |
| ROM 3.1 bollard pull (#7718) | 2026-12-25 | Bollard pull from brake power by ROM 3.1-99 5.4.4 K_PF, with the spread against the toolkit factors. |
| Push at speed and in waves (#7718) | 2026-12-26 | Compare assumed sustained contact forces with the factored demand at one station. |

## 1. Purpose and scope

The inventory covers the baseline tug package, static tow calculations
and the [jackup wet-tow example](../../../../docs/domains/ship-design/tug/jackup-wet-tow.md).
Source locators refer to the current implementation. The synthetic
cases check arithmetic only. Equipment suitability remains unevaluated.

The inventory includes every authored public function, class and public class
member under the existing AST checker's contract. Dataclass fields and enum
members are described with their classes; there are no authored public methods
at the pin. Imported helpers are identified in section 9. The initializer only
describes submodules and provides no convenience exports.
[src/digitalmodel/tug/__init__.py:L1-L13]

`passing_ship_forces` and `vessel_seakeeping` are outside this pack. Their packs
and consistency tests remain follow-up under the parent multi-module issue.

## 2. Inputs and outputs

Units are encoded in parameter and field names; no runtime unit conversion
framework is enforced. `_t` denotes tonnes-force for towline and pull, but
displacement and fuel quantities are mass in tonnes. Angles are degrees,
lengths metres, power kW, energy kWh or kJ as named, and assist speed knots.
The wet-tow records are frozen. Other result dataclasses are mutable.
Defaults cited below are implementation assumptions. The ROM 3.1-99 Tables
4.1–4.3, 5.4.4, 5.7.3(a), Figure 5.05 and UFC 4-159-03 beam load readings
are assumed pending publisher verification. Ahead thrust does not establish
a push fraction.

| Public symbol | Inputs, units and validation | Output contract and public data members | Evidence |
|---|---|---|---|
| `push_capacity_at_condition` | ASD or conventional tug, positive bollard pull and static push, matched calm and wave push per tug (tf), speed through water (m/s), significant wave height (m), unfactored station demand (tf), tug count. Only reductions are covered. | Push fractions, minimum required fraction and margin (tf) at one position. A shortfall fails. Otherwise suitability remains not established. | [src/digitalmodel/tug/push_capacity.py:L32-L113] |
| `BollardPullResult` | Required fields; no checks | `propulsion` string, `installed_power_kw`, `bp_ahead_t`, `bp_astern_t`, `transverse_pull_t` | [src/digitalmodel/tug/bollard_pull.py:L37-L45] |
| `EscortForceResult` | Required fields; no checks | `speed_kn`, `steering_force_t`, `braking_force_t`, `exceeds_bollard_pull` boolean | [src/digitalmodel/tug/bollard_pull.py:L48-L55] |
| `bollard_pull` | Finite positive `installed_power_kw`; `propulsion` case-normalized through `Propulsion`; optional `factor_t_per_kw` override finite and positive; booleans and text refused (#7113) | `BollardPullResult`; ahead from power times factor; astern and transverse pull still use package factors even with an override | [src/digitalmodel/tug/bollard_pull.py:L58-L99] |
| `escort_force` | Finite nonnegative `speed_kn` and `bp_ahead_t`, finite positive `lateral_area_m2`, booleans refused (#7113); finite lift and finite nonnegative drag coefficients; coefficient defaults exist | `EscortForceResult`; dynamic-pressure forces in tonnes-force; comparison flag uses steering force only | [src/digitalmodel/tug/bollard_pull.py:L102-L165] |
| `WindPart` | Frontal `area_m2`, `shape_coefficient` and `height_coefficient` | One wind load contribution, validated when used | [src/digitalmodel/tug/bollard_pull.py:L168-L174] |
| `RequiredBollardPull` | Required fields, no checks | `wind_t`, `current_t`, `wave_drift_t`, `tow_force_t`, `required_bp_t` | [src/digitalmodel/tug/bollard_pull.py:L177-L185] |
| `required_bollard_pull` | Finite nonnegative wind parts, speeds, bow area, drag coefficient and significant wave height. Positive beam and gravity, reflection in [0, 1] and efficiency in (0, 1]. Booleans, text and `None` refused (#6399) | `RequiredBollardPull` for aligned loads at zero tow speed | [src/digitalmodel/tug/bollard_pull.py:L204-L290] |
| `Propulsion` | Enum string values `conventional`, `conventional_nozzle`, `asd`, `tractor_vsp`, `rotor` | Members `CONVENTIONAL`, `CONVENTIONAL_NOZZLE`, `ASD`, `TRACTOR_VSP`, `ROTOR`; unknown value raises `ValueError` | [src/digitalmodel/tug/constants.py:L16-L23] |
| `OperatingPhase` | Required `name`, `power_fraction`, `duration_h`; constructor unchecked | Phase record; fraction is dimensionless, duration in hours | [src/digitalmodel/tug/emissions.py:L29-L35] |
| `HybridSizingResult` | Required fields; constructor unchecked | `total_energy_kwh`, `peak_power_kw`, `baseline_engine_kw`, `battery_power_kw`, `battery_energy_kwh`, dimensionless `peak_energy_fraction` | [src/digitalmodel/tug/emissions.py:L38-L47] |
| `EmissionsResult` | Required fields; constructor unchecked | `fuel_mass_t`, `co2_t`, `nox_rate_g_per_kwh`, `tier_iii_nox_limit_g_per_kwh`, `tier_iii_compliant` boolean | [src/digitalmodel/tug/emissions.py:L50-L58] |
| `imo_tier_iii_nox_limit` | Finite, positive numeric `rated_rpm` | Encoded piecewise rate in g/kWh; applicable regulation and edition NOT_EVALUATED | [src/digitalmodel/tug/emissions.py:L61-L73] |
| `cycle_energy` | Finite positive `installed_power_kw`; nonempty `profile`; every duration finite and nonnegative, fraction finite within the closed unit interval | Sum of phase power times duration in kWh; zero-load and zero-duration phases permitted; invalid inputs raise `ValueError` | [src/digitalmodel/tug/emissions.py:L76-L93] |
| `size_hybrid` | Same power/profile validation through `cycle_energy`; `baseline_fraction` strictly inside the unit interval; implementation default exists | `HybridSizingResult`; integrates only phase demand above baseline; zero total energy returns zero battery share; no efficiency/reserve model | [src/digitalmodel/tug/emissions.py:L96-L136] |
| `fuel_and_emissions` | Power/profile as above; case-normalized `fuel` must be a stored key; optional `sfoc_g_per_kwh`, `nox_rate_g_per_kwh` and `rated_rpm`; NOx rate must be finite and nonnegative | `EmissionsResult`; omitted SFOC scales with stored fuel heating-value ratio; CO2 uses stored carbon factor; compliance flag compares rate to encoded limit | [src/digitalmodel/tug/emissions.py:L139-L191] |
| `AssistedVessel` | Required `name`, `contact_low_m`, `contact_high_m`; no band-order or finite checks | Contact-band record above waterline in metres; `name` is an identifier, not a physical property | [src/digitalmodel/tug/fendering.py:L24-L30] |
| `FenderHeightResult` | Required fields; no checks | `fender_height_m`, `fender_face_height_m`, `mean_overlap_fraction`, `worst_vessel`, `worst_overlap_fraction`, `all_vessels_contact` | [src/digitalmodel/tug/fendering.py:L33-L42] |
| `BerthingEnergyResult` | Required fields; no checks | `berthing_energy_kj`, `fender_rated_energy_kj`, dimensionless `utilisation`, `adequate` boolean | [src/digitalmodel/tug/fendering.py:L45-L52] |
| `optimize_fender_height` | Nonempty `fleet`, positive `fender_face_height_m` by comparison; `search_step_m` has a default but no positive/finite validation | `FenderHeightResult`; grid scan maximizes mean face overlap; ties retain first candidate; contact flag only means positive geometric overlap | [src/digitalmodel/tug/fendering.py:L68-L118] |
| `berthing_energy` | Positive `displacement_t` mass, nonnegative normal `approach_speed_m_s`; `fender_rated_energy_kj` and mass/eccentricity/softness coefficients unchecked; defaults exist | `BerthingEnergyResult`; utilization is required/rated energy, infinite for nonpositive rating; adequacy compares utilization to unity | [src/digitalmodel/tug/fendering.py:L121-L198] |
| `GirtingResult` | Required fields; no checks | `towline_force_t`, `tow_point_lever_m`, optional `equilibrium_heel_deg`, `deck_edge_angle_deg`, optional `margin_deg`, `critical_towline_t`, `girting_safe` | [src/digitalmodel/tug/stability_girting.py:L33-L44] |
| `heeling_arm_curve` | Finite nonnegative `towline_force_t` and `tow_point_lever_m`, positive `displacement_t` and optional `heel_angles_deg` | List of `(heel_deg, heeling_arm_m)` pairs; omitted angles select the encoded sampling grid | [src/digitalmodel/tug/stability_girting.py:L47-L84] |
| `critical_towline_force` | Finite real `gz_curve` pairs `(heel_deg, gz_m)` at strictly increasing heels. Positive finite real `tow_point_lever_m`, `displacement_t` and `deck_edge_angle_deg` | Critical transverse force in tonnes-force by bisection. An empty curve or no positive sampled bound gives zero | [src/digitalmodel/tug/stability_girting.py:L146-L214] |
| `assess_girting` | Same curve, lever, displacement and deck edge as `critical_towline_force`, plus finite real `towline_force_t` at or above zero | `GirtingResult` with heel and margin set to `None` when equilibrium is absent. A pass requires positive margin and force below the critical force | [src/digitalmodel/tug/stability_girting.py:L217-L283] |
| `angle_of_vanishing_stability` | Nonempty `gz_curve` of finite (heel, GZ) pairs with strictly increasing heels, refused otherwise (#5364); sign convention unchecked | Degrees at the first nonpositive GZ after the first heel, interpolated from a positive point or the previous heel if GZ was not positive; otherwise returns last sampled angle, which does not establish an actual zero crossing | [src/digitalmodel/tug/stability_girting.py:L286-L309] |
| `is_self_righting` | `gz_curve` as above; `threshold_deg` in (0, 180], default is an encoded assumption | Boolean comparing the previous function's returned angle with threshold; no independent self-righting qualification | [src/digitalmodel/tug/stability_girting.py:L312-L323] |
| `TowlineLoadResult` | Required fields; no checks | `static_load_t`, `dynamic_factor`, `design_load_t`, `society`, `safety_factor`, `required_mbl_t`, optional `selected_mbl_t`, optional `adequate`, `rule` (rule, edition and clause) | [src/digitalmodel/tug/towline.py:L72-L84] |
| `speed_amplification_factor` | Nonnegative `assist_speed_kn`, positive `reference_speed_kn` by comparisons; `exponent`, `cap` and finite values unchecked; the example supplies every parameter explicitly | Dimensionless float from upper/lower clipping of speed-ratio power; section 4 demonstrates synthetic parameters only | [src/digitalmodel/tug/towline.py:L87-L128] |
| `towline_load` | Finite positive `bollard_pull_t` and optional `selected_mbl_t`, finite `dynamic_factor` at least unity; booleans, text and `None` refused (#6399); case-normalized `society` must be a `TOWLINE_RULES` key (`DNV`, `DNV-2010`, `ABS`); `LR` raises `ValueError` | `TowlineLoadResult`; the cited class factor, read at the bollard pull, multiplies design load; absent selection returns `None` for adequacy | [src/digitalmodel/tug/towline.py:L131-L205] |
| `snapback_recoil_energy` | `line_load_t` finite and >= 0 (#6010); `line_length_m`, `line_mbl_t`, `elongation_at_break` positive by comparisons; elongation default exists | kJ linear-spring energy proxy; no recoil velocity, exclusion-zone geometry or injury criterion | [src/digitalmodel/tug/towline.py:L208-L252] |
| `PadeyeForce` | Required fields, no checks | `forward_t`, `transverse_t` positive to starboard, `vertical_t` positive up and `tension_t` | [src/digitalmodel/tug/towline.py:L255-L262] |
| `bridle_forces` | Finite longitudinal `tow_force_t` ? 0, positive spacing and reach, signed rise | Pair of `PadeyeForce` records in port, starboard order | [src/digitalmodel/tug/towline.py:L265-L295] |
| `WetTow` | Windage, hull geometry, Hs, flows, wave drift, track clearance and route | Shared load and drift inputs in SI units | [src/digitalmodel/tug/jackup_wet_tow.py:L30-L45] |
| `Line` | MBL, amplification, payout, submerged weight and EA | Main or emergency line inputs | [src/digitalmodel/tug/jackup_wet_tow.py:L48-L56] |
| `Tug` | Rating per tug, delivery fractions, lines and response in minutes | Single tug or one of two identical tugs | [src/digitalmodel/tug/jackup_wet_tow.py:L59-L72] |
| `LineCheck` | Per-line result | Design load, safety factors, elastic, geometric and combined stiffness | [src/digitalmodel/tug/jackup_wet_tow.py:L75-L83] |
| `line_check` | Line and rated BP in tf | Class check and free catenary stiffness at rated pull | [src/digitalmodel/tug/jackup_wet_tow.py:L86-L117] |
| `DriftTrack` | Free drift result | East and north velocities, speed, bearing and minutes to contact | [src/digitalmodel/tug/jackup_wet_tow.py:L120-L128] |
| `drift_to_hazard` | Constant flow case, wave drift in m/s and distance along track in m | Zero speed gives infinite time and no bearing | [src/digitalmodel/tug/jackup_wet_tow.py:L131-L151] |
| `WeatherWindow` | Joint forecast result | Limits, tow hours, longest spell, surplus and first possible start | [src/digitalmodel/tug/jackup_wet_tow.py:L154-L163] |
| `weather_window` | Tow, paired Hs and wind intervals, alphas, step and contingency in hours | Continuous window covering transit and contingency | [src/digitalmodel/tug/jackup_wet_tow.py:L166-L206] |
| `TowOption` | One arrangement | Demand, line checks, surviving pull, time and distance margins and mechanical verdict | [src/digitalmodel/tug/jackup_wet_tow.py:L209-L229] |
| `WetTowComparison` | Both arrangements | Options, drift, forecast, stability basis and decision | [src/digitalmodel/tug/jackup_wet_tow.py:L291-L300] |
| `compare_wet_tow` | Tow, tug alternatives, forecast inputs and verified stability wind speeds in knots | Fewest tugs meeting the screen, neither, or not established for missing stability evidence | [src/digitalmodel/tug/jackup_wet_tow.py:L303-L361] |
| `tug_push_alongside` | Keyword-only SI inputs: ship length, beam wind and current speeds, lateral areas, non-negative lateral coefficients for loads toward the tugs, signed resisting yaw coefficients, tug positions within half the ship length of midships, bollard pull and push fraction in (0, 1]; optional tugs per position and densities; non-finite, boolean and text inputs refused, and a position needing more than 1,000,000 tugs refused (#9023) | Dict: lateral force and yaw moment, push in tf at each position, tugs needed, minimum and maximum wind speeds for a given fleet (both None with a warning if infeasible), and the coefficient and push-fraction sources named as not established | [src/digitalmodel/tug/push_alongside.py:L108-L263] |
| `transverse_wind_coefficient` | Keyword-only empirical C (Table 4-2), superstructure and hull heights in m, superstructure, hull and longitudinal areas in m2 | UFC 4-159-03 (2020) Eq. 4-2 transverse wind drag coefficient Cyw | [src/digitalmodel/tug/ufc_beam_coefficients.py:L110-L128] |
| `transverse_wind_shape` | Wind angle from the bow in degrees | Wind shape fyw with sin(5θ) assumed from Figure 4-4. Printed Eq. 4-3 gives 0.707 at 45° against 0.782 in the figure. | [src/digitalmodel/tug/ufc_beam_coefficients.py:L131-L134] |
| `wind_yaw_coefficient` | Finite real scalars. Wind angle modulo 360 in [0, 180] deg, zero-moment angle in (0, 180) deg and nonnegative amplitudes a1, a2 from Table 4-5 | Eq. 4-8 normalized wind yaw moment coefficient about the centre of gravity, exactly zero at the zero-moment angle | [src/digitalmodel/tug/ufc_beam_coefficients.py:L137-L155] |
| `ship_parameter_chi` | Positive finite real scalars for waterline length, beam and draft in m, midship coefficient up to one and displaced volume in m3 up to LwL × B × T | Eq. 4-12 ship parameter chi = LwL^2 Am/(B V) with Am = Cm B T from Eq. 4-13 | [src/digitalmodel/tug/ufc_beam_coefficients.py:L158-L176] |
| `transverse_current_coefficient` | T/d in [0, 1], chi, optional C1 (3.2) and K (2) | Eq. 4-10 transverse current drag coefficient Cyc (Seelig et al. 1992) with C0 from Eq. 4-11. Section 4-5.1 covers currents up to and including 1.5 m/s in wide channels. | [src/digitalmodel/tug/ufc_beam_coefficients.py:L179-L192] |
| `current_eccentricity_ratio` | Finite real current angle in degrees and a Table 4-10 hull name | Eqs. 4-25 and 4-26 give ec/LwL. Section 4-5.4 recommends the level keel fit below 1.5 m/s. Current yaw at or above that speed and trim effects are not established. | [src/digitalmodel/tug/ufc_beam_coefficients.py:L195-L205] |
| `screen_yaw_moment_coefficient` | Keyword-only UFC yaw and lateral coefficients signed as in Figure 3-3, tug side, moment origin, centre of gravity forward of midships in m, ship length in m | Yaw coefficient about midships, bow away from the tugs positive (UFC 3-5.3, Figures 3-3 and 3-4); a lateral load away from the tugs refused | [src/digitalmodel/tug/ufc_beam_coefficients.py:L212-L241] |
| `beam_coefficients` | Ship type, yaw row and hull names from Tables 4-2, 4-5 and 4-10. Positive finite geometry and water depth with draft at most depth within relative tolerance 1e-9. Mean hull height is hull area divided by waterline length. Superstructure height and area may both be zero. Omit the offset or give a finite signed distance within half the ship length from midships. | Beam areas and lateral and yaw coefficients for `tug_push_alongside`, spread over Table 4-2 C and K = 2, 3, 5, sources and limits. An offset moves wind yaw to midships. | [src/digitalmodel/tug/ufc_beam_coefficients.py:L251-L359] |
| `beam_wind_force_t` | Keyword-only wind speed in m/s, longitudinal windage area in m2, form factor C_VF in [1.0, 1.3] (default 1.3), specific weight of air in t/m3 (default 1.225e-3) | ROM 3.1-99 Table 4.1 simplified form at 90 deg, F_TV = (rho/2g) C_VF V^2 A_LV in t with g = 9.81 | [src/digitalmodel/tug/rom31_beam_coefficients.py:L176-L186] |
| `current_transverse_factor` | Keyword-only water depth and draft in m (depth not below draft) | ROM 3.1-99 Table 4.2 readings and deep-water rule assumed pending verification. Interpolated C_CT with uncertainty from 1.2 through the assumed endpoint 1.06 at 7.0, then 1.00 (status `assumed`). Below 1.2 the reported discrepancy is unverified (status `not established`) | [src/digitalmodel/tug/rom31_beam_coefficients.py:L135-L173] |
| `beam_current_force_t` | Keyword-only current speed in m/s, Lpp, beam and draft in m, C_CT in [1.0, 6.0], friction coefficient C_r (default 0.004), specific weight of water in t/m3 (default 1.03) | Dict: ROM 3.1-99 Table 4.2 pressure and Table 4.3 friction transverse forces at 90 deg and their total, in t | [src/digitalmodel/tug/rom31_beam_coefficients.py:L195-L210] |
| `beam_coefficients` | ROM 3.1-99 variant. Keyword-only windage area in m2, overall length in m, superstructure (`centred`, `forward`, `aft`), loading (`ballast`, `full_load`), C_CT, Lpp, beam and draft in m; optional C_VF, C_r and centre of gravity forward of midships in m | Dict: beam wind and current areas, lateral and yaw coefficients for `tug_push_alongside` (K_ev and K_ec at 90 deg), the spread over C_VF 1.0 to 1.3 and C_VT 1.25, the K_ev loading rows and C_r 0.001 to 0.004, the 5.7.3 a) holding factor 1.25, ROM densities, references and gaps | [src/digitalmodel/tug/rom31_beam_coefficients.py:L213-L309] |
| `spread_against_ufc` | ROM 3.1-99 and UFC 4-159-03 `beam_coefficients` outputs for one ship | Dict: ROM over UFC ratios of the drag-form force (C_y A) and yaw (C_n A L) products for wind and current, a yaw ratio of None for missing or different moment origins or where the UFC yaw coefficient is zero to within 1e-12, the density ratios and the speed-averaging notes | [src/digitalmodel/tug/rom31_beam_coefficients.py:L312-L354] |
| `bollard_pull_from_brake_power` | Keyword-only brake power in kW and a ROM propeller row (`fixed_pitch`, `fixed_pitch_nozzle`, `controllable_pitch`, `controllable_pitch_nozzle`, `schottel`, `voith_schneider`) | Dict: assumed ROM 3.1-99 5.4.4 (p. 159) T_PF = K_PF W_R/1000 range in t for the 500-2000 or 2000-4000 CV band (lower band assumed at 2000 CV), K_PF in t/kW, the toolkit `BP_FACTOR_T_PER_KW` pull and its ratio to the ROM mid value where a type matches; outside 500 to 4000 CV `not established` | [src/digitalmodel/tug/rom31_bollard_pull.py:L81-L151] |
| `ahead_thrust_at_speed` | Keyword-only ROM propeller row (same keys as `bollard_pull_from_brake_power`), speed fraction 0 to 1 and an optional bollard pull in t | Dict: ROM 3.1-99 Figure 5.05 (p. 154, 2000 CV tug) ahead thrust in percent read from the digitised curves (status `digitised`, 0 to 55 % speed, ±1.0 point), the fraction of the curve's own zero-speed value and the thrust in t; from 55 % to 90 % only the band of all lines (status `band`, single-curve values `None`); one common line from 90 % to 100 % (status `common`) | [src/digitalmodel/tug/rom31_speed_thrust.py:L119-L176] |

The source-file census also includes the initializer described in section 1.
`constants.py` defines the enum above and the following data: `BP_FACTOR_T_PER_KW`,
`ASTERN_FRACTION`, `DNV_TRANSVERSE_PULL_FRACTION`,
`TRANSVERSE_PULL_FRACTION`, `FUEL_CO2_FACTOR`, `FUEL_LHV_MJ_PER_KG`,
`GRAVITY_M_S2`, `SEAWATER_DENSITY_T_M3`, `AIR_DENSITY_T_M3` and
`REFLECTION_COEFFICIENTS`. These data require a case-specific input basis.
[src/digitalmodel/tug/constants.py:L26-L94]

`SFOC_MGO_G_PER_KWH` is a separate empirical default in `emissions.py`.
[src/digitalmodel/tug/emissions.py:L23-L25]

## 3. Method and governing sources

The implementation routes are:

- Power and propulsion factors produce bollard pull; a caller override changes
  only the ahead factor. Escort forces use dynamic pressure and supplied hull
  area/coefficients. [src/digitalmodel/tug/bollard_pull.py:L56-L163]
- To estimate continuous pull demand, sum wind by part, bow drag and wave
  drift, then divide by tug efficiency. The six reflection coefficients come
  from [Det Norske Veritas, DNV-RP-H103 (April 2011), ?7.2.6.4, Table 7-1](https://home.hvl.no/ansatte/gste/ftp/MarinLab_files/Litteratur/DNV/rp-h103_2011-04.pdf#page=108).
  [src/digitalmodel/tug/bollard_pull.py:L188-L266]
- Pass `tow_force_t` to `bridle_forces` for the equilibrium split. Each leg
  carries half the forward pull. The transverse forces cancel, and the
  vertical components depend on junction elevation.
  [src/digitalmodel/tug/towline.py:L265-L295]
- Both girting calculations reject missing or nonfinite heel or GZ samples
  across the whole curve, including points beyond the deck edge. At an
  interior contact the next GZ must exceed the cosine heeling arm. An
  upright contact counts only as the first searched sample. The
  assessment interpolates the first rising crossing and compares the load
  with the critical force found by bisection.
  [src/digitalmodel/tug/stability_girting.py:L102-L283]
- Fender height is a grid search over mean vertical overlap; berthing energy
  is a coefficient-weighted kinetic-energy screen.
  [src/digitalmodel/tug/fendering.py:L62-L178]
- Towline speed amplification is a clipped power law. Required MBL is the class
  factor at the bollard pull times the amplified pull; snapback is a
  linear-spring energy proxy.
  [src/digitalmodel/tug/towline.py:L85-L242]
- `TOWLINE_RULES` holds the class factors. `DNV` is the utility factor K of
  [DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3], July 2020, amended October 2020](https://diving-rov-specialists.com/index-b-documents_htm_files/vd_48-dnv-rules-class-chap10-vessels-special-ops.pdf#page=110).
  `DNV-2010` is [DNV Rules for Classification of Ships, January 2010, Pt.5 Ch.7 Sec.2 D104, Table D1](https://rules.dnv.com/docs/pdf/dnvpm/rulesship/2010-01/ts507.pdf).
  `ABS` is the Reference Load 2BP of [ABS Rules for Steel Vessels Under 90 m, 2014, 5-11-1/9.3](https://ww2.eagle.org/content/dam/eagle/rules-and-guides/archives/conventional_ocean_service/5_under90_2014/U90M_Part_5_e-Sept14.pdf).
  Later editions were not available to read.
  [src/digitalmodel/tug/towline.py:L27-L67]
- Duty-cycle energy is summed by phase, battery demand is the portion above
  baseline, and fuel/emissions estimates use stored fuel factors and an encoded
  RPM-based limit. [src/digitalmodel/tug/emissions.py:L61-L191]

Review the governing rules and project-specific input basis before using the
encoded defaults for an engineering decision.

## 4. Worked examples and regression examples

Example E1 is synthetic arithmetic, based on the independent hand calculation
in the executable docstring below. The reference speed, exponent and cap are
synthetic, not recommendations. The floor and cap operations describe the public
implementation [src/digitalmodel/tug/towline.py:L109-L126]. No towline class factor,
bollard-pull assumption, emission factor or stability criterion is exercised.

```python
"""E1: independent square-law calculation with synthetic parameters.

Reference speed = 2 knots, exponent = 2, cap = 4 (all synthetic).
For speeds [0, 1, 2, 3, 4, 6] knots, the dimensionless speed ratios are
[0, 1/2, 1, 3/2, 2, 3]. Squaring by hand gives raw ratios
[0, 1/4, 1, 9/4, 4, 9] = [0, 0.25, 1, 2.25, 4, 9].
For raw <= 1 the floor gives 1; for 1 < raw < 4 the factor equals raw;
for raw >= 4 the cap gives 4. Thus 1 <= factor <= 4 and the factors are
[1, 1, 1, 2.25, 4, 4]. The exact fractions are binary-representable;
no empirical tolerance is needed. Basis: these hand calculations only.
"""
from digitalmodel.tug.towline import speed_amplification_factor

speeds_kn = (0, 1, 2, 3, 4, 6)
reference_speed_kn = 2
exponent = 2
cap = 4
factors = tuple(
    speed_amplification_factor(
        assist_speed_kn=speed,
        reference_speed_kn=reference_speed_kn,
        exponent=exponent,
        cap=cap,
    )
    for speed in speeds_kn
)
```

The executable test reads this block from the pack, checks the explicit inputs
and compares its result with independently squared rational values and the
hand-derived clamped vector. Merely repeating the production formula is not the
test oracle. [tests/docs/test_tug_agent_pack.py:L92-L112]

### Alongside push at one station

One conventional tug falls 1 tf short in the assumed example. For a 20 tf
unfactored station load from `tug_push_alongside`, the ROM 3.1-99 (Spanish
edition) §5.7.3 a) factor of 1.25 (assumed) gives 25 tf. A 50 tf tug
therefore needs to sustain 50% of its bollard pull normal to the ship.

| Assumed tug | Static calm (tf) | Calm at speed (tf) | Waves at speed (tf) | Fraction of rating | Margin (tf) |
|---|---:|---:|---:|---:|---:|
| Conventional | 40 | 32 | 24 | 0.48 | −1 |
| ASD | 45 | 36 | 27 | 0.54 | +2 |

Table E2. Synthetic readings for two 50 tf tugs at 1.5 m/s through water
and 1 m significant wave height, each considered separately.

For the conventional tug, (40/50) × (32/40) × (24/32) = 0.48. For the ASD
tug, (45/50) × (36/45) × (27/36) = 0.54. The difference comes entirely
from the assumed readings. Published type-specific fractions are not
established. ROM 3.1-99 Figure 5.05 describes ahead thrust. A positive
margin leaves wave loads on the ship and continuity of contact unchecked.
Run `tests/tug/test_push_capacity_7718.py` for both cases and a separate
load check against UFC 4-159-03 (12 March 2020), Table 4-6.

## 5. QA gates and executable checks

Use the existing AST checker directly:

```bash
uv run --no-project python scripts/docs/check_agent_pack_functions.py --pack src/digitalmodel/tug/docs/agent-pack.md
```

Use the named test roots with scratch supplied by the launch environment.
PyYAML is required by the imported naval-architecture helpers during collection;
declare it explicitly so the command also collects tests in an isolated environment:

```bash
PYTHONPATH=src uv run --no-project --with pytest --with pyyaml python -m pytest tests/tug tests/docs/test_tug_agent_pack.py tests/docs/test_agent_pack_functions.py tests/test_main_module_routing.py -q -rA -p no:cacheprovider --basetemp="$TMPDIR/tug-pack-checks"
```

The package-specific checks run the unchanged checker on this real pack, verify
the tug registry pointer, execute E1 and require the ten-section form and named
NOT_EVALUATED disciplines. Copied synthetic packages calibrate added-function,
stale-definition and public-member drift; the real source is never edited by
these negative tests. This is inventory consistency, not equation verification.
[tests/docs/test_tug_agent_pack.py:L43-L129]

## 6. Known failure modes and pitfalls

- Most physical calculations rely on sign comparisons rather than finite-value
  checks. NaN, infinity, wrong units and physically inconsistent inputs are not
  generally rejected. Duty-cycle power/profile checks are an explicit exception.
  [src/digitalmodel/tug/emissions.py:L76-L93]
- The speed function does not validate exponent or cap. A cap below the unity
  floor can return below-floor factors; a negative exponent at zero speed can
  raise `ZeroDivisionError`. E1 does not qualify these domains.
  [src/digitalmodel/tug/towline.py:L109-L126]
- Supplying a bollard-pull factor does not override astern/transverse fractions.
  A comparison flag does not establish an operating limit or class compliance.
  [src/digitalmodel/tug/bollard_pull.py:L80-L97]
- Fender search requires an ordered finite contact-band basis and positive
  finite resolution from the caller. Zero resolution divides by zero; negative
  resolution does not define a meaningful search. Tied optima retain the first
  scanned centre; no continuous optimum is established.
  [src/digitalmodel/tug/fendering.py:L85-L111]
- Girting needs physically qualified GZ samples. Empty and single-point
  curves give no equilibrium. The critical load depends on the sampled
  bounds and interpolation. Equality at the deck edge leaves zero margin.
  A final angle without a crossing cannot establish self-righting. [src/digitalmodel/tug/stability_girting.py:L102-L309]
- `None` for absent selected MBL or missing equilibrium is not a measured zero.
  Nonpositive fender rating yields infinite utilization. Dataclass construction
  alone establishes no domain validity.
  [src/digitalmodel/tug/towline.py:L181-L199]
  [src/digitalmodel/tug/stability_girting.py:L262-L283]
  [src/digitalmodel/tug/fendering.py:L165-L178]
- Battery sizing omits efficiencies, reserve, degradation and transient response.
  Fuel comparisons omit lifecycle accounting; negative or nonfinite SFOC
  inputs are not comprehensively rejected.
  [src/digitalmodel/tug/emissions.py:L116-L191]
- Spring energy does not establish recoil dynamics or a personnel exclusion zone.
  A negative or non-finite line load is rejected (#6010).
  [src/digitalmodel/tug/towline.py:L221-L242]

## 7. Lessons log

- A complete symbol table prevents unnoticed API drift; it does not validate
  formulas, coefficients or engineering applicability.
- Explicit synthetic parameters keep arithmetic regression evidence separate
  from defaults whose source and applicability are NOT_EVALUATED.
- Existing assertion names that mention a standard or compliance demonstrate
  encoded behavior only; qualification needs a primary source and governing case.

## 8. Maintenance

The maintainer will keep this pack, the tug registry entry and package-specific
consistency tests aligned with the source. A public API change will require an
inventory update and a fresh checker run. A numerical qualification claim will
require independently sourced criteria and evidence for its intended use.

## 9. Dependencies and other implementations

`jackup_wet_tow` calls `required_bollard_pull` and `towline_load`. It uses
`advective_displacement_m` for current and wind, `solve_towline` for suspended
geometry and `window_spans` for consecutive forecast intervals.
[src/digitalmodel/tug/jackup_wet_tow.py:L11-L25]

The pack imports no package during AST inventory. The E1 runtime imports only
the towline module and its constants, math and dataclass dependencies.
[scripts/docs/check_agent_pack_functions.py:L76-L122]
[src/digitalmodel/tug/towline.py:L19-L24]

`stability_girting` imports and re-exports `compute_gz_curve` and
`compute_area_under_gz` from
`digitalmodel.naval_architecture.floating_platform_stability`. These are not
definitions authored inside this package and need no duplicate inventory row.
Call the tug APIs through their submodules; the initializer has no dispatcher,
CLI or engine registration. No alternative implementation, licensed solver or
external benchmark is qualified here.
[src/digitalmodel/tug/stability_girting.py:L25-L28]
[src/digitalmodel/tug/stability_girting.py:L326-L335]

## 10. Coverage and open items

The following is executable test coverage, not measured engineering performance:

| Existing test file | Supported observation | Evidence |
|---|---|---|
| `test_jackup_wet_tow.py` | Hand checks of pull, recovery, drift, line strength and stiffness, shared limits and tug choice | [tests/tug/test_jackup_wet_tow.py:L82-L259] |
| `test_required_bollard_pull.py` | Generic raked barge, tug capacity comparison, reflection coefficients and padeye force balance | [tests/tug/test_required_bollard_pull.py:L18-L130] |
| `test_tug_toolkit.py` | Pull/escort behavior, sampled girting, contact/energy screens, DNV 2010, DNV 2020 and ABS 2014 towline factors at hand-worked pulls, LR refusal, recoil trend, duty-cycle and emissions behavior | [tests/tug/test_tug_toolkit.py:L60-L403] |
| `test_towline_explicit_parameters.py` | Explicit reference/exponent behavior and clipping around explicit caps | [tests/tug/test_towline_explicit_parameters.py:L19-L132] |
| `test_girting_similarity.py` | Load scaling, deck-edge equality, rising crossings, upright contacts and rejection of incomplete curves and invalid scalars | [tests/tug/test_girting_similarity.py:L49-L182] |
| `test_fender_geometry_invariants.py` | Contact-band translation and input-permutation invariance on synthetic geometry | [tests/tug/test_fender_geometry_invariants.py:L63-L101] |
| `test_hybrid_input_validation.py` | Invalid phase/power rejection, phase endpoints and independent energy/peak-shaving arithmetic | [tests/tug/test_hybrid_input_validation.py:L17-L117] |
| `test_tug_agent_pack.py` | Real inventory/registry consistency, synthetic drift rejection, exact E1 arithmetic and pack form | [tests/docs/test_tug_agent_pack.py:L43-L129] |

At the code pin, the prescribed pytest-only environment collects the following
baseline. Counts are observations from the original command in section 5,
before PyYAML was declared explicitly and before the new test file was included;
they are not constants used by calculations.

| Test root | Collected | Passed | Failed | Skipped |
|---|---|---|---|---|
| `tests/tug` | 116 | 116 | 0 | 0 |
| `tests/docs/test_agent_pack_functions.py` | 19 | 19 | 0 | 0 |
| `tests/test_main_module_routing.py` | 9 | 4 | 5 | 0 |

Table: baseline execution observations at the code pin in the pytest-only environment.

With the new test file included, the same named roots collect 148 items:
143 pass, the same 5 routing cases fail, and 0 skip. The new file contributes
4 passing checks. These are execution observations from the original command;
they establish the scoped regressions only, not full-suite coverage.

The routing failures are `test_known_console_script_resolves` (distribution
entry-point metadata absent), and `test_known_subcommand_dispatches`,
`test_existing_file_goes_to_engine`, `test_unknown_non_file_arg_keeps_engine_contract`
and `test_no_args_goes_to_engine` (the run-contract import reaches an unavailable
`pandas` dependency in that recorded environment). The first missing analysis
dependency depends on the environment. A repeat on 2026-10-28 with PyYAML
declared explicitly collected 148 items: 143 passed, the same 5 routing cases
failed, and 0 skipped; the four routing imports reached missing `numpy`.
These baseline counts predate the additional static tow tests in #4676.
[tests/test_main_module_routing.py:L19-L59]
[src/digitalmodel/__main__.py:L51-L64]
[src/digitalmodel/__main__.py:L117-L117]
[src/digitalmodel/hydrodynamics/diffraction/orcaflex_exporter.py:L12-L12]

| Discipline | Status | Missing basis and next qualification step |
|---|---|---|
| Towline class factors | NOT_EVALUATED | DNV (2010, 2020) and ABS (2014) factors are cited. Open: an LR clause, editions after 2020, and applicability to the vessel; confirm the governing edition before accepting required MBL. |
| Bollard-pull assumptions | NOT_EVALUATED | Qualified propulsion/power factors, measured pull and escort coefficients; establish a documented input basis and validation envelope. |
| Emission factors | NOT_EVALUATED | Accessible primary factor/limit source, fuel basis and engine data; qualify operational applicability and separate lifecycle scope. |
| Stability/girting criteria | NOT_EVALUATED | Qualified GZ curve, loading case, downflooding limit and governing rule; review sampling and equilibrium criteria against that case. |
| Fender and spring proxies | NOT_EVALUATED | Equipment/contact data, energy coefficients, material response and applicable criteria; qualify these before operational decisions. |

Table: engineering qualification gaps; no acceptance criterion is established by the arithmetic example.

Example E1 covers speed-factor clipping. The generic barge regression checks
static demand against an independent in-house calculation and checks padeye
forces by equilibrium. The full repository suite, imported GZ-helper implementation,
live equipment response, transient tow dynamics and material recoil dynamics
remain outside these checks.
The parent issue remains open for the other packages and qualification follow-up.

## Continual improvement

Compare the current yaw fit with measurements at different trims and speeds
before extending its range beyond the level keel data in UFC Table 4-10.
