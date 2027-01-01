# Lifting-lug module knowledge pack

| Header | Value |
| --- | --- |
| Package | `src/digitalmodel/lifting_lug` |
| Code pin | `6416ae5a5d3189628d779a021634b15808bae62b` |
| Status | DRAFT; software contracts documented, engineering qualification incomplete |
| Import | `digitalmodel.lifting_lug` |

Summary: this pack records the implemented screening interfaces and their
limits. Source locators establish software behavior; they do not establish
engineering acceptance. Synthetic examples check arithmetic only. Governing
criteria and applicability remain NOT_EVALUATED.

### Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-11-05 | Record the public inventory, synthetic example and qualification gaps so documentation drift is detectable. |
| 1 | 2026-12-19 | #5102: add the DNVGL-ST-N001 (2016) and DNV 2.7-3 (2011) checks and the required consequence factor. |
| 2 | 2026-12-19 | #5255, #5256: add the DNV 2.7-3 (2011) sling breaking-load function and the API RP 2A-WSD lift load factor. |
| 3 | 2026-12-22 | #5743: add the built-up and API 17D form padeye_checks functions; geometric areas without allowables, weld loads about both axes, sling angle limited to 45 degrees. |
| 4 | 2026-12-22 | #5743 review 2: api17d_checks uses the Annex G limits (0.85 Sy tear-out, Sy/2.5 shear) for every equipment type; the workbook policy moves to api17d_workbook_policy_checks. |
| 5 | 2026-12-22 | #5743 review 3: api17d_checks no longer takes factor overrides, so the published Annex G limits cannot be weakened under that name; basis is API Spec 17D 3rd ed. (Oct 2021) with Addendum 1 (Dec 2022). |
| 6 | 2026-12-24 | #6865: lug_checks counts each cheek plate over its own radius in the net-tension and tear-out area; inputs are checked with common.validate. |
| 7 | 2026-12-24 | #6503 follow-up: the code checks refuse numpy.timedelta64 (NumPy registers it as an integer); the code_checks.py locators, stale since #6577, are recomputed. No factor or limit changes. |
| 8 | 2026-12-25 | #7174 (part): add padeye_design_space, five mechanisms on one AISC ASD (1989, assumed) basis and a sample set in which each mechanism governs one design. |
| 9 | 2026-12-26 | Require a consequence factor and apply the AISC ASD (1989) D3 effective net area and allowable. |

## 1. Purpose and scope

Three interfaces coexist: circular-padeye workflow screening, typed nominal
plate/direct-weld assessment, and an offline rectangular welded-plate demand
study. Their geometry, units and status conventions differ. No interface alone
establishes lifting qualification or code compliance.
[src/digitalmodel/lifting_lug/workflow.py:L4-L26]
[src/digitalmodel/lifting_lug/assessment.py:L4-L11]
[src/digitalmodel/lifting_lug/welded_study.py:L1-L6]

Inventory policy: section 2 includes public function/class definitions in
all package Python files and explicit public class members. Re-exports have
one defining-source row. Constants, private helpers, nested local functions and
generated dataclass methods have no separate rows. Field defaults and function
signatures below describe implementation choices, not qualified design values.
[scripts/docs/check_agent_pack_functions.py:L1-L10]

## 2. Inputs and outputs

The table records exact Python fields or signatures. Required fields have no
assignment; explicit assignments are software defaults. Dataclass fields are
also the result schema when a calculation returns that class. The method and
validation notes following the table explain units and constraints. Property
rows show getter signatures; access those members as attributes.

| Public symbol | Fields or call signature | Output contract | Evidence |
| --- | --- | --- | --- |
| `PlateGeometry` | `thickness_mm: float; pin_diameter_mm: float; hole_diameter_mm: float; width_mm: float; centre_to_loaded_edge_mm: float` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/assessment.py:L47-L65] |
| `PlateGeometry.demands` | `PlateGeometry.demands(self, load_kn: float)` | PlateDemands | [src/digitalmodel/lifting_lug/assessment.py:L60-L65] |
| `SlingLoad` | `static_load_kn: float; dynamic_amplification: float; skew_factor: float; basis: str` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/assessment.py:L69-L87] |
| `StressLimit` | `allowable_mpa: float; source: str` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/assessment.py:L91-L104] |
| `PadeyeAllowables` | `pin_bearing: StressLimit \| None = None; net_tension: StressLimit \| None = None; shear_tearout: StressLimit \| None = None; weld_direct_shear: StressLimit \| None = None` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/assessment.py:L108-L114] |
| `DirectWeld` | `effective_length_mm: float; effective_throat_mm: float` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/assessment.py:L118-L133] |
| `CheckResult` | `name: str; demand_mpa: float \| None; allowable_mpa: float \| None; utilization: float \| None; status: Status; method_source: str; allowable_source: str; reason: str` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/assessment.py:L137-L147] |
| `PadeyeAssessment` | `plate: PlateGeometry; load: SlingLoad; allowables: PadeyeAllowables; weld: DirectWeld \| None; design_load_kn: float; checks: tuple[CheckResult, ...]; qualification_checks: tuple[CheckResult, ...]; required_weld_throat_mm: float \| None; screening_status: Status; status: Status` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/assessment.py:L151-L163] |
| `assess_padeye` | `assess_padeye(plate: PlateGeometry, load: SlingLoad, allowables: PadeyeAllowables, weld: DirectWeld \| None=None)` | PadeyeAssessment | [src/digitalmodel/lifting_lug/assessment.py:L194-L255] |
| `abs_lifting_appliance_allowables` | `abs_lifting_appliance_allowables(yield_mpa: float, tensile_mpa: float, crane_class: str)` | PadeyeAllowables: ABS Guide for Certification of Lifting Appliances (2007, Aug 2014; superseded 1 July 2016) 2-2/5.5 and 2-2/Table 1 plate allowables; weld left None. | [src/digitalmodel/lifting_lug/abs_lifting_allowables.py:L60-L106] |
| `PlateDemands` | `pin_bearing: float; net_tension: float; shear_tearout: float` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/mechanics.py:L22-L27] |
| `plate_demands_mpa` | `plate_demands_mpa(load_kn: float, thickness_mm: float, pin_diameter_mm: float, hole_diameter_mm: float, width_mm: float, centre_to_loaded_edge_mm: float)` | PlateDemands | [src/digitalmodel/lifting_lug/mechanics.py:L30-L75] |
| `render_report` | `render_report(result: PadeyeAssessment)` | HTML string; no file write. | [src/digitalmodel/lifting_lug/report.py:L18-L161] |
| `Load` | `gross_kip: float; factor: float; lug_count: int; source: str` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/welded_study.py:L99-L121] |
| `Load.fy` | `Load.fy(self)` | Factored vertical reaction per lug, kip. | [src/digitalmodel/lifting_lug/welded_study.py:L115-L121] |
| `Geometry` | `width: float; height: float; hole_x: float; hole_y: float; hole_radius: float; weld_leg: float; source: str` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/welded_study.py:L125-L170] |
| `Geometry.scaled` | `Geometry.scaled(self, scale)` | Scaled width, height and hole offsets, in. | [src/digitalmodel/lifting_lug/welded_study.py:L148-L156] |
| `Geometry.invalid_reason` | `Geometry.invalid_reason(self, scale)` | Reason string or None. | [src/digitalmodel/lifting_lug/welded_study.py:L158-L170] |
| `demands` | `demands(geometry, load, thickness, scale, weld_multiplier, angle, direction)` | Nine signed demands keyed by UNITS; kip, kip-in, kip/in and ksi. | [src/digitalmodel/lifting_lug/welded_study.py:L173-L219] |
| `build_study` | `build_study(geometry, load)` | Dictionary of grid rows, provenance, units, limits and content revision. | [src/digitalmodel/lifting_lug/welded_study.py:L302-L324] |
| `validate` | `validate(data)` | Same dictionary or ValueError. | [src/digitalmodel/lifting_lug/welded_study.py:L327-L333] |
| `lookup` | `lookup(data, revision, parameters, intended_use)` | Independent copy of exact grid row or error. | [src/digitalmodel/lifting_lug/welded_study.py:L336-L349] |
| `write_outputs` | `write_outputs(data, directory)` | None; writes versioned JSON, CSV and HTML. | [src/digitalmodel/lifting_lug/welded_study.py:L352-L356] |
| `render_report` | `render_report(data)` | HTML string; no file write. | [src/digitalmodel/lifting_lug/welded_study_output.py:L147-L150] |
| `write_outputs` | `write_outputs(data, directory)` | None; writes versioned JSON, CSV and HTML. | [src/digitalmodel/lifting_lug/welded_study_output.py:L190-L205] |
| `LoadFactor` | `name: str; value: float; source: str` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/code_checks.py:L65-L71] |
| `Padeye` | `plate_thickness_mm: float; pin_diameter_mm: float; hole_diameter_mm: float; outer_radius_mm: float; yield_strength_mpa: float; cheek_thickness_mm: float = 0.0; cheek_radius_mm: float \| None = None` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/code_checks.py:L74-L111] |
| `Padeye.thickness_mm` | `Padeye.thickness_mm(self)` | Total plate thickness at the hole, mm. | [src/digitalmodel/lifting_lug/code_checks.py:L103-L105] |
| `Padeye.effective_radius_mm` | `Padeye.effective_radius_mm(self)` | Thickness-weighted radius, mm. | [src/digitalmodel/lifting_lug/code_checks.py:L107-L111] |
| `n001_dynamic_factor` | `n001_dynamic_factor(static_hook_load_t: float, location: str)` | float | [src/digitalmodel/lifting_lug/code_checks.py:L114-L127] |
| `lift_dynamic_factor` | `lift_dynamic_factor(static_hook_load_t: float, dynamic_factor: float \| None=None, lift_location: str \| None=None)` | tuple[float, str]: factor and its basis; exactly one of the two options is required. | [src/digitalmodel/lifting_lug/code_checks.py:L130-L158] |
| `api_rp_2a_wsd_lift_load_factor` | `api_rp_2a_wsd_lift_load_factor(lift_location: str, member: str, edition: str)` | dict: minimum load factor of API RP 2A-WSD 2.4.2.c, tension allowable over yield, required yield over static tension stress, and clause. | [src/digitalmodel/lifting_lug/code_checks.py:L176-L201] |
| `n001_load_factors` | `n001_load_factors(static_hook_load_t: float, location: str, skew_factor: float)` | list[LoadFactor] | [src/digitalmodel/lifting_lug/code_checks.py:L204-L217] |
| `dnv_273_load_factors` | `dnv_273_load_factors(gross_mass_t: float, operational_class: str, legs: int=1, skew_factor: float \| None=None, most_loaded_share: float \| None=None, sling_angle_deg: float \| None=None)` | list[LoadFactor] | [src/digitalmodel/lifting_lug/code_checks.py:L220-L266] |
| `dnv_273_sling_required_mbl_kn` | `dnv_273_sling_required_mbl_kn(resultant_sling_force_kn: float, edition: str)` | dict: required sling minimum breaking load (MBL) in kN to DNV 2.7-3 (2011-05) 7.3.2, the resultant sling force, the factor and clause. | [src/digitalmodel/lifting_lug/code_checks.py:L275-L296] |
| `n001_checks` | `n001_checks(padeye: Padeye, design_load_kn: float, use: str)` | Bearing and tear-out result dictionaries. | [src/digitalmodel/lifting_lug/code_checks.py:L299-L308] |
| `dnv_273_checks` | `dnv_273_checks(padeye: Padeye, design_load_kn: float)` | Bearing and tear-out result dictionaries. | [src/digitalmodel/lifting_lug/code_checks.py:L311-L318] |
| `LugCheck` | `name: str; demand_mpa: float; allowable_mpa: float; utilization: float; passes: bool` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/workflow.py:L62-L67] |
| `design_load_kn` | `design_load_kn(static_load_kn: float, dynamic_amplification: float, skew_factor: float, consequence_factor: float)` | float | [src/digitalmodel/lifting_lug/workflow.py:L70-L87] |
| `lug_checks` | `lug_checks(design_load_kn: float, total_thickness_mm: float, pin_diameter_mm: float, hole_diameter_mm: float, outer_radius_mm: float, yield_strength_mpa: float, *, cheek_thickness_mm: float=0.0, cheek_radius_mm: float \| None=None)` | list[LugCheck] | [src/digitalmodel/lifting_lug/workflow.py:L90-L141] |
| `router` | `router(cfg: dict)` | dict | [src/digitalmodel/lifting_lug/workflow.py:L155-L170] |
| `PlateLayer` | `radius: float; thickness: float; count: int = 1` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/padeye_checks.py:L122-L132] |
| `effective_cheek_thickness` | `effective_cheek_thickness(cheek: float, parent: float, fraction: float=0.75)` | float: Effective cheek-plate thickness, `min(t_cheek, fraction * t_parent)`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L135-L137] |
| `pin_hole_diameter` | `pin_hole_diameter(pin: float, clearance: float=3.0, ratio: float=1.05)` | float: Pin-hole diameter `max(D + clearance, ratio * D)` (clearance in pin units). | [src/digitalmodel/lifting_lug/padeye_checks.py:L140-L147] |
| `padeye_radii_from_pin` | `padeye_radii_from_pin(pin: float, main: float=2.0, cheek: float=1.75, second_cheek: float=1.5)` | tuple[float, float, float]: First-guess radii as multiples of the pin diameter: main, cheek, second cheek. | [src/digitalmodel/lifting_lug/padeye_checks.py:L150-L154] |
| `padeye_bearing_stress` | `padeye_bearing_stress(load: float, pin: float, layers: Sequence[PlateLayer])` | float: Nominal pin bearing stress `P / (D_pin * sum(n_i t_i))`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L162-L164] |
| `padeye_pullout_shear_area` | `padeye_pullout_shear_area(hole: float, layers: Sequence[PlateLayer])` | float: Geometric two-plane shear pull-out area `2 * sum(n_i (R_i - D_h/2) t_i)`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L167-L180] |
| `padeye_net_tension_area` | `padeye_net_tension_area(hole: float, layers: Sequence[PlateLayer])` | float: Geometric net section across the hole `sum(n_i (2 R_i - D_h) t_i)`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L183-L192] |
| `cheek_plate_load` | `cheek_plate_load(load: float, cheek_thickness: float, layers: Sequence[PlateLayer])` | float: Load taken by one cheek plate, shared in proportion to bearing thickness. | [src/digitalmodel/lifting_lug/padeye_checks.py:L195-L197] |
| `ring_fillet_weld_throat_area` | `ring_fillet_weld_throat_area(radius: float, leg: float)` | float: Throat area of a circular fillet weld of radius `R`: `2 pi R a / sqrt(2)`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L200-L202] |
| `shackle_jaw_side_gap` | `shackle_jaw_side_gap(jaw_width: float, total_thickness: float)` | float: Clear gap each side of the padeye inside the shackle jaw. | [src/digitalmodel/lifting_lug/padeye_checks.py:L205-L207] |
| `sling_clearance` | `sling_clearance(shackle_inside_length: float, sling_diameter: float, radius: float, hole: float)` | float: Gap between sling and padeye crown inside the shackle bow. | [src/digitalmodel/lifting_lug/padeye_checks.py:L210-L216] |
| `Rectangle` | `b: float; h: float; y: float` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/padeye_checks.py:L220-L225] |
| `BuiltUpSection` | `area: float; centroid_y: float; ixx: float; iyy: float; ixx_own: float; ixx_transfer: float` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/padeye_checks.py:L229-L235] |
| `built_up_section` | `built_up_section(rects: Sequence[Rectangle])` | BuiltUpSection: Area, centroid and second moments of rectangles symmetric about x = 0. | [src/digitalmodel/lifting_lug/padeye_checks.py:L238-L250] |
| `PadeyeBaseMoments` | `PadeyeBaseMoments(m_out: float, m_in: float, out_of_plane_lever: float, in_plane_lever: float)` | Tuple `(M_out, M_in)` with the levers used as attributes. | [src/digitalmodel/lifting_lug/padeye_checks.py:L253-L263] |
| `padeye_base_moments` | `padeye_base_moments(in_plane: float, vertical: float, out_of_plane: float, hole_height: float, vertical_offset: float, *, out_of_plane_lever: float \| None=None)` | PadeyeBaseMoments: Moments at the padeye base from the pin forces; the out-of-plane lever is the load-point height above the base section (default: the hole height). | [src/digitalmodel/lifting_lug/padeye_checks.py:L266-L293] |
| `combined_stress` | `combined_stress(fx: float, fy: float, fs: float)` | float: Plane-stress von Mises `sqrt(fx^2 + fy^2 - fx fy + 3 fs^2)`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L296-L304] |
| `api17d_padeye_design_load` | `api17d_padeye_design_load(mass_kg: float, lift_points: int, sling_angle_deg: float, laf: float, *, g: float=9.80665, single_point_factor: float=5.0, multi_point_factor: float=3.0)` | float: Design load on one padeye, N. | [src/digitalmodel/lifting_lug/padeye_checks.py:L325-L350] |
| `dnv_shackle_wll` | `dnv_shackle_wll(set_wll: float, lift_points: int, sling_angle_deg: float)` | float: Minimum shackle WLL from the lifting-set WLL (DNV 2.7-1 sec. 8 rule). | [src/digitalmodel/lifting_lug/padeye_checks.py:L353-L369] |
| `max_shackle_pin_diameter` | `max_shackle_pin_diameter(nominal: float, plus_tolerance_pct: float, coating: float=0.0)` | float: Largest pin diameter: `B (1 + tol/100) + 2 * coating`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L372-L374] |
| `api17d_hole_limits` | `api17d_hole_limits(pin_max: float, upper: float=1.06, lower: float=1.03)` | tuple[float, float]: Hole diameter limits `(lower * B, upper * B)` from the largest pin diameter. | [src/digitalmodel/lifting_lug/padeye_checks.py:L377-L379] |
| `api17d_thickness_limits` | `api17d_thickness_limits(jaw_width: float, lower: float=0.75, upper: float=0.9)` | tuple[float, float]: Padeye thickness limits `(0.75 A, 0.9 A)` from the shackle jaw width `A`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L382-L384] |
| `api17d_min_radius` | `api17d_min_radius(hole_max: float, factor: float=1.75)` | float: Minimum padeye radius `1.75 * DH_max`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L387-L389] |
| `api17d_weld_height` | `api17d_weld_height(min_thickness: float, factor: float=0.5)` | float: Full-penetration weld height `h = 0.5 * t_min`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L392-L394] |
| `api17d_clearance` | `api17d_clearance(design_load_n: float, threshold_n: float=57827.0, large_mm: float=25.4, small_mm: float=12.7)` | float: Clearance below the shackle, mm: 25.4 mm (1 in) above 57 827 N (13 000 lbf), else 12.7 mm. | [src/digitalmodel/lifting_lug/padeye_checks.py:L397-L401] |
| `api17d_padeye_height` | `api17d_padeye_height(flange_width: float, weld_height: float, clearance: float)` | float: Height from base to hole centre `H = F/2 + h + C`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L404-L406] |
| `api17d_padeye_length` | `api17d_padeye_length(radius: float, height: float, weld_height: float, angle_deg: float=30.0)` | float: Base length `L = 2 (R / cos 30 + (H - h) tan 30)`. | [src/digitalmodel/lifting_lug/padeye_checks.py:L409-L413] |
| `api17d_tearout_stress` | `api17d_tearout_stress(load_n: float, radius: float, hole: float, thickness: float)` | float: Tear-out stress `3 Fp / (2 R t - DH t)`, MPa for N and mm. | [src/digitalmodel/lifting_lug/padeye_checks.py:L416-L418] |
| `Api17dWeldStresses` | `throat_area: float; in_plane_shear_force: float; out_of_plane_shear_force: float; shear_stress: float; tensile_force: float; tensile_stress: float; in_plane_moment: float; out_of_plane_moment: float; in_plane_lever: float; out_of_plane_lever: float; in_plane_inertia: float; out_of_plane_inertia: float; in_plane_bending_stress: float; out_of_plane_bending_stress: float; bending_stress: float; direct_stress: float; max_shear_stress: float` | Dataclass record; fields shown at left. | [src/digitalmodel/lifting_lug/padeye_checks.py:L422-L448] |
| `api17d_weld_stresses` | `api17d_weld_stresses(load_n: float, sling_angle_deg: float, weld_height: float, length: float, thickness: float, height: float, *, static_sling_load_n: float, side_load_fraction: float=0.05, throat_factor: float=0.707)` | Api17dWeldStresses: Stresses on the two-sided base weld group (length `L`, thickness `t`). | [src/digitalmodel/lifting_lug/padeye_checks.py:L451-L497] |
| `api17d_checks` | `api17d_checks(yield_mpa: float, tearout: float, weld: Api17dWeldStresses)` | dict[str, bool]: Pass/fail of the API 17D (2021) Annex G tear-out and weld stress limits. | [src/digitalmodel/lifting_lug/padeye_checks.py:L506-L531] |
| `api17d_workbook_policy_checks` | `api17d_workbook_policy_checks(yield_mpa: float, tearout: float, weld: Api17dWeldStresses, *, reusable: bool, reusable_factor: float=0.85, shear_sf: float=1.44, shear_yield_ratio: float=1.0 / math.sqrt(3.0), tension_sf: float=1.67, bending_sf: float=1.52)` | dict[str, bool]: The source workbook's acceptance policy, kept apart from the code check. | [src/digitalmodel/lifting_lug/padeye_checks.py:L534-L562] |
| `PadeyeDesign` | `name: str; pin_diameter_mm; hole_diameter_mm; plate_thickness_mm; edge_distance_mm; width_mm; base_length_mm; hole_height_mm; cheek_thickness_mm=0.0; cheek_radius_mm=0.0; weld_leg_mm=0.0` | Dataclass record; mm. | [src/digitalmodel/lifting_lug/padeye_design_space.py:L45-L58] |
| `mechanism_utilisations` | `mechanism_utilisations(design: PadeyeDesign, design_load_kn: float, yield_mpa: float, electrode_mpa: float, *, side_fraction: float=0.05)` | dict: AISC ASD (1989, assumed) utilisation of bearing, tear_out, net_tension, cheek_weld (None without cheeks) and out_of_plane, plus the governing name, chosen at 1 N so it is the same at every load. | [src/digitalmodel/lifting_lug/padeye_design_space.py:L90-L134] |
| `governing_table` | `governing_table(designs, design_load_kn: float, yield_mpa: float, electrode_mpa: float, *, side_fraction: float=0.05)` | list[dict]: one row per named design in a nonempty iterable with each utilisation and the governing mechanism. | [src/digitalmodel/lifting_lug/padeye_design_space.py:L150-L160] |

Table 1. Public definitions, including methods and properties.

The SI mechanics and assessment interfaces use kN, mm and MPa. Load factors
and utilization are dimensionless. Plate geometry requires finite positive
dimensions, pin no larger than hole, width larger than hole and positive loaded
edge ligament. Mechanics accepts finite nonnegative load, including zero. The
typed load requires explicit factor basis; limits require positive finite MPa
and nonempty source text. Missing limits or effective weld geometry produce
NOT_EVALUATED checks. Source text is retained without authentication.
[src/digitalmodel/lifting_lug/mechanics.py:L30-L73]
[src/digitalmodel/lifting_lug/assessment.py:L36-L133]

The circular workflow uses kN, mm and MPa, requires positive load/factors and
compares to internal yield-based limits. Its router mutates cfg and writes JSON;
the AISC path requires explicit skew and consequence factors. Its defaults differ from the typed API.
[src/digitalmodel/lifting_lug/workflow.py:L69-L135]
[src/digitalmodel/lifting_lug/workflow.py:L149-L321]

The welded study uses inches, kip and degrees from upward vertical. Load takes
unfactored gross weight, a positive explicit factor, integer positive lug count
and source text. Geometry takes a rectangular profile, hole offsets/radius and
weld leg, all in inches, plus source text. Constructor finiteness checks do not
establish geometry validity: invalid_reason evaluates ligaments at a requested
scale. demands requires positive thickness, scale and weld multiplier, an angle
in the supported interval and direction exactly minus or plus one.
[src/digitalmodel/lifting_lug/welded_study.py:L98-L214]

The padeye_checks module returns nominal stresses and geometric areas in any
consistent units (N, mm, MPa for its sizing functions). Its pull-out and net
areas are full geometric areas, not permitted design areas: AISC ASD 1989 D3
width limits and the 0.45 Fy pin-hole, 0.60 Fy gross and 0.50 Fu net
allowables are not applied, and combined_stress carries no allowable. Sling
angles are from vertical and limited to 0 to 45 degrees (DNV 2.7-1, June
2013); dnv_shackle_wll accepts one, two or four legs only. The weld group is
loaded about both axes: in-plane sling shear bends the strong axis, and the
side force of 5 percent of the static sling load acts normal to the eye on
the weak axis. api17d_checks applies the API 17D (3rd ed., Oct 2021, with Addendum 1, Dec 2022)
Annex G limits for every equipment type, with fixed factors that callers cannot
weaken: tear-out at most 0.85 Sy, both shear measures at most Sy/2.5, tension
at most Sy/1.67 and bending at most Sy/1.52. The workbook's reusable-only
0.85 reduction and its 1.44 margin on Sy over root 3 sit apart in
api17d_workbook_policy_checks, which can only be stricter. The 1.03 and 1.06
hole factors and the 5 and 3 load factors with LAF are unverified workbook
parameters.
[src/digitalmodel/lifting_lug/padeye_checks.py:L1-L56]

## 3. Method and governing sources

Nominal plate demands divide force by projected bearing area, net tensile area
and two rectangular tear-out ligaments. Width is across the hole and loaded-edge
distance is measured from its centre. These idealizations exclude contact peaks,
pin bending, out-of-plane load, hoop tension and interacting failure modes.
[src/digitalmodel/lifting_lug/mechanics.py:L30-L73]

Typed assessment multiplies the supplied static tension by both supplied factors.
Direct weld shear uses total effective length times effective throat, with no
implicit doubling or leg conversion. Required throat rearranges the same
nominal demand equation using the supplied allowable. Screening compares demand
to allowable; overall status also includes unresolved qualification checks.
Thus passing nominal stresses does not make overall qualification PASS.
[src/digitalmodel/lifting_lug/assessment.py:L166-L255]

The circular workflow maps outline radius to plate width and edge distance and
combines main/cheek thickness. It uses internal yield multipliers and imported
leg-count skew minima. The source labels these with AISC and DNV references;
this pack neither reproduces licensed factors nor independently qualifies them.
The typed assessment accepts explicit limits instead and does not inherit those
workflow resistance policies. `design.standard` can instead select DNVGL-ST-N001
(June 2016) or DNV 2.7-3 (May 2011), each with its own load factors, stress
limit, pin-bearing and tear-out formulas.
[src/digitalmodel/lifting_lug/workflow.py:L53-L56]
[src/digitalmodel/lifting_lug/workflow.py:L87-L135]
[src/digitalmodel/lifting_lug/workflow.py:L149-L234]

The welded study resolves a vertical reaction and horizontal component, forms
the signed moment at the base, distributes direct and moment loads over two
co-projected equal straight weld lines, and calculates nominal rectangular plate
stresses. build_study evaluates its fixed parameter grid in both directions,
marks invalid geometry and duplicate zero-angle direction explicitly, and stores
absolute-response envelopes with signed values. Content revisions detect
accidental mutation; they are not approval signatures. lookup requires a matching
revision, exact grid node and screening use; interpolation is absent.
[src/digitalmodel/lifting_lug/welded_study.py:L169-L214]
[src/digitalmodel/lifting_lug/welded_study.py:L235-L344]

The source embeds references to elementary stress/strain, shear, equilibrium
and beam-stress texts and to lifting qualification requirements. These are code
provenance records, not independently reviewed publications in this pack.
[src/digitalmodel/lifting_lug/mechanics.py:L4-L13]
[src/digitalmodel/lifting_lug/assessment.py:L22-L24]
[src/digitalmodel/lifting_lug/welded_study.py:L43-L78]

| Topic | Status | Evidence needed before engineering use |
| --- | --- | --- |
| Workflow resistance and load-factor rules | NOT_EVALUATED | Governing editions, clauses and applicability review; internal constants alone are insufficient. |
| Supplied typed allowables and load basis | NOT_EVALUATED | Authenticated material, allowable and loading evidence for intended geometry and duty. |
| Weld detailing and load path | NOT_EVALUATED | Effective dimensions, centroid/load alignment, practical minima and any weld-group moments. |
| Lifting qualification | NOT_EVALUATED | Applicable testing, approval and complete failure-mode coverage. |
| Historical study reproduction | NOT_EVALUATED | Qualified source profile, original geometry and benchmark evidence. |
| Physical/solver comparison | NOT_EVALUATED | Independent benchmark or measured/solver evidence for the intended domain. |

Table 2. Open qualification items. No primary engineering publication or licensed
criterion value is qualified or reproduced by this pack.

## 4. Worked examples and regression examples

This synthetic section-arithmetic example supplies no allowable or design verdict.
Choose 10 kN, thickness 10 mm, pin/hole diameters 20 mm, width 60 mm and
centre-to-loaded-edge distance 30 mm. Independently, force is 10000 N and
areas are 200 mm2 for bearing, 400 mm2 for tension and 400 mm2 for two-plane
tear-out. Dividing gives 50, 25 and 25 MPa. Equal pin/hole diameters are a
software boundary case, not a fit recommendation.

```python
from digitalmodel.lifting_lug.mechanics import plate_demands_mpa

result = plate_demands_mpa(
    load_kn=10.0, thickness_mm=10.0, pin_diameter_mm=20.0,
    hole_diameter_mm=20.0, width_mm=60.0, centre_to_loaded_edge_mm=30.0,
)
print(result.pin_bearing, result.net_tension, result.shear_tearout)
```

Expected printed values: `50.0 25.0 25.0`. The documentation test executes this
exact block and compares the three demands with the independent area calculation.

## 5. QA gates and executable checks

Run with the declared test dependencies available and scratch under TMPDIR.
The inventory checker itself uses only the standard library and imports no solver.

```bash
uv run --no-project --with pytest python -m pytest \
  tests/lifting_lug tests/workflows/test_lifting_lug_design.py \
  tests/workflows/test_welded_padeye_study.py tests/docs/test_screening_agent_packs.py \
  tests/docs/test_agent_pack_functions.py tests/docs/test_digitalmodel_routing_contract.py \
  -q -rA -p no:cacheprovider --basetemp="$TMPDIR/lifting-pack-tests"
uv run --no-project python scripts/docs/check_agent_pack_functions.py \
  --pack src/digitalmodel/lifting_lug/docs/agent-pack.md
```

Documentation tests check all three screening pack inventories, registration,
ten-section form, locator bounds, examples and CLI drift failures in temporary
copies of real packages. Existing mechanics, assessment, report and study tests
cover runtime behavior; none independently certifies engineering applicability.
`tests/docs/test_screening_agent_packs.py`

## 6. Known failure modes and pitfalls

- Do not mix SI mechanics with the inch/kip welded study. SlingLoad assumes
  tension already includes angle; study Load derives each equal vertical
  reaction from unfactored gross weight and applies its factor once.
  [src/digitalmodel/lifting_lug/assessment.py:L69-L88]
  [src/digitalmodel/lifting_lug/welded_study.py:L98-L120]
- The typed direct weld assumes concentric direct shear only. Its screening
  status is distinct from qualification. Missing limits are unevaluated, and
  overall status remains unevaluated unless a failed check makes it FAIL.
  [src/digitalmodel/lifting_lug/assessment.py:L118-L133]
  [src/digitalmodel/lifting_lug/assessment.py:L186-L255]
- Circular thickness aggregation and internal allowables do not resolve cheek
  load transfer or interaction. The workflow also fails a below-minimum entered
  skew factor even when its design calculation uses the governing minimum.
  [src/digitalmodel/lifting_lug/workflow.py:L149-L234]
- Study lookup returns a row with validity and qualification statuses, not
  necessarily calculated values. Digest validation detects content edits but
  does not authenticate provenance. Off-grid requests raise KeyError.
  [src/digitalmodel/lifting_lug/welded_study.py:L235-L282]
  [src/digitalmodel/lifting_lug/welded_study.py:L322-L344]
- Output functions have side effects. Circular JSON output protects the input configuration but may overwrite an
  existing summary, and study output requires a new or empty directory. Two source
  modules define write_outputs and two define render_report: both definitions
  appear separately in section 2, distinguished by source path.
  [src/digitalmodel/lifting_lug/workflow.py:L312-L321]
  [src/digitalmodel/lifting_lug/welded_study_output.py:L190-L205]

## 7. Lessons log

A package inventory must include secondary assessment and study interfaces, not
only the engine router. Source-qualified duplicate names need separate rows.
Software status and engineering qualification must remain visible separately;
a nominal stress result alone cannot close a lifting approval requirement.

## 8. Maintenance and review

The maintainers own this pack. Changes to any package definition require an
inventory check; changes to stress models, factors, geometry or status policy
also require a method/limitation review. A reissue adds a revision-history row.
Independent engineering review must resolve section 3 before design acceptance.

## 9. Dependencies and other implementations

Mechanics and typed assessment use the standard library; reporting adds HTML
escaping. The circular router imports installation-analysis skew policy, bringing
that module's NumPy/Pydantic requirements and package initialization dependencies.
The welded study uses dataclasses, Decimal, hashing, JSON and parameter products;
its output module adds CSV and temporary staging. No licensed solver is run by
these interfaces. No independent program comparison is supplied by this pack.
[src/digitalmodel/lifting_lug/mechanics.py:L15-L18]
[src/digitalmodel/lifting_lug/assessment.py:L13-L19]
[src/digitalmodel/lifting_lug/workflow.py:L28-L51]
[src/digitalmodel/orcaflex/installation_analysis.py:L16-L21]
[src/digitalmodel/lifting_lug/welded_study.py:L8-L16]
[src/digitalmodel/lifting_lug/welded_study_output.py:L1-L11]

Existing study derivation: `docs/domains/lifting/welded-padeye.html`.
Routing: `docs/registry/module-routing.yaml`, module lifting_lug, agent_pack.

## 10. Coverage and open items

Focused tests cover plate mechanics and boundaries, explicit allowable handling,
report output, circular workflow and the offline study's signed demands, grid
lookup and outputs. New pack tests add definition identity, locator, registry,
example and drift contracts. Full-repository execution, physical validation,
code qualification, practical detailing and independent solver comparison remain
NOT_EVALUATED. No runtime algorithm, factor or acceptance policy is changed.
