# Shore approach screening

Use `digitalmodel.marine_ops.installation.shore_approach` to compare steel
pipeline landfalls under quasi-static loads. The calculations use metres,
kN, kN/m, kg/m³ and MPa. Positive weight acts downwards. Supply site-specific
loads, geometry, allowable stress and equipment capacities for each case.

## Synthetic example

The example assumes 1 m of required cover. Surface pull-in meets the winch
limit but leaves the pipe exposed. Open cut provides 1.5 m of cover, and HDD
is also eligible if the site assessment confirms cover, ground and rig access.
All dimensions, material properties and limits here are illustrative.

```python
from digitalmodel.marine_ops.installation import shore_approach as shore

pipe = shore.ShorePipe(outer_diameter_m=0.50, wall_thickness_m=0.010)
profile = shore.flotation_profile(pipe, [
    shore.BuoyancySegment(200),
    shore.BuoyancySegment(100, flood_fraction=1),
])
wet = profile[1]["net_weight_kn_m"]
air = pipe.submerged_weight_kn_m(external_density_kg_m3=0, contents_density_kg_m3=1025)
surface = shore.pull_in([
    shore.RouteSegment(150, wet, friction=0.20),
    shore.RouteSegment(30, air, friction=0.04, rise_m=3,
                       bend_radius_m=600, roller_spacing_m=5),
], pipe=pipe, efficiency=0.90, capacity_kn=100)

trench = shore.open_cut(
    pipe, length_m=180, depth_m=2, bottom_width_m=1, side_slope_h_v=2,
    soil_friction_angle_deg=35, required_slope_fos=1.3,
    lowering_span_m=12, weight_kn_m=wet,
)

path = shore.HDDPath(horizontal_span_m=600, depth_m=30, entry_angle_deg=10,
                     exit_angle_deg=12, bend_radius_m=1000)
hdd = shore.hdd_pull(
    pipe, path, weight_kn_m=pipe.submerged_weight_kn_m(external_density_kg_m3=1200),
    friction=0.25, fluid_drag_kn_m=0.05,
)
choice = shore.recommend_method(
    surface_disturbance_allowed=True, required_cover_m=1, allowable_stress_mpa=150,
    surface=surface, trench=trench, hdd=hdd, hdd_site_suitable=True,
    available_hdd_pull_kn=300,
)
assert choice["recommended_method"] == "open_cut"
```

| Case | Result | Interpretation |
| --- | --- | --- |
| Tow and flooding | −0.789 and +1.030 kN/m | The empty reach tends to rise and the flooded reach tends to sink. |
| Surface | 48.34 kN winch demand, 94.13 MPa peak | The pipe carries 43.51 kN before winch losses. |
| Open cut | Slope factor 1.40, lowering stress 10.03 MPa | Backfill is 1,800 m³ of excavation less 35.34 m³ of pipe. |
| HDD | 212.56 kN required pull, 65.33 MPa peak | The empty pipe is buoyant in drilling mud. |

The selection rule tries surface pull-in, open cut, then HDD. This order
is a screening preference. It does not optimize cost or schedule. Review
`eligible_methods` and `exclusions`. The recommendation is `None` if no case
qualifies. Prohibiting shoreline disturbance excludes both surface methods.
For HDD, separately check the minimum cover along the surveyed profile and
deduct tooling loads from rig capacity before providing the available pull.

## Calculation limits

- **Buoyancy.** The profile assumes full immersion. It subtracts displacement
  and net buoyancy aids from steel, concrete and contents weight. Flood fraction
  is the fraction of bore volume occupied by local water. Run each flooding
  stage separately. `required_cwc_thickness_m(pipe, target_weight_kn_m=1)`
  gives 0.05314 m total radial concrete on the empty example pipe without
  aids. Each added cubic metre contributes the density difference between
  concrete and water times gravity. Check towing dynamics and flood transients
  separately.
- **Surface pull-in.** On each straight incline, friction is the equivalent
  sliding or roller coefficient times normal weight. Gravity adds signed
  weight per metre times rise. Winch demand divides head tension by efficiency.
  A prescribed beach radius contributes local bending only. The force model
  omits curvature reactions, breakout and hydrodynamic drag.
- **HDD.** `path.sections()` orders tangents and circular arcs from pipe entry
  towards the rig. An arc of angle θ in radians has length Rθ, projection
  R sin θ and height R(1 − cos θ). For a flexible string inside an upward
  curve, the wall reaction per metre is |w cos θ − T/R|, where θ now denotes
  local inclination. The axial balance includes friction on that reaction,
  w sin θ and distributed fluid drag. The calculation locates internal tension
  extrema and rejects compression. At zero weight and drag the tension ratio
  is exp(μθ) over a bend. See the [capstan relation, equation 15](https://pipa.com.au/wp-content/uploads/2020/10/other-information-1-directional_drilling_ppi.pdf#page=25)
  and the [HDD installation loads discussion, §2.3.1](https://www.dsd.gov.hk/EN/Files/Technical_Manual/technical_papers/HATS1102.pdf#page=6).
  Check pipe stiffness reactions, drilling pressures and collapse separately.
- **Stress.** Steel axial stress T/A already includes friction. The bending
  envelope adds E·OD/(2R) for curvature and qL²/(8Z) for simply supported
  roller or lowering spans. Here q is transverse line load and Z is the
  steel section modulus. Each pull section uses its own maximum tension.
- **Trenching.** The symmetric trapezoid assumes a pipe on the invert and
  backfill to grade. The slope factor is tan φ′ times horizontal run per unit
  rise for cohesionless soil without seepage, following [USACE EM 1110-2-1902,
  Appendix C, equation C-27](https://www.publications.usace.army.mil/Portals/76/Publications/EngineerManuals/EM_1110-2-1902.pdf#page=85).
  Finite slopes, surcharge, erosion, shoring and construction safety require
  a site-specific geotechnical assessment.

These screens establish no code compliance. Consult [ASCE MOP 108](https://sp360.asce.org/personifyebusiness/Merchandise/Product-Details/productId/317484703)
for HDD design and [API RP 1102](https://www.api.org/-/media/files/publications/2021_catalog/05_transportation.pdf#page=1)
for road or rail crossings where applicable. Assess global buckling under
[DNV-RP-F110 (2019)](https://www.dnv.com/energy/standards-guidelines/dnv-rp-f110-global-buckling-of-submarine-pipelines/)
and hydrodynamic on-bottom stability under
[DNV-RP-F109 (2021)](https://www.dnv.com/energy/standards-guidelines/dnv-rp-f109-on-bottom-stability-design-of-submarine-pipelines/)
separately.
