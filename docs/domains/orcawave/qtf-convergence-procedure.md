# Full QTF convergence procedure

**Converge the first-order results first, then the free surface data, one item at a time.** This is the procedure for every full QTF run made with this repository: springing of a tension leg platform (sum frequencies) and slow drift in shallow water (difference frequencies).

It follows the guidance in [data-qtfs.md](reference/data-qtfs.md) and the steps shown by Orcina example L06. The [example spec](../../../examples/hydrodynamics/diffraction/full_qtf_cylinder/spec.yml) shows every input named below.

## Steps

| Step | What to do | Spec setting | Pass when |
|---|---|---|---|
| 1 | Refine the body mesh on a first-order run. Include the shortest second-order period. Make panels shorter at the waterline | `solve_type: potential_and_source`, `load_rao_method: both` | Haskind and diffraction load RAOs agree, and stop changing with the mesh |
| 2 | Check mean drift by pressure integration, control surface and momentum conservation | `solve_type: diagonal_qtf` or `mean_drift` | The methods agree |
| 3 | Run the full QTF without surface forcing to check the quadratic loads alone | `free_surface_zone: {type: none}` | Quadratic loads stop changing with the body mesh |
| 4 | Add the free surface zones from the recipe | `qtf_free_surface.suggested_free_surface_zone` | The run completes: this is the base case |
| 5 | Vary one item at a time, in the order below | `free_surface_zone` | Potential loads stop changing |
| 6 | Compare direct with indirect potential loads | `qtf: {load_calculation_method: Both}` | The difference, which is the body mesh error, is acceptable |
| 7 | Cut the run time, then go back to all periods and headings | `load_calculation_method: Direct`, crossing angles, frequency range | Results hold within the accepted error |

Order for step 5:

1. `quadrature.radial_nodes`
2. `quadrature.azimuthal_nodes`
3. `expansion_order` (32 at most)
4. `outer_circle_segments`
5. `quadrature.number_of_annuli`, which moves the outer circle
6. `inner_radius`

The agreement needed in each step is a project decision. Write it down before the run.

## The recipe for step 4

```python
from digitalmodel.hydrodynamics.diffraction.qtf_free_surface import (
    suggested_free_surface_zone,
)

zone = suggested_free_surface_zone(
    body_radius=1.0,        # circle about the global origin that holds every body (m)
    panel_size=0.1,         # panel size of the body mesh (m)
    water_depth=10.0,
    frequencies_rad_s=[1.5, 2.0, 2.5, 3.0],
    frequency_types="sum",  # or "difference", "both"
    symmetry_planes=0,      # global symmetry planes of the mesh
)
```

- The zones are centred on the global origin. Move the body there if its mesh axis is elsewhere.
- Wavelengths cover first-order and second-order waves. A sum-frequency run needs the wave at twice the highest frequency, which is a quarter of the first-order wavelength in deep water.
- Where the water is shallow or the panels coarse, the outer circle can fall inside the inner one. The result then has no quadrature zone.

## Saving run time

- Integration is much faster in the quadrature zone than in the panelled zone, so reduce `inner_radius` with the outer circle held.
- For slow drift, use `frequency_types: difference`, unidirectional pairs (`max_crossing_angle: 0`) and a `max_frequency` that drops short difference periods. Set the same cutoff period in OrcaFlex.
- Restarting from a saved first-order model avoids solving it again. The spec cannot write a restart file yet; set it up in OrcaWave.

## Limits of what is checked here

- The generated files use data names from files saved by OrcaWave. The names and values are tested without a licence.
- Steps 2, 3, 5 and 6 compare solver results, so they need a licence. The generator writes pressure integration only for a QTF run; select the other two mean drift methods in OrcaWave.
- `type: none` writes a blank mesh file name, as two ship models held here do. Confirm on the first licensed run that the surface forcing is left out.
