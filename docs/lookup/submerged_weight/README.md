# Submerged weight and specific gravity lookup table (P14 module 17)

**Answer.** The table has 284,310 cells of the submerged weight and specific gravity of a coated pipe. The layers are steel, a corrosion coating, concrete and contents. No cell breaks an invariant: 0 breaks over 16 invariants. The Deckhand tool `submerged_pipe_weight` matches the table at all 24 nodes it was called at. Five hand calculations agree with the module to within their 6-figure rounding. The out-of-range probes found three faults in the module's input checks, filed as #6334, #6335 and #6336. The module is not changed here.

Build: `python scripts/lookup/build_submerged_weight_table.py`. It takes about 45 s and writes the table to `reports/lookup/submerged_weight/` (ignored by git) and this folder's `summary.json`. Code: `src/digitalmodel/lookup/submerged_weight.py`. Tests: `tests/lookup/test_submerged_weight_lookup.py`.

## What each cell calls

Each cell calls the module code and repeats no weight formula:

- `subsea.on_bottom_stability.e305_simplified.weight_build_up`, the layered build-up, with g = 9.81 m/s2. Its inputs are steel, corrosion coating, concrete and contents. The build-up's other terms are held at zero: inside corrosion allowance, water absorption of the concrete, marine growth, field joints and added mass.
- `subsea.on_bottom_stability.dnv_rp_f109.submerged_weight_per_meter`, the single-coating function that the Deckhand tool is ported from. Its gravity of 9.81 m/s2 is fixed inside the function. It is called with one coating of the same outer diameter and the same mass. That coating's density is the volume-weighted density of the corrosion coating and the concrete (column `equivalent_coating_density_kg_m3`), so the function must return the build-up's weight.

Specific gravity (`specific_gravity`) is the pipe's mass per metre over the mass of water it displaces: `weight_n_m / buoyancy_n_m` of the build-up. The pass/fail flag `sinks` means a positive submerged weight. 255,071 cells sink and 29,239 float. SG runs from 0.0978 to 7.26.

## How to read the table

Columns: the eight swept inputs, then the outputs `submerged_weight_n_m` (N/m, positive downward), `specific_gravity`, `mass_kg_m`, `buoyancy_n_m`, `outer_diameter_m`, the four layer masses (kg/m), `equivalent_coating_density_kg_m3`, `f109_submerged_weight_n_m` and `sinks`.

| Axis | Nodes | Range | Note |
|---|---|---|---|
| `concrete_m` | 10 | 0 to 0.15 m | radial |
| `steel_od_m` | 13 | 0.1143 to 1.524 m | steel outside diameter, 4.5 in to 60 in |
| `wall_m` | 9 | 0.005 to 0.040 m | |
| `corrosion_coating_m` | 3 | 0, 0.005, 0.010 m | radial, under the concrete |
| `corrosion_coating_density_kg_m3` | 3 | 900 to 1450 | |
| `concrete_density_kg_m3` | 3 | 2250 to 3400 | |
| `contents_density_kg_m3` | 3 | 0 (empty) to 1250 | |
| `water_density_kg_m3` | 3 | 1000 to 1050 | |

Steel density is held at 7850 kg/m3.

To read a value, call `lookup_weight(table, outputs, **point)`. It interpolates multilinearly, and it refuses NaN, infinite, negative and boolean inputs; NumPy scalars are accepted. The thicknesses and the contents density may be zero. If `result.trusted` is false, the point lies outside the grid or in a cell where `sinks` flips; call `cell(...)` directly there.

Interpolation error at 2,000 random points (seed 1717): 1,514 were trusted, and 486 fell in a cell where `sinks` flips.

| Output | Median | p99 | Max |
|---|---|---|---|
| SG, relative error | 0.10 % | 0.57 % | 0.95 % |
| W error over buoyancy | 0.11 % | 0.95 % | 1.9 % |

The weight is quadratic in the diameters, so interpolation is not exact along the geometry axes. It is exact along the three layer-density axes, because SG and W are linear in them. W itself is not given as a relative error, because W passes through zero.

A direct call takes about 35 µs and a table lookup about 1.3 ms. The table is a coverage and invariant record; it is not a faster path.

Refinement: the sweep tool adds midpoints where `sinks` flips or where neighbouring SG values differ by more than 0.25. It ran 2 passes and then stopped at the 300,000-cell cap (`refine_capped`). Where candidates tie, the tool takes them in axis order, so the axes are ordered concrete first and the thin coating last, and the cap went to concrete, OD and wall. The density axes were not refined, and they need no refinement because the outputs are linear in them.

## Invariants (all 0 breaks)

The owner's two invariants:

- **Thicker concrete or denser contents never lower the submerged weight.** W is non-decreasing in `concrete_m` (255,879 neighbour pairs) and in `contents_density_kg_m3` (189,540 pairs). Every concrete density on the grid exceeds every water density.
- **SG rises with every added mass at fixed volume.** SG rises strictly with contents density, with concrete density where there is concrete, and with coating density where there is coating. Where a layer has no volume, its density must not change SG. W obeys the same rules.

The other checks:

- SG and W are non-increasing in water density.
- A thicker layer moves W with the sign of (layer density minus the density it displaces). This holds for concrete against water, for the steel wall against the contents (the wall grows inward), and for the corrosion coating against water in cells without concrete. A 900 kg/m3 coating in 1025 kg/m3 water lowers W.
  - The coating rule does not hold under concrete. There, a thicker coating also pushes the concrete ring outward and enlarges it, so W rises even for a coating lighter than water. The first draft of this check wrongly flagged 7,875 pairs for that reason. The test `test_light_coating_under_concrete_still_adds_weight` keeps that physics.
- The single-coating F109 function equals the layered build-up within 1e-12 of the buoyancy.
- Outer diameter = OD + 2 coating + 2 concrete.
- `sinks` equals W > 0.
- No NaN.

Planted-break tests show that the concrete and SG invariants do catch a wrong cell.

## Hand calculations

Areas are π/4 (outer² − inner²), and masses are area × density. W = (Σ masses − ρw Ao) × 9.81, and SG = Σ masses / (ρw Ao). Steel is 7850 kg/m3. All five cells are table nodes.

| Cell | Working | Hand W (N/m) | Hand SG | Module W | Module SG |
|---|---|---|---|---|---|
| H1: 20 in (0.508 m) × 20 mm, bare, empty, water 1025 | Di 0.468. As 0.0306619 m2, so steel 240.696 kg/m. Ao 0.202683 m2, so water 207.750 kg/m. (240.696 − 207.750) × 9.81 = 323.20 | 323.202 | 1.15859 | 323.20219 | 1.1585857 |
| H2: 12.75 in (0.3239 m) × 12.7 mm, 50 mm concrete at 3400, empty | Di 0.2985, Dk 0.4239. As 0.0124163 m2 gives 97.4682 kg/m. Ak 0.0587321 m2 gives 199.689 kg/m. Total 297.157 kg/m. Ao 0.141129 m2 gives 144.657 kg/m. W 1496.02 N/m | 1496.02 | 2.05421 | 1496.0236 | 2.0542142 |
| H3: 30 in (0.762 m) × 20 mm, 5 mm coating at 900, 100 mm concrete at 2250, contents 625 | Dc 0.772, Dk 0.972. Steel 365.977 kg/m, coating 0.012048 × 900 = 10.8432 kg/m, concrete 0.273947 × 2250 = 616.380 kg/m, contents 0.409415 × 625 = 255.885 kg/m. Total 1249.09 kg/m. Water 0.742032 × 1025 = 760.582 kg/m | 4792.21 | 1.64227 | 4792.2111 | 1.6422745 |
| H4: 60 in (1.524 m) × 5 mm, bare, empty, water 1050 | Steel 0.0238604 × 7850 = 187.304 kg/m. Water 1.82415 × 1050 = 1915.35 kg/m. The pipe floats | −16952.2 | 0.0977908 | −16952.172 | 0.09779084 |
| H5: 4.5 in (0.1143 m) × 5 mm, 10 mm coating at 1450, contents 1250, water 1000 | Dc 0.1343. Steel 13.4775 kg/m, coating 0.003905 × 1450 = 5.66225 kg/m, contents 0.00854395 × 1250 = 10.6799 kg/m. Total 29.8197 kg/m. Water 14.1658 kg/m | 153.564 | 2.10504 | 153.56444 | 2.1050444 |

The largest relative difference is 3.7e-6, the rounding of the 6-figure hand values.

## Deckhand MCP tool

The tool `submerged_pipe_weight` is a JavaScript port of `dnv_rp_f109.submerged_weight_per_meter`. It was checked at website commit c6f946f9, the commit the live service reported on 23 Dec 2026, and it was run as that commit's local stdio server. The tool takes one coating, so the 24 table nodes were given to it as follows:

- 7 with the corrosion coating only;
- 7 with concrete only;
- 8 with both layers, given as one coating of the table's equivalent density;
- 2 bare, one of them the lightest pipe on the grid, which floats.

At all 24 nodes the tool's weight equals the table's `f109_submerged_weight_n_m` to the last bit, and it is within 9.6e-16 of the buoyancy of the layered build-up. The tool's coated diameter equals the table's outer diameter. The tool warns exactly where the table says the pipe floats. One more node was called on the live service, and it matched the module's F109 value exactly. The values are in `tests/lookup/data/submerged_weight_deckhand_cells.json`.

## Out-of-range probes

The probes are booleans, a zero density under a positive thickness, and a finite diameter whose square overflows. Each one that is accepted, or that fails with something other than the modules' `ValueError`, names an issue (`KNOWN_CAUSES`).

| Function | Input | Result | Issue |
|---|---|---|---|
| F109 single coating | `D_outer_m=True`, `rho_w_kg_m3=True`, `rho_contents_kg_m3=True` | accepted as 1.0 | #6334 |
| F109 single coating | `D_outer_m=1e155` | `OverflowError` | #6335 |
| F109 single coating | `rho_coat_kg_m3=0` with a coating | refused | |
| Build-up | `steel_od_m=True` | refused | |
| Build-up | `steel_od_m=1e155` | `OverflowError` | #6335 |
| Build-up | concrete or coating density 0 with a positive thickness | accepted | #6336 |

## Sources and assumed values

Every input range is the worker's choice, and every value below is marked **assumed**:

- **Concrete density, 2250 to 3400 kg/m3, and thickness up to 150 mm.** One secondary source gives 2250 to 2600 for ordinary aggregate, 3000 to 3400 for iron-ore aggregate, and 40 to 150 mm thick ([projectmaterials, "What is concrete weight coating"](https://blog.projectmaterials.com/quick-answers/pipes/what-is-concrete-weight-coating/)). No second primary source was found.
- **Steel 7850 kg/m3, seawater 1025 kg/m3, coating densities 900 to 1450 kg/m3.** These are common values. A producer data sheet that was fetched (Borcoat HE3450) gave no readable density, and no primary source was confirmed.
- **Gravity 9.81 m/s2.** This is the modules' own value, recorded by them as clause 1.5 of DNV-RP-F109. The current DNV-RP-F109 edition (2021-05, amended 2025-09) was not read.
- **Formulas.** The tables test the module against geometry only (areas times densities). No standard's text is quoted.

## Limits

- The table covers four layers only. Corrosion allowance, absorption, marine growth, field joints and added mass are zero.
- Positive W means the pipe sinks. This is not an on-bottom stability check or a flotation check.
- Concrete density is above water density everywhere on the grid. A concrete lighter than water would make thicker concrete lower the weight; that is physics and outside this table.
