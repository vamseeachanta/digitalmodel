# Data center pod: AI rack density, server inlet temperatures

In an open (uncontained) hot-aisle/cold-aisle pod with 10 % oversupply, the
four end racks take in hot exhaust air. The supply jets cannot reach them. At
40 kW per rack, 12 of 60 server inlets are above the ASHRAE TC 9.9 recommended
maximum of 27 C, and 2 are above the A2 allowable maximum of 35 C. RCI_HI is
75 % (below 90 % is "poor" by Herrlin's scale). The middle six racks stay at
the 20 C supply temperature. The 100 kW case (80 % of the heat to direct
liquid cooling, 20 kW to air) shows the same pattern, with RCI_HI 80 %. The
recirculation comes from the pod layout and the supply ratio, not from the
rack power. Raising the supply ratio from 1.1 to 1.3 at 40 kW lifts RCI_HI to
95 % and brings every server within A1 allowable (hottest 31.4 C). The cost
is 18 % more fan air and a lower RTI (74 %). Return temperatures and the RTI
agree with the energy balance within 4.2 %.

## Basis

| Item | Value | Basis |
|---|---|---|
| Pod | 10 racks in two rows of 5, shared 1.2 m cold aisle, 1.2 m hot aisles, room section 5.4 x 7.2 x 3.6 m, open aisles | Assumed generic layout |
| Rack | 0.6 W x 1.2 D x 2.2 H m, solid block; front face draws, rear face blows | Assumed |
| 40 kW per rack | All air cooled. Four 8-GPU HGX-class servers per rack (NVIDIA DGX H100: about 10.2 kW maximum system power, NVIDIA datasheet) | Public data, rounded |
| 100 kW per rack | 80 % of heat to direct-to-chip liquid, 20 kW to air. Liquid-cooled racks of the GB200 NVL72 class are reported at about 120 kW | Liquid share assumed |
| Server air rise | 15 K | Assumed |
| Supply | Floor grilles across the full cold aisle (3.6 m2), 20 C, 1.1 x total rack air (raised-floor CRAH) | Assumed |
| Return | Ceiling grilles over both hot aisles | |
| Criteria | Recommended 18 to 27 C; A1 allowable 15 to 32 C; A2 10 to 35 C | ASHRAE TC 9.9, Thermal Guidelines, 5th edition |
| Metrics | RCI_HI, RCI_LO (Herrlin 2005); RTI (Herrlin 2007) | |

Table 1. Case basis.

The supply velocity across the floor grilles is 6.8 m/s at 40 kW and 3.4 m/s
at 20 kW air per rack. Perforated tiles do not reach these velocities; a real
pod at this density uses grates, in-row coolers or rear-door heat exchangers.
The case keeps one supply path so that the two densities can be compared.

## Results

| Quantity | 40 kW air: CFD | Hand | Diff. | 100 kW (20 kW air): CFD | Hand | Diff. | Cause of differences over 10 % |
|---|---|---|---|---|---|---|---|
| Return temperature (C) | 33.38 | 33.64 | -1.9 % of rise | 33.21 | 33.64 | -3.1 % of rise | |
| RTI (%) | 89.2 | 90.9 | -1.9 % | 88.1 | 90.9 | -3.1 % | |
| Mean server inlet (C) | 23.26 | 20.0 | +3.3 K (22 % of the 15 K rack rise) | 22.78 | 20.0 | +2.8 K (19 %) | The hand calculation assumes no recirculation. CFD shows exhaust air wrapping round the row ends and over the end racks |
| Hottest server inlet (C) | 37.2 (rack B1, top) | 20.0 | | 37.0 (rack A5, top) | 20.0 | | as above |
| Hottest intake face (C) | 40.0 | | | 40.1 | | | |
| Servers in recommended range | 48 of 60 | 60 | | 49 of 60 | 60 | | |
| Servers above A1 allowable (32 C) | 8 | 0 | | 5 | 0 | | |
| RCI_HI (%) | 75.3 | 100 | | 80.1 | 100 | | |
| RCI_LO (%) | 100 | 100 | 0 | 100 | 100 | 0 | |

Table 2. Data center pod CFD against the energy balance. "Hand" is the
energy balance: return = supply + P / (m_supply c_p); server inlet = supply.
Steady RANS (realizable k-epsilon) with buoyancy, 124,128 cells of 0.1 m,
3,000 SIMPLE iterations, 6 ranks, 4.5 minutes each.

| Quantity (40 kW per rack, all air) | Supply ratio 1.1 | Supply ratio 1.3 | Hand, ratio 1.3 | Difference, ratio 1.3 |
|---|---|---|---|---|
| Return temperature (C) | 33.38 | 31.05 | 31.54 | -4.2 % of rise |
| RTI (%) | 89.2 | 73.7 | 76.9 | -4.2 % |
| Mean server inlet (C) | 23.26 | 21.84 | 20.0 | +1.8 K (12 % of the rack rise), recirculation at the end racks |
| Hottest server inlet (C) | 37.2 | 31.4 | 20.0 | |
| Servers in recommended range | 48 of 60 | 52 of 60 | 60 | |
| Servers above A1 allowable (32 C) | 8 | 0 | 0 | |
| RCI_HI (%) | 75.3 | 94.8 | 100 | |
| Floor grille velocity (m/s) | 6.8 | 8.0 | | |

Table 3. Effect of the supply ratio at 40 kW per rack. The ratio 1.3 run used
2 ranks (12 minutes) because the other 4 were in use.

![40 kW per rack](results/rack40kW_air/datacenter_40kW_liq0.png)

## What it means

- Air alone at 40 kW per rack needs 2.2 m3/s per rack. With 10 %
  oversupply, an open pod lets exhaust reach the end racks. A supply ratio of
  1.3 keeps every server within A1 allowable but uses 18 % more fan air.
  Containment or end-of-row doors are the usual alternatives; the present
  runs do not test them.
- Moving 80 % of the heat to liquid halves the air flow and the supply
  velocity. It does not remove the recirculation at the row ends. The remaining
  air load still needs containment.
- The chip-level side of the liquid path is in
  [`../gpu_cold_plate`](../gpu_cold_plate/README.md).

## Reproduce

```sh
NP=6 ./Allrun <run_dir> 40 0 3000          # 40 kW per rack, all air
NP=6 ./Allrun <run_dir> 100 0.8 3000       # 100 kW per rack, 80 % liquid
SUPPLY_RATIO=1.3 NP=6 ./Allrun <run_dir> 40 0 3000
python analyze.py <run_dir> results/<name>
```
