# Mooring Fatigue

Estimates tension-tension fatigue damage, life and margin for mooring chain and steel wire rope from tension-range bins.

| Curve family | Load variable | Extra line inputs |
|---|---|---|
| `DNVGL-OS-E301:` `stud_chain`, `studless_chain`, `stranded_rope`, `spiral_rope` (July 2018, Ch.2 Sec.2 Table 4) | Stress range on nominal area | `area_mm2`: two bars for chain, `pi d^2 / 4` for wire rope |
| `API-RP-2SK:` same four names (October 2005, 6.2.1 Table 3) | Tension range over reference breaking strength | Chain: `diameter_mm` or `orq_breaking_strength_kN`. Wire rope: `breaking_strength_kN` and `mean_load_ratio` |

- **Safety factor (`dff`):** use the one that goes with the curve. E301 [6.4.2] asks for 5 to 8 on lines not regularly inspected ashore; API RP 2SK 7.5 asks for 3.
- **Welded-detail classes:** a DNV-RP-C203 class such as `D` is refused. It overstates studless chain life about 16 times. If a class does apply (for example a shackle assessed on hot-spot stress), state why in `sn_curve.welded_detail_override`. The result repeats the reason as a warning.
- **Not covered:** bending at fairleads and stoppers, loose studs, corrosion loss and synthetic ropes. Use the corroded diameter or area where the code asks for it.

Run:

```bash
uv run python -m digitalmodel examples/workflows/mooring-fatigue/input.yml
```

Outputs go to `examples/workflows/mooring-fatigue/results/`: the resolved configuration `input.yml`, a per-bin damage CSV and a per-line summary CSV. Each line states its curve, standard, edition and clause.
