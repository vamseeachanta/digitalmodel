# Rigid jumper and spool bend geometry

The MJ02 case supplies six tangent bends for a geometry study. Site clearance,
end loads and design capacity are **not established**. From the repository
root, print the solver-neutral YAML with

```sh
uv run python -c 'import yaml; from digitalmodel.subsea.jumper_tools.jumper_cases import mj02_case; print(yaml.safe_dump(mj02_case(), sort_keys=False))'
```

## MJ02 M-jumper

The dimensions are [Zhu et al., Processes 10(10), 2133 (2022), Table 1](https://doi.org/10.3390/pr10102133)
(p.4). Figure 1 (p.3) draws L1–L4 between the bend tangent points, so each
is a straight tube, and its caption names D the external diameter. The
[public model](../../../docs/domains/orcaflex/library/model_library/mj02_zhu2022_m_jumper_fullscale/spec.yml)
at revision `5d3f3c9f9` reads the same lengths corner to corner; it is
compared below.

- The centreline radius is R = 2 × 0.27 = 0.54 m. Each corner adds R to an
  end leg and 2R to an inner run: legs 4.54 m, shoulders 4.08 m, dip 7.08 m
  and bottom run 11.08 m, for a 19.24 m span. The bottom run is
  7.08 − 4.54 = 2.54 m below the hubs. Generic M cases require a run above
  the hubs unless `m_dip_position="below_hubs"` is set.
- The 270 mm OD and 210 mm bore give a 30.000 mm wall.
- The seven straights are the Table 1 lengths, summing to 36 m; the shortest
  is 3 m. Six quarter circles add 1.62π m for **41.0893801 m**.
- The MJ02 model's 13 sections sum to 34.60938 m. It keeps the same six arcs
  but trims 12R = 6.48 m from the 36 m of corner-to-corner legs.
- The default mesh has one element per straight and four chords per bend,
  giving 32 nodes. Chords approximate the arcs. Mesh convergence is not established.

## F06 spool comparison

The public Orcina F06 model at the same repository revision gives six
90° arcs of 1.28648 m in `07_lines.yml` (Spool) and a 0.273 m OD in
`05_line_types.yml` under `docs/domains/orcaflex/examples/modular/F06/`.
Dividing arc length by π/2 gives **0.819 m**, about 3 OD. The seven straights
sum to 27.172 m, so the developed length is 27.172 + 6 × 1.28648 = **34.89088 m**.
The F06 bend axes in global coordinates are not established. Neither example
defines a minimum bend radius for other pipes.
