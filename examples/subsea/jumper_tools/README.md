# Rigid jumper and spool bend geometry

The MJ02 case supplies six tangent bends for a geometry study. Site clearance,
end loads and design capacity are **not established**. From the repository
root, print the solver-neutral YAML with

```sh
uv run python -c 'import yaml; from digitalmodel.subsea.jumper_tools.jumper_cases import mj02_case; print(yaml.safe_dump(mj02_case(), sort_keys=False))'
```

## MJ02 M-jumper

The [public model](../../../docs/domains/orcaflex/library/model_library/mj02_zhu2022_m_jumper_fullscale/spec.yml)
at revision `5d3f3c9f9` cites [Zhu et al., Processes 10(10), 2133 (2022), Table 1](https://doi.org/10.3390/pr10102133).
The corner-to-corner interpretation and diameter basis D = OD are **assumed**
from MJ02. Independent confirmation from the paper is not established.

- The 3 m shoulders and 10 m bottom run span 16 m. A 6 m dip from the
  4 m shoulders puts the bottom run 2 m below the hubs. Generic M cases
  require a run above the hubs unless `m_dip_position="below_hubs"` is set.
- The 270 mm OD and 210 mm bore give a 30.000 mm wall. The centreline
  radius is 2 × 0.27 = 0.54 m. The shortest straight is 3 − 2 × 0.54 = 1.92 m.
- The seven corner-to-corner lengths sum to 36 m. Trimming twelve radii
  leaves 29.52 m. Six quarter circles add 1.62π m for **34.6093801 m**.
  The 13 MJ02 sections sum to 34.60938 m. Rounding each arc to five
  decimals allows a total difference of 0.00003 m.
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
