# Natural periods of a floating wind turbine from RAFT

`digitalmodel.marine_ops.fowt_raft.run_raft(design)` runs
[RAFT](https://github.com/WISDEM/RAFT) on one rigid floating turbine. It returns the
unloaded position, the six natural periods and, with `cases=True`, the mean position in
each load case.

RAFT is not installed with this package, because it brings about 140 others. Install it
in your own environment:

```
pip install openraft==2.0.4
```

```python
import yaml
from digitalmodel.marine_ops.fowt_raft import run_raft

with open("my-design.yaml", encoding="utf-8") as stream:
    summary = run_raft(yaml.safe_load(stream))
print(summary.periods_s)   # seconds, by motion
```

Know these limits before you use it:

- The adapter was written from the source of openraft 2.0.4 and its unit tests use a
  stand-in. It has been run with RAFT 2.0.4 on the OC4 semisubmersible test design;
  the periods are in `docs/domains/orcaflex/examples/fowt/oc4-deepcwind/raft_periods.json`.
  Check it on a design with known periods before relying on it for another one.
- RAFT leaves potential-flow added mass out of the natural periods unless its panel
  solution has run. The adapter runs that solution first when the design asks for it.
- `periods_s` is `None` when the modes cannot be matched to the motions one to one. The
  frequencies and mode shapes are still returned.
- Arrays of turbines and flexible structures are rejected.
