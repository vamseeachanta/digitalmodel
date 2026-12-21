# CAD and finite element tools, 21 December 2026

Keep the existing workflow. Quiddity is the strongest candidate for a future
trial because it could recover hole dimensions from STEP geometry even when
the original design history is missing. Its accuracy on the reference plate is not established.

| Project | Decision | Licence | Latest GitHub release | Stars | Open issues |
|---|---|---|---|---:|---:|
| [Mechanical Engineering Skills](https://github.com/BaratiLab/mechanical-engineering-skills) | Watch | MIT | [None](https://github.com/BaratiLab/mechanical-engineering-skills/releases) | 488 | 0 |
| [AgentFEM](https://github.com/haoming-luo/agentfem) | Skip | Apache-2.0 | [0.5.6, 21 Dec](https://github.com/haoming-luo/agentfem/releases/tag/v0.5.6) | 56 | 23 |
| [Quiddity](https://github.com/pzfreo/quiddity) | Watch | Apache-2.0 | [0.7.3, 16 Dec](https://github.com/pzfreo/quiddity/releases/tag/v0.7.3) | 137 | 127 |
| [Draftwright Python](https://github.com/pzfreo/draftwright-python) | Skip | AGPL-3.0 | [0.4.35, 23 Sep](https://github.com/pzfreo/draftwright-python/releases/tag/v0.4.35) | 111 | 189 |

Table 1. Repository counts and stable releases observed on GitHub for
[issue #4812](https://github.com/vamseeachanta/digitalmodel/issues/4812).
The Open Source Initiative approves the permissive [MIT](https://opensource.org/license/mit)
and [Apache-2.0](https://opensource.org/license/apache-2.0) licences and the
network copyleft [AGPL-3.0](https://opensource.org/license/agpl-3.0).

## What each tool would add

- **Mechanical Engineering Skills** includes a hand check in its quick FEA
  procedure. The [CalculiX cantilever](../../examples/reporting/calculix-beam-validation-wrk-1341.yaml)
  already compares tip displacement with beam theory. Reconsider the procedure
  if it catches a support or load error that the existing checks miss.
- **AgentFEM** records convergence and benchmark comparisons. Reproducing the
  cantilever would require a FEniCSx environment. Any reduction in setup work
  or improvement in the displacement check is not established.
- **Quiddity** could supply candidate dimensions for review before analysis.
  The [plate screen](build123d-plate-screen.md) defines one 20.000 mm through
  hole centred at (30.000, 30.000) mm. A trial should recover that diameter,
  location and through condition from the exported solid and find no extra holes.
- **Draftwright Python** can dimension that plate, but upstream ended Python
  development after the [0.5.0 release candidates](https://github.com/pzfreo/draftwright-python/releases).
  The successor uses Rust and needs a separate evaluation.

## Trial eligibility

The issue limits the 30-minute trials to packages on the locked Python route.
The [lock file](../../uv.lock) at `fbffdef69` contains none of
`mechanical-engineering-skills`, `agentfem`, `quiddity` or `draftwright`.
The skills use a separate installer. No trial ran and no dependency changed.
