# Subsea power cable standards metadata

The FOWT watch-circle screen (`src/digitalmodel/orcaflex/mooring_design_fowt.py`)
references DNV-ST-0359 for the scope of wind power plant cable systems. The
minimum bend radius (MBR) limit is supplied by the caller. The public
publisher metadata establishes neither a dynamic MBR clause nor a design
factor.

## Publisher metadata

| Reference | Title | Edition | Scope stated on the public product page |
| --- | --- | --- | --- |
| [DNV-RP-0360](https://www.dnv.com/energy/standards-guidelines/dnv-rp-0360-subsea-power-cables-in-shallow-water/) | Subsea power cables in shallow water | 2016-03, amended 2021-10 | Guidance for all life-cycle phases of subsea power cable projects, with a focus on static service in shallow water. |
| [DNV-ST-0359](https://www.dnv.com/energy/standards-guidelines/dnv-st-0359-subsea-power-cables-for-wind-power-plants/) | Subsea power cables for wind power plants | 2025-12 | Subsea power cable systems within offshore wind power plants, inter-array and export, with their components and interfaces. |

Table 1. Public product-page metadata for the two DNV cable documents. Only
citation metadata was consulted; no document content.

Access record:

- 2026-12-21: both publisher product pages opened directly; edition and scope metadata agree with the table. No standard text consulted.

- 2026-11-05: both product pages read directly (issue #3286, closed PR #3877).
- 2026-12-19: the same two URLs re-checked. A direct request from the
  working environment was refused by its network policy (`www.dnv.com` not
  allowed), so the check used the publisher's pages as indexed by a web
  search restricted to `dnv.com`. The edition and scope above agree with
  the 2026-11-05 reading. A direct re-read of both pages is recommended
  before release.

The ST-0359 page does not state static or dynamic service. Naming it as the
wind-farm cable reference does not establish dynamic applicability or
validate the catenary model. The earlier repository labels for RP-0360
(edition 2024-03 or 2021-09, "dynamic subsea power cables", a dynamic MBR
clause) were not supported by the publisher's page.

## Calculation citation and resolver

`mooring_design_fowt.py` emits `DNV-ST-0359`, revision `2025-12`, section
`Scope (public product page)`. Its note states the public-source limits and
the caller-supplied MBR basis. The change of citation changed no numerical
result: the FOWT atlas regenerated for it (`atlases/fowt_mooring/22ec552f1fb6`) has the same grid values and
validation record as the atlas it replaces (`5cbbbbbc0caa`). The atlas
`78d2c397036f` replaces both: the check now uses the catenary minimum radius
instead of a circular-arc radius (#4278, items 56 and 57), and its
utilisations are 11 to 109 times higher.

A configured wiki needs
`wikis/engineering-standards/wiki/standards/dnv-st-0359.md` with matching
`code_id`, `publisher` and `revision` frontmatter; missing or mismatched
metadata raises `CitationResolutionError`. The repository's own wiki tree
(`knowledge/wikis/engineering-standards/wiki/standards/dnv-st-0359.md`)
provides that page. A separately maintained wiki that holds only an RP-0360
page does not satisfy the dependency and needs the same ST-0359 page before
it can run the wind-cable workflow. An unconfigured installation keeps the
warning and empty-sidecar behaviour.

## Historical citation corrections

The six archived RP-0360 FOWT manifests retain their original bytes and
basis fields as hashed historical evidence. Each has a neighboring
`citation-correction.json` with the corrected RP-0360 edition and static
scope, the ST-0359 wind-cable reference, and an explicit `to verify` status.
Each corresponding entry in `atlases/historical-provenance.json` links that
sidecar. Raw manifest readers still see historical labels; consult the
sidecar for corrected citation metadata. No automatic overlay is applied.
The frozen `mooring_design.py` docstring still names RP-0360. Its companion
module emits ST-0359 (2025-12); the docstring correction remains to verify
when the screening record can be regenerated and its source digest re-pinned.
The local regeneration attempt was blocked by unavailable `matplotlib`.

## What is not established

Dynamic service applicability, an MBR clause, fatigue criteria, design
factors and standards compliance remain open. They require a separately
verified engineering basis beyond the public product pages. The geometric
screen and its caller-supplied limit provide no such qualification.

Verification status: **to verify** against a held edition. Neither edition
was consulted; clause titles, dynamic applicability, MBR criteria and factors
are not established. `Scope (public product page)` labels publisher metadata,
not a verified standard clause title.
