# Named-field steel catenary riser installations

Steel catenary riser (SCR) installations at named Gulf of Mexico fields, from a
public MMS report (#7289). Load them with
`digitalmodel.data_systems.engineering_databases.load_scr_field_installations`.

| Row | Field | Host | Block | Water depth (ft / m) | Riser | Size (in) | Count | Top termination | First installed |
|---|---|---|---|---|---|---|---|---|---|
| `auger-tlp-export-scrs` | Auger | TLP | GB 426 | 2860 / 871.728 | export | 12 | not given | not given | 1994 |
| `independence-hub-production-scrs` | Independence Hub | deep-draft semisubmersible | MC 920 | 8000 / 2438.400 | gas production | not given | 7 | flex joint | not given |

Table 1. Rows in `data.json`. Water depth in metres is the reported feet
times 0.3048 m (exact); the loader checks it.

Source: J P Kenny, Inc., *Deepwater Riser Design, Fatigue Life and Standards
Study Report*, document 86330-20-R-RP-005 Revision 1, 22 October 2007, MMS
TA&R project 572 (`sources.yml`). Auger: page 23 of 98, section 7.1, which
names the Auger SCRs as the first SCRs, installed in 1994. Independence Hub:
page 92 of 98, the report's summary of Mekha, OTC 18584 (2007). The report
prints "Garden Bank block 426"; the protraction area is Garden Banks (GB).

The rows are not model inputs. Not established for either row: wall
thickness, hang-off angle, line length, hang-off position and touchdown soil.
Also not established: the export product and SCR count at Auger, and the SCR
size and installation year at Independence Hub. The full model rows remain
those of `data/scr_configurations/`.
