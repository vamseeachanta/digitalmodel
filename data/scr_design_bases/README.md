# Published steel catenary riser design bases

Case-study design bases for steel catenary risers (SCRs) from a public report
(#7289). Load them with
`digitalmodel.data_systems.engineering_databases.load_scr_design_bases`; read
cited parametric ranges from them with
`digitalmodel.data_systems.scr_cases.cited_design_basis_ranges`.

| Row | Region | Host | Riser | Service | Water depth (ft / m) | OD (in / mm) | Wall (in / mm) |
|---|---|---|---|---|---|---|---|
| `mms-tdz-gom-semisub-production` | Gulf of Mexico | semisubmersible | production | sour | 4000 / 1219.200 | 10.75 / 273.050 | 1.25 / 31.750 |
| `mms-tdz-gom-semisub-oil-export` | Gulf of Mexico | semisubmersible | oil export | non-sour | 4000 / 1219.200 | 24 / 609.600 | 0.938 / 23.825 |
| `mms-tdz-woa-fpso-production` | West of Africa | FPSO (tanker based) | production | non-sour | 2460 / 749.808 | 10.75 / 273.050 | 0.866 / 21.996 |

Table 1. Rows in `data.json`. The imperial values are the report's primary
values (Table 4.1, page 4-1); the SI values are converted at 1 in = 0.0254 m
and 1 ft = 0.3048 m. The SI values printed in the report are rounded
(1,220 m, 609 mm) and are held as `printed_si`; the loader checks them within
0.5 %.

Source: Granherne Inc, *New Touch Down Zone (TDZ) Solutions for Steel Catenary
Risers (SCRs)*, JIP summary report to the US Minerals Management Service and
PHMSA, Revision 0, March 2008, BSEE Technical Assessment Program file
`494aa.pdf` (`sources.yml`). The Gulf of Mexico production riser also carries
its 20 deg hang-off angle (Figure 4.1 caption, page 4-2) and its 10,000 psi
internal pressure (section 4.2, page 4-1). The report gives neither for the
other two rows, so they hold `null`.

These are JIP case-study design bases, not as-built field designs; the report
names no field. They hold no line length, coating, material grade, contents
or soil, so they are not expanded into case specs: the full model rows remain
those of `data/scr_configurations/`.

Not established: as-built field SCR configurations, TLP hosts, site touchdown
soil, and the hang-off angles of the export and FPSO cases.
