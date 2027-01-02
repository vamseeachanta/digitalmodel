# Published steel catenary riser design bases

Case-study design bases for steel catenary risers (SCRs) from a public report and a paper
(#7289). Load them with
`digitalmodel.data_systems.engineering_databases.load_scr_design_bases`; read
cited parametric ranges from them with
`digitalmodel.data_systems.scr_cases.cited_design_basis_ranges`.

| Row | Region | Host | Riser | Service | Water depth (ft / m) | OD (in / mm) | Wall (in / mm) |
|---|---|---|---|---|---|---|---|
| `mms-tdz-gom-semisub-production` | Gulf of Mexico | semisubmersible | production | sour | 4000 / 1219.200 | 10.75 / 273.050 | 1.25 / 31.750 |
| `mms-tdz-gom-semisub-oil-export` | Gulf of Mexico | semisubmersible | oil export | non-sour | 4000 / 1219.200 | 24 / 609.600 | 0.938 / 23.825 |
| `mms-tdz-woa-fpso-production` | West of Africa | FPSO (tanker based) | production | non-sour | 2460 / 749.808 | 10.75 / 273.050 | 0.866 / 21.996 |

Table 1. Report rows in `data.json`. The imperial values are the report's primary
values (Table 4.1, page 4-1); the SI values are converted at 1 in = 0.0254 m
and 1 ft = 0.3048 m. The SI values printed in the report are rounded
(1,220 m, 609 mm) and are held as `printed_si`; the loader checks them within
0.5 %.

Source: Granherne Inc, *New Touch Down Zone (TDZ) Solutions for Steel Catenary
Risers (SCRs)*, JIP summary report to the United States Minerals Management Service and
PHMSA, Revision 0, March 2008, BSEE Technical Assessment Program file
`494aa.pdf` (`sources.yml`). The Gulf of Mexico production riser also carries
a 20 deg hang-off angle for the configuration with a 100 m titanium segment
(Figure 4.2, page 4-2) and its 10,000 psi
internal pressure (section 4.2, page 4-1). The report gives neither for the
other two rows, so they hold `null`.

Table 4.1 gives no field name, line length, coating, material grade, contents or
soil for the three JIP case studies, and the three stored rows hold none of these
fields. Elsewhere the report compares its alternative TDZ designs with conventional
X-65 welded riser sections (pp. 8-1 and 9-1), and its Gulf of Mexico and West of
Africa upset-end production risers are steel grade X65 (p. 7-4). Table 4.2 (page 4-3)
gives X65 steel with 9, 5 and 5 in (229, 127 and 127 mm) of thick lightweight coating
for the three cases; that coating is an alternative TDZ design and is not stored. The
full model rows are in `data/scr_configurations/`.

A fourth row, `ogbeifun-2021-fpso-8in-x70` (`kind` `si_paper_design_basis`),
holds the generic FPSO study case of Ogbeifun et al., *Vessel relocation
solution for steel catenary riser touch down fatigue management*, Ocean
Engineering 237 (2021) 109632, accepted manuscript on Strathprints (CC BY-NC-ND
4.0), Table 2 and section 4.1, page 13:

| Field | Value as printed |
|---|---|
| Host, top termination | FPSO, flex joint; riser at 90 deg to the vessel heading |
| Pipe size | 8 in (nominal; no OD is printed) |
| Wall thickness | 16.700 mm |
| SMYS | 482 MPa |
| Internal design pressure | 10 ksi |
| Hang-off angle | 12 deg (vertical reference printed in Table 2: "Hang off angle with the vertical") |
| Content density | 600 kg/m3 |
| Flex-joint stiffness | 12 kN.m/deg, linear |
| Water depth | 1500 m |
| Design life | 30 years |

Table 2. The paper row. Values are as printed, including nominal inches and pressure in ksi.
The OD and D/t are not established for this row.
`cited_design_basis_ranges` takes the OD and
D/t ranges over the three report rows only. The region, riser type and service
are not stated in the paper and are not held.

Not established: as-built field SCR configurations, TLP hosts, site touchdown
soil, the hang-off angles of the two MMS report export and FPSO cases, and the
OD of the paper row.
