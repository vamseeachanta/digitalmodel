# Data systems

Data acquisition, catalogue validation and migration utilities.

## Engineering catalogues

The [engineering databases plan-lite](../../../docs/plans/engineering-databases-plan-lite.md)
defines the fields, units and citation requirements for the first eight
catalogues below. Six contain cited component rows. Structure properties
and soil stiffness remain empty. Tests check the published rows and use
invented fixtures to exercise validation.

| Catalogue | Directory | Loader in `engineering_databases` |
| --- | --- | --- |
| Line pipe | `data/line_pipe` | `load_line_pipe(directory)` |
| Flexible pipe | `data/flexible_pipe` | `load_flexible_pipe(directory)` |
| Structure properties | `data/riser_database/structure_properties` | `load_structure_properties(directory)` |
| Soil stiffness | `data/soil_stiffness` | `load_soil_stiffness(directory)` |
| Riser buoyancy modules | `data/riser_buoyancy` | `load_riser_buoyancy(directory)` |
| Riser coatings, insulation and VIV suppression | `data/riser_coatings` | `load_riser_coatings(directory)` |
| Riser flex, stress and keel joints | `data/riser_joints` | `load_riser_joints(directory)` |
| Riser tensioners | `data/riser_tensioners` | `load_riser_tensioners(directory)` |
| Steel catenary riser configurations (Orcina A05 example inputs) | `data/scr_configurations` | `load_scr_configurations(directory)`; `scr_cases.base_case_spec`, `expand_matrix` |
| Pipelay installation inputs (Orcina E01-E04 S-lay example inputs) | `data/pipelay_installation` | `pipelay_cases.load_pipelay_installation(directory)`, `base_case_spec`, `expand_matrix` |
| Pile axial capacity (API RP 2GEO Table 1 sand) | `data/pile_axial_capacity` | `load_pile_axial_capacity(directory)` |
| Mooring chain coefficients (breaking, proof, mass, EA) | `data/mooring_chain` | `load_mooring_chain(directory)`; `mooring_chain_cases.chain_properties`, `expand_cases` |
| Wave scatter (Hs-Tp counts from the NDBC 44008 2023 hourly record and the WA DoT Rottnest Island 02 record 2005-2010 and Exmouth record 2006-2009, gaps) | `data/wave_scatter` | `wave_scatter.load_wave_scatter(directory)`, `sea_state_cases`, `expand_matrix`, `build_dotwa_rottnest_record`, `build_dotwa_exmouth_record` (both with swell and wind-sea direction tables from the Waverider FV01 files); rebuild with `python -m digitalmodel.data_systems.wave_scatter`; hourly DoT extract from `scripts/data/dotwa_wave_hourly.py` |
| Regional metocean (Gulf of Mexico hurricane extremes, API Bulletin 2INT-MET 2007; North Sea Hywind Buchan Deep extremes, Metocean Design Basis RE2014-002 Rev 2; United States East Coast NDBC 44008, 44017 and 44025 scatter references and ISD 992790, ISD 996330 (buoy 44017) and NDBC 44025 stdmet wind statistics and joint wind speed-Hs table; North West Australia IMOS PIL200 and PIL100 measured current profiles, 2012-2014; Western Australia DoT Rottnest Island 02, Exmouth and Cape Naturaliste 02 scatter references; Brazil Campos Basin ISD 868905 platform wind statistics) | `data/regional_metocean` | `regional_metocean.load_regional_metocean(directory)`, `extreme_values`, `expand_metocean_cases`, `operational_cases`, `expand_operational_matrix`, `summarise_current_profile`, `current_profile_cases`, `expand_current_profile_matrix`; rebuild the profile with `scripts/data/imos_current_profile.py`; check with `python -m digitalmodel.data_systems.regional_metocean --check` |

Table 1. Catalogue entry points; directories are repository-relative.

Each loader checks its JSON schema, exact unit labels, row citations and
engineering relationships. Synthetic records require `allow_synthetic=True`.
Validation establishes consistency; source rights and engineering suitability
require independent review. Data directories must be supplied explicitly and are
not bundled into the installed wheel.

The [migration utilities](data/README.md) cover existing file conversion tools.

## Continual improvement

Check catalogue descriptions against the generated register when adding data.
