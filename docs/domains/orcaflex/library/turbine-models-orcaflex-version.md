# Turbine models and OrcaFlex 12.0

OrcaFlex 12.0 cannot open a text data file that contains a turbine if an earlier version saved it (Orcina, OrcaFlex 12.0 release notes). It converts the blades to the beam model only when it opens a binary data file (`.dat`) written by an earlier version (#4821).

The blade data tell the version. Before 12.0 a blade is a list of segmented `BladeSections`; the 12.0 beam blade is given by profile stations (`BladeProfileSpecifiedBy`, #4820). A file with no `# Program: OrcaFlex` header is a fragment split from the source in its folder and carries that file's blade data.

Conversion route for an 11.x file, while an 11.x licence is installed: open the source YAML in 11.6 and save it as a binary data file, open the `.dat` in 12.0, re-discretise the blades, rerun, and record the change in results. The binary copies are kept in private storage, not in this repository.

Checks: `OrcaFlexYAMLValidator(target_orcaflex_version="12.0")` reports an error for a turbine file with pre-12.0 blade data or a pre-12.0 header. `OrcaFlexModelRunner` refuses such a file before `LoadData` when the loaded OrcaFlex is 12.0 or later (`turbine_version_gate.check_before_load`). `tests/solvers/orcaflex/test_turbine_version_gate.py` fails when a turbine YAML is added or changed without its row here.

| File | Header writer | Blade data | Opens in |
|---|---|---|---|
| `docs/domains/orcaflex/examples/modular/K01/K01 5MW spar FOWT/includes/15_turbines.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/modular/K02/K02 10MW fixed-bottom OWT/includes/15_turbines.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/modular/K03/K03 15MW semi-sub FOWT/includes/15_turbines.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/modular/L02/L02 OC4 Semi-sub/includes/15_turbines.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/modular/L04/L04 Sectional bodies/includes/15_turbines.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/modular/L05/L05 Panel pressures/includes/15_turbines.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/raw/K01/K01 5MW spar FOWT.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/raw/K02/K02 10MW fixed-bottom OWT.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/raw/K03/K03 15MW semi-sub FOWT.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/raw/L02/L02 OC4 Semi-sub.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/raw/L04/L04 Sectional bodies.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/raw/L05/L05 Panel pressures.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/yml/K01/K01 5MW spar FOWT.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/yml/K02/K02 10MW fixed-bottom OWT.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/yml/K03/K03 15MW semi-sub FOWT.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/yml/L02/L02 OC4 Semi-sub.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/yml/L04/L04 Sectional bodies.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/examples/yml/L05/L05 Panel pressures.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/library/model_library/k02_10mw_fixed_bottom_owt/modular/includes/20_generic_objects.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/library/model_library/k02_10mw_fixed_bottom_owt/monolithic/K02 10MW fixed-bottom OWT.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/library/model_library/k03_15mw_semi_sub_fowt/modular/includes/20_generic_objects.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/library/model_library/l02_oc4_semi_sub/modular/includes/20_generic_objects.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/library/model_library/l02_oc4_semi_sub/monolithic/L02 OC4 Semi-sub.yml` | 11.6b | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/library/model_library/l04_sectional_bodies/modular/includes/20_generic_objects.yml` | none | BladeSections | OrcaFlex 11.x only |
| `docs/domains/orcaflex/library/model_library/l05_panel_pressures/modular/includes/20_generic_objects.yml` | none | BladeSections | OrcaFlex 11.x only |
| `tests/solvers/orcaflex/modular_generator/goldens/typed/iea15_beam_rotor/20_generic_objects.yml` | none | BladeProfile (beam) | OrcaFlex 12.0 and later |

Table: turbine YAML files in this repository and the OrcaFlex version each needs.
