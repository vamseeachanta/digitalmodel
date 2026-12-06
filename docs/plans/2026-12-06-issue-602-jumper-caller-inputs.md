# Plan for #602: jumper conversion inputs become caller-supplied

> Status: draft for adversarial review
> Complexity: T2
> Issue: https://github.com/vamseeachanta/digitalmodel/issues/602
> Basis: engineering-basis ruling recorded 6 Dec 2026 (item 5)

## Scope and basis

The ruling (item 5) directs the following for the jumper conversion layer:

- The normal drag coefficients Cdn 2.4 (coated) and 3.6 (strake and buoyancy sections), the axial drag coefficient Cdz 0.008, the Poisson ratio 0.293 and the 5.0 m hub clearance become required caller inputs with no default.
- Water depth, water density and seabed normal stiffness lose their defaults; a missing value raises `ValueError`.
- Seabed shear stiffness is 0 unless the caller sets it.

The common rule applies: where no source is held, the value is a required input with no default. No published source is cited for any of these values. The values that the two committed domain specifications will carry are project inputs supplied by the caller and are marked as such; they are not cited data.

This is the smallest change that applies the ruling. It does not reopen the line model (segment mesh, M-profile orientation, smeared coatings), which a later plan will address.

## Current state on main (verified at ce89ccd5)

Module `src/digitalmodel/marine_ops/installation/jumper_to_modular_spec.py`:

- `:50-56` module constants `_CDN_COATED = 2.4`, `_CDN_KITTED = 3.6`, `_CDZ = 0.008`, `_CAN = 1.0`, `_POISSON = 0.293`, commented as "mirrored from the extracted real model".
- `:58-60` `_HUB_CLEARANCE_M = 5.0`, commented "Not present in the domain spec; assumption".
- `:89-95` `build_line_types(pipe=None, connector_weight_kg=1678.5, connector_length_m=1.3, buoy=None, strake=None)`; `:119` and `:158` use `_POISSON`; `:125-126` use `cdn` and `_CDZ`; `:144`, `:146`, `:147` pass `_CDN_COATED` / `_CDN_KITTED`; `:160` the connector `Cd` row uses `_CDZ` for the axial term.
- `:207` `build_modular_spec(spec_path: str)`.
- `:231` `water_depth = float(water.get("depth", 1400))`; `:232` `end_a_z = -(water_depth - _HUB_CLEARANCE_M)`.
- `:303` `"density": float(water.get("density", 1.025))`.
- `:308-310` seabed normal stiffness defaults to 100; `:311-316` shear defaults to the normal value (100 when both are absent).
- `:290-294` the metadata description states that hub clearance is an assumption pending GA verification.

Source of the current constant values: the extracted model `docs/domains/orcaflex/jumper/plet_to_plem/spec.yml:213-216` (PoissonRatio 0.293, Cdn 2.4000000000000004, Cdz 0.008) and `:240-243` (PoissonRatio 0.293, Cdn 3.6, Cdz 0.008). This file is an extracted project model, not a published source.

Callers of the functions that will change (from `git grep` at ce89ccd5, excluding generated agent packs and registry maps):

- `build_modular_spec`: `src/digitalmodel/marine_ops/installation/jumper_input.py:79` (`generate_input`, itself called from `jumper_input.py:104` CLI and from tests); `tests/solvers/orcaflex/modular_generator/test_gom_tieback_jumper_pipeline.py:62`, `:88`, `:126-127`; `tests/solvers/orcaflex/modular_generator/test_jumper_modular_spec.py:56`, `:72`, `:87`, `:101`; `tests/marine_ops/installation/test_jumper_config_propagation.py:270`.
- `build_line_types`: `jumper_to_modular_spec.py:332` (internal); `tests/solvers/orcaflex/modular_generator/test_gom_tieback_jumper_pipeline.py:135`.
- `generate_input`: `tests/solvers/orcaflex/modular_generator/test_jumper_input.py:43` (subprocess) and `:111`.
- `walk_m_profile` keeps its signature (`:167-172`); only its `end_a_z` argument changes value source.

Fixtures and retained outputs that depend on the defaults:

- `docs/domains/orcaflex/subsea/jumper/installation/gom_tieback_mf_plet/spec.yml:22-29` and `gom_tieback_plet_plem/spec.yml:28-35` supply water depth 1400, density 1.025 and normal stiffness 1000, and no shear stiffness and no conversion block.
- Retained outputs `docs/domains/orcaflex/subsea/jumper/installation/generated/jumper-a/includes/03_environment.yml:37` and `generated/jumper-b/includes/03_environment.yml:37` carry `SeabedShearStiffness: 1000.0`, produced by the shear-equals-normal default.
- `tests/solvers/orcaflex/modular_generator/test_jumper_input.py:105-120` compares regenerated and retained YAML values.
- `tests/orcaflex/test_model_default_tokens.py:193-194` and `:199-200` pin SHA-256 value fingerprints of both retained `03_environment.yml` files.
- `tests/solvers/orcaflex/modular_generator/test_jumper_modular_spec.py:25-40`: the `domain_spec` fixture writes `"environment": {}` (`:33`), relying on every default.
- `docs/domains/orcaflex/subsea/jumper/installation/README.md:20` states that the source specifications remain unchanged; `:73-78` describes hub clearance as a retained converter assumption.
- `stage_1_load_spec` (`src/digitalmodel/marine_ops/installation/jumper_installation.py:159-168`) checks only the presence of `metadata`, `pipe` and `environment`; `JumperInstallationSpec` ignores unknown top-level keys (`jumper_installation_schema.py:14` and `:220-221`), so a new top-level block will not break schema validation in `tests/marine_ops/installation/test_jumper_installation_schema.py`.

Open pull requests: none touches these files (open PRs 4564, 4598, 4604 and 4606 were checked by changed-file list).

## Proposed change

1. `src/digitalmodel/marine_ops/installation/jumper_to_modular_spec.py:50-60`: remove `_CDN_COATED`, `_CDN_KITTED`, `_CDZ`, `_POISSON` and `_HUB_CLEARANCE_M`. `_CAN` stays (outside the ruling; see Out of scope). Replace the comment block with a statement that the hydrodynamic coefficients, Poisson ratio and hub clearance are caller inputs with no default.
2. Same file: add a private helper `_required_number(mapping, dotted_path, *, minimum=None, exclusive=False)` that returns a finite float or raises `ValueError` naming the dotted spec path and stating that no default is applied. Booleans and strings will be rejected.
3. Same file: add a frozen dataclass `ConversionInputs` with fields `cdn_coated`, `cdn_kitted`, `cdz`, `poisson_ratio`, `hub_clearance_m`, all without defaults, and a reader `read_conversion_inputs(spec) -> ConversionInputs` that reads a new top-level domain-spec block:

   ```yaml
   modular_conversion:
     cdn_coated: <float>        # required, >= 0
     cdn_kitted: <float>        # required, >= 0
     cdz: <float>               # required, >= 0
     poisson_ratio: <float>     # required, finite
     hub_clearance_m: <float>   # required, >= 0 and below water depth
   ```

   A missing block or field raises `ValueError` naming `modular_conversion.<field>`. Sign checks are physical identities (a drag coefficient and a clearance cannot be negative), not engineering limits. The check `hub_clearance_m < water depth` is a geometric identity (the hub sits in the water column).
4. Same file `:89-95`: `build_line_types` gains a required keyword-only argument `inputs: ConversionInputs` with no default. `:119`, `:158` use `inputs.poisson_ratio`; `:126` and `:160` use `inputs.cdz`; `:144` uses `inputs.cdn_coated`; `:146-147` use `inputs.cdn_kitted`. Callers affected: `jumper_to_modular_spec.py:332` and `test_gom_tieback_jumper_pipeline.py:135`.
5. Same file `:224-232`: water depth becomes `_required_number(spec, "environment.water.depth", minimum=0, exclusive=True)`; `end_a_z = -(water_depth - inputs.hub_clearance_m)`.
6. Same file `:300-318`: density becomes `_required_number(spec, "environment.water.density", minimum=0, exclusive=True)`; normal stiffness becomes `_required_number(spec, "environment.seabed.stiffness.normal", minimum=0)`; shear stiffness becomes the caller value when `environment.seabed.stiffness.shear` is present (validated finite and non-negative) and `0.0` otherwise.
7. Same file `:290-294`: the generated description will state that the hydrodynamic coefficients, Poisson ratio and hub clearance are caller inputs, that the 5.0 m fixture value is an unverified assumption pending GA verification (#480, #481), and that the M-profile orientation remains an assumption pending GA verification (#480). `jumper_input.py:80-85` overwrites the metadata, so retained outputs are not affected by this text.
8. Module docstring `:1-25`: record the required inputs and the shear rule.
9. Fixture update, `docs/domains/orcaflex/subsea/jumper/installation/gom_tieback_mf_plet/spec.yml` and `gom_tieback_plet_plem/spec.yml`: add the `modular_conversion` block with `cdn_coated: 2.4`, `cdn_kitted: 3.6`, `cdz: 0.008`, `poisson_ratio: 0.293`, `hub_clearance_m: 5.0`, preceded by the comment "Caller-supplied project inputs for this model. Values are carried from the extracted model docs/domains/orcaflex/jumper/plet_to_plem/spec.yml (LineTypes) and the earlier converter; no published source is cited." No shear stiffness will be added, so both models take shear 0 under the ruling.
10. Retained outputs: regenerate `generated/jumper-a` and `generated/jumper-b` with `python -m digitalmodel.marine_ops.installation.jumper_input generate <spec> <dir> --name jumper-a|jumper-b`. The only expected value change is `SeabedShearStiffness: 1000.0` to `0.0` in both `includes/03_environment.yml` files; `20_generic_objects.yml`, `01_general.yml`, `master.yml` and `inputs/parameters.yml` are expected to be value-identical, and the implementation will confirm this by YAML value comparison before committing.
11. `tests/orcaflex/test_model_default_tokens.py:193-194` and `:199-200`: replace the two pinned fingerprints with the regenerated values and add a comment citing #602 and the shear rule, following the existing comment convention at `:178-179`.
12. `tests/solvers/orcaflex/modular_generator/test_jumper_modular_spec.py:25-40`: the `domain_spec` fixture will write `environment.water.depth`, `environment.water.density`, `environment.seabed.stiffness.normal` and a `modular_conversion` block with distinct synthetic values, and its docstring will state that these are synthetic caller inputs, not engineering values.
13. `tests/solvers/orcaflex/modular_generator/test_gom_tieback_jumper_pipeline.py:133-157`: `test_line_type_properties_traceable_to_jumper_lift` will pass an explicit synthetic `ConversionInputs`; its assertions do not depend on the drag or Poisson values and stay unchanged.
14. `docs/domains/orcaflex/subsea/jumper/installation/README.md`: add revision 1 to the table at `:11-13`, replace `:20` (source specifications now carry the conversion block), and replace the hub-clearance sentence at `:75-78` with the caller-input statement and the shear rule.

## Tests, red then green

New tests in `tests/solvers/orcaflex/modular_generator/test_jumper_modular_spec.py` (synthetic inputs only):

1. `test_missing_water_depth_raises`: removes `environment.water.depth`; expects `ValueError` naming the path. Fails on main because `:231` substitutes 1400. Passes after step 5.
2. `test_missing_water_density_raises`: removes `environment.water.density`; expects `ValueError`. Fails on main because `:303` substitutes 1.025. Passes after step 6.
3. `test_missing_seabed_normal_stiffness_raises`: removes `environment.seabed.stiffness.normal`; expects `ValueError`. Fails on main because `:308-310` substitutes 100. Passes after step 6.
4. `test_seabed_shear_is_zero_unless_supplied`: normal stiffness supplied, shear absent; expects `environment.seabed.stiffness.shear == 0.0` in the returned dict and in `ProjectInputSpec`. Fails on main because `:311-316` copies the normal value. Passes after step 6.
5. `test_missing_conversion_input_raises`, parametrized over `cdn_coated`, `cdn_kitted`, `cdz`, `poisson_ratio`, `hub_clearance_m` and over a missing `modular_conversion` block; expects `ValueError` naming `modular_conversion.<field>`. Fails on main because the spec block is ignored and module constants apply. Passes after step 3.
6. `test_conversion_inputs_reach_line_types_and_end_a`: identity oracle with distinct, exactly representable synthetic values (for example Cdn 1.5 and 2.5, Cdz 0.0625, Poisson 0.25, hub clearance 2.5 m, depth 100 m). Asserts each coated line type carries Cdn 1.5, each kitted type Cdn 2.5, every Homogeneous type Cdz 0.0625 and PoissonRatio 0.25, the connector `Cd` axial term 0.0625, and End A z equal to -(100 - 2.5) = -97.5 m. Fails on main because the constants 2.4, 3.6, 0.008, 0.293 and 5.0 are emitted. Passes after steps 4 and 5.
7. `test_module_carries_no_conversion_constants`: asserts the module has no attribute `_CDN_COATED`, `_CDN_KITTED`, `_CDZ`, `_POISSON` or `_HUB_CLEARANCE_M`. Fails on main (`:52-60`). Passes after step 1.

Guard (expected to pass on main and after the change):

8. `test_seabed_shear_follows_caller_value` in the same file: a supplied shear of 25 is emitted unchanged.

Updated existing tests (green after the fixture steps, not red-first):

- `test_jumper_modular_spec.py` existing four tests: green after step 12.
- `test_gom_tieback_jumper_pipeline.py::test_line_type_properties_traceable_to_jumper_lift`: green after step 13.
- `test_gom_tieback_jumper_pipeline.py` parametrized tests and `test_jumper_config_propagation.py::TestModularSpecConnectorConsistency::test_connector_rows_and_mass_follow_override` (`:257-282`): green after step 9.
- `test_jumper_input.py::test_retained_input_matches_source` (`:105-120`) and `::test_generation_and_validation_without_solver` (`:20-73`): green after steps 9 and 10.
- `tests/orcaflex/test_model_default_tokens.py::test_model_changes_preserve_parsed_base_values` (`:321-328`): green after step 11.

Verification command: `uv run pytest tests/solvers/orcaflex/modular_generator/test_jumper_modular_spec.py tests/solvers/orcaflex/modular_generator/test_gom_tieback_jumper_pipeline.py tests/solvers/orcaflex/modular_generator/test_jumper_input.py tests/marine_ops/installation/ tests/orcaflex/test_model_default_tokens.py -q`. No OrcFxAPI import or licence is required.

## Acceptance criteria

- `build_modular_spec` raises `ValueError` naming the path when water depth, water density, seabed normal stiffness or any of the five `modular_conversion` fields is absent.
- No numeric default remains for those eight values in `jumper_to_modular_spec.py`; seabed shear is 0.0 unless supplied.
- Both committed domain specifications carry the `modular_conversion` block with a comment marking the values as caller-supplied project inputs without a cited source.
- Regenerated retained models differ from main only in `SeabedShearStiffness` (1000.0 to 0.0), confirmed by YAML value comparison.
- The seven red tests above fail on ce89ccd5 and pass after the change; the listed existing tests pass.

## Out of scope and still blocked

- `_CAN = 1.0` (`:55`), steel density 7.85 and modulus 212e6 kPa (`:117-118`), the connector OD 1.8 m / ID 1.5 m, bending stiffness, axial stiffness, GJ and normal Cd 1.2 (`:151-160`), and the connector defaults in `build_line_types` (`:91-92`) are outside the ruling and remain literals. They are listed for a basis ruling in #4644.
- Wave period default 8 s and other metocean defaults (`:319-329`) and the uniform 0.5 m segment length (`:240`) are outside the ruling.
- `JumperInstallationSpec` still defaults water density to 1.025 (`jumper_installation_schema.py:65-67`); that schema is not on the conversion path and is outside this change.
- The M-profile orientation (`:17-22`) remains an assumption pending GA verification (#480, #481); the PLET-PLEM geometry still mirrors MF-PLET.
- A second water density, `jumper_lift.py:36` `SEAWATER_DENSITY_KG_M3 = 1025.0`, still sizes the smeared coatings (`:282-286`, `:320`); it is tracked with the other remaining literals in #4644.
- Historical corpus reports under `docs/reports/` that record digests of the retained models are records of earlier runs and will not be regenerated.

## Risks

- A caller outside this repository that relied on the defaults will now receive `ValueError`. This is the intended fail-closed behaviour; the error text names the missing path.
- Changing shear from 1000 to 0 changes seabed lateral restraint in both retained models. No solver result is retained, so no analysis result is invalidated, but any downstream comparison against earlier generated models will show the difference.
- If regeneration changes any value other than shear (for example through float formatting), the implementation will stop and report the difference rather than repinning fingerprints.

Generated with Claude Code
