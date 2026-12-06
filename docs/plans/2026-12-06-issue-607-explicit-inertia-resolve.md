# Plan for #607: explicit inertia by default in `diffraction resolve`

> Status: draft for adversarial review
> Complexity: T2
> Issue: https://github.com/vamseeachanta/digitalmodel/issues/607
> Basis: engineering-basis ruling recorded 6 Dec 2026 (item 6)

## Scope and basis

The ruling selects option (a):

- Explicit inertia (mass, centre of gravity, radii of gyration) is required by default.
- Estimation becomes an explicit opt-in.
- Estimated values are labelled "uncited estimate" in the output until a source and applicability range are cited.
- The coefficients `KXX_COEFF`, `KYY_COEFF` and `KZZ_COEFF` stay reachable only behind the opt-in.

The plan applies this to the `diffraction resolve` command and to the library function it wraps (`resolver.resolve`), so the default holds whichever way it is called. It also adds the CLI inputs needed to supply inertia, because the command cannot accept them today. It supersedes the `mesh-to-spec` design in `docs/plans/2026-05-15-issue-607-orcawave-given-mesh-cli.md`, which was not built.

## Current state on main (verified at ce89ccd5)

- `src/digitalmodel/hydrodynamics/diffraction/cli.py:588-610`: `resolve` options are `--outcome`, `--mesh`, `--water-depth`, `--out`, `--loa`, `--beam`, `--draft`, `--displacement`, `--hull-id` and `--inertia-mode`. There is no option for mass, centre of gravity or radii of gyration. The tutorial states this at `docs/domains/diffraction/tutorials/mesh-to-spec.md:85-86`.
- `cli.py:605-609`: `--inertia-mode` defaults to `free_floating`. This is the schema mode (`input_schemas.py:201-208`), not a switch between explicit and estimated inertia.
- `cli.py:623`: the help text is one line, "Resolve sparse inputs into a complete DiffractionSpec YAML.", and names no minimum physical inputs.
- `cli.py:672-681`: assumptions are printed with source and confidence only; no estimate label.
- `src/digitalmodel/hydrodynamics/diffraction/resolver.py:157-165`: `ResolverInputs` has no field that controls estimation. Pydantic ignores unknown keys here, so a stray `estimate_inertia` key is dropped silently.
- `resolver.py:424-534` (`_resolve_inertia`) fills every missing inertia value without asking:
  - mass from the hull lookup or `estimate_mass_from_dimensions` (`:444-462`, `:545-619`);
  - centre of gravity from `estimate_cog_from_dimensions` (`:463-476`);
  - radii of gyration from `estimate_radii_of_gyration_from_dimensions` (`:477-490`);
  - a diagonal inertia tensor from the same radii in `explicit` mode (`:491-521`).
  When dimensions are absent it first derives them from the mesh bounding box (`:439-442`).
- `resolver.py:522-532`: `cog_z` is derived from the centre of gravity. When the centre of gravity was supplied, this is a derivation, not an estimate.
- `src/digitalmodel/hydrodynamics/diffraction/parametric_spec_generator.py:58-61`: `KXX_COEFF = 0.34`, `KYY_COEFF = 0.25`, `KZZ_COEFF = 0.26`, described only as "standard naval architecture empirical coefficients" (`:206`). `estimate_mass_from_dimensions` falls back to a block coefficient of 0.65 (`:182`). No source or applicability range is recorded for any of them.
- Callers of `resolve` / `ResolverInputs`:
  - `cli.py:657-666`;
  - `src/digitalmodel/hydrodynamics/diffraction/spec_author.py:339-345` (`intent_to_resolver_inputs`; `AuthoredIntent` carries no mass, centre of gravity or radii fields, `:84-118`);
  - the package docstring example at `src/digitalmodel/hydrodynamics/diffraction/__init__.py:18-25`;
  - tests in `tests/hydrodynamics/diffraction/test_resolver.py`, `test_resolve_cli.py`, `test_mesh_to_spec_example.py` and `test_spec_author.py`.
- Other estimator callers outside `resolve`: `parametric_spec_generator.py:285-287` (`generate_diffraction_spec`, used at `:385` and `:461`).
- `tests/hydrodynamics/diffraction/test_resolve_cli.py:13-50` asserts that `resolve` with only mesh and water depth exits 0 and writes a spec. This is the behaviour the ruling removes.
- `tests/hydrodynamics/diffraction/test_mesh_to_spec_example.py:81-86` and `:101` assert that mass, centre of gravity, radii and `cog_z` are ledgered as `[estimated_from_data, medium]`.

## Proposed change

1. **Opt-in field** (`resolver.py:157-165`): add `estimate_inertia: bool = False` to `ResolverInputs`.
2. **Explicit-inertia requirement** (`resolver.py:437-442`, before dimension derivation). A new helper `_missing_explicit_inertia(inertia) -> list[str]` will return the missing names among:
   - `vessel.inertia.mass`;
   - `vessel.inertia.centre_of_gravity`;
   - `vessel.inertia.radii_of_gyration` in `free_floating` mode, or `radii_of_gyration` or `inertia_tensor` in `explicit` mode.
   When the list is non-empty and `estimate_inertia` is false, `_resolve_inertia` will raise a new `MissingInertiaError(ValueError)` that names each missing field. The message will state that the values cannot be inferred from the mesh and that estimation needs `estimate_inertia=True` (CLI `--estimate-inertia`). With the requirement met, no estimator, hull lookup or mesh dimension derivation will run.
3. **Labelling under the opt-in** (`resolver.py:444-521`). When `estimate_inertia` is true, every inertia value filled by the resolver will be labelled:
   - The ledger record `basis` will be prefixed `"uncited estimate: "`, and `reference` will read `"uncited estimate (<function or hull id>)"`.
   - `cog_z` (`:522-532`) will carry the same label only when the centre of gravity was itself estimated.
   - The resolved spec will get `metadata.tags` entry `"uncited-estimate:vessel.inertia"`, so the label travels with the YAML.
   - The ledger `source` and `confidence` values will be left unchanged, so the label is added without changing provenance semantics (see Risks).
4. **CLI inputs** (`cli.py:588-610`):
   - `--mass` (kg, float);
   - `--cog X Y Z` (m, `nargs=3`);
   - `--radii-of-gyration KXX KYY KZZ` (m, `nargs=3`);
   - `--estimate-inertia` (flag, default off).
   Supplied values will be passed as `partial_spec={"vessel": {"inertia": {...}}}`, so they are treated as user-supplied and are not ledgered. `estimate_inertia` will be passed through at `cli.py:659-665`.
5. **CLI output and help**:
   - The `resolve` docstring (`cli.py:623`) will list the minimum physical inputs that cannot be inferred from a mesh (mass, centre of gravity, radii of gyration, water depth). It will state that `--estimate-inertia` produces an uncited estimate.
   - When the resolved spec carries the uncited-estimate tag, the command will print `[UNCITED ESTIMATE] vessel inertia is estimated from principal dimensions; no source or applicability range is cited.` before the assumptions list (`cli.py:672`).
   - A `MissingInertiaError` will use the existing `[ERROR]` exit-1 path (`cli.py:682-684`), and no output file will be written.
6. **Coefficients stay behind the opt-in**: `estimate_radii_of_gyration_from_dimensions` and the `KXX/KYY/KZZ` constants will be reached from `resolve` only when `estimate_inertia` is true. A comment at `parametric_spec_generator.py:58` will record "no source; reachable from resolve only under estimate_inertia". The constants and functions themselves will not change.
7. **Other callers**:
   - `spec_author.author_spec` (`spec_author.py:492`, the user-facing entry point that calls `intent_to_resolver_inputs` at `:519`) will gain `estimate_inertia: bool = False` and pass it through `intent_to_resolver_inputs` (`:339-345`) to the resolver. Because `AuthoredIntent` has no inertia fields, the authoring path will raise `MissingInertiaError` unless the caller opts in. With the opt-in, it will append the open question "Inertia is an uncited estimate; supply mass, centre of gravity and radii of gyration." The authoring CLI and the `examples/workflows/spec-authoring-llm/README.md` call will expose the same opt-in. Estimation is never switched on by the authoring path itself.
   - The package docstring example (`__init__.py:18-25`) will show explicit inertia through `partial_spec`.
8. **Tutorial** (`docs/domains/diffraction/tutorials/mesh-to-spec.md:53-57`, `:65-86`). The documented command will add `--mass 82000 --cog 5 0 -1 --radii-of-gyration 1.291 2.944 3.109`. The radii will be shown as the closed-form radii of a uniform solid box of 10 m x 4 m x 2 m (k = sqrt((a^2 + b^2)/12)), labelled as synthetic demonstration inputs, not vessel properties. The paragraphs at `:75-86` will be rewritten for the new default and the opt-in.

## Tests, red then green

| Test (file) | Red on main because | Green after |
| --- | --- | --- |
| `test_resolve_cli_without_inertia_fails_and_names_inputs` (`tests/hydrodynamics/diffraction/test_resolve_cli.py`) | `resolve` with mesh and water depth only exits 0 and writes the spec (same call as `:30-46`). | Exit 1; no output file; output names `--mass`, `--cog`, `--radii-of-gyration` and `--estimate-inertia`. |
| `test_resolve_cli_explicit_inertia_writes_spec_without_estimates` (same file) | `--mass`, `--cog` and `--radii-of-gyration` do not exist; Click exits 2. | Exit 0; the spec inertia equals the inputs; no ledger row for mass, centre of gravity or radii; no uncited-estimate tag. |
| `test_resolve_cli_estimate_inertia_labels_uncited_estimate` (same file) | `--estimate-inertia` does not exist; Click exits 2. | Exit 0; output contains `[UNCITED ESTIMATE]` and each inertia row contains `uncited estimate`; spec `metadata.tags` contains `uncited-estimate:vessel.inertia`. |
| `test_resolve_help_lists_minimum_physical_inputs` (same file) | `resolve --help` does not mention mass, centre of gravity or radii of gyration. | Help names all three, plus water depth, and the opt-in. |
| `test_resolve_without_inertia_raises_by_default` (`tests/hydrodynamics/diffraction/test_resolver.py`) | `resolve(ResolverInputs(mesh_file=..., water_depth=50.0))` returns a spec. | Raises `MissingInertiaError` naming the three fields. |
| `test_partial_inertia_does_not_fill_the_rest` (same file) | A partial spec with mass only gets centre of gravity and radii estimated. | Raises naming `centre_of_gravity` and `radii_of_gyration`. |
| `test_author_spec_requires_inertia_opt_in` (`tests/hydrodynamics/diffraction/test_spec_author.py`) | `author_spec` resolves with estimated inertia and no opt-in. | Without `estimate_inertia=True`, `author_spec` raises `MissingInertiaError`; with it, the uncited-estimate open question is present. |
| `test_estimate_inertia_opt_in_labels_records` (same file) | `estimate_inertia=True` is ignored as an unknown key, so the ledger basis lacks `uncited estimate` and the spec has no tag. | Every inertia ledger record and the spec tag carry the label. |
| `test_gyration_coefficients_unreachable_without_opt_in` (same file) | With `estimate_radii_of_gyration_from_dimensions` monkeypatched to raise `AssertionError`, a resolve without inertia calls it and raises `AssertionError`. | Raises `MissingInertiaError` before any estimator; with explicit inertia, no estimator is called. |

Existing tests to update in the same change:

- `test_resolve_cli.py:13-50`: add `--estimate-inertia` so the test keeps covering the printed assumptions.
- `test_resolver.py`: add `estimate_inertia=True` to the tests that exercise the estimators and to the outcome tests that pass no inertia, at `:127`, `:142`, `:183`, `:239`, `:297`, `:317`, `:349`, `:378`, `:429`, `:458`, `:473`, `:486`, `:497` and `:509`. The detailed-spec test at `:160` stays unchanged and still asserts an empty ledger.
- `test_mesh_to_spec_example.py:72-111`: the estimated set at `:81-86` will shrink to `{"vessel.inertia.cog_z"}` because the tutorial supplies inertia explicitly, and `:62-68` will add assertions for the supplied radii.
- `test_spec_author.py`: assertions on open questions will include the new uncited-estimate question where the authored spec is resolved (`:169-216`, `:256-280`). The exact assertions affected will be confirmed during implementation.

## Acceptance criteria

- `diffraction resolve` without mass, centre of gravity and radii of gyration exits non-zero, writes nothing, and names the missing inputs and the opt-in flag.
- With the three inputs supplied, the spec carries them unchanged and no inertia estimate is generated.
- With `--estimate-inertia`, the spec is written, every estimated inertia value is labelled `uncited estimate` in the CLI output and the ledger, and the YAML carries the `uncited-estimate:vessel.inertia` tag.
- `KXX_COEFF`, `KYY_COEFF`, `KZZ_COEFF` and the 0.65 block coefficient are not evaluated by `resolve` unless `estimate_inertia` is true.
- `resolve --help` states the minimum physical inputs that cannot be inferred from the mesh (issue acceptance item 5).
- The documented tutorial command runs offline and its test passes.

## Out of scope and still blocked

- A cited source and applicability range (hull type, loading condition) for the gyration coefficients and the 0.65 block coefficient. Until one is held, the label stays.
- `parametric_spec_generator.generate_diffraction_spec` (`:285-287`) still estimates mass, centre of gravity and radii when no override is given. Making that path follow the same default is a separate change, tracked in #4645. It is not reached from `diffraction resolve`.
- New `AuthoredIntent` inertia fields, so an authored intent could carry explicit inertia. Follow-up; until then the authoring path requires the explicit opt-in.
- An `--inertia-tensor` CLI input for `explicit` mode. The library accepts a tensor through `partial_spec`; the CLI exposes radii only.
- Issue acceptance items on frequency and heading options and on dry-run packaging. These are covered by existing commands and are not part of this ruling.

## Risks

- Behaviour change for library users: any caller of `resolve` that relied on silent estimation will now get `MissingInertiaError`. All in-repo callers are listed above. Out-of-repo callers will need `estimate_inertia=True` or explicit inertia.
- Ledger confidence for uncited estimates stays `medium` (or `high` for close hull-lookup matches, `resolver.py:569-573`). A reviewer may require `low` for any uncited estimate. That change would also need updates to `test_resolver.py:203` and `test_mesh_to_spec_example.py:101`.
- `--displacement` is not accepted as an explicit mass. For a freely floating body mass equals displaced mass, but the ruling names mass explicitly. Accepting the identity can be decided at review.
- The tutorial radii are closed-form values for a uniform solid box. They are synthetic and must not be presented as vessel properties; the tutorial text will say so.

Generated with Claude Code
