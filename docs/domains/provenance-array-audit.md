# NumPy provenance-container audit

## Summary

The bounded audit for issue #2313 identifies retained numerical data beside
source identities and derived quantities. `AccelerogramRecord` now snapshots
its sample bytes, isolates public array headers, and reconstructs snapshots
after copy or pickle. Mesh results distinguish missing measurements from
recorded values even inside nested arrays. The inventory lists the checks
and remaining gaps for each container.

## Revision history

| Revision | Date | What changed and why |
|---|---|---|
| Initial | 2026-10-19 | Inventory provenance-bearing numerical containers and protect accelerogram samples from mutation beside a retained source digest. |
| Update | 2026-10-25 | Reject ndarray subclasses before coercion, restore array-aware record equality, and retain snapshot bytes and metadata without a mutable array header. |
| Update | 2026-12-24 | Give the validation cache and `data_hash` an exact identity for NumPy values and stop cached results being shared with callers. |
| Update | 2026-12-24 | Give pandas values in the validation cache key and `data_hash` the same exact identity. |
| Update | 2026-12-24 | `RangeValidator` reports a breach of a single set limit instead of raising a pydantic error, refuses non-finite or non-real limits, and fails NaN, boolean, masked, complex, text and time values instead of passing them. Limits keep their exact int, Decimal or Fraction value, and integer, object and float data (including an `np.longdouble` wider than float64) are compared exactly, so a breach finer than one float step (2**53 + 1 against 2**53) is reported. |
| Update | 2026-12-24 | Categorical category sets and order are part of the validation-cache key and `data_hash`; non-categorical digests are unchanged. |
| Update | 2026-12-24 | `KinematicResult` keeps private copies of its time series, summary and processing chain and returns a fresh copy on each read. Its constructor refuses a summary that differs from the record's, record columns that differ from the record's samples, and a column that is not of integer or float dtype or holds NaN or an infinity, so a NaN record no longer integrates into NaN velocity and displacement. |
| Update | 2026-12-31 | `Quantity` and `HydrostaticsResult` compare array masks and stored values separately. `HydrostaticsResult` requires a `Quantity` for each result item. |

## Boundary and method

Discovery searched `src/digitalmodel` Python source for provenance identities
(`source_digest`, `source_sha256`, `input_hash`, `data_hash`, `source_hash`,
`sha256`) and array/reconstruction paths (`ndarray`, `frombuffer`, `setflags`,
`__reduce__`, `__setstate__`). Candidate definitions and consumers were read
without importing solver integrations. This lexical search can miss dynamic
storage, differently named identities and nested arrays in arbitrary metadata.

For `AccelerogramRecord`, the acceptance boundary is ordinary constructor and dataclass APIs, public
array reads and base chains, shallow/deep copy, current pickle protocols, and
legacy default dictionary-state reconstruction. Deliberate access to a record's
raw `__dict__` or `object.__setattr__` is outside this boundary. Explicit array
copies and derived outputs may be writable because they do not retain aliases
to the stored samples. Object-reference arrays are refused rather than encoded
as raw pointer bytes. Masked arrays and other ndarray subclasses are rejected
before coercion so that masks or subclass semantics cannot silently disappear.
Plain ndarray inputs and ordinary numerical sequences remain supported.

Retained samples are represented by tuples of immutable bytes, dtype and shape
metadata. Public reads require this byte-backed snapshot representation; a raw
array inserted without initialization is rejected before a header is created.
This check does not qualify arbitrary dictionary-state tampering. Equality uses
an identity fast path, array-aware sample comparisons and all three scalar
metadata fields; distinct record classes defer to the other operand.

## Inventory

Paths in this table are relative to `src/digitalmodel/`.

| Container and location | Retained data and identity | Public and reconstruction paths | Disposition |
|---|---|---|---|
| `AccelerogramRecord`, `seismic/readers/ascii.py` | Time and acceleration arrays; file-byte `source_digest`; sample count, time step and peak acceleration depend on the arrays. | Dataclass fields, caller arrays, `acceleration_g`, copy/deepcopy, pickle and default dictionary state. | Implemented and regression tested in the three slices below. |
| `KinematicResult`, `seismic/response_spectrum/calculations.py` | Record, DataFrame, summary and processing-chain dictionaries; the nested record carries the source digest. | Public mutable fields; default copy/pickle; summary is computed separately from the DataFrame. | Implemented: the time series, summary and chain are private copies and every read returns a fresh copy; the constructor checks that the summary equals the one computed from the record, that `time_s` and `acceleration_m_s2` equal the record's samples, and that all six columns are of integer or float dtype with finite values. Both frame axes have independent storage on input and read. Processing arrays compare by value. Copy, deepcopy and pickle, including legacy dictionary state, rebuild through the constructor. Regressions: `tests/seismic/test_kinematic_result_integrity.py`. The derived columns (velocity, displacement) are not recomputed by the constructor. |
| `TriMesh`, `naval_architecture/mesh_validation.py` | Canonical vertices/faces, cached source digest and scale. | Existing immutable byte backing, public ndarray views and `__setstate__`. | Existing protection inspected; additional mutation qualification NOT_EVALUATED here. |
| `ClippedMesh`, `naval_architecture/mesh_clipping.py` | Vertices, faces, cap tags, waterline and plane arrays; derived face areas. | Existing snapshot initialization, defensive public views and constructor reduction. | Existing protection inspected; additional mutation qualification NOT_EVALUATED here. |
| `Quantity` and `HydrostaticsResult`, `naval_architecture/mesh_results.py` | Array-valued quantities beside `input_hash`, quantity and conventions mappings. | Existing snapshot/deepcopy reads and constructor reduction. | `HydrostaticsResult` requires a mapping from text keys to `Quantity` objects, a text `input_hash` and a conventions mapping. Equality checks every field, including nested lists, tuples and mappings. See the mesh checks below and `tests/naval_architecture/test_mesh_result_identity.py`. |
| `DataProvenance` and `TransformationRecord`, `infrastructure/core/provenance.py` and `infrastructure/persistence/provenance.py` | Source hashes and arbitrary metadata/parameters that can contain arrays; no typed retained sample field. | Mutable dictionaries, serialization helpers, default copy/pickle. `compute_hash` hashes ndarray bytes without shape/dtype. | NOT_EVALUATED: define metadata ownership and hash-schema compatibility before changing identity. |
| `ValidationResult` / `ValidationIssue`, `infrastructure/validation/pipeline.py` | Cached data hash, arbitrary issue values and mutable summaries; values can contain arrays. | Pydantic fields and validation-cache references. | Cache key and `data_hash` identify NumPy values by dtype, shape, mask and byte digest instead of rounded, elided `str()` text; the key includes validator settings; the cache stores and returns private copies. pandas `Series`, `DataFrame` and `Index` values are identified by dtype, names, index and the same array identity of their values instead of rounded, row-elided `str()` text; a DataFrame encodes its index once and each column as dtype and values. Dict items in object data (tuple, NumPy or mixed int/str keys, for example `Series.to_dict()` of a MultiIndex Series) are encoded as key-sorted `[key, value]` identity pairs, so they no longer raise. Regressions: `tests/infrastructure/validation/test_cache_identity.py` and `test_cache_identity_pandas.py`. A categorical dtype in a `Series`, `DataFrame` column or `CategoricalIndex` is identified by its categories and `ordered` flag, not only by the text "category", and a bare `pd.Categorical` by that dtype and its codes; regressions in `test_cache_identity_categorical.py`. `RangeValidator` limits and values are checked with `digitalmodel.common.validate`, and compared with the exact limit values; regressions in `test_range_validator_domain.py`. |
| `RaoRegistry`, `hydrodynamics/hull_library/rao_registry.py` | Persistent JSON lists, reference metadata and content digest in filenames. | Registration serializes incoming arrays with `tolist`; loading verifies content then returns a fresh parsed payload. | No typed ndarray field retained by this registry. Persistent identity and mutable parsed payloads need a separate contract; copy/pickle NOT_EVALUATED. |
| `TableSet`, `subsea/on_bottom_stability/e305_tables.py` | Tuple axes and table values beside `source_sha256` and citation metadata. | Frozen dataclasses and tuple values; no retained ndarray. | NumPy backing/header defect is inapplicable to the numerical tuples. Citation metadata ownership and copy/pickle NOT_EVALUATED. |

## Implemented slices and independent oracles

### Mesh results

`Quantity` refuses a masked array as its direct value. Arrays nested in
containers or result conventions retain their masks. Equality checks dtype,
shape and mask before comparing all stored values, including those under
matching masks. In conventions, these checks also apply to arrays stored in
object cells. Equality compares structured arrays containing object references
field by field, including nested fields. An unmasked array matches an otherwise
identical array with an all-false mask. A missing entry cannot match a recorded
value.

Pass a reference result as a value in the conventions mapping, for example
`conventions={"reference": result}`. The constructor rejects `conventions=result`
because copying the result as a dictionary would discard its input hash and
conventions. A nested result compares its quantities, input hash and conventions,
including their masks. A plain mapping of the same quantities does not match it.

For quantity values, equality checks recorded measurements with
`digitalmodel.common.validate.finite` and `finite_values`. Invalid readings,
including NaN, compare unequal. Comparison uses the original values to retain
integer precision. Matching absent fields (`None`), dates and times compare
as metadata. The constructor still accepts absent values for uncomputed results.

### Accelerogram records

1. Snapshot constructor inputs into immutable byte backing. Caller aliases,
   noncontiguous views, direct writes and write-flag restoration through every
   public ndarray base cannot alter retained samples.
2. Return fresh ndarray headers over those bytes. Public shape, dtype and stride
   edits, including edits through base chains, do not change future reads or
   derived quantities. Array reads share immutable bytes without copying them.
3. Reconstruct through the constructor for copy/deepcopy and pickle; normalize
   legacy dictionary state on load. Preserve dataclass `replace` and `asdict`
   behavior and independent writable derived arrays.

`tests/seismic/test_record_integrity.py` writes a synthetic SI record. Its
docstring gives the independent hand calculation: four samples, adjacent times
differing by 0.5 s, and the largest acceleration magnitude equal to 2 m/s².
Array values, dtype, sample count, time step, peak acceleration, units and the
digest of the literal file bytes are checked after mutation attempts and
reconstruction. Exact equality is used; no physical acceptance tolerance or
engineering coefficient is introduced. Existing unit-conversion constants and
reader validation limits are unchanged.

The focused reader, baseline and integrity suite passes 57 tests with NumPy
1.26.4, compared with 32 before this update. The 25 added cases include 21
failures reproduced before implementation and four compatibility checks.
The integrity module now contains 50 cases. Both sample fields are exercised
for masked and subclass inputs, unsnapshotted state and retained header edits.
Equality is checked for reflexivity, independent snapshots, every field change
and distinct operand classes. This qualification does not cover the entire
response-spectrum workflow or the other containers in the inventory.

The digest still identifies source file bytes. Direct construction or
`dataclasses.replace` can intentionally pair new samples with an existing
digest; neither operation authenticates those samples. The fix prevents later
mutation of the accepted snapshot and does not certify input provenance.

## Sources

- [NumPy ndarray.flags reference, Notes](https://numpy.org/doc/stable/reference/generated/numpy.ndarray.flags.html),
  accessed 2026-10-19: WRITEABLE restoration depends on ultimate buffer ownership.
- [NumPy ndarray reference, buffer parameter and Notes](https://numpy.org/doc/stable/reference/generated/numpy.ndarray.html),
  accessed 2026-10-19: new array headers can use existing buffer storage.
- [Python pickle reference, pickling class instances and reduction protocol](https://docs.python.org/3/library/pickle.html#pickling-class-instances),
  accessed 2026-10-19: default restoration bypasses initialization; reduction and
  state hooks control reconstruction, and copy uses the same protocol.
- Repository implementation context: `naval_architecture/mesh_geometry.py`,
  `_read_only`, and the snapshot/reconstruction methods inventoried above.

## Later slices

Retain subclass semantics explicitly or reject the input before coercion when
extending another provenance-bearing numerical container; a writable-flag test
alone cannot detect mask loss or mutable header aliases.

Establish a versioned shape/dtype-aware identity
contract before changing generic ndarray hashing. Requalify existing mesh
containers and nested metadata separately; their static inventory entries do
not claim complete mutation coverage.
