# Hosted execution contracts

The opt-in `digitalmodel.workflows.hosted_execution` module provides resource,
destination and executable checks for new hosted executors. Existing executors
remain unchanged; adoption requires the follow-up work below. No engineering
solution or licensed solver result is produced by these infrastructure checks.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-10-19 | Add reusable execution contracts to address pathname replacement, scalar coercion and nested checkout boundaries. |
| 1 | 2026-10-19 | Enforce iterator ceilings and bounded requests, clarify executable memory-file failures, and skip incompatible utility aliases in tests. |
| 2 | 2026-10-24 | Preserve working-directory permission errors and retry memory-file creation without an unsupported executable flag for older kernels. |
| 3 | 2026-12-24 | Classify the issue 3040 adapters and make the OrcaFlex batch worker count strict. |
| 4 | 2026-12-24 | Add `require_hosted_enrollment`, the hosted refusal check for the classified adapters. |
| 5 | 2026-12-24 | Make the CalculiX thread count and MYSTRAN timeout strict, checked before launch or output removal. |
| 6 | 2026-12-24 | Launch CalculiX by absolute path with only `OMP_NUM_THREADS` in its environment. |
| 7 | 2026-12-24 | Remove MYSTRAN stale outputs with `lstat` and descriptor-relative unlink, checking every slot first. |

## Inputs, method and guarantees

- `resource_count(value, name=..., ceilings=...)` accepts positive built-in
  integers only, including each ceiling. The invariant is
  `0 < value <= min(ceilings)` when ceilings are supplied; an empty ceiling set
  checks positivity only. This is the policy in
  [issue 1596](https://github.com/vamseeachanta/digitalmodel/issues/1596), not an
  engineering acceptance limit. Booleans, numeric strings and floats are refused.
- `result_locator(value)` accepts slash-separated ASCII identifiers starting
  with an alphanumeric character. No normalization can hide a traversal,
  absolute path, drive prefix, control character or empty component. Locators
  identify results relative to the operator-provided root; they are not host paths.
- `destination_fd(root, locator)` walks every existing component from filesystem
  root through the effective destination with `dir_fd`, `O_DIRECTORY` and
  `O_NOFOLLOW`. A `.git` object of any kind (including a linked-worktree file or
  dangling link) rejects the ancestry. The root and effective destination must
  already exist. No directory is created during validation. The returned
  descriptor stays open for descriptor-relative operations inside the context.
- `witnessed_argv(argv, executable_digests)` copies each declared executable to
  an anonymous memory file, seals it against writes/resizing, then checks its
  SHA-256 against the caller-supplied digest. Every declared executable position
  becomes an inherited descriptor locator. Position zero is mandatory. The
  kernel launches that sealed snapshot rather than reopening its source pathname.
  Source replacement and in-place modification cannot change the snapshot.
- `validated_launch(...)` checks resource counts, destination ancestry and all
  executable digests before invoking the mutation callback. Its callback receives
  `(destination_fd, count, relative_locator, witnessed_plan)`. `validated_request`
  provides the corresponding count/destination contract without launching tools.
  Both require at least one ceiling, including when ceilings are supplied as an
  iterator; an empty iterable is rejected before destination access or mutation.
- `run_witnessed(plan, timeout=..., cwd_fd=...)` executes only while the witness
  context remains open, with an empty environment, captured output and optional
  descriptor-bound working directory. The required positive finite timeout
  bounds the direct child only. A nonzero exit is returned, not converted into
  success. The caller is responsible for process-tree containment and bounded log
  retention. Permission denial attributed to the executable raises
  `NotImplementedError` with a runtime or kernel policy diagnostic. Other
  permission errors, including working-directory access failures, are preserved.

## Worked example: resource request

Inputs are synthetic: requested ranks `2`, visible capacity `4`, dispatcher
capacity `3`. Hand calculation: `min(4, 3) = 3`; `0 < 2 <= 3`, so the answer is
`2`. Changing the request to `4` gives `4 > 3`, so it is rejected. The values
are illustrative inputs, not recommended hardware settings.

```python
from digitalmodel.workflows.hosted_execution import resource_count, result_locator

assert resource_count(2, name="ranks", ceilings=(4, 3)) == 2
assert result_locator("batch/case/result.json") == "batch/case/result.json"
```

A caller with a precreated destination and independently approved executable
SHA-256 can compose validation and execution as follows. All paths and capacities
are supplied by the operator; no executable is discovered automatically.

```python
from digitalmodel.workflows.hosted_execution import validated_launch, run_witnessed


def execute(root, namespace, ranks, capacities, executable, approved_digest, timeout):
    def after_validation(destination, count, locator, plan):
        result = run_witnessed(plan, timeout=timeout, cwd_fd=destination)
        return {"locator": locator, "returncode": result.returncode}

    return validated_launch(
        root, namespace, ranks, capacities, [executable],
        {0: approved_digest}, after_validation,
    )
```

For a local launcher with a nested executable in a later argument, the caller
must supply the digest for that argument index as well. The contract tests use
public utility binaries and show a launcher actually executing the nested sealed
binary. No licensed executable is imported, queried or started by the tests.

## Trust boundary and limitations

Linux, procfs descriptor access, Python `os.memfd_create` and file sealing support
are required. Unsupported platforms or runtimes fail closed; no weaker pathname
fallback is provided. Only ELF executables are accepted; scripts would add an
unwitnessed interpreter. Copying must match the approved digest, even if the
source is modified during the copy.
When the runtime defines `MFD_EXEC`, snapshots request it explicitly. If creation
returns `EINVAL`, creation is retried once without that flag for older kernels.
Other errors and a failed retry propagate. Without `MFD_EXEC`, execution remains
subject to the kernel's default memory-file execution policy. Both paths retain
the same sealing and digest checks; no pathname execution fallback is used.

The caller must identify **every** nested executable position and use a local
launcher that preserves these inherited descriptors. Remote MPI, launchers that
close descriptors and Windows/API workers are **NOT_EVALUATED** by this module.
Executable-relative resource discovery may differ for memory-backed binaries.
The OS, dynamic loader, shared libraries and Python caller are trusted. An empty
child environment removes inherited loader overrides, but is not an OS sandbox.

The operator must exclusively control the destination directory tree throughout
validation and use. Descriptor-relative opens prevent symlink substitution from
redirecting an operation. They do not prevent a privileged actor or another writer
from reparenting an already-open directory or adding a Git marker after the check.
No claim of atomic filesystem-policy enforcement against such an actor is made.
The callback must use the descriptor, perform its workflow-specific pure checks
before mutation, and serialize only validated relative locators. Raw OS errors,
subprocess arguments and tool output are internal diagnostics; the caller must
sanitize them before external publication. Callback failures are not rolled back.

## Adoption inventory

A source search of `src/digitalmodel/{solvers,workflows,hydrodynamics}` for
subprocess launches and hosted/root configuration identifies these adoption
candidates. Source presence does not establish deployment or runtime coverage.

| Execution path | Current gap | Separately planned adoption |
| --- | --- | --- |
| OpenFOAM batch configuration, layout and execution | Scalar coercion, pathname hash witnesses, namespace ancestry, mutation order and external locators need migration | [3039](https://github.com/vamseeachanta/digitalmodel/issues/3039) |
| OrcaFlex batch and reproduction workflows | API worker resources/results and interpreter/DLL identity need a platform-specific contract | [3040](https://github.com/vamseeachanta/digitalmodel/issues/3040) |
| CalculiX, MYSTRAN, BEMRosetta, AQWA and OrcaWave subprocess adapters | Direct subprocess execution needs assessment before hosted enrollment | [3040](https://github.com/vamseeachanta/digitalmodel/issues/3040) |
| OpenFOAM runner, mesh preparation, smoke and warm-start helpers; solver benchmark and probe utilities | Auxiliary launches need caller/interface inventory during adoption | [3039](https://github.com/vamseeachanta/digitalmodel/issues/3039), [3040](https://github.com/vamseeachanta/digitalmodel/issues/3040) |

No host setup, queue work, solver execution or automatic migration is included.

### Adapter classification (issue 3040)

Classification is from source reading only; no adapter is enrolled for hosted
execution. Every adapter listed is **NOT_ENROLLED** until its column-four
contract exists, and a hosted caller must refuse it.

| Adapter | Execution mechanism | Trust boundary today | Fail-closed contract required before enrollment |
| --- | --- | --- | --- |
| `workflows/orcaflex_run_batch.py` | In-process OrcFxAPI solves in a process pool (`OrcaFlexParallelAnalysis`) | Windows API worker; outputs written by pathname under `work_dir/sims` | Worker count is strict (done, below). Result paths need `destination_fd` and relative locators; Windows DLL identity needs non-Linux evidence |
| `workflows/orcaflex_reproduce.py` | `Popen` of `sys.executable -m ...` with `_OrcFxAPIlib` set to a DLL path; `taskkill` on Windows | Interpreter and DLL identified by pathname only | Windows digest/signature evidence for interpreter and DLL; Linux memfd witnesses cannot establish it |
| `solvers/calculix/fem_chain.py` | `subprocess.run(["ccx", ...])` resolved on `PATH`, full parent environment | `PATH` lookup and inherited loader variables | `witnessed_argv` with an approved digest, empty environment and descriptor working directory |
| `solvers/mystran/fem_chain.py` | `subprocess.run([exe, bdf])` in the work directory; deletes stale outputs first | Executable by pathname; output deletion by pathname | As CalculiX, plus descriptor-relative removal of stale outputs |
| `hydrodynamics/bemrosetta/core/runner.py` | `subprocess.run` of an executable found from an environment variable, `PATH` or install folders | Discovery by search order | Operator-supplied executable and digest; no discovery on hosted runs |
| `hydrodynamics/diffraction/aqwa_runner.py` | `subprocess.run` of `aqwa` from config, `AQWA_PATH` or `PATH` | Windows executable by pathname | Windows executable evidence; output under a validated destination |
| `hydrodynamics/diffraction/orcawave_runner.py` | OrcFxAPI `Diffraction` in process, or `subprocess.run` of an executable | Windows API and executable by pathname | As OrcaFlex batch for the API path; as AQWA for the subprocess path |
| `solvers/orcawave/diffraction/orchestrator.py` | `subprocess.run` of a `.bat` script without `shell=True` (on Windows `cmd.exe` still runs it); `sys.executable` helper scripts | Command interpreter and script are unwitnessed | Refuse on hosted runs; a shell launch cannot be witnessed by this module |

`orcaflex_run_batch.resolve_workers` accepts `None` (host default) or a Python or
NumPy integer of at least 1. Booleans, floats (including `2.0`), text, NaN,
masked, complex, `Decimal`, time and sequence values raise `TypeError` or
`ValueError` before any case file is written.

`calculix.FEMChain.solve(n_threads)` accepts a Python or NumPy integer of at
least 1; anything else raises `TypeError` or `ValueError` before `ccx` starts.
It resolves `ccx` on the parent `PATH` to an absolute path (`RuntimeError` when
absent) and gives the child an environment holding only `OMP_NUM_THREADS`, so
inherited `PATH`, `LD_PRELOAD` and `LD_LIBRARY_PATH` do not reach it. The
executable itself is not digest-witnessed.
`mystran.MystranChain.solve(timeout)` accepts a finite real number of seconds
greater than 0 (Python or NumPy) and passes it on as a float; booleans, text,
`None`, NaN, infinity, masked, complex and time values are refused before any
stale output is removed. Before launch, `solve` inspects the six stale
output names (`F06`, `OP2`, `ERR`, upper and lower case) with `lstat`, relative
to one descriptor of the work directory where the platform supports `dir_fd`. A
link is removed, never followed, so a dangling link cannot redirect solver
output. A directory in any slot raises `IsADirectoryError` before anything is
removed. The executable is not digest-witnessed. Both adapters remain
**NOT_ENROLLED**.
`bemrosetta.BEMRosettaRunner.run(args, cwd, timeout)` checks its inputs before
launch: `args` is a `list` of `str` without NUL, `cwd` is `None` or a non-empty
text path without NUL, and `timeout` is a finite real number of seconds greater
than 0 (Python or NumPy), passed on as a float. Tuples, bare text, bytes, paths
in `args`, booleans, NaN, infinity, masked, complex and time values raise
`TypeError` or `ValueError` and nothing starts. Executable discovery is
unchanged, so the adapter remains **NOT_ENROLLED**.

`require_hosted_enrollment(adapter)` is the hosted refusal check. Its registry
`HOSTED_ADAPTER_STATUS` holds the eight paths above (relative to
`src/digitalmodel`), each `NOT_ENROLLED`. It returns the name only for an exact
built-in `str` key marked `ENROLLED`; unknown or non-normalized names and every
`NOT_ENROLLED` adapter raise `PermissionError`, and non-text values (`None`,
booleans, numbers, paths, bytes, `str` subclasses) raise `TypeError`. A hosted
caller must call it before any launch. No adapter calls it yet; local runs are
unchanged.

Remaining issue 3040 work: destination and locator adoption, executable
evidence, and the enrollment call inside each hosted entry point.
The CalculiX fixed 300 s timeout is unchanged.

## Sources and tests

- Python 3.11, [os file and directory operations](https://docs.python.org/3.11/library/os.html#files-and-directories): descriptor-relative operations and `memfd_create`.
- Python 3.11, [subprocess.Popen](https://docs.python.org/3.11/library/subprocess.html#subprocess.Popen): executable selection and descriptor inheritance.
- Linux man-pages 6.19 (2026), [memfd_create(2)](https://man7.org/linux/man-pages/man2/memfd_create.2.html), sealing example: immutable anonymous file lifetime and seal flags.
- Linux man-pages 6.19 (2026), [elf(5)](https://man7.org/linux/man-pages/man5/elf.5.html), `e_ident`: ELF identification bytes.
- Linux man-pages 6.19 (2026), [inode(7)](https://man7.org/linux/man-pages/man7/inode.7.html), file mode: executable permission bits.

`tests/workflows/test_hosted_execution.py` supplies synthetic scalar hand
calculations, invalid locators, nested Git markers, symlink rejection, descriptor
lifetime, no mutation on invalid requests, digest mismatch, pathname replacement,
sealed-write refusal and actual nested descriptor execution. Test watchdog
values are synthetic runtime inputs, not engineering criteria. Cache ancestry
above the isolated fixture root is excluded in tests because an approved cache
can itself reside inside a checkout; root and nested checks inside the fixture
use real filesystem descriptors. Production checks have no such exclusion.
`tests/solvers/calculix/test_solve_inputs.py` and
`tests/solvers/mystran/test_solve_inputs.py` replace `subprocess.run`, so no
solver starts, and check that refused values launch nothing and remove no output.
`tests/solvers/mystran/test_stale_output_removal.py` uses synthetic links
and directories in the output slots; no solver starts.
`tests/hydrodynamics/bemrosetta/test_run_inputs.py` replaces `subprocess.run`
and checks that refused values launch nothing.
`tests/workflows/test_hosted_enrollment.py` checks the registry against the
classification table, refusal of each adapter, unknown and malformed names and
non-text values.
