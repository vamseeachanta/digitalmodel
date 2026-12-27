# OrcaFlex worker and thread budgets

Use `parallel_runner.run_cases` for a batch that requires a checked native
thread count. Each worker requests `threads` at construction, including when
opening a saved simulation. The default is one. The ledger keeps the request
in `threads` and the readbacks in `observed_threads`. Re-extraction requires
the recorded count. A mismatch stops that case before the affected operation.

The default pool fits the case count, the existing worker cap and the integer
quotient of host CPUs by threads per model. Explicit demand above the host
count fails. A scheduler allocation, CPU affinity and CPU use by other
processes remain separate constraints.

## Reproduce the source inventory

Run `python -m digitalmodel.solvers.orcaflex.resource_audit src/digitalmodel/solvers/orcaflex`.
Inspect the errors and skipped links before using the findings. Each row
identifies a constructor or worker argument and the operations visible in its
scope. Dynamic bindings and adapter calls require the caller review below.
The source audit leaves runtime budgets at `NOT_EVALUATED`.

| Operation | Entry points | Resource contract |
|---|---|---|
| Simulation and saved-result extraction | `parallel_runner.run_one`, `reextract` | Explicit count, native readback and host check |
| Simulation | `orcaflex_parallel_analysis`, `orcaflex_optimized_parallel`, `orcaflex_optimized_parallel_v2`, `run_to_sim`, `universal/batch_processor`, `universal/universal_runner` | Explicit count and readback when `solver_threads` is supplied. Otherwise the native default applies. |
| Results and views | `universal_cli._generate_html_report`, `opp_visualization` | Native default. View preparation can also invoke statics. |
| Conversion | `orcaflex_converter_enhanced` | Explicit count and readback when `solver_threads` is supplied, including parallel file conversion. Otherwise the native default applies. |
| Conversion | `orcaflex_yml_converter`, `parameterised_model`, `examples_integration/converter` | Native default, including parallel file conversion |
| Vessel preprocessing | `preprocess/load_vessel` | Explicit single native thread at construction |
| Other constructor candidates | Individual rows from the command above | Treat an omitted thread argument as the native default. Dynamic arguments require readback before claiming a budget. |

[Orcina's Model constructor and threadCount property](https://www.orcina.com/webhelp/OrcFxAPI/Content/html/Pythonreference%2CModel.htm)
define the default as the number of processing cores. A worker count alone
cannot establish a one-thread solver budget.
