# Mooring buoy reference comparison

Git checkout preserves both comparison inputs under `core.autocrlf=true`
and `false`. The repository pins `text eol=lf` on the
[template](../../domains/orcaflex/library/templates/mooring_buoy/spec.yml)
and [C07 reference](../../domains/orcaflex/examples/yml/C07/C07%20Metocean%20buoy%20in%20deep%20water.yml).
The [checkout test](../../../tests/solvers/smoke/test_mooring_input_checkout_bytes.py)
pins the SHA-256 digests at `a52f0ca2f`. Without the attributes, automatic
CRLF translation changes the input bytes.

Run `python -m pytest tests/solvers/smoke/test_mooring_input_checkout_bytes.py`
from the repository root. Both checkouts regenerate the full
`reference-differences.json` with a fixed hash seed. Every row and digest
must agree across the two runs. The strict comparison still reports differences
between the generated model and C07. No difference is waived.

The test exercised Git translation on Linux. Native Windows checkout, solver
loading and engineering parity remain unverified. A new source or reference
revision requires review of both digests.
