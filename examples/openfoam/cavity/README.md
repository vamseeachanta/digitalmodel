# OpenCFD cavity smoke test

From the repository root on a solver host, copy the tutorial to a fresh
scratch directory. The runner selects the newest installed OpenCFD release
unless `OPENFOAM_VERSION` is set. See the [CFD rerun rules](../../../scripts/cfd/README.md#cfd-rerun-rules).

```bash
source scripts/cfd/lib/cfd_chain.sh
cfd_load_openfoam
case_dir=$(mktemp -d)/cavity
cp -r "$FOAM_TUTORIALS/incompressible/icoFoam/cavity/cavity" "$case_dir"
uv run openfoam run "$case_dir"
```

Check `log.blockMesh`, `log.icoFoam`, the transient time directories and
`run_manifest.json` for the selected release, installation path and elapsed
time. Keep the tutorial copy and generated fields outside the checkout.
