# Full QTF example: truncated cylinder

Shows how to set the free surface zones of a full QTF run. `spec.yml` is the input and `generated/QTFCylinder.yml` is the OrcaWave file written from it.

```bash
diffraction validate-spec spec.yml
diffraction convert-spec spec.yml --solver orcawave --format single -o output
```

The zone values come from the OrcaWave help recipe, so they are the first case of a convergence study and not a converged answer. Follow the [convergence procedure](../../../../docs/domains/orcawave/qtf-convergence-procedure.md). No licensed solve has been made.
