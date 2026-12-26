- tests: every pytest process now runs BLAS on one thread (`OPENBLAS_NUM_THREADS`, `OMP_NUM_THREADS`,
  `MKL_NUM_THREADS`), not only pytest-xdist workers. A one-process run sums in the same order as the xdist
  workers and the nightly shards; an explicit setting in the environment still wins.
