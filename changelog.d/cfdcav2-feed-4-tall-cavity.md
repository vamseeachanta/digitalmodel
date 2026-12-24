- cfd (cav-02): the OpenFOAM v2606 `buoyantCavity` tutorial against Betts and Bokhari (2000) at all seven measured
  heights on three meshes, with a run script, comparison tables, run times and a post-processing test
  (`docs/domains/cfd/runs/cav-02-tall-cavity`). k-omega SST, fine mesh: temperatures within 1.7 to 5.6 % RMS of
  the plate difference; wall-jet peaks at y/H 0.3 to 0.7 14 to 38 % fast; Nusselt number 20.8 % low. Fine-mesh GCI on
  the actual refinement ratios is 0.2 to 1.4 %; the discrepancy persists under refinement, its cause is not
  established by these runs (only SST, adiabatic ends, heat balance above 0.5 %). A rebuilt mesh
  replaces the previous run only once its staged profiles and logs check complete at one final iteration.
