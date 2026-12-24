- OrcaFlex and OrcaWave input writers (assetutilities #250): the chain, synthetic
  rope, wire rope and riser pipe line-type exports, the multi-segment mooring line
  export, the OrcaWave MCP vessel-type export, the OrcaWave orchestrator's vessel
  diffraction config and the legacy catenary riser model writer pass a no-alias
  dumper, so a repeated object is written in full rather than as a YAML anchor
  and alias. The FPSO mooring atlas is rebuilt on the new source fingerprint; its
  response moved by at most 4.5e-12 relative.
