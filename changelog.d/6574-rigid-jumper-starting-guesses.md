- OrcaFlex (#6574) `ModularModelGenerator.generate` takes `starting_guess_lines`:
  named lines whose user-specified shape is a native statics starting guess.
  Their #2514 starting-shape findings are logged as warnings and do not block
  publication. The rigid jumper names its rigging lines; JumperLine stays gated.
