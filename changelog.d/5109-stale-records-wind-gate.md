- reports and CI (#5109): the vessel seakeeping report is rebuilt as revision L after
  `wave_spectra.py` began refusing invalid input (#5176); only the source digest changes,
  the example results are unchanged. The capability report inventory records the new
  pipeline FFS manifest digest (#5227); the report HTML is byte-identical. Four wind
  energy test files that no CI domain ran are added to the structural domain gate.
