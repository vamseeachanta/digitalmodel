- subsea.pipeline.cover_screen (#7717): `buried_pipe_cover_screen` takes an
  optional `uplift_jetted_clay` mapping and reports the DNV-RP-F110 (October
  2007) Table B-8 jetting row for one clay layer through `jetted_clay_uplift`;
  the download check keeps the zero-shear overburden.
