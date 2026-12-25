- hydrodynamics.aqwa (#7149): the AqwaReader stdout parsers accept only the
  layout named in `aqwa_reader.STDOUT_LAYOUT` and refuse any other. A missing
  marker, an empty label, a numeric column header or trailer row, which would
  drop a data point, and any non-finite value are refused. The AQWA version
  is not established, because no native output sample is held.
