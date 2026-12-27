- geotechnical.pipe_embedment (#7439 follow-up): every input is checked with
  `digitalmodel.common.validate`, so NumPy booleans, complex, masked, text and
  array values are refused; a drained friction angle above 50 degrees (assumed
  bound, the range groundhog 0.15.0 validates) is refused with
  PipeEmbedmentError instead of raising OverflowError.
