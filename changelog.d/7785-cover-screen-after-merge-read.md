- The buried pipe cover screen weights each fully liquefied layer by the volume
  the pipe displaces in it (#7785). Flotation and sinking use the resulting soil
  specific gravity. At a springline interface the upper layer supplies the label
  for these checks. A density tie passes the minimum flotation ratio and leaves
  sinking unestablished. The caller's safety factor and download checks also use
  `common.limits`. The water check warns and withholds its verdict if the supplied
  and weight-derived specific gravities differ by more than 0.1% of the larger
  value. The screen cites DNV-RP-F109 (October 2010), page 9, sections 3.2 and
  3.3. Callers must omit unused options because explicit `None` is rejected.
