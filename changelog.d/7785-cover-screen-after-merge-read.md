- The buried pipe cover screen weights each fully liquefied layer by the volume
  the pipe displaces in it (#7785). Flotation and sinking use the resulting soil
  specific gravity. At a springline interface the upper layer supplies the label.
  The lower of the supplied and weight-derived pipe specific gravities governs
  both flotation checks in soil. The higher governs sinking. A density tie passes
  the minimum flotation ratio and leaves sinking unestablished. If the pipe
  values differ by more than the assumed 0.1% of the larger, the screen warns
  and withholds water, flotation and sinking verdicts. Download still uses the
  submerged weight. The caller's safety factor and download checks use
  `common.limits`. The screen cites DNV-RP-F109 (October 2010), page 9, sections
  3.2 and 3.3. Callers must omit unused options because explicit `None` is rejected.
