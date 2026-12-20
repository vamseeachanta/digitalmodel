# Input sweep for issue #5364

The [CSV](input-sweep-2026-12-20.csv) is partial. The issue reports 687 affected
functions in a sweep of 1,547. The original CSV was unavailable. An earlier
sweep of 1,397 functions supplied 755 complete observations across 374
functions. Truncated observations are omitted. Reproductions on
`65a377026` add 30 observations and give the table 397 distinct functions.
The overlap with the full sweep is unknown.

Each row identifies a function, an input and a kind of invalid value.
The result records the original behaviour. Where only a classification was
available, the result reads `pass`, `zero` or `number`. The status records the
outcome of this review. Open entries still need a domain review.
Negative wave readings count as missing hours and interrupt any calm spell.
