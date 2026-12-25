- hydrodynamics.aqwa (#7189 follow-up): an AqwaReader stdout row is taken as
  the column header or the trailer only when it holds text and no number. A
  first or last data row with one unreadable cell (`********`, `1.#INF`) or
  one missing cell is refused, where it was dropped as the header or trailer.
