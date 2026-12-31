- hull_wastage_screen: the global check now gives RENEW for a section member
  whose lower bound is 0 mm (a reading at or below its uncertainty), as the
  module report's method text states; before, it raised ValueError. Every
  number of the screen now passes digitalmodel.common.validate, so an
  np.timedelta64 value is refused. Module report revision H (finding F9).
