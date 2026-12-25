- floating_wind.screening (#7105): the concept screen refuses an infinite or
  boolean peak period (it passed the motion check with a DAF of 1.0), a
  reversed or NaN modal band, infinite limits, a mooring stiffness without an
  allowable offset, and an empty load-case list; the module report gains
  revision C, a synthetic spar worked by hand through the four checks.
  Worked spar: GM 22.066 m, heave 30.296 s, pitch 33.326 s, governing DAF
  0.271 against 2.0, offset 20.0 m against 30 m.
