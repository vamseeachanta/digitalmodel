- subsea.pipeline.cover_screen (#7785 after-merge read): the F109 Sec. 3.3 minimum ratio,
  the caller's flotation factor and the sinking screen compare through `common.limits`, so a
  pipe as dense as the springline soil passes the minimum ratio and its sinking is not
  established. A layer interface within rounding of the springline belongs to the layer above
  it, so splitting one layer no longer changes the result. The Sec. 3.2 water check evaluates
  both sides of Eq. (3.1); when `pipe_specific_gravity` and (w_s + b) / b differ by more than
  0.1 % the check is not established and a warning is given. The download verdict uses the
  same comparison. Taking the springline layer as
  the Sec. 3.3 soil is listed as a modelling assumption.
