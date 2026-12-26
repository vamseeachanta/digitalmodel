- subsea.pipeline.uplift_resistance (#7717, follow-up to #7808): the Schaminee
  lower bound is not established below arctan(0.5) = 26.565051177 deg, where it
  is negative; K0 and KP use cancellation-free forms, so phi near 90 deg gives
  the right f and r = 0 no longer divides by zero; unconfirmed F110 provisions
  and the 0.010 H mobilisation limit are marked assumed and TO CONFIRM; inputs
  are checked with `digitalmodel.common.validate`.
- subsea.pipeline.cover_screen: a single-layer uplift model (sand or clay) needs
  the layer to start strictly below the springline; every numeric input is
  checked with `digitalmodel.common.validate` whenever it is given.
