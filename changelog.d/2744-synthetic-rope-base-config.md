- synthetic_rope_mooring_fatigue (#2744 item 2): the base config no longer holds design life,
  dff, creep_safety_factor, T-N curve, creep or minimum-tension values. On the input-file
  engine path these were deep-merged under the input and silently filled any omitted value;
  an input that omits one is now refused with an error naming the field. Complete inputs,
  such as the example, give the same results.
