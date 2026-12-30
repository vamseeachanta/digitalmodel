- floater_screen `ballast_list_trim` (follow-up to #7774): GM and effective MCT
  that are zero within displacement-interpolation roundoff now count as zero, so
  an interpolated neutral case withholds list and trim instead of reporting a
  90° list and a −4.1 × 10¹³ m trim. Inserting an exact intermediate table row
  no longer changes the outcome. The process_piping report rebinds to the new
  source digest; its figures are unchanged.
