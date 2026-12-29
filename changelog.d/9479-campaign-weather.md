- Marine operations (#9479). `HourlyCampaign.analyze` ranks start dates and
  months by P80 waiting time under joint wave, peak period, wind and current
  limits. It keeps ties and excludes dates at the optional P80 cutoff.
  Rankings use completed starts only. The analysis reports unfinished starts,
  whole-year uncertainty ranges, hours lost by cause and activity, and cost
  when given a vessel day rate.
