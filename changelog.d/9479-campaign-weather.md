- Marine operations (#9479). `HourlyCampaign.analyze` ranks start dates and
  months by P80 waiting time under joint wave, peak period, wind and current
  limits. Rankings keep ties and use completed starts only. The optional
  cutoff treats unfinished waits as unbounded and lists only dates with
  P80 strictly below the limit across all attempts. The analysis reports
  unfinished starts, whole-year uncertainty ranges, hours lost by cause
  and activity, and cost when given a vessel day rate.
