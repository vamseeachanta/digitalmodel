- CI: the content store workflow sets `PYTHONNOUSERSITE=1`, so packages in a runner user's
  `~/.local` can no longer break the job.
