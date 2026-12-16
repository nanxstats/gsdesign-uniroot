# Supporting files for the review of keaven/gsDesign#395

- `tolerance-probe.R`: calls eight functions with 13 values of `tol` and
  records whether each returns a value or stops, with the message. Run it
  from the root of a gsDesign checkout: `Rscript tolerance-probe.R out.csv`.
  With R-devel, install the checkout into a library first and pass the
  library as a second argument.
- `tolerance-probe-<commit>-R-<version>.csv`: its output for master
  (d3b119ce) and for the head of the pull request (cfcbb53b), with R 4.6.2
  and with R-devel r91092.
- `suggestion.diff`: the suggested change, against the head of the pull
  request. Apply with `git apply suggestion.diff`.
