# moveprofile 0.2.0

* Terminology: "movement phase" instead of "movement strategy" throughout.
  `mvmt()` gains `phase` for the column with expert-labelled phases;
  `strategy` still works but is deprecated. Output columns, object
  attributes, printed summaries and plot legends use `phase`; the column of
  `wolf_profiles` is renamed to `phase`. `review()` argument `strategies` is
  renamed to `phases`.
* `classify()` and `profiles()`: metrics are calculated from NSD re-referenced
  to the start of each segment (`nsd_ref = "segment_start"`, new default).
  Segmentation still uses NSD from the start of the track. Use
  `nsd_ref = "track"` for the behaviour of version 0.1.0.
* `rolling_var` replaced by `rolling_sd`; `rolling_sd` and `volatility` are now
  calculated on the log scale, log(1 + x).
* `profiles()` and `classify()` gain `custom_metrics` (experimental): a named
  list of user-defined metric functions calculated from the positions,
  timestamps and NSD of each segment, used together with the built-in
  metrics, including the bootstrap. For example, the radius of gyration or
  the distance travelled.
* Metric `nsd_cv` removed.
* New function `fix_rate()` to summarise the GPS fix interval.
* `nsd()` gains `skip_days` to remove the first days of each track (e.g.
  capture effects).
* `nsd()` gains `ref_period` to use the centroid of a chosen period as the
  reference position of NSD: the first N days of the track, a calendar
  period for all animals, or a period for each animal (data frame with
  `id`, `from`, `to`).

# moveprofile 0.1.0

* Initial CRAN submission.
