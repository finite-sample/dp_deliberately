# deliberately (development version)

* Attendance AUC compares attendees and nonattendees scored by the same
  model. A constant predictor now gives 0.5 even with uneven fold sizes.
  The outcome `attended` cannot serve as a baseline predictor.
* Missing recruitment stages are counted separately so that other stages
  retain their counts.
* Weighted benchmark comparisons report when the sampling table is missing.
* `audit_dp()` counts repeated or nested turn intervals once per speaker when
  computing pairwise overlap and moderator or expert speaking shares.
* `detectable_change()` uses both tails of the normal test and reports zero
  when the target power is at or below the test size.

# deliberately 0.1.0

* Initial release candidate: explicit data requirements for sampling, participation,
  deliberative exchange, learning, and attitude movement diagnostics.
* Typed CSV inputs, structured validation, researcher-defined subgroup contrasts
  and policies, and reproducibility metadata.
* Survey-design and optional CR2/Satterthwaite inference; supported assignment
  randomization uses randomizr. Declared testing families receive Holm adjustment.
* Searchable HTML reports, synthetic scenarios, and a distortions data adapter.
* Audit fixes: correct coverage for unscored knowledge and interruption ratios;
  reject malformed logical flags and configuration at public boundaries.
