# deliberately (development version)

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
