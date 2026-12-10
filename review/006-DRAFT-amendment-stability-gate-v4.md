# DRAFT amendment, version 4: what the stability audit re-derives, counts and reports

Version 4 of 2026-12-09, revised after the review of version 3
(`006-REVIEW-v3-Nemotron-3-Ultra.md`). Version 3 answered the review of
version 2 (`006-REVIEW-v2-Nemotron-3-Ultra.md`), which answered the
review of version 1 (`006-REVIEW-Gemini-Neon-Latest.md`). Not yet part of
PREREGISTRATION.md. It must be filed by **2026-12-31**, when section 13
freezes the registration's text. The code it pins is `R/labelStability.R`
at `b55eef9`, on `dev`. Version 4 changes wording only; no code changes.

## Changes from version 3, by finding of the third review

- **H2, R2:** version 3 said a class could not fall below 50 by chance,
  because classes are percentiles of the resample. That was wrong. Books
  with no downloads never enter the labelled set, and all of them sit at
  or below the lower cut, so the number of them drawn shrinks the failure
  class by a random amount. Point 5 now names both sources of an empty
  resample: step 4 and step 5. The review's second mechanism is half
  right. Ties at a cut cannot push a class below the size its percentile
  implies: with inclusive cuts they only add books to a class. But they
  can lift the full set's class to 50 when the percentile alone gives
  fewer, and a resample that misses the tie then fails. Point 5 says so.
- **H1, R1:** point 5 now says why 5% was chosen, and that the number is
  a judgement, not a derivation. R1's wording is not used. It said a
  simulation showed empty rates "well below 5%" for a sound rule, and no
  such simulation was run. It also repeated version 3's appeal to the
  95th percentile, which the review itself called a rationalisation;
  that appeal is dropped. S1, the simulation, is not adopted: the empty
  rate depends on the wave's counts and `s(m)`, and neither exists yet.
- **H3, R3:** point 5 now says the same-width move rate is conditional on
  a width chosen by the resample, so it is not like-for-like with the
  reference rate. R3 said the bias makes the rate a lower bound. The
  direction is not established, so the text does not claim one. S2 was
  already in place: point 6 reports the move rate over all non-empty
  resamples.
- **H7, R4:** point 6 now says the wave's label rule is not yet written,
  and that `auditStability()` needs it to report its width and cuts.
- **H4, S3:** not adopted. "One label per cut" already counts per cut.

## Changes from version 2, by finding of the second review

- **G1, N1** (the owner's decision of 2026-12-09): a stratum fails if more
  than **5%** of its resamples are empty, not if any one is (point 5).
  Under "any", the verdict depended on the number of resamples. The review
  proposed 1%. (Version 3 also argued that the review's example, a class
  falling below 50 by chance, could not happen. It can; see H2 above.)
- **G2, G6, N2, N4, and the gap noted under question 6:** the reference
  rate is read at the width the full set's step 4 selected, and compared
  with the move rate over the resamples that chose that width. The move
  rate over all resamples and the width shares are reported beside them
  (points 5 and 6). The rule now reports its width and cuts, and
  `auditStability()` computes the shares and the same-width rate
  (`b55eef9`).
- **G3, N3:** the summaries are over non-empty resamples, and point 4 says
  so. So do the code's docs.
- **G4:** point 3 says why `s(m)` is not re-estimated per resample.
- **G5, N5** (the owner's decisions of 2026-12-09): point 7 is new. The
  number of books on a cut is reported. A book can sit on a cut without
  ties, which the review's "ties will be far rarer" missed: R's default
  percentile puts the cut on one book's count whenever `(N - 1) * p` is
  whole. So the stratum is also reported with those books in the band only
  where a cut is **tied** (two or more books on it), not wherever one book
  is.
- **G7, P1, P3:** not adopted. How much an author-level resample would
  widen the rates is for the paper; point 6 states the direction. The 2013
  numbers in point 5 illustrate the scale and are not filed as results.

---

- **<filing date> — the stability audit: what it re-derives, which labels
  it audits, and what it reports.** A clarification of sections 5 and 9,
  filed before the registration's text is frozen and before any count of
  the wave's exists. No outcome, percentile, band width, fold or endpoint
  changes, so section 11's rule on reporting both ways does not apply; the
  one detail of a label it fixes, a book on a cut, is reported both ways
  wherever it decides a label (point 7). The 2013 rates below were
  computed before it was adopted, and point 5 says what they were used
  for.
  1. *What was ambiguous.* Section 9 reads "bootstrap over books, rule
     re-derived per resample: flip rate ≤ 2%". It was written against the
     audit of the 2013 median split, which has no band, so the only way a
     label could change was a reversed class. There, 1.3% of books flipped.
     The wave's label has a band (section 5, step 7). A label can change in
     two ways: a **swap** (class reversed) or a **move** (between a class
     and the band). Section 9 also left open which steps of section 5 are
     re-derived, and on which of the strata of the amendment of 2026-11-20.
     The audit code counted swaps only, and dropped moves without saying so
     (review/005, finding F9.4).
  2. *Which labels.* The audit is run separately on every stratum of the
     amendment of 2026-11-20 that survives section 5, steps 4 and 5, and on
     the Children and Young Adult track (section 5.6) if it survives.
     **Novels**, the primary stratum, decides whether the wave passes the
     stability gate. Every other stratum's result is reported beside its
     exploratory results, and its failure does not fail the wave.
  3. *What each resample re-derives.* The resample is drawn with
     replacement from the stratum's eligible books before the author cap.
     That is the set on which section 5, step 3 sets the cuts. Each
     resample re-derives:
     - step 3, the cuts;
     - step 4, the noise rule and its widening, read against the `s(m)` of
       the amendment of 2026-12-04, point 4(c), held at its filed values:
       `s(m)` measures the counter's month-to-month noise at a level `m`,
       not the books drawn, so it is not re-estimated per resample;
     - step 5, at least 50 drawn books per class;
     - step 7, the band;
     - section 9's exclusion of books with no downloads from the labelled
       set.

     A resample that fails step 4 at the 5th/95th percentiles, or fails
     step 5, labels no book. **Step 6, the author cap, is not re-derived.**
     It runs after the cuts are set and never moves them. In a resample
     that repeats books, a one-book author drawn three times would trip a
     cap meant for distinct books. Its seeded draw over a sorted author
     list would shift for every later author whenever an earlier author's
     count changed. And a capped-out book leaves the dataset; it does not
     join the band.
  4. *The rates.* Each drawn occurrence of a book counts: a book drawn `m`
     times counts `m` times. Labels are compared book by book, the drawn
     label against the same book's label on the full set.
     - The **swap rate** is the share whose class is reversed, among the
       drawn occurrences labelled on both.
     - The **move rate** is the share labelled on one and in the band on
       the other, among the drawn occurrences labelled on at least one.

     A book in the band both times is in neither rate: the rule did not
     decide it twice. **Empty resamples** are those in which no drawn
     occurrence is labelled on both; their number is `n_empty_flip`. The
     mean, standard deviation and 95th percentile of each rate are taken
     over the non-empty resamples, and are never reported without the
     number left out.
  5. *What can fail, and what is evidence.* The stratum fails the stability
     gate if **more than 5% of its resamples are empty**. A stratum that
     passes on its full set can still produce empty resamples by chance,
     in two ways:
     - Step 4: the full set only just passes at 5th/95th.
     - Step 5: books with no downloads never enter the labelled set, and
       all of them sit at or below the lower cut. A resample that draws
       more of them has a smaller failure class. Ties can also lift the
       full set's class to 50 when the percentile alone gives fewer, and
       a resample that misses the tie falls short.

     The 5% threshold is a judgement fixed before any count exists, not a
     derivation. A few empty resamples are what a sound rule near one of
     these limits produces. Empty resamples one draw in twenty mean that
     whether the stratum can be labelled at all depends on which books
     were drawn. It is a share and not a count, so the verdict does not
     depend on the number of resamples. It also fails if its mean swap
     rate exceeds 2%. Under a
     valid banded rule this cannot happen: a book in the bottom fifth can
     only reach the top fifth of a resample if at least 80% of that
     resample is drawn from the bottom fifth. At 250 books the chance of
     that is about 7 × 10^-92. So a swap rate above 0 flags a defective rule.
     **Neither condition is cited as evidence that the label is stable, and
     the paper never reports a passed gate without the move rate beside
     it.**

     The evidence is the move rate beside its **reference rate**. Without
     ties a band rule depends only on ranks, so its move rate depends only
     on the stratum's size `N` and its percentiles. The reference rate is
     the same audit run on `1:N` at the band width the full set's step 4
     selected (`referenceMoveRate()`); it reads no data. Re-deriving step 4
     lets a resample choose another width, which moves books by itself, so
     the move rate is reported twice:
     - over the resamples that chose the full set's width (the
       **same-width move rate**), the one compared with the reference rate;
     - over all non-empty resamples, beside the share choosing each width.

     A same-width move rate above the reference means ties or the cuts'
     positions unsettle the label more than resampling alone would; the
     width shares show how much the width itself wobbles. A same-width
     move rate below the reference can mean a tie block holding a cut in
     place; the band share then departs from the share its percentiles
     imply. Neither direction is a failure, and both are reported.
     The two rates are not like-for-like. The reference rate's width is
     fixed. The same-width rate keeps only the resamples that chose the
     full set's width, and that choice is itself an outcome of the
     resample. If the resamples that widen are those whose cuts move most,
     the comparison is skewed, in a direction not known in advance. So
     the same-width rate is read with the width shares and with the move
     rate over all non-empty resamples, never alone.

     No pass mark is set on moves. A fixed bar is wrong in scale: even
     untied the move rate shrinks with `N`, from about 5.5% at 756 books to
     2.2% at 5,000 (20th/80th). A multiple of the reference rate would be a
     new threshold chosen with the 2013 ratios in view. Those ratios are
     1.20 and 1.55: pooled over the 756 books of the 2013 corpus, with
     1,000 resamples, the moves were 6.6% and 12.7% against the reference's
     5.5% and 8.2%, at 20th/80th and 10th/90th. (Version 1 quoted 6.9% and
     11.7%, from 200 resamples.)
  6. *Reported for each audited stratum:*
     - `n_empty_flip`, and its share of the resamples;
     - the swap rate's mean, standard deviation and 95th percentile;
     - the same-width move rate and the number of resamples it rests on,
       beside the reference rate at the stratum's `N` and the full set's
       width;
     - the move rate's mean, standard deviation and 95th percentile over
       all non-empty resamples;
     - the share of resamples choosing each band width (20th/80th,
       10th/90th, 5th/95th, or none);
     - the share of books in the band on the full set;
     - the number of books on a cut, and on tied cuts (point 7).

     The audit is `auditStability()` in `R/labelStability.R` at the
     commit pinned above, 1,000 resamples, seed 1, with a rule that reports
     its band width and cuts as `bandRule()` does. The wave's label rule,
     which re-derives steps 3, 4, 5 and 7 against the filed `s(m)`, is
     not yet written. Without those two attributes,
     `auditStability()` cannot report the width shares, the same-width
     rate or the books on a cut. The bootstrap resamples
     books, as section 9 registered, not authors as section 7's inference
     does. Books by one author have correlated counts, so these rates
     understate the variation an author-level resample would show. They
     describe the rule's sensitivity to the sample; they are not a
     confidence bound.
  7. *A book on a cut.* Section 5 had not said whether a book whose count
     equals a cut is labelled; point 8 says it is. That decides the label
     of every book on a cut, and only of those. There can be one without
     ties: with R's default percentile, when `(N - 1) * p` is a whole
     number the cut is one book's count. That book is an artefact of the
     estimator, and moving it alone into the band changes one label per
     cut. A **tied cut**, one that two or more books sit on, moves a block
     of books together. So the number of books on a cut and the number on
     tied cuts are reported for each stratum, and wherever a cut is tied
     the stratum's results are also reported with the books on its cuts in
     the band, exploratory under section 10. The labels of every other
     book are the same either way.
  8. *Sections edited in this commit.*
     - **Section 5, step 3**, adds: "Percentiles are R's default estimator
       (`stats::quantile()`, type 7). A book at or below the lower cut is a
       failure and one at or above the upper cut a success; only books
       strictly between them are in the band." The same holds at each
       width of step 4.
     - **Section 9's opening sentence** reads: "The five tests in
       `data-raw/label-audit.R` are run on each audited stratum's
       constructed label before any modelling; Novels' results decide
       whether the wave passes a gate, and every other stratum's are
       reported beside its exploratory results (amendment of <filing
       date>)."
     - **Section 9, the stability row**, reads: "bootstrap over each
       stratum's eligible books before the author cap, steps 3, 4, 5 and 7
       re-derived per resample (step 6 not): fails if more than 5% of
       resamples label no book or the mean swap rate exceeds 2%, neither
       cited as evidence of stability; the move rate among resamples
       choosing the full set's band width is reported beside its reference
       rate on `1:N`, with the width shares and the books on a cut, and
       with no pass mark; a stratum with a tied cut is also reported with
       the books on its cuts in the band (amendment of <filing date>)."
