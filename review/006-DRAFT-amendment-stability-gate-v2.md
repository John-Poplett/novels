# DRAFT amendment, version 2: what the stability audit re-derives, counts and reports

Version 2 of 2026-12-09, revised after the round-006 review of version 1
(`006-REVIEW-Gemini-Neon-Latest.md`). Not yet part of PREREGISTRATION.md.
It must be filed by **2026-12-31**, when section 13 freezes the
registration's text. Version 1 named S as its deadline, which missed the
freeze (review F7). The code it pins is `R/labelStability.R` at `f15abfb`,
on `dev` once merged.

## Changes from version 1, by finding

- **F1, M1:** point 3 fixes what each resample re-derives: section 5's steps
  3, 4, 5 and 7 and the zero-download exclusion, on the stratum's eligible
  books before the author cap. The author cap is left out, with the review's
  reasons. This settles version 1's open question B.
- **F2, M2:** point 2 says which labels are audited. Every stratum that
  survives steps 4 and 5 is audited, and so is the Children and Young Adult
  track. Novels decides the wave. This settles open question A.
- **F3, M3:** a resample that labels nothing is counted
  (`n_empty_flip`), and a single one fails the stratum. In the code since
  `f15abfb`.
- **F4, O1** (the owner's decision of 2026-12-09): on the wave's banded
  label, stability is a reported diagnostic and no longer a pass mark on
  swaps. A swap cannot happen under a valid banded rule (point 5). The move
  rate is reported beside a **reference rate** that reads no data: the same
  rule run on the ranks `1:N`. Version 1's point 5 claimed no yardstick
  for moves could be set without the 2013 rates in view, which was wrong,
  and it is withdrawn.
- **F6, M4** (the owner's decision of 2026-12-09): section 5, step 3 says a
  book at a cut is labelled, and that cuts use R's default percentile
  (`stats::quantile()`, type 7). Section 5 had not said either, and summed
  integer counts can tie at a cut. The seed and the number of resamples are
  pinned.
- **F5, O2:** `data-raw/label-audit.R` prints and writes every number point
  6 lists (`f15abfb`).
- **F7, O3:** 1,000 resamples (was 200), and the wording "each drawn
  occurrence counts". The 2013 figures are stated as pooled over the 756
  books. The amendment's date is the filing date. Section 9's opening
  sentence is edited (point 7).
- **Review, question 7:** the bootstrap resamples books, not authors, and
  point 6 says what that implies.

---

- **<filing date> — the stability audit: what it re-derives, which labels
  it audits, and what it reports.** A clarification of sections 5 and 9,
  filed before the registration's text is frozen and before any count of
  the wave's exists. No outcome, percentile, band width, fold or endpoint
  changes, so section 11's rule on reporting both ways does not apply. The
  2013 rates below were computed before it was adopted, and point 5 says
  what they were used for.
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
       the amendment of 2026-12-04, point 4(c), which is held at its filed
       values;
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
     occurrence is labelled on both; their number is `n_empty_flip`.
  5. *What can fail, and what is evidence.* The stratum fails the stability
     gate if any resample is empty. That is a rule unable to label its own
     stratum at some draws, which is the one instability a banded label can
     show starkly. It also fails if its mean swap rate exceeds 2%. Under a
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
     the same audit run on `1:N` at the percentiles the full set chose
     (`referenceMoveRate()`); it reads no data. A move rate above it means
     ties, or a band width that wobbles between resamples, unsettle the
     label more than resampling alone would. A move rate below it can mean
     a tie block holding a cut in place; the band share then departs from
     the share its percentiles imply. Neither direction is a failure, and
     both are reported.

     No pass mark is set on moves. A fixed bar is wrong in scale: even
     untied the move rate shrinks with `N`, from about 5.5% at 756 books to
     2.2% at 5,000 (20th/80th). A multiple of the reference rate would be a
     new threshold chosen with the 2013 ratios in view. Those ratios are
     1.20 and 1.55: pooled over the 756 books of the 2013 corpus, with
     1,000 resamples, the moves were 6.6% and 12.7% against the reference's
     5.5% and 8.2%, at 20th/80th and 10th/90th. (Version 1 quoted 6.9% and
     11.7%, from 200 resamples.)
  6. *Reported for each audited stratum:*
     - the swap rate's mean, standard deviation and 95th percentile;
     - `n_empty_flip`;
     - the move rate's mean, standard deviation and 95th percentile, beside
       the reference rate at the stratum's `N` and percentiles;
     - the share of books in the band on the full set;
     - the share of resamples choosing each band width (20th/80th,
       10th/90th, 5th/95th, or none).

     The audit is `auditStability()` in `R/labelStability.R` at the
     commit pinned above: 1,000 resamples, seed 1. The bootstrap resamples
     books, as section 9 registered, not authors as section 7's inference
     does. Books by one author have correlated counts, so these rates
     understate the variation an author-level resample would show. They
     describe the rule's sensitivity to the sample; they are not a
     confidence bound.
  7. *Sections edited in this commit.*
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
       re-derived per resample (step 6 not): fails if any resample labels
       no book or the mean swap rate exceeds 2%, neither cited as evidence
       of stability; the move rate is reported beside its reference rate on
       `1:N`, with no pass mark (amendment of <filing date>)."
