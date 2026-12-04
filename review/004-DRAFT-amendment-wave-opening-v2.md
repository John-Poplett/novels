# DRAFT amendment, version 2: the wave opens after four pre-window windows

Version 2 of 2026-12-04, revised after the round-004 review
(`004-REVIEW-Claude-Sonnet5-5.md`) of version 1. Not yet part of
PREREGISTRATION.md. It is filed, if adopted, **before the snapshot of
2026-12-07 is retrieved** (that snapshot is taken at 04:00 UTC on
2026-12-07): the registered window's first counted interval begins
2026-12-07, and the December test reads that snapshot, so the decision to
adopt this rule must precede both.

---

- **2026-12-04 — the wave opens after four pre-window windows, by the
  snapshot of 2027-06-05 at the latest.** Committed before the snapshot of
  2026-12-07 was retrieved and before `data-raw/december-test.R` was run, so
  no count this amendment's rules read had been seen when it was adopted.
  1. *Why.* The counter's floor (amendment of 2026-11-23) is either
     month-to-month noise, which the sum of 25 windows shrinks, or a
     persistent property of each book, which summing adds up instead of
     removing. The registered window opens with the interval beginning
     2026-12-07, when one pre-window window exists and none can be compared.
     Opening the wave after four complete windows lets the persistence of the
     floor be measured at lags 1 to 3, and the label's noise rule be set from
     measured month-to-month variation, before any window of the wave is
     counted. Four windows are enough to read lag 3 once, at the precision of
     the December test (about ±0.09 on the calibration books), and no more.
  2. *The wave is 25 consecutive grid snapshots.* Its first snapshot is S; its
     750 days begin at the grid snapshot before S. Section 2 otherwise stands:
     the per-book sum, the site-total divisor, the anchored grid. From S on,
     section 11's gap rule applies to the wave unchanged.
  3. *When it opens: by missing data only.* S is the grid snapshot after the
     first grid snapshot T, from 2027-02-05 on, at which both hold:
     a. every grid snapshot from 2026-11-07 to T is present, taken on its
        grid date or as a late catch-up under section 4 (a missed date with
        no catch-up is absent); and
     b. snapshot T's copies agree, by SHA-256, on every machine that holds
        one.
     With no failures, T is 2027-02-05 and S is **2027-03-07**, and the wave's
     last snapshot is 2029-02-24. Each failure moves S one grid date later.
     If (a) and (b) have not both held at any T up to 2027-05-06, S is
     **2027-06-05** regardless (last snapshot 2029-05-25). Nothing else
     moves S: no condition depends on the value of any count,
     correlation or label, or on any act of the analyst.
  4. *A duty, not a condition: the floor amendment.* Between T and the
     retrieval of S, an amendment is filed that does exactly the following,
     on snapshots up to T and on counts only (the live counter on the site is
     not consulted):
     a. *The lag profile.* For every pair of disjoint pre-S windows, the
        Spearman correlation of their counts, grouped by lag and averaged
        within a lag, with a bootstrap interval (books resampled, 1,000
        resamples, seed 20261207, as `R/floorPersistence.R`), for the
        calibration books (English texts with no downloads in 2018), all
        eligible books and the bottom quintile, as the December test.
     b. *The reading.* The calibration books' point estimate at the largest
        lag available (lag 3 when S is 2027-03-07) is read against the
        December test's thresholds: below 0.3 noise, above 0.7 persistent,
        between both. The profile across lags is reported, and called
        drifting if lag 1 minus the largest lag is at least 0.2.
     c. *The replacement for section 5, step 4* (the amendment of 2026-11-23,
        point 5), in this form, with only its numbers taken from the data:
        the band must satisfy `c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)`,
        where `c_lo` and `c_hi` are the cuts as 25-window counts and `s(m)` is
        the within-book standard deviation of one window's count at mean
        level `m`, estimated on the eligible books from the pre-S windows: each
        book's standard deviation across its pre-S windows, averaged within
        deciles of its pre-S mean count, and read at the decile containing
        `m`. It replaces `sqrt(c_lo)`, the Poisson value, and the widening
        sequence (10th/90th, then 5th/95th) is unchanged.
     d. *Reconsidering the label,* if the December test or the reading of (b)
        is persistent: chosen from this closed list only, with the reason:
        widen the band beyond (c)'s requirement to a stated percentile pair;
        leave a stratum unanalysed; or no change, with the persistence
        reported as a limitation. Subtracting a floor stays forbidden (point
        2 of the amendment of 2026-11-23).
     If it is not filed before S is retrieved, the wave opens anyway with the
     registered rules, and the late filing is reported as a deviation, with
     the wave read both ways under section 11.
  5. *Snapshots before S are evidence, never outcome.* They may be used to set
     rules, under point 4 only, and their counts are published as monitoring
     is (point 3 of the amendment of 2026-11-23): no label is built, nothing is
     paired with a text or a feature, and none is ever summed into the label.
     A predictor built from pre-S counts alone is reported, exploratory, beside
     the bibliographic baseline (section 7), so a reader can see how much of
     the wave's label the floor's persistence could have foretold.
  6. *Eligibility is unchanged:* `Issued` on or before 2026-12-31, from the
     catalogue frozen then (amendment of 2026-11-20 for an outage, whose
     "before any window data are used" now means before S is retrieved).
     Books issued in 2027 before S join the next wave, an accepted loss of
     roughly 200 books. This also repairs a flaw: section 3 admits books
     issued to 2026-12-31 "so that at least one month of its life on the
     platform precedes the window", but the registered first interval began
     2026-12-07, so any book issued after that date had its launch days
     counted. Here every eligible book has at least 36 days on the platform
     before the wave's first interval begins (2026-12-31 to 2027-02-05).
  7. *Other amendments.* Point 3 of the amendment of 2026-11-23 reads "the
     window" as the wave of this amendment: the split-half reliability starts
     at S, and before S the lag profile of point 4 takes its place. Its points
     4 and 5, due "before 2027-01-01", are due under point 4 here instead. The
     December test runs as committed (`data-raw/december-test.R`); its reading
     is reported as registered, and if persistent it requires point 4(d).
  8. *Sections edited, in a commit that follows this one (this amendment
     governs from its own commit):* the title and Status paragraph (the wave,
     without years); section 2 (the window as point 2 here; "two named years"
     becomes "the wave's 750 days"; the divisor paragraph's "2027–2028
     window"); section 3 (criterion 2's rationale as point 6; "books added
     during the window"); section 5 (step 4 as point 4(c), once filed; "after
     the window opens" means after S); section 9 (the reliability gate's
     "first 12 snapshots" are the wave's); section 11 (the amendments of
     2026-11-20 and 2026-11-23, as points 6 and 7; the gap rule's "next
     eligible window is 2030–2031" becomes "the next wave"); section 12
     ("before the window opens" means before S); section 13 (the timetable
     from S: the window closes with the wave's 25th snapshot, S plus 720
     days; the label is constructed within 36 days of it and the results are
     published within 95 days of it, the registered intervals, so by
     2029-08-28 at the latest; the 12-month sensitivity analysis is the
     wave's first 12 snapshots, as "2027 only" was the registered window's).
  9. *Reported both ways.* The window is part of the outcome definition, so
     section 11 requires the registered reading too: snapshots 2027-01-06 to
     2028-12-26, the same eligible books, and the same rules as the wave
     (point 4(c) and (d)), so that it isolates the change of window. It is
     exploratory under section 10, and where the two disagree the amended
     reading decides. It shares 20 to 23 of its 25 snapshots with the wave, so
     it is a weak robustness check; its use is to show that the start was not
     chosen to rescue a result. It is flagged twice: its first months are the
     evidence point 4 sets the rules on, and its first interval counts the
     launch days of every book issued after 2026-12-07 (their number is
     reported). Section 11's gap rule applies to it separately: a gap in it
     voids that reading, not the wave.
