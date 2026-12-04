# DRAFT amendment, version 3: the wave opens after four pre-window windows

Version 3 of 2026-12-04, revised after the round-004 reviews of version 1
(`004-REVIEW-Claude-Sonnet5-5.md`) and version 2
(`004-REVIEW-Deepseek-4.1-flash.md`). Not yet part of PREREGISTRATION.md.
It is filed, if adopted, before the snapshot of 2026-12-07 is retrieved
(04:00 UTC on 2026-12-07).

---

- **2026-12-04 — the wave opens after four consecutive pre-window windows,
  by the snapshot of 2027-06-05 at the latest.** Committed before the
  snapshot of 2026-12-07 was retrieved and before `data-raw/december-test.R`
  was run: no count from any snapshot later than 2026-11-07 had been seen
  when this was adopted. The 2026-11-07 snapshot had been analysed (the
  amendment of 2026-11-23, points 1(c) and 4), and it is the first window of
  the lag profile below.
  1. *Why.* The counter's floor was found on 2026-11-23, after registration.
     It is either month-to-month noise, which the sum of 25 windows shrinks,
     or a persistent property of each book, which summing adds up. The
     registered window opens with the interval beginning 2026-12-07, when
     only one window exists. Opening after four consecutive windows lets the
     floor's persistence be read at lag 1 on three pairs instead of one, its
     course over lags 1 to 3 be described, and the label's noise rule be set
     from measured variation, before any window of the wave is counted.
  2. *The wave is 25 consecutive grid snapshots.* Its first snapshot is S;
     its 750 days begin on the date of the grid snapshot before S. Section 2
     otherwise stands: the per-book sum, the site-total divisor, the anchored
     grid. From S on, section 11's gap rule applies to the wave unchanged.
  3. *When it opens: by missing data only.* S is the grid snapshot after the
     first grid snapshot T, from 2027-02-05 on, at which both hold:
     a. the four consecutive grid snapshots ending at T are present, each
        taken on its grid date or as a late catch-up under section 4; and
     b. those four snapshots agree, by SHA-256, across the copies held at
        filing: the collector's, `ts-appliance`'s, `gpu-box`'s and the
        off-site copy in B2 (OPERATIONS.md). A copy not yet delivered is not
        a disagreement; a mismatch counts as absence under (a).
     With no failures T is 2027-02-05, S is **2027-03-07** and the wave's last
     snapshot is 2029-02-24. A missing or mismatched snapshot moves T to the
     next grid date at which four consecutive good snapshots end. If none has
     by T = 2027-05-06, S is **2027-06-05** regardless, and the lag profile
     uses the good windows there are. The catalogue (point 6) is the only
     other input: S is not earlier than the first grid snapshot after a
     qualifying catalogue is retrieved, and if none is retrieved by
     2027-06-05 the wave does not open and the registration is revised, as
     for a changed instrument. Nothing else moves S: no condition depends on
     the value of any count, correlation or label, or on any act of the
     analyst.
  4. *Rules fixed now; their numbers come from the pre-S windows.* Computed
     on the snapshots up to T, from counts only (the live counter on the
     site is never consulted), with `R/floorPersistence.R` as committed in
     `98ce453` for correlations and intervals (books resampled, 1,000
     resamples, seed 20261207). The numbers are filed by amendment between T
     and the retrieval of S; the rules apply to the wave from this
     amendment's commit whether or not that filing is on time.
     a. *The lag profile.* For each pair of the pre-S windows, the Spearman
        correlation of their counts, averaged within each lag, with its
        interval, for the calibration books (English texts with no downloads
        in 2018), for all eligible books and for the eligible books in the
        bottom quintile of their mean pre-S count.
     b. *The reading* is the calibration books' lag-1 average (three pairs
        when S is 2027-03-07), on its point estimate, against the December
        test's thresholds: below 0.3 noise, above 0.7 persistent, between
        both. The thresholds are lag-1 quantities, so only lag 1 is read
        against them. Lags 2 and 3 are reported as description of whether
        the floor decays; nothing follows from them.
     c. *The noise rule replacing section 5, step 4* (the amendment of
        2026-11-23, point 5): the band must satisfy
        `c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)`, where `c_lo` and `c_hi`
        are the cuts as 25-window counts and `s(m)` is the within-book
        standard deviation of one window's count at mean level `m`. It is
        estimated on the eligible books: deciles are assigned on each book's
        mean over the first two of the four pre-S windows ending at T, and
        `s` is each book's standard deviation over the last two, averaged
        within the decile, read at the decile containing `m` (the top or
        bottom decile if `m` lies outside the range). It reduces to the
        registered `4 * sqrt(c_lo)` when `s(m) = sqrt(m)`. It assumes a book's
        deviations in different windows are independent, and that is stated
        with it. It is the rule for noise only: a persistent floor varies
        between books, not within them, and no band width removes it (point
        4(d)). The widening sequence (10th/90th, then 5th/95th) is unchanged;
        a stratum whose band still fails at 5th/95th is reported and not
        analysed separately, as section 5, step 5 treats a small stratum.
     d. *If the reading is persistent* (the December test's or (b)'s), the
        label stands: subtracting a floor is forbidden (point 2 of the
        amendment of 2026-11-23), and no band removes one. What point 4 of
        that amendment calls reconsidering the label is fixed now as two
        reported analyses: (i) how much of the wave's label the floor could
        have foretold, as the AUC of a logistic regression of the label on
        the log of each book's mean pre-S count, cross-validated in the
        section 6 folds, reported beside the bibliographic baseline with no
        significance claim, and the R² of the wave's `share_per_million` on
        that mean; (ii) whether the persistence is automated traffic or
        readers, as the calibration books' lag-1 average beside the eligible
        books'. Books with no readers in 2018 persisting as strongly as books
        with readers points to a floor common to the counter, not
        readership. Both are reported whatever the reading; the reading only
        decides whether the paper calls the floor a limitation of the label.
  5. *Snapshots before S are evidence, never outcome.* They set the numbers
     of point 4 and nothing else. Their counts are published as point 3 of
     the amendment of 2026-11-23 publishes its monitoring. They are never
     summed into the label, never used as an outcome, and never paired with a
     text or a feature; the one pairing with the wave's label is point
     4(d)(i), exploratory.
  6. *Eligibility is unchanged:* `Issued` on or before 2026-12-31, from the
     catalogue frozen then. The amendment of 2026-11-20's "before any window
     data are used" means before S is retrieved, and its "the wave's start is
     revisited" is replaced by point 3's catalogue rule. Books issued in 2027
     join a later wave, as the registration always intended. This repairs a
     flaw: section 3 admits books issued to 2026-12-31 "so that at least one
     month of its life on the platform precedes the window", but the
     registered first interval began 2026-12-07, so any book issued in
     December had launch days counted. Here every eligible book has at least
     36 days on the platform before the wave's first interval (2026-12-31 to
     2027-02-05).
  7. *Other amendments.* Point 3 of the amendment of 2026-11-23 reads "the
     window" as the wave: its split-half reliability starts at S, and before
     S the lag profile takes its place. Its points 4 and 5, due "before
     2027-01-01", are met by point 4 here. The December test runs as
     committed; its reading is reported as registered, and counts in 4(d).
  8. *Sections edited, in a commit that follows this one.* Until then this
     amendment governs wherever the text below disagrees with it. The title
     and Status paragraph (the wave, without years); section 2 (the window
     as point 2; "two named years" becomes "the wave's 750 days"; the
     divisor paragraph's "2027–2028 window"); section 3 (criterion 2's
     rationale as point 6; "books added during the window"); section 5
     (step 4 as point 4(c); "after the window opens" means after S); section
     9 (the reliability gate reads the wave's first 12 snapshots against
     point 4(c)'s estimate, not against Poisson); section 11 (the amendments
     of 2026-11-20 and 2026-11-23, as points 6 and 7; the gap rule's "the
     next eligible window is 2030–2031" becomes "the next wave opens no
     earlier than 2030"); section 12 ("before the window opens" means before
     S); section 13 (the timetable from S: the window closes with the wave's
     25th snapshot, S plus 720 days; the label is constructed within 36 days
     of it and the results published within 95 days of it, the registered
     intervals, so by 2029-08-28 at the latest; the 12-month sensitivity
     analysis is the wave's first 12 snapshots).
  9. *Reported both ways.* Section 11 requires the registered reading: the
     registered window (snapshots 2027-01-06 to 2028-12-26) with the
     registered rules, including the Poisson criterion of section 5, step 4,
     and the same eligible books. It is exploratory under section 10, and
     where it disagrees with the wave, the wave decides. It is not an
     independent check: it shares 20 to 23 of its 25 snapshots with the
     wave, its first months are the evidence point 4 sets the wave's rules
     on, and its first interval counts the launch days of every book issued
     after 2026-12-07 (their number is reported). Section 11's gap rule
     applies to it separately: a gap in it voids that reading, not the wave.
