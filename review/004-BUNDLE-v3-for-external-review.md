# Review request: a draft amendment to a pre-registration

This file is self-contained: everything needed is below. You have no access
to the project's files and cannot run code, so do not ask for either.

## Your role and task

You are an independent, sceptical methods reviewer. Review the **draft
amendment** in Part 2 against the **registration excerpts** in Part 3. The
amendment is to be filed in the next few hours, before the snapshot of
2026-12-07 exists, so judge it as written now.

Write a review with this structure:

1. **Verdict**, one paragraph: file as is / file after fixes / do not file.
2. **Findings**, most severe first. For each: severity (*blocking*: must fix
   before filing; *important*; or *minor*), the draft point and registration
   section concerned, what is wrong, and a concrete fix, with proposed
   wording where useful.
3. **Answers** to the six questions below, briefly.

Be concrete and cite passages. Do not pad, and do not restate the draft.

The grid dates in the draft have been verified independently (anchor
2026-11-07, every 30 days: 2026-12-07, 2027-01-06, 2027-02-05, 2027-03-07,
2027-04-06, 2027-05-06, 2027-06-05; a wave starting 2027-03-07 ends
2029-02-24, one starting 2027-06-05 ends 2029-05-25). Take them as given
unless you see a logical error in how they are used.

## Questions

This is the third round. Version 2 was reviewed and found to (a) read the
lag-3 correlation against thresholds defined for lag 1, (b) let a permanent
early gap force the latest start, (c) claim more blindness than was true,
(d) leave the analyst a choice among corrective options after seeing the
floor's persistence, and (e) report a "registered" reading that applied the
amended rules. Version 3 answers these. Check above all that the fixes
work and introduced no new problem.

1. **Remaining degrees of freedom.** Is there still any choice the analyst
   can make after seeing data that changes the outcome or its reading?
   Check point 3 (opening, now four consecutive good snapshots, a named set
   of copies, a catalogue rule) and point 4 (numbers filed later, rules
   fixed now).
2. **Point 4(d).** If the floor reads persistent, the label now stands and
   two analyses are reported instead of any correction. Is that defensible,
   and are the two analyses well specified?
3. **Point 4(c).** Is the noise rule, with deciles from the first two
   pre-S windows and the standard deviation from the last two, sound and
   unambiguous? Is stating the independence assumption enough?
4. **Point 4(b).** Is reading the lag-1 average (three pairs) against
   0.3/0.7, with lags 2 and 3 as description only, now coherent with the
   December test?
5. **Consistency.** Does anything in the draft contradict the excerpts, or
   leave standing a passage it should edit? Point 8 says the draft governs
   until the edits are made; is that adequate?
6. **New problems.** Anything the revision introduced, or that a sceptical
   reader would still object to.

# Part 1: Background

The project labels books on Project Gutenberg (PG) as successes or failures
by their share of PG's downloads over a fixed window, then tests whether a
classifier reading only the text predicts the label beyond what
bibliographic information (genre, length, date added, id) does. The
registration (Part 3) was written on 2026-11-07, before any of the window's
data exist.

PG publishes, per book, a trailing 30-day download count (unique address-
days; addresses fetching over 100 books a day excluded as robots). The
project snapshots it every 30 days on a grid anchored at 2026-11-07, so
consecutive snapshots count disjoint 30-day windows and the label sums 25 of
them.

**The floor.** In the first snapshot (2026-11-07), books with no downloads
at all in 2018 now get a median of about 400 downloads a month (English
texts: median 423, standard deviation 173, where Poisson counting would give
about 21). It is almost certainly automated traffic that PG's robot filter
misses. The catalogue's 20th percentile, near where the label's lower cut
falls, lies inside this floor.

**The December test** (Part 3, amendment of 2026-11-23, point 4): the
Spearman correlation between the 2026-11-07 and 2026-12-07 counts on the
339 "calibration books" (English texts with no downloads in 2018), read
against 0.3 (noise) and 0.7 (persistent). Its script was committed on
2026-12-04, before the second snapshot exists. With 339 books, one pair's
95% bootstrap interval is about ±0.09.

**The decision the draft implements (the project owner's).** Open the wave
later than registered, so that four pre-window windows exist and the floor's
persistence can be measured at lags 1 to 3 before any wave window is
counted. Three options were considered: open as registered; open on a fixed
later date; open by a pre-registered rule. A free choice of start after
seeing data was rejected as double-dipping. Two earlier
versions were reviewed; version 3 moves the start only on missing data,
fixes every rule's form now, and leaves only the rules' numbers to be
computed from the pre-window windows.

# Part 2: The draft amendment (version 3)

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

# Part 3: Excerpts of the registration (PREREGISTRATION.md)

Sections in full unless marked; omitted sections are marked [...].

# Pre-registration: label wave 2027–2028

**Status.** Written 2026-11-07, before any download series exists for the
window it describes. The commit that adds this file is the registration. Any
change made after the window opens is an amendment under section 11, dated and
published, and the analysis is reported both ways.

The document is deliberately literal. "Wave" means a labelling run over a fixed
calendar window; "added" means the date Project Gutenberg issued the ebook. No
term here is a metaphor for something else.

---

## 1. The claim under test

The project's question is whether writing style predicts the success of a novel.
Two claims are separated, because only the second one is interesting:

- **H1 (learnability).** A text model predicts the label better than chance
  within the wave.
- **H2 (beyond bibliographic information).** A classifier that reads only the
  text knows something about the label that bibliographic information (genre,
  length, dates, ebook number: section 6) does not: added to the bibliographic
  baseline as one score, it predicts the label better than the baseline
  alone.

H1 can be true for a label that is mostly a proxy for era, length and genre.
H2 is the claim the project exists to test, and it is the primary endpoint.
If H2 fails, the honest publication is a dataset and a negative result, not a
style claim. If it holds, it is still not a style claim by itself: the text
model reads content as well as style. Only the style-restricted model of
section 6 speaks to style, and it is exploratory (amendment of 2026-11-23,
section 11).

## 2. Outcome definition

**Success** is the downloads a book accumulates during the wave window,
divided by Project Gutenberg's total downloads in the same months.

- The window is **2027-01-01 to 2028-12-31**, 24 months, identical for every
  book in the wave.
- Per-month counts are obtained from the trailing 30-day counter by taking one
  snapshot every 30 days on a fixed grid anchored at the first snapshot
  (`2026-11-07`: `2026-12-07`, `2027-01-06`, `2027-02-05`, …), so consecutive
  snapshots are disjoint windows and the sum is the window total without
  deconvolution. A calendar rule cannot deliver this: the same day of each month
  is 28 days in February, which counts two days twice, and 31 days elsewhere,
  which leaves a one-day hole.
- The window is measured by the snapshots dated inside it. On that grid there
  are **25**, from `2027-01-06` to `2028-12-26`, whose windows cover 750 days
  beginning `2026-12-07`. The effective period is therefore 750 days rather
  than the 731 of the calendar window. It is identical for every book, and the
  divisor is summed over the same 25 snapshots, so the difference cancels in
  `share_per_million`; it is recorded here so that no later reader supposes
  731 days were measured.
- The site total is read from the same source on the same days. The divisor is
  per million downloads, so the outcome is "share of platform attention", not a
  raw count.
- This is **not** lifetime success. It is attention during two named years. The
  documentation must say so wherever the label is used.

The divisor exists because platform scale changes; without it, waves are not
comparable and the 2027–2028 window would be a measurement of Gutenberg's
traffic growth rather than of books.

## 3. Population and eligibility

A book is eligible for the wave if **all** of the following hold at
2026-12-31:

1. It is in the Project Gutenberg catalogue as `Type == "Text"` and
   `Language == "en"`.
2. `date_added` (the catalogue's `Issued` date) is on or before 2026-12-31, so
   that at least one month of its life on the platform precedes the window.
3. It is assigned to at least one genre stratum by the subject-heading map
   (`inst/extdata/genre_subjects.csv`, the successor to the bookshelf
   allow-list, pinned by hash at freeze; section 11, 2026-11-20).
4. It has extractable text.

Books added during the window do not join it. They join the next wave. This is
the cost of equal exposure and it is accepted.

**Why the wave is not an intake year.** Books added in 2027 number roughly 430
in the eight genres (5,581 genre-subject English texts arrived 2014–2026, about
430 a year). Split across eight genres that is ~54 per genre; a 20th/80th
percentile trim would leave ~11 per class, too few to label. The wave admits
every eligible book, which keeps exposure equal without shrinking the pool.

[... section 4, instrumentation, omitted ...]

## 5. Label construction

Fixed order of operations. No step may be reordered after the window opens.

1. Sum the counts of every snapshot dated inside the window — 25 of them on the
   anchored grid (section 2) — per book.
2. Divide by the site total for the same months; multiply by 1e6. This is
   `share_per_million`.
3. Within each stratum (section 11, 2026-11-20), compute the 20th and 80th
   percentiles of `share_per_million` across eligible books.
4. **Noise separation.** The band must satisfy
   `c_hi - c_lo >= 4 * sqrt(c_lo)` in downloads, where `c_lo` and `c_hi` are
   the cuts expressed as counts. If it does not, widen the band symmetrically
   (10th/90th, then 5th/95th) until it does, and report which percentile was
   used. This is a property of the counts, not of the outcome.
5. **Class size.** Each stratum must yield at least 50 books per class. If it
   does not at the chosen percentile, it is reported and not analysed
   separately; its books stay in Fiction and All (section 11, 2026-11-20,
   which withdrew the merge partners).
6. **Author cap.** At most 2 books per author per genre, selected with
   `set.seed(42)` over a sorted author list. This mirrors the 2013 corpus,
   where the cap was 2 per genre.
7. Books in the band are **unlabelled**, not assigned to either class.

Percentiles are used rather than absolute thresholds because the scale of the
counter is not stable across years; the 2013 thresholds (7–224 downloads) are
meaningless against today's counts.

The band is deliberately wide. A book inside it is one whose class the counter
cannot settle, and leaving it unlabelled converts measurement noise into lost
coverage instead of a wrong label. The 2013 corpus's own audit measured the
cost: 84 books sit within ±2 standard errors of a median cut, against 11 near a
90th-percentile cut.

[... sections 5.5, 5.6 omitted ...]

## 6. Folds and models

- **Folds**: 5 author-grouped folds from `inst/extdata/author_folds.csv`, or a
  successor table with the same property, pinned by hash at freeze. The
  frozen `fold` column in `novels` is not author-disjoint (85 of 514 authors
  span folds) and must not be used.
- **Text model**: TF-IDF (unigrams, as in the existing pipeline) with
  `glmnet`, `family = "binomial"`, `type.measure = "auc"`, inner `foldid`
  grouped by author. Alpha selected by inner cross-validation, not by the outer
  test folds; the selected alpha is reported.
- **Bibliographic baseline**: logistic regression on
  `genre + log10(text length) + log10(date_added as an ordinal) +
  log10(gutenberg_id) + publication year`, if publication year is available
  at freeze. If it is not, the baseline is `genre + log10(text length) +
  log10(date_added) + log10(gutenberg_id)` and the omission is reported. The
  `gutenberg_id` term was added by the amendment of 2026-11-23 (section 11).
  These covariates are what this registration calls **bibliographic
  information**: what is known about a book without reading it.
- **Bibliographic information is a yardstick, never an input.** The text model reads only
  the text. H2 is judged by a small **stacked model** (the primary
  comparison, amendment of 2026-11-23): logistic regression of the label on
  the baseline's covariates plus one more column, the text model's score.
  Training books' scores are pre-validated (each scored by a text model that
  did not see it); test books are scored by the text model fitted on the
  whole training fold.
- **Style-restricted model** (exploratory): a second text model, on
  features that carry little content (amendment of 2026-11-23), judged
  against the bibliographic baseline in the same stacked form.
- **All models** are fitted on the same rows and the same folds.

## 7. Primary analysis and power

**Endpoint.** Within the Novels stratum (section 11, 2026-11-20), paired
difference in held-out AUC, stacked minus bibliographic (section 11,
2026-11-23), computed once per fold and averaged over the 5 folds. Positive
means the pure-text classifier added to the bibliographic baseline.

**Inference.** A 95% bootstrap CI over books, resampling whole authors, not
rows, so the CI respects the fold structure. The paired t across 5 folds is
reported as a secondary check.

**Minimum detectable effect.** From the 2013 corpus, the paired fold-level SD
of the stacked difference is about 0.022 at ~151 test books per fold
(amendment of 2026-11-23, section 11, point 5). With the wave's expected
~2,000 books (~400 per fold), the SD scales as the square root of test size:
about 0.013. At 5 folds, one-sided α = 0.05 and power 0.8, the detectable
difference is `(2.132 + 0.842) * 0.013 / sqrt(5) ≈ 0.018`. (As registered,
for the text-minus-bibliographic comparison: SD 0.068, scaled 0.042, about
0.056.)

**Declared minimum effect of interest: 0.05 AUC.** As registered, this was
the smallest difference the design could detect. The amended design detects
about 0.018, so 0.05 is kept as a substantive bar, the smallest gain worth
calling a result, not as a limit of the design. It is not lowered after the
2013 estimates were seen (section 11, 2026-11-23, point 5).

## 8. Decision rules

- **H2 is supported** only if the bootstrap CI for the paired difference lies
  entirely above 0 *and* the point estimate is at least 0.05.
- **H2 is rejected** if the CI includes 0 or the estimate is below 0.05.
- **Inconclusive** is a permitted and reportable outcome.
- A result on H1 with H2 rejected is reported as "the label is learnable from
  the bibliographic record", which is a statement about the label.

## 9. Audit gates

The five tests in `data-raw/label-audit.R` are run on the constructed label
before any modelling. A wave that fails a gate is reported, not silently fixed.

| gate | rule |
|---|---|
| artefacts | report zero-download books, count under 5 and under 30, top-decile share, duplicate titles. No book with 0 downloads may enter the labelled set. |
| stability | bootstrap over books, rule re-derived per resample: flip rate ≤ 2%. |
| reliability | empirical month-to-month dispersion over the first 12 snapshots; if it exceeds Poisson, the band is widened under section 5 step 4 *before* labelling, and the change is recorded in the snapshot log. |
| predictability | the bibliographic baseline AUC is reported whether or not H2 is supported. |
| agreement | not available for this wave. No second source has sufficient coverage (Wikidata P2034 reaches 15.4% of the 2013 corpus; Open Library ratings reach 4.4% with at least five ratings). Reported as absent, not as passed. |

## 10. Multiplicity

One primary endpoint (section 7). Every additional comparison — sensitivity
windows, per-genre models, the author-productivity model, the registered
text-minus-bibliographic difference, the comparisons with section 6's
original baseline and with subject headings, the style-restricted model,
the feature-family contest — is labelled
exploratory and reported without significance claims. The five audit gates are
not hypotheses and are not corrected.


## 11. Deviations

- Amendments are dated, appended to this file, and published with the analysis.
- **2026-11-25 — the 2013 scrape was about 5 November 2012, not May.**
[... amendment of 2026-11-25 omitted ...]

- **2026-11-23 — the counter's floor, and monitoring its reliability.**
  1. *Findings.* (a) The 2013 count was not cumulative. The Wayback Machine's
     captures of book 215's page read "Downloads 3796" (2011-07-16), 3434
     (2012-05-02), 3423 (2012-10-18) and 3802 (2013-01-17), and from
     2013-04-30 "downloads in the last 30 days"; a count that falls is not a
     running total. The corpus's 3,433 for book 215 dates its scrape to about
     May 2012. The 2013 labels and the wave therefore read the same kind of
     counter, a trailing window. (b) A third reading exists: the Standardized
     Project Gutenberg Corpus's metadata of 2018-07-18 (Zenodo
     10.5281/zenodo.2422561) carries the counter for all 751 books, and
     reproduces the 2013 labels at AUC 0.989 (2026-11-07: 0.899). (c) The
     counter now has a floor. Books with no downloads in 2018 get a median
     of 395 a month in the 2026-11-07 snapshot; English texts among them,
     423, with a standard deviation of 173 where Poisson counting would give
     21. Across the catalogue the ratio of the 80th to the 20th percentile
     fell from about 7 (2018) to about 2 (2026), and the catalogue's 20th
     percentile (401 in that snapshot) lies inside the floor's own spread.
     The wave's own cuts, within its strata and over 25 windows, do not yet
     exist. The floor is almost certainly automated traffic. Its catalogue
     covariates (id, year added, authors, title length, subjects) predict
     about a third of its log variance on English texts (10-fold
     cross-validated R² 0.34, `data-raw/floor-calibration.R`).
  2. *The floor is not subtracted from the label.* Its predictable part is
     predicted from bibliographic information, including the baseline's own
     id and date added. Subtracting it would put bibliographic information
     into the outcome, which the amendment of 2026-11-23 (point 2) forbids.
     A constant floor would change no rank and so no label. The outcome of
     section 2 stands.
  3. *Monitoring, not peeking.* After each snapshot, and only from counts:
     the split-half reliability of the window so far (the sum of the odd
     windows against the sum of the even ones, Spearman correlation stepped
     up by Spearman-Brown), and the share of books placed in the same class
     (above the 80th or below the 20th percentile) by both halves; for all
     eligible books, for the bottom quintile, and for the calibration books
     (English texts with no downloads in 2018). These are published as they
     are computed. No interim label is built, nothing is paired with a text
     or a feature, and no window length, cut or rule is changed on their
     evidence during the window. The full reliability curve is reported with
     the results.
  4. *The December test, fixed now.* The snapshots of 2026-11-07 and
     2026-12-07 measure disjoint windows, both before the wave's. On the
     calibration books, the Spearman correlation of their two counts
     estimates how much of the floor persists from one month to the next.
     Read in advance: below **0.3**, the floor is mostly month-to-month
     noise, which the sum of 25 windows shrinks; above **0.7**, it is mostly
     a persistent property of each book, which summing does not remove, and
     the label is reconsidered by amendment before 2027-01-01; between them,
     both, reported as such. A correlation above 0.7 cannot tell persistent
     automated traffic from readers the calibration books have gained since
     2018; the amendment it triggers decides which it is. The same
     correlation is reported for all eligible books and for the bottom
     quintile, as the first point of the curve of point 3.
  5. *The noise-separation rule (section 5, step 4) assumes Poisson
     counting,* and the floor's spread is about eight times that. A
     replacement based on the floor's measured spread is decided with the
     December result, by amendment before 2027-01-01.
  6. *A filter at source is a change of scale.* If Project Gutenberg starts
     removing automated traffic during the window, the floor drops in a step.
     That is not a change of the counter's definition: the same books are
     counted over the same trailing window, with less noise. A floor removed
     evenly changes no book's rank within a window, and the share of section 2
     absorbs the change in the site total, so the wave continues. The step is
     dated from the calibration books' counts and reported, and the
     reliability of point 3 is reported before and after it. A change that is
     not confined to the floor (a new window length, a cumulative count, books
     counted differently) remains a changed counter, and section 11 suspends
     the wave.

  The rule on a changed counter (this section) is edited to point to point 6.
  Section 5 is not yet edited; the amendment that follows the December test
  will edit it.
[... other amendments omitted ...]

- **2026-11-20 — if the 2026-12-31 catalogue cannot be retrieved.** Project
  Gutenberg has served a maintenance page since at least 2026-11-17.
  Eligibility is fixed from the first `pg_catalog.csv` that Project
  Gutenberg regenerated on or after 2026-12-31 (by its `Last-Modified`) and
  that is retrieved by 2027-01-31. The cut-off stays `Issued` ≤ 2026-12-31, so
  the population does not change. Only the Type, Language and Bookshelves are
  read up to a month later, and those fields are not downloads, so they reveal
  nothing about the outcome. Mirrors are not used: on 2026-11-20 they served
  copies frozen weeks earlier. If no qualifying catalogue is retrieved by
  2027-01-31, the wave's start is revisited and amended before any window data
  are used.
[... other amendments omitted ...]

- An amendment that changes the outcome definition, the percentile rule, the
  folds or the endpoint means the wave is reported **both** as registered and
  as amended.
- A snapshot gap longer than one month inside the window invalidates the wave;
  the next eligible window is 2030–2031.
- If the counter's definition changes at source (for example, the 30-day window
  is replaced by a cumulative count), the wave is suspended and the registration
  is revised before restarting. A changed counter is a different instrument. A
  filter of automated traffic is not a change of definition (amendment of
  2026-11-23, the counter's floor, point 6).


## 12. Not covered by this registration

These are real dependencies, and they must be resolved and recorded **before
the window opens**. They are listed so that their absence cannot be discovered
after the fact:

1. **Genre assignment for books outside the 2013 corpus.** The allow-list
[... rest of section 12 omitted ...]

## 13. Freeze and publication

| date | event |
|---|---|
| 2026-11-30 | instrumentation running; first snapshot taken (trial, not part of any window) |
| 2026-12-31 | registration frozen; eligibility fixed from the catalogue of that date |
| 2027-01-01 | window opens |
| 2028-12-31 | window closes |
| 2029-01-31 | last snapshot for the window retrieved; label constructed |
| 2029-03-31 | audit run; models fitted; results published with this document |

The first snapshot was taken **2026-11-07** (trial), ahead of the date below and
not part of any window; the series then runs every 30 days from that anchor. It
is stored as `data-raw/snapshots/2026-11-07/`.

The 12-month window (2027 only) is reported as a pre-declared sensitivity
analysis alongside the primary 24-month result. It is not a fallback: the
primary result stands or falls on 24 months.
