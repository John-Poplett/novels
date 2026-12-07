# Review request: a draft amendment to a pre-registration (round 005)

This file is self-contained: everything needed is below. You have no access
to the project's files and cannot run code, so do not ask for either. Where
Part 1 names a file or section, its text is in Part 2 (the draft) or Part 3
(verbatim excerpts of `PREREGISTRATION.md` and the header of
`data-raw/december-test.R`). Return your review as text, not as a file.

# Part 1: the brief

**What to review:** `review/005-DRAFT-amendment-lower-cut.md`, a draft
amendment to `PREREGISTRATION.md`, the registration of a label wave. A
book's success is its share of Project Gutenberg downloads, summed over 25
snapshots of a trailing 30-day counter on an anchored 30-day grid. The
label is the top fifth against the bottom fifth of each genre stratum. The
middle is a band that stays unlabelled.

**Your role:** an independent, sceptical methods reviewer. You did not write
the draft and owe it nothing. The project owner will decide on the strength
of your recommendation, so make it one they can act on.

**Deadline you are judging against:** the amendment is either filed before
the snapshot of 2026-12-07 is retrieved (22:00 CST on 2026-12-06) or not
filed at all. After that, a rule fixed "without sight of the data" can no
longer be claimed. Judge it as something that has to be fileable today.
A fix that needs data, simulation or a week of work is not mandatory; it is
a reason to reject, or a note for later.

## Background, all in `PREREGISTRATION.md`

- Status paragraph (top): an amendment made after the window opens is
  reported both ways.
- Section 2 (outcome), section 3 (eligibility), section 5 (label
  construction: step 3 the percentile cuts, step 4 the noise-separation rule
  with its widening sequence, step 5 the 50-per-class minimum), section 7
  (primary endpoint, Novels stratum), section 8 (decision rules), section 9
  (audit gates, especially stability), section 10 (multiplicity),
  section 13 (timetable).
- Section 11, the amendment of **2026-12-04** (the wave opens after four
  pre-window windows). Point 4 fixes rules whose numbers come from the
  pre-window snapshots W. 4(b) is the persistence reading and 4(c) the noise
  rule. **4(d)** is what this draft completes: on a persistent reading the
  label stands and three analyses measure the damage.
- Section 11, the amendment of **2026-11-23**, "the counter's floor"
  (points 1 to 6). Point 2 forbids subtracting the floor. Point 4 is the
  December test, with thresholds 0.3 and 0.7. Point 6 covers a filter at
  source.
- Section 11, the amendment of **2026-11-20** (genre strata; Novels is
  primary).
- `data-raw/december-test.R` and `R/floorPersistence.R`: how the calibration
  books and the persistence correlation are defined.

**Facts to take as given:** the calibration set (English texts with no
downloads in 2018) is 339 books. In the 2026-11-07 snapshot, the only one
analysed so far, they have a median of 423 downloads and an SD of 173. The
catalogue's 20th percentile in that snapshot is 401, and its 80th/20th
ratio is about 2. No count from any later snapshot has been seen. The
draft's estimate that the floor's 90th percentile sits near the catalogue's
60th percentile assumes a normal spread. It is labelled rough, so check its
arithmetic and treat it as an order of magnitude.

**History you should know:** the owner decided on 2026-12-04 to add a
*mechanical* correction: a rule fixed in advance, with no analyst
discretion. An earlier idea of picking the corrected books from a closed list
was rejected because the list would have been chosen after seeing the data.
The draft's front section ("Choices this draft makes") states its four
choices and the alternatives considered. The amendment text proper is
everything below the `---` rule.

## Questions

1. **Consistency.** Does the draft contradict, or forget to edit, any passage
   of the registration, in particular sections 5, 8, 9, 10, 13 and points
   4(b) to 4(d) and 9 of the amendment of 2026-12-04? Its point 7 lists the
   sections it edits. Is that list complete?
2. **Does the correction correct?** On a persistent floor, does raising only
   the lower cut to the floor's 90th percentile make "failure" mean "not
   distinguishable from a book with no readers"? Consider books with a high
   floor and no readers, books with readers and a low floor, and the
   success class. Is leaving the upper cut alone defensible?
3. **Researcher degrees of freedom.** The 90th percentile, the minimum of
   100 calibration books, the 0.7 trigger and the "rank, not count" transfer
   are all fixed now. Was any of them chosen with knowledge that could favour
   a result, for example the 2026-11-07 numbers quoted in the draft? Is the
   hard switch at 0.7 a problem? A reading of 0.69 and one of 0.71 give very
   different labels.
4. **Carrying the floor from W into the wave as a rank `q`** (draft points 3
   and 4). Is it valid when the wave's eligible books include books that are
   not estimation books in W, when strata change composition between W and
   the wave, and when there is a filter at source (2026-11-23, point 6)? Is
   the 90th percentile of 339 books, or of fewer once restricted to
   estimation books, estimated precisely enough to set a cut?
5. **The band and class sizes** (draft point 4). With the lower cut pinned,
   widening moves the upper cut alone. Is that right, or should the noise
   rule be read differently on a raised cut? Is making H2 *inconclusive*
   when Novels cannot be labelled the right fallback, against the
   alternative of falling back to the uncorrected label?
6. **Reported both ways** (draft point 5). Is the primary/exploratory swap
   by reading sound? Does redefining failure count as a change of outcome
   definition under the Status paragraph and section 11, and does the draft
   handle it as one?
7. **Anything a sceptical reader of the published result would object to.**

## What to deliver

Write `review/005-REVIEW-<reviewer>.md` (or return the text) with exactly
these parts:

1. **Recommendation.** Exactly one of:
   - **ADOPT** as drafted.
   - **ADOPT WITH FIXES**: filed only after the mandatory fixes of part 3.
   - **REJECT**: not filed. Give the specific findings that make it unfixable
     by tonight, or that make the correction worse than leaving point 4(d)
     as it stands, and say what, if anything, should be done instead.

   Follow it with one paragraph of reasons that cites finding IDs.
2. **Findings.** Number them F1, F2, … and order them most severe first. For
   each:
   - severity: *blocking* (the amendment must not be filed with it),
     *important*, or *minor*;
   - where: the draft point, and the registration section or amendment point
     concerned;
   - what is wrong, concretely, with the passage quoted or cited;
   - why it matters to the result or to its credibility.

   A finding is a defect or a risk, not a preference. Agreement with a
   choice is not a finding; put it under part 4 if it is worth saying.
3. **Fixes** (for ADOPT WITH FIXES; for REJECT, only if a fix would reverse
   the recommendation).
   - **Mandatory fixes M1, M2, …**: each names the finding(s) it resolves
     (every *blocking* finding needs one) and gives replacement wording for
     the draft, ready to paste.
   - **Optional fixes O1, O2, …**: each names its finding(s), with wording or
     a one-line description, and why it is worth doing.
   - Every fix cites at least one finding, and every *blocking* or
     *important* finding is either fixed or explicitly left alone with a
     reason.
4. **Answers** to questions 1 to 7, briefly, citing finding IDs where they
   overlap.

Be concrete; cite passages. Do not restate the draft, and do not pad. Check
arithmetic rather than assume it. If you cannot verify a claim from the
files, say so rather than guess.

# Part 2: the draft under review (`review/005-DRAFT-amendment-lower-cut.md`)

## DRAFT amendment, version 1: if the floor persists, the lower cut rises above it

Version 1 of 2026-12-05. Not yet part of PREREGISTRATION.md. It must be
filed, with the section edits of point 7 in the same commit, before the
snapshot of 2026-12-07 is retrieved (04:00 UTC on 2026-12-07, 22:00 CST on
2026-12-06), so that its first sentence stays true.

### Choices this draft makes, for review

The decision of 2026-12-04 fixed the idea: on a persistent reading, raise
only the lower cut to just above the calibration books' floor and leave the
upper cut alone, with the 4(d) analyses reported either way. It left four
choices open. Each is answered below; the alternatives are listed so a
reviewer can push back on the choice rather than only on the wording.

1. **Which percentile of the floor.** The 90th percentile of the calibration
   books' per-book mean count over W. Alternatives: the 75th (fewer books
   moved, more floor left in the band) or the median (only the floor's
   lower half is cleared, which hardly corrects anything). Rough scale, from
   the one window already analysed (2026-11-07, catalogue-wide, one window,
   no stratum, assuming a roughly normal spread): the English calibration
   books' median 423 and SD 173 put a 90th percentile near 645. With the
   catalogue's 20th percentile at 401 and its 80/20 ratio near 2, that is
   somewhere around the catalogue's 60th percentile. **So on a persistent
   reading the failure class could be most of a stratum, and the band
   between the cuts narrow.** That is what the correction means, not a
   by-product of it, but it should be chosen knowing the size.
2. **Which estimate, on which scale.** The floor is located on W, as point 4
   of the amendment of 2026-12-04 locates every other number, and carried
   into the wave as a **rank**, not a count: `q`, the share of a stratum's
   estimation books whose mean over W is at or below the floor level. The
   wave's lower cut is then the stratum's `q`th percentile of
   `share_per_million`. A rank is immune to a change in the site total and
   needs no conversion between W's counts and the wave's shares. Its cost:
   if a filter at source (amendment of 2026-11-23, point 6) lowers the floor
   during the wave, `q` is then too high, which costs coverage and band
   width, not bias. The alternative, locating the floor on the calibration
   books' counts in the wave itself, tracks such a step, but it sets a cut
   from wave data, which point 4 was written to avoid.
3. **A stratum that cannot be labelled after the cut moves.** Contrary to the
   note of 2026-12-04, raising the lower cut cannot shrink the failure class:
   it only adds books to it. What it can break is the band. With the lower
   cut pinned, section 5, step 4's widening moves the upper cut alone
   (90th, then 95th), and that shrinks the success class: at the 95th
   percentile a stratum needs about 1,000 eligible books before the author
   cap to reach 50 successes. A stratum that fails is reported and not
   analysed separately, as now. **For Novels this would leave the primary
   endpoint without a label;** the draft makes H2 *inconclusive* under
   section 8 in that case, with the uncorrected label's analysis reported as
   exploratory. The alternative, falling back to the uncorrected label for
   the primary, would test H2 on the label this amendment says is
   contaminated.
4. **What triggers it, and the both-ways reading.** The trigger is point
   4(b)'s reading (three lag-1 pairs on the regular timetable, including the
   December test's pair), not the December test's alone; the December test
   decides only if (b) cannot be computed. Only *persistent* (above 0.7)
   triggers; *between* does not, keeping the registered thresholds' meaning.
   Whatever the reading, both labels are constructed and reported: the
   corrected one is primary when the reading is persistent and exploratory
   otherwise, and the other way round for the uncorrected one.

Not changed: the upper cut's percentile (80th, widened only by step 4),
point 2 of the amendment of 2026-11-23 (no floor is subtracted from any
count), and the 4(d) analyses, which are run on every reading.

---

- **2026-12-05 — if the floor persists, the lower cut rises above it.**
  Committed before the snapshot of 2026-12-07 was retrieved and before
  `data-raw/december-test.R` was run: no count from any snapshot later than
  2026-11-07 had been seen when this was adopted. It completes point 4(d) of
  the amendment of 2026-12-04, which kept the label unchanged on a
  persistent reading and measured the damage; this amendment corrects the
  label by a rule fixed now, and keeps the measurements.
  1. *Why.* A persistent floor that varies between books puts in the failure
     class the books the counter's automated traffic visits least, whether
     or not anyone reads them, and lets a book with a high floor and no
     readers escape it. No band removes this (point 4(c) of the amendment of
     2026-12-04), and subtracting the floor is forbidden (point 2 of the
     amendment of 2026-11-23). Raising the lower cut above the floor changes
     what failure means, from "in the bottom fifth" to "not distinguishable
     from a book with no readers in 2018", which is the claim the label was
     meant to make. The upper cut is left alone: a success is still in the
     top fifth.
  2. *The trigger.* The rule applies when point 4(b) of the amendment of
     2026-12-04 reads *persistent*: the calibration books' lag-1 average over
     W, on its point estimate, above 0.7. If W allows no lag-1 pair, the
     December test's reading decides in its place. A reading of *noise* or
     *between* leaves section 5 as it stands.
  3. *The floor level, fixed on W.* `f` is the 90th percentile, over the
     calibration books among the estimation books of point 4 of the
     amendment of 2026-12-04, of each book's mean count over the windows of
     W. If fewer than 100 calibration books qualify, `f` is not computed, the
     rule does not apply, and that is reported. For each stratum, `q` is the
     percentage of the stratum's estimation books whose mean count over W is
     at or below `f`. `f`, each stratum's `q` and the number of books behind
     each are filed with point 4's numbers, before S is retrieved.
  4. *The cut.* In section 5, after step 3: if the rule applies and a
     stratum's `q` exceeds the percentile of its lower cut, the lower cut is
     the stratum's `q`th percentile of `share_per_million` across eligible
     books. It is never lowered. In step 4 the lower cut then stays at `q`,
     and the band widens by moving the upper cut alone, to the 90th and then
     the 95th percentile; if `q` is at or above the upper percentile tried,
     that step fails. A stratum whose band still fails, or whose classes
     fall below 50 under step 5, is reported and not analysed separately. If
     that stratum is Novels, the primary endpoint has no label: H2 is
     *inconclusive* under section 8, and the uncorrected label's analysis
     (point 5) is reported, exploratory. The audit's stability gate
     re-derives the cuts in each resample with `f` and `q` held at their
     filed values.
  5. *Reported both ways.* Both labels are constructed on every reading: the
     corrected one (this amendment) and the uncorrected one (section 5
     without point 4). The primary analysis uses the corrected label if the
     rule applies and the uncorrected one otherwise; the other is reported
     beside it, exploratory under section 10. If `q` is at or below the
     registered lower percentile the two labels are identical, and that is
     stated. Point 4(d) of the amendment of 2026-12-04 is run on each, and
     its statement in the paper (that failure may partly reflect the
     counter's floor) is made of the uncorrected label, and of the corrected
     one only as far as 4(d)(ii) finds the floor reaching above `f`.
  6. *What it assumes.* That a book's rank against the floor over W carries
     into the wave. A floor that fades during the wave (a filter at source,
     amendment of 2026-11-23, point 6) leaves `q` too high, which costs
     coverage, not validity; the step is dated and reported as that point
     requires. Books issued too late to be estimation books are labelled by
     the stratum's `q` all the same, since `q` is a percentile, not a
     per-book judgement. And a cut at the floor's 90th percentile leaves a
     tenth of the calibration books' floor above it: point 4(d)(ii) reports
     how far into the success class that tenth reaches.
  7. *Sections edited in this commit.* Section 5, step 3 (the raised lower
     cut, as point 4) and step 4 (on a raised lower cut, the band widens
     upward only); section 8 (H2 is *inconclusive* when Novels has no
     label); section 9 (the stability gate holds `f` and `q` fixed);
     section 10 (adds the second label of point 5 to the exploratory
     comparisons); section 13 (the row for point 4's numbers adds `f` and
     each stratum's `q`). Point 4(d) of the amendment of 2026-12-04 is
     edited to say "the label stands, unless the amendment of 2026-12-05
     applies".

# Part 3: registration excerpts (`PREREGISTRATION.md`, verbatim)

## Status paragraph

**Status.** Written 2026-11-07, before any download series exists for the
window it describes. The commit that adds this file is the registration. Any
change made after the window opens is an amendment under section 11, dated and
published, and the analysis is reported both ways. As registered, the window
was 2027-01-01 to 2028-12-31; the amendment of 2026-12-04 (section 11) opens
it after four pre-window windows instead, with the snapshot of 2027-03-07
unless snapshots are missing, and by that of 2027-06-05 at the latest.

## Section 2. Outcome definition

**Success** is the downloads a book accumulates during the wave window,
divided by Project Gutenberg's total downloads in the same months.

- The window is **25 consecutive grid snapshots**, from the wave's first
  snapshot S, identical for every book in the wave. S is the snapshot of
  2027-03-07 unless pre-window snapshots are missing, and that of 2027-06-05
  at the latest (amendment of 2026-12-04, section 11, points 2 and 3). As
  registered, the window was 2027-01-01 to 2028-12-31, 24 months.
- Per-month counts are obtained from the trailing 30-day counter by taking one
  snapshot every 30 days on a fixed grid anchored at the first snapshot
  (`2026-11-07`: `2026-12-07`, `2027-01-06`, `2027-02-05`, …), so consecutive
  snapshots are disjoint windows and the sum is the window total without
  deconvolution. A calendar rule cannot deliver this: the same day of each month
  is 28 days in February, which counts two days twice, and 31 days elsewhere,
  which leaves a one-day hole.
- The window is measured by its 25 snapshots, from S to S plus 720 days,
  whose windows cover **750 days** beginning on the date of the grid snapshot
  before S: with no snapshot missing, `2027-03-07` to `2029-02-24`, beginning
  `2027-02-05`. (As registered, the 25 snapshots dated inside the calendar
  window, `2027-01-06` to `2028-12-26`, beginning `2026-12-07`: 750 days
  rather than the 731 of the calendar window.) It is identical for every
  book, and the
  divisor is summed over the same 25 snapshots, so the difference cancels in
  `share_per_million`; it is recorded here so that no later reader supposes
  731 days were measured.
- The site total is read from the same source on the same days. The divisor is
  per million downloads, so the outcome is "share of platform attention", not a
  raw count.
- This is **not** lifetime success. It is attention during the wave's 750
  days. The
  documentation must say so wherever the label is used.

The divisor exists because platform scale changes; without it, waves are not
comparable and the wave's window would be a measurement of Gutenberg's
traffic growth rather than of books.

## Section 3. Population and eligibility

A book is eligible for the wave if **all** of the following hold at
2026-12-31:

1. It is in the Project Gutenberg catalogue as `Type == "Text"` and
   `Language == "en"`.
2. `date_added` (the catalogue's `Issued` date) is on or before 2026-12-31, so
   that at least 36 days of its life on the platform precede the wave's first
   counted interval (amendment of 2026-12-04, section 11, point 6).
3. It is assigned to at least one genre stratum by the subject-heading map
   (`inst/extdata/genre_subjects.csv`, the successor to the bookshelf
   allow-list, pinned by hash at freeze; section 11, 2026-11-20).
4. It has extractable text.

Books added after 2026-12-31 do not join it, including those added before the
wave's first snapshot. They join the next wave. This is
the cost of equal exposure and it is accepted.

**Why the wave is not an intake year.** Books added in 2027 number roughly 430
in the eight genres (5,581 genre-subject English texts arrived 2014–2026, about
430 a year). Split across eight genres that is ~54 per genre; a 20th/80th
percentile trim would leave ~11 per class, too few to label. The wave admits
every eligible book, which keeps exposure equal without shrinking the pool.

## Section 4. Instrumentation

- One snapshot of the **entire** catalogue every 30 days, on the grid anchored
  at `2026-11-07`, at a fixed hour of the UTC day. The grid is enforced in
  code (`nextSnapshotDate()`, `writeDownloadSnapshot()`):
  - exactly 30 days after the previous snapshot: written;
  - before the next grid date, or under 30 days and off the grid: refused as
    an overlap;
  - over 30 days (a late, catch-up snapshot): written under the date it was
    taken, with its actual interval recorded as a gap;
  - under 30 days but on the grid (the snapshot after a late one): written,
    with the doubly counted days recorded. The series returns to the grid
    rather than shifting every later date.
- The schedule is executed by a **daily check**, not a calendar expression: the
  job asks whether today has reached the next grid date after the latest
  snapshot, and exits before downloading if it has not. A machine asleep on the
  due date therefore catches up on its next run instead of skipping a month, and
  the run after that is due on the grid date again. The grid's anchor is the one
  date configured in code (`SNAPSHOT_ANCHOR`).
- Stored append-only as `(gutenberg_id, snapshot_date, source, downloads)`.
  Nothing is ever overwritten.
- Provenance per snapshot: source URL, retrieval timestamp, SHA-256 of the
  payload, row count.
- Missing months are recorded as missing and never interpolated. A gap of more
  than one month in the window invalidates the wave (section 11).
- The counter's definition is recorded with the data: unique address-days,
  deduplicated per address per day, addresses exceeding 100 ebooks in a day
  excluded as robots.
- **Backfill is forbidden.** A series that starts late does not get a
  reconstructed prefix.

## Section 5. Label construction

Fixed order of operations. No step may be reordered once the wave's first
snapshot S is retrieved (amendment of 2026-12-04; as registered, after the
window opens).

1. Sum the counts of every snapshot dated inside the window — 25 of them on the
   anchored grid (section 2) — per book.
2. Divide by the site total for the same months; multiply by 1e6. This is
   `share_per_million`.
3. Within each stratum (section 11, 2026-11-20), compute the 20th and 80th
   percentiles of `share_per_million` across eligible books.
4. **Noise separation.** The band must satisfy
   `c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)` in downloads, where `c_lo` and
   `c_hi` are the cuts expressed as 25-window counts and `s(m)` is the
   within-book standard deviation of one window's count at mean level `m`,
   measured on the pre-window snapshots as the amendment of 2026-12-04
   (section 11, point 4(c)) specifies. As registered the rule was
   `c_hi - c_lo >= 4 * sqrt(c_lo)`, which assumes Poisson counting and to
   which the amended rule reduces when counts are Poisson. If it does not
   hold, widen the band symmetrically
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

## Section 7. Primary analysis and power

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

## Section 8. Decision rules

- **H2 is supported** only if the bootstrap CI for the paired difference lies
  entirely above 0 *and* the point estimate is at least 0.05.
- **H2 is rejected** if the CI includes 0 or the estimate is below 0.05.
- **Inconclusive** is a permitted and reportable outcome.
- A result on H1 with H2 rejected is reported as "the label is learnable from
  the bibliographic record", which is a statement about the label.

## Section 9. Audit gates

The five tests in `data-raw/label-audit.R` are run on the constructed label
before any modelling. A wave that fails a gate is reported, not silently fixed.

| gate | rule |
|---|---|
| artefacts | report zero-download books, count under 5 and under 30, top-decile share, duplicate titles. No book with 0 downloads may enter the labelled set. |
| stability | bootstrap over books, rule re-derived per resample: flip rate ≤ 2%. |
| reliability | empirical month-to-month dispersion over the wave's first 12 snapshots, at the decile of `c_lo / 25`, reported against the pre-window `s(c_lo / 25)` of section 5, step 4. It no longer widens the band (amendment of 2026-12-04, point 8): the rule is fixed before the wave's first snapshot is retrieved. |
| predictability | the bibliographic baseline AUC is reported whether or not H2 is supported. |
| agreement | not available for this wave. No second source has sufficient coverage (Wikidata P2034 reaches 15.4% of the 2013 corpus; Open Library ratings reach 4.4% with at least five ratings). Reported as absent, not as passed. |

## Section 10. Multiplicity

One primary endpoint (section 7). Every additional comparison — sensitivity
windows, per-genre models, the author-productivity model, the registered
text-minus-bibliographic difference, the comparisons with section 6's
original baseline and with subject headings, the style-restricted model,
the feature-family contest, the pre-window count analyses and the
registered-window reading (amendment of 2026-12-04, points 4(d) and 9) — is
labelled
exploratory and reported without significance claims. The five audit gates are
not hypotheses and are not corrected.

## Section 11 (excerpts): the amendments of 2026-12-04, 2026-11-23 (floor) and 2026-11-20 (strata)

- Amendments are dated, appended to this file, and published with the analysis.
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
     first grid snapshot T, from 2027-02-05 on, at which all of these hold:
     a. the four consecutive grid snapshots ending at T are present, each
        taken on its grid date or as a late catch-up under section 4 (the
        days a catch-up counts twice are reported with point 4's numbers);
     b. those four snapshots agree, by SHA-256, across every copy held, at
        00:00 UTC three days after T, in the locations OPERATIONS.md names
        when this amendment is filed (the collector's, `ts-appliance`,
        `gpu-box`, and the off-site copy in B2), with at least two locations
        holding one; a mismatch counts as absence under (a); and
     c. a qualifying catalogue (point 6) has been retrieved by T.
     With no failures T is 2027-02-05, S is **2027-03-07** and the wave's last
     snapshot is 2029-02-24. A missing or mismatched snapshot, or a late
     catalogue, moves T to the next grid date at which (a) to (c) hold. If
     none has by T = 2027-05-06: with a qualifying catalogue retrieved by
     then, S is **2027-06-05** (last snapshot 2029-05-25) and point 4 uses
     the good pre-S snapshots there are; without one, the wave does not
     open and the registration is revised, as for a changed instrument.
     Nothing else moves S: no condition depends on the value of any count,
     correlation or label, or on any act of the analyst.
  4. *Rules fixed now; their numbers come from the pre-S windows.* W is the
     set of pre-S snapshots: the four ending at T, or at the 2027-05-06 cap
     every good snapshot up to then. The estimation books are the books of
     each set below issued at least 30 days before the first snapshot of W
     and present in every snapshot of W (as `data-raw/december-test.R` sets
     `issued_by`). Counts only; the live counter on the site is never
     consulted. Each pair's Spearman correlation is computed as
     `R/floorPersistence.R` does at `98ce453`; for the lag averages, books
     are resampled with replacement from the books-by-W matrix, 1,000
     resamples with seed 20261207, every pair's correlation recomputed and
     averaged within each lag in each resample, and the 2.5th and 97.5th
     percentiles are the interval. The December test runs `98ce453`
     unchanged; the script for W extends it to this specification and is
     committed before T. The numbers are filed by amendment between T and
     the retrieval of S; the rules apply to the wave from this amendment's
     commit whether or not that filing is on time.
     a. *The lag profile.* The averaged correlation at each lag W allows,
        with its interval, for the calibration books (English texts with no
        downloads in 2018), for all eligible books and for the eligible
        books in the bottom quintile of their mean count over W.
     b. *The reading* is the calibration books' lag-1 average (three pairs
        when S is 2027-03-07), on its point estimate, against the December
        test's thresholds: below 0.3 noise, above 0.7 persistent, between
        both. The thresholds are lag-1 quantities, so only lag 1 is read
        against them. Longer lags are reported as description of whether
        the floor decays; nothing follows from them.
     c. *The noise rule replacing section 5, step 4* (the amendment of
        2026-11-23, point 5): the band must satisfy
        `c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)`, where `c_lo` and `c_hi`
        are the cuts as 25-window counts and `s(m)` is the within-book
        standard deviation of one window's count at mean level `m`. W's
        windows are split in time: deciles of the eligible estimation books
        are assigned on each book's mean over the earlier part, and `s` is
        the pooled standard deviation over the later part, the square root
        of the decile's mean within-book sample variance (unbiased for the
        variance; with two windows, `sqrt(mean((x3 - x4)^2 / 2))`), read at
        the decile containing `m` (the end decile if `m` lies outside the
        range). With four windows the split is two and two; with three, one
        and two; with two, both serve both and the regression to the mean
        this invites is reported; with fewer, step 4 stays the registered
        Poisson rule and that is reported as a deviation. It reduces to the
        registered `4 * sqrt(c_lo)` when the counts are Poisson. It assumes a
        book's deviations in different windows are independent; positive
        serial correlation makes it too lax, and that is stated with it. It
        is the rule for noise only: a persistent floor varies between books,
        not within them, and no band width removes it (point 4(d)). The
        widening sequence (10th/90th, then 5th/95th) is unchanged; a stratum
        whose band still fails at 5th/95th is reported and not analysed
        separately, as section 5, step 5 treats a small stratum.
     d. *If the reading is persistent* (the December test's or (b)'s), the
        label stands: subtracting a floor is forbidden (point 2 of the
        amendment of 2026-11-23), and no band removes one. The paper then
        states that the failure class may partly reflect which books the
        counter's floor favours rather than readers' neglect, and that H2
        can partly reflect text correlates of that. What point 4 of that
        amendment calls reconsidering the label is fixed now as analyses
        reported whatever the reading, exploratory, with no significance
        claim:
        i. *Download continuity:* on the labelled books of the Novels
           stratum, in the section 6 folds, the cross-validated AUC of a
           logistic regression of the label on `log1p` of each book's mean
           count over the windows of W it was on the platform throughout,
           beside the bibliographic baseline. This is readership and floor
           together, not the floor alone.
        ii. *The floor's reach into the wave:* the Spearman correlation and
           the R² on the `log1p` scale between that pre-S mean and the
           wave's `share_per_million`, on the calibration books and on the
           bottom quintile of eligible Novels.
        iii. *Traffic or readers:* the calibration books' lag-1 average beside
           the bottom quintile's (the comparator at the same count level)
           and all eligible books'. Books with no readers in 2018 persisting
           as strongly as low-count books with readers is consistent with a
           floor common to the counter; a correlation alone cannot rule out
           readers gained since 2018.
  5. *Snapshots before S are evidence, never outcome.* They set the numbers
     of point 4 and nothing else. Their counts are published as point 3 of
     the amendment of 2026-11-23 publishes its monitoring. They are never
     summed into the label, never used as an outcome, and never paired with a
     text or a feature; the only pairings with the wave's label are point
     4(d)(i) and (ii), exploratory.
  6. *Eligibility is unchanged:* `Issued` on or before 2026-12-31. In the
     amendment of 2026-11-20, a qualifying catalogue is one regenerated on
     or after 2026-12-31 and retrieved by T (point 3(c)), no longer by
     2027-01-31; "before any window data are used" means before S is
     retrieved; and its last sentence, that the start is revisited, is
     replaced by point 3. Books issued in 2027 join a later wave, as the
     registration always intended. This repairs a flaw: section 3 admits
     books issued to 2026-12-31 "so that at least one month of its life on
     the platform precedes the window", but the registered first interval
     began 2026-12-07, so any book issued after 2026-12-07 had launch days
     counted, and one issued after 2026-11-07 had less than a month before
     it. Here every eligible book has at least 36 days on the platform
     before the wave's first interval (2026-12-31 to 2027-02-05).
  7. *Other amendments.* Point 3 of the amendment of 2026-11-23 reads "the
     window" as the wave: its split-half reliability starts at S, and before
     S the lag profile takes its place. Its points 4 and 5, due "before
     2027-01-01", are met by point 4 here. The December test runs as
     committed; its reading is reported as registered, and counts in 4(d).
  8. *Sections edited in this commit.* The title and Status paragraph (the
     wave, without years); section 2 (the window as point 2; "two named
     years" becomes "the wave's 750 days"; the divisor paragraph's
     "2027–2028 window"); section 3 (criterion 2's rationale as point 6;
     "books added during the window"); section 5 (step 4 as point 4(c);
     "after the window opens" means after S); section 5.6 (its
     `4 * sqrt(c_lo)` is section 5, step 4 as amended); section 9 (the
     reliability gate reports the wave's first 12 snapshots' dispersion at
     the decile of `c_lo / 25` against `s(c_lo / 25)`, and no longer widens
     the band); section 10 (adds point 4(d) and point 9 to the exploratory
     comparisons); section 11 (the amendments of 2026-11-20 and 2026-11-23,
     as points 6 and 7; the gap rule's "the next eligible window is
     2030–2031" becomes "the next wave opens no earlier than 2030");
     section 12 ("before the window opens" means before S); section 13 (the
     2026-12-31 row fixes eligibility and freezes the registration's text,
     and a row is added for point 4's numbers, filed before S is retrieved;
     the timetable runs from S: the window closes with the wave's 25th
     snapshot, S plus 720 days; the label is constructed within 36 days of
     it and the results published within 95 days of it, the registered
     intervals, so by 2029-08-28 at the latest; the 12-month sensitivity
     analysis is the wave's first 12 snapshots).
  9. *Reported both ways.* Section 11 requires the registered reading: the
     registered window (snapshots 2027-01-06 to 2028-12-26) with the
     registered rules, which are the Poisson criterion of section 5, step 4,
     and the endpoint as amended on 2026-11-20 and 2026-11-23, on the same
     eligible books. (The pre-2026-11-23 endpoint is reported as that
     amendment already requires.) It is exploratory under section 10, and
     where it disagrees with the wave, the wave decides. It is not an
     independent check: it shares 20 to 23 of its 25 snapshots with the
     wave, its first months are the evidence point 4 sets the wave's rules
     on, and its first interval counts the launch days of every book issued
     after 2026-12-07 (their number is reported). Section 11's gap rule
     applies to it separately: a gap in it voids that reading, not the wave.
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

  Points 3 to 5 are read as the amendment of 2026-12-04 states (point 7):
  "the window" is the wave, and points 4 and 5 are met by its point 4.
- **2026-11-20 — genres from subject headings; Novels is the primary stratum.**
  1. *Mechanism (sections 3 and 12.1).* Genre strata come from the
     catalogue's Library of Congress subject headings through
     `inst/extdata/genre_subjects.csv`, the successor the registration allows,
     pinned by hash at freeze. The bookshelf allow-list is superseded.
     Calibrated against the 2013 labels (`data-raw/genre-calibration-subjects.R`),
     the headings recover the 2013 genres with recall 0.96–1.00; the shelves
     managed 0.25–0.98, Romance 0.25. The 2013 authors' "genre" field was
     evidently the subject heading. Recall is the only measure (quota
     sample). The calibration is re-run on the frozen catalogue.
  2. *Strata.* Adventure, Detective/Mystery, Historical Fiction, Romance,
     Science Fiction, Short Stories and Poetry, as in 2013; **Fiction**, all
     fiction (any fiction heading; Poetry excluded); **Novels**, Fiction over
     50,000 words (section 5.5's `novel` boundary), counted on the same
     normalised text as the features; and **All**, every eligible book.
     Strata overlap by design. Each is its own dataset with its own percentile
     cuts (section 5, step 3), so one book may be labelled differently in
     different strata. The 2013 "Fiction" was mostly novels (recall 0.98
     against Fiction, 0.72 against Novels), and the paper's title predicts
     novels. Children/YA remains the secondary track (section 5.6).
  3. *Primary endpoint (sections 7, 8 and 10).* The primary endpoint, the one
     AUC difference to which the decision rules of section 8 apply, is computed
     within **Novels**: the label is the top and bottom 20% of download share
     among Novels, and both models are trained and tested on Novels only.
     Every other stratum is fitted and reported with its interval, but is
     exploratory: it can neither confirm nor refute H2, and no significance is
     claimed for it. Two reasons. *Multiplicity:* with ten strata each tested
     at 5%, the chance that at least one shows a style effect by luck alone is
     about 40% (1 − 0.95¹⁰). Correcting for it (Bonferroni, 0.5% each) raises
     the five-fold critical value from about 2.1 to about 4.6 standard errors
     and the minimum detectable effect from about 0.056 to about 0.10 AUC,
     above the declared 0.05; this cost does not depend on stratum size.
     *Size:* the uncertainty shrinks with the square root of the test books
     per fold (0.068 at about 150 in 2013), so the smaller strata, labelling
     about 40% of their books, could detect only about 0.15 (Historical
     Fiction, 694 catalogue books) or 0.13 (Romance, 946) even uncorrected,
     and less after the author cap. Novels is the large stratum, matches the
     paper's title, and its narrow length range gives the baseline the least
     help from length, so a style effect there is the hardest to explain
     away. Its size is computed and filed once the texts are fetched, before
     any label is built; if it is much smaller than expected, the registration
     is revisited before any window data are used. Within Novels, the
     baseline's `genre` term is one indicator per content stratum.
  4. *Form as a stratum (section 5.5).* Section 5.5 said making form a genre
     would make the baseline circular. It does not: within a stratum the label
     is a percentile of downloads, so membership cannot predict it, and
     `log10(text length)` stays in the baseline. Restricting to novels narrows
     the length range, which leaves the baseline less help from length and the
     text model more weight to carry: a stricter comparison, not a circular
     one.
  5. *Class size (section 5, step 5).* A stratum short of 50 books per class is
     reported and not analysed separately; its books stay in Fiction and All.
     The declared merge partners are withdrawn: the supersets take their
     place.
  6. *Wording of the earlier 2026-11-20 amendment.* There, "Type, Language and
     Bookshelves" should now read "Type, Language and Subjects"; Novels also
     reads the text, which is not a download count either.

  Sections 3, 5, 5.5, 7 and 12.1 are edited to match and point here.

## Section 13. Freeze and publication

| date | event |
|---|---|
| 2026-11-30 | instrumentation running; first snapshot taken (trial, not part of any window) |
| 2026-12-04 | amendment: the window opens after four pre-window windows (section 11) |
| 2026-12-31 | registration's text frozen; eligibility cut-off (`Issued` ≤ 2026-12-31), read from the first qualifying catalogue, retrieved by T |
| T, 2027-02-05 at the earliest | fourth consecutive good pre-window snapshot; the window's first interval begins |
| before S is retrieved | the numbers of the amendment of 2026-12-04, point 4, filed |
| S, 2027-03-07 (2027-06-05 at the latest) | the wave's first snapshot |
| S + 720 days, 2029-02-24 (2029-05-25 at the latest) | the wave's 25th snapshot; window closes |
| within 36 days, by 2029-04-01 (2029-06-30) | label constructed |
| within 95 days, by 2029-05-30 (2029-08-28) | audit run; models fitted; results published with this document |

As registered: window 2027-01-01 to 2028-12-31, label by 2029-01-31, results
by 2029-03-31.

The first snapshot was taken **2026-11-07** (trial), ahead of the date below and
not part of any window; the series then runs every 30 days from that anchor. It
is stored as `data-raw/snapshots/2026-11-07/`.

The 12-month window (the wave's first 12 snapshots, 360 days) is reported as
a pre-declared sensitivity analysis alongside the primary result over 25
snapshots. It is not a fallback: the primary result stands or falls on the
full window.

## `data-raw/december-test.R`, header comment

```r
# The December test (PREREGISTRATION.md section 11, amendment of 2026-11-23,
# point 4). Committed before the 2026-12-07 snapshot existed, so every choice
# below was fixed without sight of the data it reads.
#
# The snapshots of 2026-11-07 and 2026-12-07 count disjoint 30-day windows,
# both before the wave's. The Spearman correlation of their counts on the
# calibration books estimates how much of the counter's floor persists from
# one month to the next. Registered reading, on the calibration books' point
# estimate: below 0.3, mostly month-to-month noise; above 0.7, mostly a
# persistent property of each book, and the label is reconsidered by
# amendment before 2027-01-01; 0.3 to 0.7, both. The same correlation is
# reported for all eligible books and for the bottom quintile.
#
# Choices the registration left open, fixed here (R/floorPersistence.R):
# * Books: English texts (Type "Text", Language exactly "en", as section 3)
#   in both snapshots. Zero counts are kept: a book counted 0 is observed.
# * Calibration books: those with downloads == 0 in the 2018 SPGC metadata
#   (as data-raw/floor-calibration.R, which dropped 2026 zeros; this keeps them).
# * All eligible books, provisionally: section 3 as far as it applies before
#   the freeze, from the catalogue given: issued on or before 2026-10-08, so
#   that both windows are complete, and in at least one genre stratum by the
#   subject-heading map. Extractable text (criterion 4) is not checked.
# * Bottom quintile: the eligible books at or below the 20th percentile of
#   the 2026-11-07 count. Selecting on one window's count restricts its range
#   and regresses it to the mean, so this correlation reads low by design;
#   it is the first point of point 3's curve, not a separate test.
# * A 95% percentile bootstrap interval (1,000 resamples of books, seed
#   20261207) is reported beside each estimate. It does not change the
#   reading, which the registration fixed on the point estimate.
# * The catalogue: one retrieved on or after the second snapshot date, its
#   SHA-256 recorded with the result.
#
#   Rscript data-raw/december-test.R --spgc=SPGC-metadata-2018-07-18.csv \
#       --catalogue=pg_catalog.csv.gz
#
# Writes data-raw/december-test-2026-12-07.csv and .txt (the result and its
# provenance), refusing to overwrite them. --rehearse=DIR reads snapshots from
# DIR instead, skips the SPGC md5 check and writes to a temporary directory,
# so the script can be exercised on synthetic data and never stand in for
# the test.

```
