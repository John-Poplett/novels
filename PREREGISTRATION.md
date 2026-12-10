# Pre-registration: the label wave

**Status.** Written 2026-11-07, before any download series exists for the
window it describes. The commit that adds this file is the registration. Any
change made after the window opens is an amendment under section 11, dated and
published, and the analysis is reported both ways. As registered, the window
was 2027-01-01 to 2028-12-31; the amendment of 2026-12-04 (section 11) opens
it after four pre-window windows instead, with the snapshot of 2027-03-07
unless snapshots are missing, and by that of 2027-06-05 at the latest.

The document is deliberately literal. "Wave" means a labelling run over a fixed
window of 25 grid snapshots; "added" means the date Project Gutenberg issued
the ebook. No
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

## 3. Population and eligibility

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

## 4. Instrumentation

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

## 5. Label construction

Fixed order of operations. No step may be reordered once the wave's first
snapshot S is retrieved (amendment of 2026-12-04; as registered, after the
window opens).

1. Sum the counts of every snapshot dated inside the window — 25 of them on the
   anchored grid (section 2) — per book.
2. Divide by the site total for the same months; multiply by 1e6. This is
   `share_per_million`.
3. Within each stratum (section 11, 2026-11-20), compute the 20th and 80th
   percentiles of `share_per_million` across eligible books. Percentiles are R's
   default estimator (`stats::quantile()`, type 7). A book at or below the lower
   cut is a failure and one at or above the upper cut a success; only books
   strictly between them are in the band (amendment of 2026-12-09). The same
   holds at each width of step 4.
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

## 5.5 Form and audience attributes

Two things that could be called genres are recorded as **attributes**. Neither
enters the primary label; either can be added, corrected or ignored without
touching the outcome definition. They are supplementary columns in the released
data.

**`form` — length class.** One value per book, from a word count of the same
normalised text the features are built from: `flash` (≤ 1,500 words),
`short story` (1,501–15,000), `novella` (15,001–50,000), `novel` (> 50,000).
The flash ceiling is 1,500 because published definitions vary between 1,000 and
1,500; taking the wider end keeps borderline pieces in the category and makes
the boundary explicit. Measured on the 2013 corpus
(`stringi::stri_count_words()`): 13 flash, 194 short story, 138 novella, 409
novel. Flash fiction is not a content genre because there is no pool: 13 of 754
books, none under 500 words, 12 of the 13 Science Fiction, and the median
corpus book is 56,972 words. More importantly, length is already a predictor —
one length feature reaches AUC 0.632 on the 2013 label. *Superseded
2026-11-20 (section 11):* this paragraph argued that making form a genre would
make the bibliographic baseline circular. It does not, for the reasons given
there, and Novels (fiction of `novel` form) is now a stratum, and the primary
one.

**`children_or_ya` — audience attribute.** A boolean, true when the catalogue
marks the book as young-reader material by **either** of the two signals it
carries: the `Category: Children & Young Adult Reading` bookshelf, or a
Library of Congress subject subdivision containing "juvenile" (for example
`Animals -- Juvenile fiction`). These are different cataloguing practices over
overlapping sets, not two names for one set: the shelf covers 6,346 of 61,930
English texts, the subdivision 6,632, and 4,365 carry both. They are not
interchangeable. The shelf alone misses 4 of 36 Tom Swift, 5 of 25 Motor Boys
and 3 of 4 Moving Picture Boys, and in the 2013 corpus the subdivision finds 54
books against the shelf's 48. The attribute is therefore their union, 8,613
records.

It is deliberately not called `is_ya`. Neither signal isolates young adult
fiction, and the name must say what is measured. Section 5.6 uses it for a
separate audience track; it is not one of the eight content genres.

`children_or_ya` is not part of eligibility (section 3), the label rule
(section 5) or the primary endpoint (section 7). `form` defines the Novels
stratum (section 11, 2026-11-20) and is otherwise an attribute.

## 5.6 The Children and Young Adult track

An audience category is worth measuring even though it cross-cuts content
genre, so the wave adds one **secondary** track defined in section 5.5. It is
pre-registered because the alternative — constructing it after seeing results —
is the failure mode the rest of this document exists to prevent.

**Why the track is "children and young adult", not "young adult".** Young adult
fiction is a legitimate standalone category, and current cataloguing practice
treats it as one: LC guidance defines children's fiction as intended for
readers through age 12 and young adult fiction as 13 to 18, and the book trade
assigns YOUNG ADULT FICTION separately from JUVENILE FICTION. Project
Gutenberg's records do not follow that split. Its "juvenile" subdivision is the
LC umbrella for young readers up to about age 15 — children's books plus the
younger end of YA — and exactly **one** of 61,930 English texts carries the
heading "Young adult fiction" (id 67979, *The Blue Castle*, 1926, also tagged
Romance fiction). No PG signal isolates the 13–18 band, so a YA-only track could
be pre-registered only by inventing a definition after inspection. The track is
the umbrella, named for what it is.

**Why a separate track and not a ninth genre.** The audience marker cross-cuts
content genre: in the 2013 corpus 71 books carry one of the two signals, and
the 48 shelf books alone sit across seven of the eight genres (Adventure 19,
Detective/Mystery 13, Short Stories 11, Fiction 2, one each in three others).
Pooling would count those books twice and break the 50/50 balance per genre.
Analysed separately, the overlap is harmless, exactly as the 2013 corpus's
existing multi-genre books are harmless in per-genre analyses.

**What Project Gutenberg actually holds.** Measured 2026-11-07 against the
English `Text` catalogue (61,930 records):

| signal | records |
|---|---|
| "Category: Children & Young Adult Reading" shelf | 6,346 |
| "juvenile" subject subdivision | 6,632 |
| both signals (union — the track pool) | 8,613 |
| LCSH "young adult fiction" (exact) | 1 |
| LCSH "young adult" anywhere in the subject string | 5 |
| union books carrying one of the eight genre subjects | 1,550 |
| added to the shelf 2014–2025 | 2,492 (144–300 a year) |
| 2013 corpus: shelf / juvenile / either | 48 / 54 / 71 |

Named holdings: Tom Swift 36, Rover Boys 31, Motor Boys 25, Radio Boys 21,
Bobbsey Twins 19, Outdoor Girls 14, Moving Picture Boys 4. **Hardy Boys 0,
Nancy Drew 0, The Catcher in the Rye 0** — the first two have not been
uploaded, and Salinger (1951) is not public domain in the United States. The
pool is therefore historical juvenile series and children's classics, not
contemporary YA. Any publication claim says so.

**Definition.** Eligible books are those with `children_or_ya` true, in the wave
population of section 3. That population already requires assignment to one of
the eight content genres, so children's non-fiction, which carries the same
subdivision, does not enter. The label uses
the same window, the same 20th/80th band trim, the same separation rule
(section 5, step 4, as amended on 2026-12-04) and the same author cap as
section 5, applied within this pool.
Folds are author-grouped as in section 6. A pool that cannot yield 50 per class
is reported and the track is dropped for that wave.

**Status.** Secondary and exploratory: it is reported with its own AUC and CI
but is not part of the primary endpoint, is not powered by the calculation in
section 7, and is never pooled with the eight-genre result. This keeps the
multiplicity rule in section 10 intact.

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

The five tests in `data-raw/label-audit.R` are run on each audited stratum's
constructed label before any modelling; Novels' results decide whether the
wave passes a gate, and every other stratum's are reported beside its
exploratory results (amendment of 2026-12-09). A wave that fails a gate is
reported, not silently fixed.

| gate | rule |
|---|---|
| artefacts | report zero-download books, count under 5 and under 30, top-decile share, duplicate titles. No book with 0 downloads may enter the labelled set. |
| stability | bootstrap over each stratum's eligible books before the author cap, steps 3, 4, 5 and 7 re-derived per resample (step 6 not): fails if more than 5% of resamples label no book or the mean swap rate exceeds 2%, neither cited as evidence of stability; the move rate among resamples choosing the full set's band width is reported beside its reference rate on `1:N`, with the width shares and the books on a cut, and with no pass mark; a stratum with a tied cut is also reported with the books on its cuts in the band (amendment of 2026-12-09). |
| reliability | empirical month-to-month dispersion over the wave's first 12 snapshots, at the decile of `c_lo / 25`, reported against the pre-window `s(c_lo / 25)` of section 5, step 4. It no longer widens the band (amendment of 2026-12-04, point 8): the rule is fixed before the wave's first snapshot is retrieved. |
| predictability | the bibliographic baseline AUC is reported whether or not H2 is supported. |
| agreement | not available for this wave. No second source has sufficient coverage (Wikidata P2034 reaches 15.4% of the 2013 corpus; Open Library ratings reach 4.4% with at least five ratings). Reported as absent, not as passed. |

## 10. Multiplicity

One primary endpoint (section 7). Every additional comparison — sensitivity
windows, per-genre models, the author-productivity model, the registered
text-minus-bibliographic difference, the comparisons with section 6's
original baseline and with subject headings, the style-restricted model,
the feature-family contest, the pre-window count analyses and the
registered-window reading (amendment of 2026-12-04, points 4(d) and 9) — is
labelled
exploratory and reported without significance claims. The five audit gates are
not hypotheses and are not corrected.

## 11. Deviations

- Amendments are dated, appended to this file, and published with the analysis.
- **2026-12-09 — the stability audit: what it re-derives, which labels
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
     5.5% and 8.2%, at 20th/80th and 10th/90th. (A first draft quoted 6.9% and
     11.7%, from 200 resamples; review/006.)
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

     The audit is `auditStability()` in `R/labelStability.R` at
     commit `3def8e8`, 1,000 resamples, seed 1, run on the wave's label
     rule, `waveLabelRule()` in `R/waveLabelRule.R` at the same commit,
     with the filed `s(m)`. That rule re-derives steps 3, 4, 5 and 7 and
     reports its band width and cuts as `bandRule()` does; without them,
     `auditStability()` cannot report the width shares, the same-width
     rate or the books on a cut. (Corrected on the day of filing, before
     any use: the commit first pinned, `b55eef9`, still averaged the move
     rate over empty resamples, against point 4, and the rule was not yet
     written.) The bootstrap resamples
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
       reported beside its exploratory results (amendment of 2026-12-09)."
     - **Section 9, the stability row**, reads: "bootstrap over each
       stratum's eligible books before the author cap, steps 3, 4, 5 and 7
       re-derived per resample (step 6 not): fails if more than 5% of
       resamples label no book or the mean swap rate exceeds 2%, neither
       cited as evidence of stability; the move rate among resamples
       choosing the full set's band width is reported beside its reference
       rate on `1:N`, with the width shares and the books on a cut, and
       with no pass mark; a stratum with a tied cut is also reported with
       the books on its cuts in the band (amendment of 2026-12-09)."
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
- **2026-11-25 — the 2013 scrape was about 5 November 2012, not May.**
  A correction of a finding; no hypothesis, outcome, rule or analysis
  changes.
  1. *What was said.* The amendment of 2026-11-23 (point 1(a)) dated the
     scrape "to about May 2012" from one book: the corpus's 3,433 for
     book 215 against captures of 3,434 (2012-05-02) and 3,423
     (2012-10-18). Both are within 11 of the corpus, so that book could not
     choose between May and October.
  2. *What was measured.* The Wayback reader (`R/wayback.R`,
     `data-raw/wayback-2012.R`) read the captures either side of 2012-05-15
     and of 2012-10-15 for every corpus book: 754 books, every reading
     parsed (`data-raw/wayback-manifest.csv` and
     `data-raw/wayback-manifest-2012-10.csv`). The ratios below cover 753
     books and 2,278 distinct readings: 11003 (*Michelangelo's Shoulder*)
     has a corpus count of 0, so its ratio is undefined, and its captures
     read 11 and 12 in May and 0 on 2 November, the only one matching the
     corpus. Median |log(capture / corpus)| by capture month: May 2012,
     0.277 (1,266 readings); October, 0.143 (226); **November, 0.010
     (570)**, with 87% of November readings within 10% of the corpus. By
     day, the share equal to the corpus count exactly is 20–35% on 1–3
     November, 38% on the 4th (74 readings) and **67 of 67 on the 5th**.
     For the 643 books with three or more readings, the median date of the
     capture nearest the corpus is 2012-11-02. No captures between 6 November and
     31 December were read, so a scrape a day or two later is not excluded:
     the date is 5 November 2012, ±1 day.
  3. *What follows.* Point 1(a)'s conclusion stands: the count fell between
     captures, so it was a trailing window, and the 2013 labels and the wave
     read the same kind of counter. Only the date changes. Any count the
     2013 corpus lacks (the two rows the metadata lost, and the three
     patched LibriVox rows' text editions) is read from the capture nearest
     2012-11-05, not from May.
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
- **2026-11-23 — a feature-family contest is declared (exploratory).**
  1. *The question.* Which families of text features know something about
     the label beyond bibliographic information, and beyond one another. It
     is a third question, beside H2 (does anything in the words add to
     bibliographic information?) and the style-restricted model (does how a
     book is written add, apart from what it is about?). It is not a test of
     H2, whose endpoint (section 7) is unchanged, and no result of it can
     confirm or refute H2.
  2. *The families.* Each is a pure-text classifier, fitted on the Novels
     stratum with the rows, folds and alpha selection of section 6, and each
     contributes one pre-validated score (amendment of 2026-11-23, point 2):
     - **T**, TF-IDF unigrams (section 6);
     - **F**, Mosteller and Wallace's function words without the six below
       (amendment of 2026-11-23, point 6a);
     - **P**, the six possessive and personal forms (*her, his, my, our,
       your, their*), their own family because in fiction they track a
       protagonist's gender and the narrative person;
     - **G**, the grammatical-category rates (point 6b);
     - **S**, punctuation and sentence lengths (point 6c);
     - **N**, narrative-form features, only if they are defined, coded and
       hashed before any label is built (point 6), and otherwise absent.
  3. *The adjudicator.* One stacked logistic regression of the label on the
     bibliographic baseline's covariates plus one score per family. Its
     held-out AUC is the full model's. A family's **unique contribution** is
     the full model's AUC minus the AUC of the same stacked model without
     that family's score, computed per fold and averaged over the 5 folds,
     with the 95% bootstrap interval of section 7 (whole authors resampled).
     Each family is also reported **alone** beside the baseline, which is
     the stacked comparison of section 7 for that family.
  4. *Why families and not features.* A single penalised fit over every
     column (lasso, ridge, or the elastic net between them) cannot
     adjudicate between feature kinds. The lasso keeps one of a group of
     correlated features almost arbitrarily, and these families share the
     same words, so which features survive changes from fold to fold and is
     not evidence about kinds. About 10,000 sparse TF-IDF columns against
     about 100 dense columns sharing one penalty is decided partly by the
     count of columns (on the 2013 corpus, the joint fit of the amendment of
     2026-11-23, point 5, measured less than the stacked model at every
     level), and any per-family penalty weighting that corrects for it is a
     choice of its own. Ridge spreads credit over everything and selects
     nothing. One score per family leaves the stacked model a handful of
     columns, which are stable to fit and each answer for one kind of
     feature.
  5. *Reading the results.* Unique contributions need not add up to the
     full model's gain over the baseline: where families overlap, the
     overlap belongs to none of them. The **shared part**, the full gain
     minus the sum of the unique contributions, is reported with them. The
     families F, P, G and S carry little content but are not free of it
     (point 6a's period markers), so a unique contribution of style
     families beyond T is the closest this registration comes to evidence
     about style, and is reported descriptively.
  6. *Multiplicity and status (section 10).* Exploratory: every number is
     reported with its interval and without a significance claim, and none
     is corrected or ranked beyond what the intervals show.
  7. *Fixed before any label is built.* The families' definitions, the
     stacked model and this reporting table, pinned with point 6's features
     (section 13).

  Section 10 is edited to list the contest among the exploratory analyses.
- **2026-11-23 — H2 is "beyond bibliographic information"; the text model is
  judged against the bibliographic baseline; the baseline gains the ebook
  number; a
  style-restricted model is declared.** Drafted 2026-11-22, filed
  2026-11-23, before the window opens and before any wave data exist.
  1. *What H2 tests (section 1).* The text model is TF-IDF over unigrams. Its
     strongest features in a corpus like this are topic words, settings,
     character names and period vocabulary, so beating the baseline shows
     that the words carry information the bibliographic baseline lacks, not that the
     information is style. H2 is renamed to say what it tests, and the word
     "style" is kept for point 6's model alone. The original paper's style
     claim is not taken as established either. Its results (Ashok, Feng and
     Choi 2013, Tables 2 and 3) compare text feature sets with one another
     (POS tags, unigrams, bigrams, grammar rules, constituents); no model
     that leaves the text out is reported, and the catalogue fields it
     describes (title, author, genre, language, download count) are used
     only to build the dataset.
  2. *Bibliographic information is a yardstick, never an input (sections 6
     and 7).* The
     registered endpoint compared two separate models, text minus
     bibliographic. Era, genre and length reach a text model through the
     words themselves: a pure-text classifier can work out that a book is a
     romance, or old, and predict by that, and the registered comparison
     credits it in full. The baseline's era terms are weak, too (`date_added`
     is when Project Gutenberg issued the ebook, not when the book was
     written), so the text model could pass by being a better clock. The
     amended endpoint withholds that credit without letting bibliographic
     information into the classifier: the text model still reads only the text, and its score
     is judged in a small stacked model beside the baseline's covariates.
     Training books' scores are pre-validated, so the stacking model is not
     fooled by in-sample confidence. The difference, stacked minus
     bibliographic, is what the pure-text classifier knows that bibliographic
     information does not. The rows, folds, bootstrap, minimum effect of interest (0.05)
     and decision rules of section 8 are unchanged. A first draft fitted
     bibliographic information and the text in one model; that puts it
     inside the classifier, and on the 2013 corpus it also measured less well (point 5).
  3. *The ebook number joins the bibliographic baseline (section 6).* Ids were assigned in
     order of digitisation, and the canon was digitised first, so a low id
     partly records fame already established when the book was chosen. It
     never reads the book and is in the catalogue at freeze. On the 2013 corpus
     it is the strongest non-text predictor (AUC 0.810 with genre and length,
     against 0.748 with `date_added`; the two correlate at 0.80).
     `log10(gutenberg_id)` is added to section 6's baseline: H2 is harder to
     pass, and a pass means more.
  4. *Reported both ways (this section's own rule).* This changes the
     endpoint and the baseline, so the wave is also reported as registered:
     text minus bibliographic with section 6's original baseline, and the
     amended stacked comparison with that baseline too, as exploratory. If
     they disagree with the amended endpoint, the disagreement is reported,
     and the amended endpoint decides.
  5. *Power, re-estimated on the 2013 corpus* (`data-raw/nested-comparison.R`,
     per-fold results in `data-raw/nested-comparison*.csv`). Five
     author-grouped folds, about 151 test books each, alpha chosen per fold
     by inner CV. "Adds" is stacked minus bibliographic:

     | baseline (yardstick) | baseline | + text score | adds | folds positive | its SD | wave MDE |
     |---|---|---|---|---|---|---|
     | section 6 as registered | 0.748 | 0.795 | +0.046 | 5 of 5 | 0.023 | 0.019 |
     | + `log10(gutenberg_id)` (amended) | 0.819 | 0.848 | +0.030 | 4 of 5 | 0.022 | 0.018 |
     | + subject headings (point 7) | 0.844 | 0.854 | +0.010 | 4 of 5 | 0.022 | 0.018 |

     The text model alone scores 0.731. The first draft's joint fit gave
     +0.046, +0.017 and −0.009 on the same rows, less at every level: one
     penalty shared by the baseline's and the text's columns handicaps it. The
     SD of the stacked difference is about 0.022 whatever the baseline, so
     section 7's arithmetic, scaled to the wave's ~400 test books per fold,
     gives a minimum detectable effect of about **0.018**, against the
     registered 0.056. (The registered 0.068 is reproduced, 0.0686, by the
     registered comparison with the id in the baseline; with section 6's
     baseline as registered that SD is 0.044.) The declared minimum effect
     of interest stays at **0.05**, but its reason changes: section 7's "the
     design cannot detect anything smaller" no longer holds, and 0.05 is kept
     as the smallest gain worth calling a result. Lowering it after seeing
     these 2013 gains would be choosing the bar to fit the data. Under these
     rules the 2013 corpus would not support H2 with any of the three
     baselines.
  6. *A style-restricted model (exploratory, sections 6 and 10).* A second
     pure-text classifier, on features that carry little content, in three
     groups. Every list, model version and line of feature code is fixed and
     pinned by hash before any label is built (section 13), and the features
     are computed on the same normalised whole text as the TF-IDF model.
     Unlike TF-IDF, whose vocabulary and weights are fitted on each fold's
     training books, these features use no labels and no other book, so
     each is computed once per book (`gutenberg_id`, however many strata it
     belongs to) and looked up per fold, with no leakage between folds.
     a. *Function words.* Relative frequencies per 1,000 words of Mosteller
        and Wallace's 70 (*Inference and Disputed Authorship: The
        Federalist*, 1964; reproduced in arXiv 2503.01869, appendix D, table
        22). The list was built for 18th-century political essays, and six
        of its words carry content in fiction: *her, his, my, our, your,
        their* track a protagonist's gender and the narrative person. They
        are a separate, declared sub-group, so their contribution can be
        reported apart. Some words (*shall, upon*) are period markers; the
        baseline's `date_added` and ebook number credit part of that era
        signal first, but not all of it. The reproduction's *thing* (the
        paper lemmatised) is checked against the 1964 list before pinning.
     b. *Grammatical categories.* Rates per 1,000 tokens of the Universal
        Dependencies part-of-speech tags (pronoun, determiner, adposition,
        auxiliary, coordinating and subordinating conjunction, particle,
        adverb, adjective, verb, noun, interjection, punctuation), from
        spaCy's `en_core_web_sm` (MIT licence; spaCy and model versions
        pinned and recorded). This is the open stand-in for LIWC's
        grammatical categories, whose dictionary is proprietary and may not
        be redistributed; it tags words in context, where LIWC counts words
        against lists. udpipe's pretrained English models are CC BY-NC-SA,
        which does not suit an MIT-licensed dataset, and are not used.
     c. *Punctuation and sentences.* Punctuation marks per 1,000 words, by
        mark, and the distribution of sentence lengths in words (mean,
        standard deviation, quartiles), using the tagger's sentence
        boundaries.
     Narrative-form features (`notes/narrative-devices.md`: cadence echo of
     period source texts, dormant returns, the open-setup curve) may be
     added under the same rule: defined, coded and hashed before any label is
     built, or not used in this wave. Content dictionaries (Empath, SEANCE,
     the General Inquirer) describe what a book is about and are not style
     features, so they are not used here. The model is judged against the
     bibliographic baseline in the same stacked form, reported with its interval and without
     a significance claim. It is the only analysis whose result may be
     described as being about style, and then descriptively.
  7. *Subject headings: a declared secondary yardstick, not the primary
     one.* The bibliographic baseline with each heading split at " -- " into its parts, each
     part in at least 3 of a fold's training books a 0/1 column, penalised,
     beside the unpenalised core (both rules pinned here). On the 2013 corpus
     the headings take the text's contribution from +0.030 to +0.010
     (point 5). They are not primary because they partly record fame: the
     2013 successes carry 3.8 headings on average and the failures 2.5, and
     the count of headings alone predicts the 2013 label with AUC 0.66, so a
     baseline holding them partly controls for "already famous", which is
     close to the outcome itself. On the 2013 corpus they are also
     contaminated (a 2026 catalogue against labels from downloads around
     2013); the wave's are frozen before its window. The comparison is
     reported as "beyond bibliographic information including subject headings, which partly
     reflect prior fame", with the heading count beside it.
  8. *Not changed.* The outcome, eligibility, strata, labels, folds, the
     audit gates and the declared minimum effect of interest. The text model
     itself is unchanged and still reads only the text.

  Sections 1, 6, 7 (endpoint and power) and 10 are edited to match and
  point here.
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
- **2026-11-20 — a text genre classifier is declared as an audit.** Section 12
  now records it: an independent check on the subject-heading strata, with no
  effect on strata, labels or the primary endpoint, and one exploratory
  sensitivity analysis whose classifier version is fixed before any label is
  built.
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
  are used. (Amended 2026-12-04, point 6: the catalogue is retrieved by T,
  before the window opens, and the start is set by that amendment's point 3.)
- **2026-11-16 — late snapshots return to the grid instead of moving it.**
  Section 4 said the job "asks the series whether 30 days have elapsed", and
  the code measured those 30 days from the *latest* snapshot. One late run
  (a machine asleep on the grid date) therefore shifted every later snapshot
  off the dates listed in section 2, permanently, and each further miss added
  another day of drift. The schedule is now computed from the anchor: a late
  snapshot is written under the date it was taken, and the next is due on the
  next grid date. That interval is shorter than 30 days, so the days by which
  the late snapshot was delayed are counted twice. They are recorded with the
  data and not adjusted, and the share's divisor uses the same snapshots. The
  alternative, a missed date becoming a month-long gap, was rejected as too
  costly under the gap rule. No observation is affected: the series holds
  only the trial snapshot, and the window has not opened.
- **2026-11-12 — the genre calibration is re-read as recall evidence only.**
  Section 12.1 filed per-genre recall and precision against the 754-book corpus.
  That corpus is a quota sample (100 books per genre, 50 per class, paper
  section 2), so a book's absence from a genre directory can mean a full quota
  rather than a judgement that it does not belong. Precision against it is
  therefore not a measurable quantity and is dropped as a gate; recall stands.
  No observation, endpoint or fold changes — the amendment corrects the reading
  of evidence filed on 2026-11-07, before the window opened.
- **2026-11-11 — sampling rule corrected before the window opened.** Section 2
  said "one snapshot every 30 days" and section 4 said "on the same day of the
  month". Those are different schedules, and section 4's is wrong for this
  counter: it gives a 28-day February interval (two days measured twice) and
  31-day intervals elsewhere (a one-day hole). Both sections now state the
  anchored 30-day grid, section 5 names the 25 snapshots that constitute the
  window, and the interval is enforced in `writeDownloadSnapshot()`. No
  observation is affected: the only snapshot taken so far sits on both grids,
  and the window had not opened.
- An amendment that changes the outcome definition, the percentile rule, the
  folds or the endpoint means the wave is reported **both** as registered and
  as amended.
- A snapshot gap longer than one month inside the window invalidates the wave;
  the next wave opens no earlier than 2030.
- If the counter's definition changes at source (for example, the 30-day window
  is replaced by a cumulative count), the wave is suspended and the registration
  is revised before restarting. A changed counter is a different instrument. A
  filter of automated traffic is not a change of definition (amendment of
  2026-11-23, the counter's floor, point 6).

## 12. Not covered by this registration

These are real dependencies, and they must be resolved and recorded **before
the window opens** (by the amendment of 2026-12-04, before the wave's first
snapshot S is retrieved). They are listed so that their absence cannot be
discovered after the fact:

1. **Genre assignment for books outside the 2013 corpus.** The allow-list
   exists; its calibration against the 754 known books must be filed before
   the window opens.
   *Filed 2026-11-07, before the freeze:* `data-raw/genre-calibration.R` scores
   it on 753 books (19836 has no bookshelf entry). Per-genre recall/precision:
   Poetry 0.89/1.00, Science Fiction 0.98/0.78, Historical Fiction 0.85/0.69,
   Detective/Mystery 0.72/0.79, Adventure 0.75/0.49, Short Stories 0.57/0.51,
   Fiction 0.82/0.17, Romance 0.25/0.39. The "Novels" shelf sits on 63.3% of
   books and is the only source of Fiction; only 25.3% of Romance books carry a
   Romance shelf. *Decided 2026-11-20 (section 11):* the shelves are superseded by
   subject headings, which recover the 2013 genres with recall 0.96–1.00
   (`data-raw/genre-calibration-subjects.R`). See SCHEMA.md.
   *Read the precision column with care (noted 2026-11-12).* The reference is a
   quota sample: section 2 of the paper fixes 100 books per genre, 50 per class,
   and the corpus tree matches file for file. A book can be absent from a genre
   directory because its quota was full rather than because it does not belong,
   so precision against this corpus is bounded by the quota and is not a quality
   gate. Recall is measurable and is the only column the wave may rely on.
   `SCHEMA.md` records the reasoning, including the 12 books labelled both
   Science Fiction and Short Stories against 88 that could have been.
2. **Publication year.** The catalogue carries the ebook date, not the original
   publication date. Without a second source (Wikidata or MARC), the baseline
   cannot separate publication era from upload era, and that limitation is
   reported. Measured 2026-11-07: the RDF's own imprint fields cover only about
   17% of records (`pgterms:marc260` 13,381, `pgterms:marc906` 12,980 of
   79,762), so the omission stands unless that source is added before the
   freeze.
3. **Withdrawals.** Books leave the catalogue. A `withdrawn_on` column is
   required; withdrawn books are reported, not silently dropped.

**Declared audit: a text genre classifier (2026-11-20).** Not a dependency,
and it changes no stratum, label or endpoint. Text classifiers, one per
content stratum, are trained on the 2013 corpus (its texts and genre labels)
and applied to the wave's books once their texts are fetched. Their output is
compared with the subject-heading strata, to estimate what the 2013 quota
sample cannot: how often a heading's stratum does not read as that genre
(precision on the wave), and how often a book reads as a genre whose heading
it lacks (misses). Disagreements are reported with a hand-checked sample;
a disagreement alone is not evidence that the heading is wrong. One
sensitivity analysis re-runs the primary comparison with Novels' content
indicators taken from the classifier instead of the headings; it is
exploratory (section 10). The classifier may improve stepwise as the dataset
expands, each version recorded, but the version used for that sensitivity
analysis is fixed and recorded before any label is built (section 13), so it
cannot be tuned on results.

Form and audience attributes are defined in section 5.5, and the Children and
Young Adult track in section 5.6. Neither is a dependency in the sense above:
the track is secondary and the attributes change no primary label.

## 13. Freeze and publication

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
