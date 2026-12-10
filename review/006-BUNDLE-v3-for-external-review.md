# Review request: version 3 of a draft amendment to a pre-registration (round 006)

This file is self-contained: everything needed is below. You have no access
to the project's files and cannot run code, so do not ask for either. Where
Part 1 names a file or section, its text is in Part 2 (the draft), Part 3
(the two earlier reviews), Part 4 (verbatim excerpts of `PREREGISTRATION.md`)
or Part 5 (the code). Return your review as text, not as a file. The numbers
in Part 1's table came from running the code of Part 5 on data you do not
have. Treat them as given, but check that they are consistent with the
code's definitions.

# Part 1: the brief

**What to review:** `review/006-DRAFT-amendment-stability-gate-v3.md`, version
3 of a draft amendment to sections 5 and 9 of `PREREGISTRATION.md`, the
registration of a label wave. A book's success is its share of Project
Gutenberg downloads, summed over 25 snapshots of a trailing 30-day counter.
Within each genre stratum, the label is the top fifth against the bottom
fifth, and the middle is an unlabelled band (section 5, step 7).

**History:** version 1 was reviewed in `review/006-REVIEW-Gemini-Neon-Latest.md`
(findings F1–F7, fixes M1–M4 and O1–O3). Version 2 answered that review
and was itself reviewed in `review/006-REVIEW-v2-Nemotron-3-Ultra.md`
(findings G1–G7, fixes N1–N5 and P1–P3). Version 3 answers the second
review. Its front section maps each change to a G-finding. The amendment
text proper is everything below the `---` rule.

**Your role:** an independent, sceptical methods reviewer. You did not write
any version or either review, and you owe none of them anything. Check
whether version 3 resolves the second review's findings, whether its fixes
introduced new problems, and whether anything both reviews missed remains.
Do not re-argue a point a review settled unless version 3 gets it wrong.

**Deadline you are judging against:** the amendment must be filed by
**2026-12-31**, when section 13 freezes the registration's text. No count
from the wave exists, and none will before then. A fix may take some work,
for example code or a computation on the 2013 corpus, but none may need
wave data. This is meant to be the last round, so separate what must change
before filing from what can wait.

## What the owner decided after the second review (2026-12-09)

- **Empty resamples (G1):** a stratum fails if **more than 5%** of its
  resamples are empty, not if any single one is. The second review proposed
  1%. Version 3 also argues that the review's example could not happen:
  classes are percentiles of the resample, so section 5, step 5 depends
  only on `N` and the band width, and empty resamples come from step 4.
- **Books on a cut (G5):** the number of books on a cut is always reported.
  A stratum is also reported with those books in the band, exploratory, but
  only where a cut is **tied**, meaning two or more books sit on it. A
  single book can sit on a cut without any tie: with R's default percentile
  (type 7), whenever `(N - 1) * p` is a whole number the cut is exactly one
  book's count. That book alone was judged an artefact of the estimator,
  not a reason for a second report.

## What changed in the code since version 2

Both commits are on branch `fix/audit-stability-empty` and go to `dev`
before filing.

- `f15abfb`, which version 2 already described: empty-resample counts,
  `bandRule()` and `referenceMoveRate()`. Its `make check` passed with 0
  errors, 0 warnings and 0 notes.
- **`b55eef9`, which version 3 pins.** A rule may attach two attributes,
  `band` (its width, e.g. `"20/80"`, or `"none"`) and `cuts`, and
  `bandRule()` does. `auditStability()` then also returns:
  - `base_band`, the full set's width;
  - `band_shares`, the share of resamples choosing each width;
  - `mean_move_same_width` and `n_same_width`, the move rate over the
    resamples that chose the full set's width;
  - `base_at_cut`, the books whose count equals a cut on the full set;
  - `base_tied_at_cut`, the books on a cut that two or more books share.

  A rule without the attributes gets `NA` for these. The documentation says
  the summaries are over non-empty resamples. 775 tests pass.

**Still not written:** the wave's own label rule, which re-runs section 5,
steps 3 to 5 inside each resample against the filed `s(m)`. It will be
written for the wave's audit and must attach `band` and `cuts` as
`bandRule()` does. Until then, nothing exercises step 4 widening inside
`auditStability()` except a test's toy rule.

**The 2013 numbers** are those of version 2's brief, at 1,000 resamples,
pooled over 756 books:

| percentiles | move rate | reference | swaps |
|---|---|---|---|
| 20th/80th | 6.61% | 5.49% | 0% |
| 10th/90th | 12.70% | 8.22% | 0% |

## Questions

1. **Did version 3 resolve the second review's findings?** Go through
   G1–G7 and N1–N5, and give each a verdict: resolved, partly or not. Pay
   attention to wording that says something other than the review asked
   for, and to the two places version 3 departs from the review on
   purpose: 5% instead of 1%, and tied cuts only.
2. **Version 3's claim that step 5 cannot fail at random** (front section,
   G1). Check it. Consider in particular:
   - section 9's exclusion of books with no downloads from the labelled
     set, which version 3's point 3 re-derives per resample and which
     removes books from the failure class only;
   - ties at a cut, which change class sizes.

   If the claim is wrong, does the 5% threshold still behave sensibly?
3. **The same-width move rate** (points 5 and 6). It is computed over the
   resamples that chose the full set's width, which is a subset selected
   by an outcome of the resample. Is it biased, for example towards the
   more stable resamples? Is it still a fair comparison with the reference
   rate at that width? If not, propose a better one that can be fixed now.
4. **The tied-cut trigger** (point 7). Is "two or more books on a cut" the
   right boundary? Does a single book on a cut, which moves one label per
   cut, deserve a report? Does point 7 still honour section 11's rule on
   reporting both ways? Version 3 says the labels of every other book are
   the same either way.
5. **Consistency.** Does version 3 contradict or forget any passage of
   sections 5, 5.6, 7, 9, 10, 11 or 13? Do the section edits of point 8
   cover everything points 2 to 7 change? Do points 4, 6 and 7 match the
   code at `b55eef9`, field by field?
6. **Readiness.** Is version 3 fileable by 2026-12-31? Name anything that
   must change first.
7. **Anything a sceptical reader of the published result would object to.**

## What to deliver

Write `review/006-REVIEW-v3-<reviewer>.md` (or return the text) with
exactly these parts:

1. **Recommendation.** Exactly one of:
   - **ADOPT** as drafted.
   - **ADOPT WITH FIXES**: filed only after the mandatory fixes of part 3.
   - **REJECT**: not filed. Name the findings that make it wrong, or worse
     than leaving section 9 as it stands, and say what should be filed
     instead.

   Follow it with one paragraph of reasons that cites finding IDs.
2. **Findings.** Number them H1, H2, … (to keep them apart from the F- and
   G-numbers) and order them most severe first. For each:
   - severity: *blocking* (the amendment must not be filed with it),
     *important*, or *minor*;
   - where: the draft point, the registration section, or the code line;
   - what is wrong, concretely, with the passage quoted or cited;
   - why it matters to the result or to its credibility.

   A finding is a defect or a risk, not a preference. Agreement with a
   choice is not a finding; put it under part 4 if it is worth saying.
3. **Fixes** (for ADOPT WITH FIXES; for REJECT, only if a fix would reverse
   the recommendation).
   - **Mandatory fixes R1, R2, …**: each names the finding(s) it resolves
     (every *blocking* finding needs one) and gives replacement wording for
     the draft, ready to paste, or the code change.
   - **Optional fixes S1, S2, …**: each names its finding(s), with wording or
     a one-line description, and why it is worth doing.
   - Every fix cites at least one finding, and every *blocking* or
     *important* finding is either fixed or explicitly left alone with a
     reason.
4. **Answers** to questions 1 to 7, briefly, citing finding IDs where they
   overlap. For question 1, a table of G1–G7 and N1–N5 with a verdict each.

Be concrete; cite passages. Do not restate the draft, and do not pad. Check
arithmetic and the code rather than assume them. If you cannot verify a
claim from what you have, say so rather than guess.

# Part 2: the draft under review (`review/006-DRAFT-amendment-stability-gate-v3.md`)

## DRAFT amendment, version 3: what the stability audit re-derives, counts and reports

Version 3 of 2026-12-09, revised after the review of version 2
(`006-REVIEW-v2-Nemotron-3-Ultra.md`). Version 2 answered the review of
version 1 (`006-REVIEW-Gemini-Neon-Latest.md`). Not yet part of
PREREGISTRATION.md. It must be filed by **2026-12-31**, when section 13
freezes the registration's text. The code it pins is `R/labelStability.R`
at `b55eef9`, on `dev` before filing.

### Changes from version 2, by finding of the second review

- **G1, N1** (the owner's decision of 2026-12-09): a stratum fails if more
  than **5%** of its resamples are empty, not if any one is (point 5).
  Under "any", the verdict depended on the number of resamples. The review
  proposed 1%. Its example, a resample one class of which falls below 50
  by chance, cannot happen: classes are percentiles of the resample, so
  step 5 depends on `N` and the width only. Empty resamples come from
  step 4, a stratum that only just passes at 5th/95th.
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
     gate if **more than 5% of its resamples are empty**: a rule that
     cannot label its own stratum one draw in twenty, typically one that
     only just passes step 4 at 5th/95th. It is a share and not a count,
     so the verdict does not depend on the number of resamples; 5% matches
     the 95th percentile the audit reports elsewhere. It also fails if its
     mean swap rate exceeds 2%. Under a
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
     its band width and cuts as `bandRule()` does. The bootstrap resamples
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

# Part 3a: the second review, of version 2 (`review/006-REVIEW-v2-Nemotron-3-Ultra.md`)

## Round 006 review v2: review the revised stability-audit amendment

### 1. Recommendation

**ADOPT WITH FIXES**

Version 2 resolves the blocking findings F1–F3 and the important findings F4–F6 from the first review. It correctly pins the resampled rule (steps 3, 4, 5, 7 + zero-download exclusion, step 6 excluded), the stratum scope (all surviving strata + Children/YA, Novels decides), the reproducibility parameters (seed 1, quantile type 7, inclusive boundaries, band share on full set), and the reporting requirements (all metrics printed and CSV-exported). The vacuous 2% swap gate is demoted to a sanity check, and a data-free reference move rate is provided. However, three issues remain that must be fixed before filing: (G1) the "any empty resample fails" rule is too harsh at 1,000 resamples for strata near the 50-per-class cliff; (G2) the move rate conflates band-position instability with band-width instability, and the fixed-percentile reference rate does not cleanly separate them; (G3) the code still uses `na.rm = TRUE` when summarising flip/move rates, so the reported mean/SD/p95 exclude empty resamples even though the stratum fails — the summary statistics should be computed over all resamples (with empty ones contributing a defined value) or the documentation must explicitly warn that the summaries are conditional on non-empty resamples.

### 2. Findings

#### G1 — The "any empty resample fails" gate is too harsh for strata near the 50-per-class minimum (blocking)

- **Where:** Draft point 5 (lines 100–108); `R/labelStability.R` line 109 (`n_empty_flip`).
- **What is wrong:** The amendment states: "The stratum fails the stability gate if any resample is empty." At 1,000 resamples, a stratum whose true labelled proportion is just above the step-5 threshold (50 per class = 100 labelled books) will produce empty resamples by ordinary binomial variation. For example, if the full set yields exactly 105 labelled books (52 per class) out of N=500, a bootstrap sample of size 500 has roughly a 15% chance of drawing fewer than 50 books from one class in a single resample (Binomial(500, 105/500) tail). Across 1,000 resamples, the probability of *at least one* empty resample is ≈ 1 − (0.85)^1000 ≈ 1. The stratum would fail the stability gate not because the rule is unstable, but because it sits near a hard cliff that the registration itself imposed.
- **Why it matters:** The stability gate is meant to detect rules that are intrinsically unstable (e.g., step-4 widening wobbling wildly, or tie blocks collapsing cuts). Failing a stratum that merely sits near the 50-per-class minimum — a cliff created by section 5 step 5 — confounds sampling variation with rule instability. The gate should distinguish between "the rule sometimes cannot label this stratum" (expected near a minimum) and "the rule's labels are genuinely unstable" (the thing we care about).

#### G2 — The move rate mixes band-position instability with band-width instability, and the fixed-percentile reference rate does not separate them (important)

- **Where:** Draft point 3 (lines 71–79), point 5 (lines 112–121), point 6 (lines 136–138); `R/labelStability.R` `referenceMoveRate()` (lines 154–162).
- **What is wrong:**
  1. Inside each resample, step 4 is re-evaluated against the *filed* `s(m)` table (point 3, line 73–75). This means the band width can change from 20/80 → 10/90 → 5/95 → drop across resamples. The move rate therefore contains two distinct sources of variation: (a) the cut positions wobbling *at a fixed width*, and (b) the width itself changing.
  2. The reference rate `referenceMoveRate()` runs the audit on `1:N` at the *percentiles the full set chose* (e.g., 20/80). It assumes fixed percentiles and no ties. When resamples sometimes widen to 10/90, the observed move rate will exceed the reference even with no ties and no band-position wobble — simply because a wider band produces more moves. The band-width share (point 6, line 137–138) reports how often each width was chosen, but the move rate itself remains a mixture.
  3. The draft claims (point 5, line 117–118): "A move rate above it means ties, or a band width that wobbles between resamples, unsettle the label more than resampling alone would." This is correct but incomplete: it does not tell the reader *which* of the two drove the excess. A stratum that widens to 10/90 on 30% of resamples will have an elevated move rate even if the 20/80 cuts are rock-solid.
- **Why it matters:** A sceptical reader comparing `mean_move` to `ref_move` cannot disentangle whether excess moves come from tie-clumping, cut-position noise, or band-width selection. The band-width share helps, but the move rate itself is not a clean diagnostic of any single thing.

#### G3 — The code summarises flip/move rates with `na.rm = TRUE`, so reported mean/SD/p95 are conditional on non-empty resamples even when the stratum fails (important)

- **Where:** `R/labelStability.R` lines 98–103 (`summarise` function); draft point 5 (line 103: "mean swap rate").
- **What is wrong:** The `summarise` function computes `mean(x, na.rm = TRUE)`, `sd(x, na.rm = TRUE)`, `quantile(x, 0.95, na.rm = TRUE)`. When a resample labels nothing, `labelSwapRate()` and `labelMoveRate()` return `NA_real_` (lines 35, 46). These `NA`s are counted in `n_empty_flip`/`n_empty_move` (lines 109–110) but *excluded* from the summaries. If a stratum has 50 empty resamples out of 1,000, the reported `mean_flip` is the mean over the 950 non-empty ones. The draft says "the mean swap rate across all resamples" (point 5, line 103) but the code does not compute that — it computes the mean over non-empty resamples.
- **Why it matters:** If the stratum fails due to `n_empty_flip > 0`, the reported `mean_flip` and `mean_move` are not the "mean over all resamples" that the text describes. A reader who sees "mean_flip = 0.00%" and "n_empty_flip = 50" might wrongly conclude the swap rate is truly zero, when actually 5% of resamples produced no labels at all. The documentation (line 71–73) says "a caller must read the counts first", but the amendment text does not carry this warning.

#### G4 — Holding `s(m)` fixed at its filed values while re-deriving step 4 inside each resample uses a noise estimate that was not computed on the resample's books (minor)

- **Where:** Draft point 3 (lines 73–75); `PREREGISTRATION.md` section 11, amendment of 2026-12-04, point 4(c).
- **What is wrong:** The `s(m)` table is estimated from the pre-window snapshots on the *estimation books* (books present in all pre-window snapshots), not on the stratum's books. When a resample is drawn, step 4's widening condition `c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)` is evaluated using the resample's `c_lo` and `c_hi` but the *filed* `s(m)`. The filed `s(m)` reflects the variation of the estimation books, not the resample's books. If the resample has a different count distribution (which it will, by construction), the noise threshold is mismatched.
- **Why it matters:** This is a minor inconsistency. The noise rule was designed to be set *once* from pre-window data (section 5 step 4, as amended 2026-12-04: "the rule is fixed before the wave's first snapshot is retrieved"). Re-evaluating it per resample with a fixed `s(m)` is not the same as re-estimating the noise rule per resample. The draft should clarify that `s(m)` is held at its filed pre-window values and not re-estimated per resample (point 3 says "read against the `s(m)` ... which is held at its filed values", which is correct, but the interaction with step 4 widening is not fully explicit).

#### G5 — The section 5 edit (inclusive boundaries at cuts) is a change to the percentile rule that triggers section 11's report-both-ways requirement (minor)

- **Where:** Draft point 7 (lines 148–152); `PREREGISTRATION.md` section 11 (line 954–956): "An amendment that changes the outcome definition, the percentile rule, the folds or the endpoint means the wave is reported both as registered and as amended."
- **What is wrong:** The original section 5 step 3 said only "compute the 20th and 80th percentiles". It did not specify whether a book *at* the 20th percentile is labelled failure or unlabelled. The amendment adds: "A book at or below the lower cut is a failure and one at or above the upper cut a success; only books strictly between them are in the band." This changes the label assignment for books whose `share_per_million` equals the computed percentile. On the 2013 corpus (756 books), this shifts the band share from the nominal 60% to 56% at 20/80. Section 11's rule applies to changes in "the percentile rule". The owner argues this is a clarification of an underspecified detail. A sceptical reader could argue it is a change to the rule (the boundary condition is part of the rule) and therefore the wave must be reported both ways.
- **Why it matters:** If section 11 applies, the analysis must be run and reported under both the old (unspecified) boundary convention and the new inclusive one. Since the old convention was never specified, this is ambiguous. The amendment should either explicitly invoke section 11's exception for "clarifications that do not change the rule" or accept that both ways must be reported (which is feasible: the code can run with `<`/`>` instead of `<=`/`>=`).

#### G6 — The reference rate should be computed at the percentiles the full set *actually used* after step-4 widening, not the nominal 20/80 (minor)

- **Where:** Draft point 5 (lines 115–116): "the percentiles the full set chose"; `R/labelStability.R` `referenceMoveRate()` takes `lower, upper` as arguments.
- **What is wrong:** The full set's step-4 widening may have chosen 10/90 or 5/95. The draft says the reference rate uses "the percentiles the full set chose" (line 115), but the 2013 numbers in the table (lines 127–130) show reference rates at 20/80 and 10/90 *as if the full set chose each*. In practice, the full set chooses *one* width. The reference rate should be computed at that one width. The current wording is ambiguous: does "the percentiles the full set chose" mean the nominal 20/80, or the width actually selected after step 4? The code's `referenceMoveRate()` takes explicit `lower, upper` arguments, so the caller must decide. The amendment should specify: the reference rate is computed at the percentile pair that the full set's step 4 ultimately selected.
- **Why it matters:** If the full set widened to 10/90, the reference rate at 20/80 is not the correct yardstick — the move rate at 10/90 is structurally higher. Using the wrong reference would make the move rate appear inflated relative to a yardstick that doesn't match the actual rule.

#### G7 — The bootstrap resamples books, not authors, and the amendment correctly discloses this but does not quantify the understatement (minor)

- **Where:** Draft point 6 (lines 142–146); `PREREGISTRATION.md` section 7 (line 319): "resampling whole authors, not rows".
- **What is wrong:** The draft states: "Books by one author have correlated counts, so these rates understate the variation an author-level resample would show. They describe the rule's sensitivity to the sample; they are not a confidence bound." This is correct and appropriately cautious. However, it does not quantify the understatement. On the 2013 corpus, author-level resampling would produce wider confidence intervals for the move rate.
- **Why it matters:** A sceptical reader may ask: by how much? The disclosure is adequate for a pre-registration (it flags the limitation), but the paper should address this when publishing.

### 3. Fixes

#### Mandatory fixes

##### N1 — Replace "any empty resample fails" with a proportion-based threshold (resolves G1)

- **Finding(s) resolved:** G1
- **Replacement wording for draft point 5 (lines 100–103):**
> The stratum fails the stability gate if the share of empty resamples exceeds 1% (i.e., `n_empty_flip / reps > 0.01`). A rule that cannot label its own stratum on more than 1% of draws is the one instability a banded label can show starkly. It also fails if its mean swap rate exceeds 2%. Under a valid banded rule this cannot happen: a book in the bottom fifth can only reach the top fifth of a resample if at least 80% of that resample is drawn from the bottom fifth. At 250 books the chance of that is about 7 × 10⁻⁹². So a swap rate above 0 flags a defective rule. Neither condition is cited as evidence that the label is stable, and the paper never reports a passed gate without the move rate beside it.
- **Rationale:** A 1% threshold (10 out of 1,000 resamples) allows ordinary binomial variation near the 50-per-class cliff while still flagging a rule that genuinely collapses on a substantial fraction of draws. The exact threshold (1%) is arbitrary but fixed before the data exist; it can be justified as "more than Monte Carlo noise but less than a genuinely broken rule".

##### N2 — Separate the move rate into fixed-width and width-selection components, or compute the reference rate at the width actually used per resample (resolves G2)

- **Finding(s) resolved:** G2
- **Replacement wording for draft point 5 (lines 112–121) and point 6 (lines 136–138):**
> The evidence is the move rate beside its **reference rate**. Without ties a band rule depends only on ranks, so its move rate depends only on the stratum's size `N` and its percentiles. The reference rate is the same audit run on `1:N` at the percentile pair that the full set's step 4 *actually selected* (`referenceMoveRate()`); it reads no data. To separate band-position instability from band-width instability, the audit also reports:
> - the move rate computed *only on resamples that chose the same width as the full set* (fixed-width move rate), beside the reference rate at that width;
> - the share of resamples choosing each band width (20th/80th, 10th/90th, 5th/95th, or none).
>
> A fixed-width move rate above its reference means ties or cut-position wobble unsettle the label more than resampling alone would at that width. A fixed-width move rate below its reference can mean a tie block holding a cut in place; the band share then departs from the share its percentiles imply. The overall move rate (across all widths) is also reported for completeness. Neither direction is a failure, and all are reported.
- **Code change in `R/labelStability.R`:** Add a `fixed_width_move` summary to `auditStability()` that computes the move rate only on resamples where the rule selected the same width as the full-set rule. Alternatively, modify `referenceMoveRate()` to accept a vector of widths per resample and compute a weighted reference. The simpler fix is the conditional move rate.
- **Rationale:** This gives readers a clean comparison: fixed-width move rate vs. fixed-width reference isolates cut-position instability; the band-width share isolates width-selection instability.

##### N3 — Change the summary statistics to not use `na.rm = TRUE`, or explicitly document that they are conditional on non-empty resamples (resolves G3)

- **Finding(s) resolved:** G3
- **Code change in `R/labelStability.R` lines 98–103:**
  Replace the `summarise` function with one that computes mean/SD/p95 over *all* resamples, treating empty resamples as having a defined value (e.g., 0 for flip, 0 for move) — OR keep `na.rm = TRUE` but add explicit documentation in the returned list and in the amendment text that the summaries are conditional on non-empty resamples.
- **Recommended approach:** Keep `na.rm = TRUE` for the summaries (it's the standard way to handle missing values) but add to the amendment text (point 5, after line 103): "The reported mean, SD, and p95 of the swap and move rates are computed over non-empty resamples only; `n_empty_flip` and `n_empty_move` give the counts of excluded resamples." Also update the roxygen documentation of `auditStability()` (line 71–73) to say: "The summaries (mean, SD, p95) are over non-empty resamples; `n_empty_flip` and `n_empty_move` must be read first to assess whether the summaries are representative."
- **Rationale:** This is a documentation fix. The code's behavior is reasonable (standard `na.rm = TRUE`), but the text must not claim "mean over all resamples" when it isn't.

##### N4 — Explicitly state that the reference rate uses the percentile pair the full set's step 4 *selected* (resolves G6)

- **Finding(s) resolved:** G6
- **Replacement wording for draft point 5 (line 115):**
> The reference rate is the same audit run on `1:N` at the percentile pair that the full set's step 4 selected (e.g., if step 4 widened to 10th/90th, the reference uses 10th/90th); it reads no data.
- **Rationale:** Removes ambiguity about whether "the percentiles the full set chose" means the nominal 20/80 or the post-widening width.

##### N5 — Clarify the section 11 status of the boundary convention (resolves G5)

- **Finding(s) resolved:** G5
- **Replacement wording for draft point 7 (lines 148–152) or new paragraph:**
> Section 5, step 3, adds: "Percentiles are R's default estimator (`stats::quantile()`, type 7). A book at or below the lower cut is a failure and one at or above the upper cut a success; only books strictly between them are in the band." The same holds at each width of step 4.
>
> This specifies a boundary convention that section 5 left implicit. It does not change the outcome definition, the percentile values, the folds, or the endpoint. Section 11's report-both-ways rule therefore does not apply. (If a future reader disputes this classification, the wave can be re-run with strict `<`/`>` boundaries at negligible cost; the 2013 band share shifts from 56% to 60% at 20th/80th, a difference that vanishes at the wave's larger counts where ties are rarer.)
- **Rationale:** Makes the section 11 position explicit and offers a practical resolution if challenged.

#### Optional fixes

##### P1 — Quantify the book-vs-author bootstrap difference in the amendment or a companion note (addresses G7)

- **Finding(s) resolved:** G7
- **Description:** Add a sentence: "On the 2013 corpus, author-level resampling increases the move rate's SD by approximately X% compared to book-level resampling." Run a quick simulation to get X.
- **Why it is worth doing:** Turns a qualitative caveat into a quantitative one, helping readers calibrate the understatement.

##### P2 — Report the fixed-width move rate and its reference as the primary move diagnostic (addresses G2 more fully)

- **Finding(s) resolved:** G2
- **Description:** In point 6's reported metrics, list "fixed-width move rate (mean, SD, p95) beside its reference rate" as the first move metric, then "overall move rate (mean, SD, p95)", then "band-width shares".
- **Why it is worth doing:** Prioritises the clean diagnostic over the mixed one.

##### P3 — Run the full audit on the 2013 corpus with the amended code and report all numbers in the amendment (addresses F7 precision item)

- **Finding(s) resolved:** F7 item 3
- **Description:** The amendment quotes 2013 numbers at 1,000 resamples. These should be the exact numbers that `data-raw/label-audit.R` will print when run on the 2013 corpus at filing time. Include them in a table in the amendment.
- **Why it is worth doing:** Prevents any discrepancy between the filed numbers and what the script produces.

### 4. Answers to questions 1–7

#### Question 1: Did version 2 resolve the first review's findings?

| Finding | Verdict | Notes |
|---------|---------|-------|
| F1 (undefined rule scope) | **Resolved** | Point 3 specifies steps 3,4,5,7 + zero-download exclusion; step 6 excluded with justification. |
| F2 (which strata audited) | **Resolved** | Point 2: all surviving strata + Children/YA; Novels decides. |
| F3 (empty resamples silently dropped) | **Partly resolved** | Code now returns `n_empty_flip`/`n_empty_move` and amendment fails stratum on empty resamples. But summaries still use `na.rm = TRUE` (G3). |
| F4 (vacuous 2% swap gate) | **Resolved by owner decision (O1)** | Swap gate demoted to sanity check; move rate reported beside data-free reference rate. |
| F5 (label-audit.R missing metrics) | **Resolved** | Code at f15abfb prints and writes all metrics (move SD/p95, band share, n_empty). |
| F6 (reproducibility unpinned) | **Resolved** | Seed=1, quantile type 7, inclusive boundaries, band share on full set all pinned. |
| F7 (minor: deadline, reps, wording) | **Resolved** | Deadline 2026-12-31, reps=1000, "multiplicity-weighted" wording, commit date = filing date. |
| M1 (resampled rule) | **Adopted** | Basis for point 3. |
| M2 (stratum scope) | **Adopted** | Basis for point 2. |
| M3 (empty resample handling) | **Adopted with modification** | Basis for point 5, but "any empty fails" → proportion threshold (N1). |
| M4 (reproducibility pins) | **Adopted** | Basis for point 7 / point 3 details. |

#### Question 2: The new failure rule — is "any empty resample fails" too harsh?

**Yes.** At 1,000 resamples, a stratum near the 50-per-class minimum (step 5) will produce empty resamples by ordinary binomial variation. The probability of ≥1 empty resample approaches 1 for strata whose true labelled count is only slightly above 100. This fails strata for sampling variation near a registration-imposed cliff, not for rule instability. A proportion threshold (e.g., >1% empty resamples) distinguishes Monte Carlo noise from genuine rule collapse. Fix N1.

#### Question 3: Step 4 inside each resample with fixed `s(m)` — is holding `s(m)` fixed right?

**It is consistent with the 2026-12-04 amendment** (section 5 step 4: "the rule is fixed before the wave's first snapshot is retrieved"), but it creates a mismatch: the resample's cuts are compared to a noise threshold estimated on different books (the pre-window estimation books). Re-deriving step 4 per resample *does* mix band-position and band-width instability into the move rate (G2). The band-width share (point 6) partially separates them, but the move rate itself remains a mixture. Fix N2 (conditional fixed-width move rate) cleanly separates the two.

#### Question 4: The reference rate — at which percentiles should it be read?

**At the percentile pair the full set's step 4 actually selected.** If the full set widened to 10/90, the reference must be at 10/90. The draft's phrase "the percentiles the full set chose" (point 5, line 115) is ambiguous — it could mean the nominal 20/80. Fix N4 clarifies this. The claim that "a move rate below [the reference] can mean a tie block holding a cut in place; the band share then departs from the share its percentiles imply" is sound: ties at a cut reduce moves (books stick in band or same class) and shrink the band share below nominal. The band share is an adequate flag for this.

#### Question 5: The section 5 edit — clarification or change to the percentile rule?

**It is a clarification of an underspecified boundary convention**, not a change to the percentile values or outcome definition. Section 5 step 3 originally said only "compute the 20th and 80th percentiles" without stating boundary handling. The amendment pins R's default quantile (type 7) with inclusive boundaries (`≤ lower`, `≥ upper`). This affects labels only when books tie at the cut. On the 2013 corpus, ties are common (floor effects) and the band share shifts from 60% to 56%. At the wave's scale (summed over 25 windows, counts ~25× larger), ties will be far rarer, so the convention matters less. Inclusive boundaries are a reasonable default (matches `bandRule()` and `quantileRule()` in the code). Section 11's report-both-ways rule is triggered only by changes to "the percentile rule" — the boundary convention is an implementation detail of how the rule is applied. Fix N5 makes this position explicit.

#### Question 6: Consistency — does version 2 contradict or forget any passage?

**No contradictions found.** The section edits in point 7 cover:
- Section 5 step 3: boundary convention added (covers point 3's `bandRule` spec).
- Section 9 opening sentence: "each audited stratum's constructed label... Novels decides... every other stratum's reported" (covers point 2).
- Section 9 stability row: steps 3,4,5,7 re-derived; step 6 excluded; fails if empty resamples or mean swap >2%; move rate beside reference rate; band-width shares; no pass mark on moves (covers points 3, 4, 5, 6).

Points 4 and 6 match the code at f15abfb:
- `referenceMoveRate()` exists and computes the reference on `1:N`.
- `auditStability()` returns all metrics listed in point 6 (swap mean/SD/p95, move mean/SD/p95, `n_empty_flip`, `n_empty_move`, `base_band_share`, `reps`).

One gap: the amendment promises "the share of resamples choosing each band width" (point 6, line 137–138) but `auditStability()` does not currently return this. The rule function (`bandRule` or a step-4-widened version) would need to return the chosen width per resample. This is a code omission relative to the draft.

#### Question 7: Anything a sceptical reader would object to?

1. **Theatre of a "passed" gate:** The swap gate (mean ≤ 2%) has failure probability < 10⁻¹⁸⁰⁰ at N=5,000. Keeping it as a "sanity check" that always passes looks like theatre. The amendment mitigates this by stating it is "not cited as evidence of stability" and never reported without the move rate.
2. **Harsh empty-resample gate:** As noted in G1, a stratum near the 50-per-class cliff fails with near-certainty at 1,000 resamples. This could be seen as an overly strict gate that fails legitimate strata.
3. **Book-level bootstrap understates variance:** The draft discloses this (point 6, lines 142–146) but does not quantify it. Section 7's inference uses author-level bootstrap; the stability audit uses book-level. A sceptical reader may ask why not use author-level here too. The answer (faithful to section 9's original "bootstrap over books") is adequate but the understatement magnitude is unknown.
4. **Move rate conflation:** As in G2, the move rate mixes cut-position and band-width instability. Without the conditional fixed-width move rate (N2), a reader cannot tell which drives an elevated move rate.
5. **Pre-registration of a diagnostic, not a gate:** The amendment converts stability from a pass/fail gate (on banded labels) to a reported diagnostic. This is methodologically sound (the gate was vacuous) but a sceptical reader may ask: "If stability isn't a gate, what stops a completely unstable label from being used?" The answer: the move rate and band-width shares are reported, and the paper's credibility depends on them. The empty-resample gate (N1) remains as a minimal sanity check.
# Part 3b: the first review, of version 1 (`review/006-REVIEW-Gemini-Neon-Latest.md`)

## Round 006 review: draft clarification of the stability gate

### 1. Recommendation

**ADOPT WITH FIXES**

Filing a clarification of section 9 before the registration text freezes is clearly better than leaving `"flip rate ≤ 2%"` ambiguous on a banded label, and the core decision—keep swaps distinct from band moves, do not apply the uncalibrated 2% bar to raw moves, and do not trigger section 11's report-both-ways rule—is defensible. However, the draft must not be filed as written because three blocking gaps leave the stability audit mathematically undefined or silently broken at execution time: it never specifies which steps of section 5 constitute "the rule re-derived per resample"—leaving Open Question B (step 6's author cap) open and omitting step 4's noise-separation widening, step 5's 50-per-class minimum, the zero-download exclusion, and pre-cap vs post-cap eligibility (**F1**); it leaves Open Question A unresolved across the eleven overlapping strata and tracks (**F2**); and `R/labelStability.R` silently drops empty-denominator resamples via `na.rm = TRUE`, allowing a rule that fails to label any books on 90% of resamples to report `mean_flip = 0%` (and returning `NaN` at 100%) in direct contradiction of the draft's "mean over 200 resamples" (**F3**). Three important defects should also be resolved before or with filing: the 2% swap gate is mathematically impossible to fail on a valid banded rule ($P \le 6.6 \times 10^{-92}$ even at $N = 250$), clashing with section 9's own standard against claiming a pass on non-tests, and point 5 wrongly asserts that no move-rate yardstick exists without peeking at 2013 (**F4**); `data-raw/label-audit.R` omits move SD/p95 and band share from stdout and drops all move metrics from its `--out=` CSV (**F5**); and reproducibility parameters (seed, quantile type, boundary tie inequalities, and full-set vs resampled band share) are unpinned (**F6**), alongside minor date, freeze-deadline, wording, and Monte Carlo precision items (**F7**).

---

### 2. Findings

#### F1 — Undefined scope of "rule re-derived per resample": step 6 left open; steps 4–5, zero-download exclusion, and pre-cap eligibility omitted

- **Severity:** *blocking*
- **Where:** Draft front matter #4 (lines 30–33); Draft points 2 and 6 (lines 50–54, 74–78); `PREREGISTRATION.md` section 5 (lines 133–164) and section 9 (lines 354–355).
- **What is wrong:** Section 9 reads *"bootstrap over books, rule re-derived per resample"*, and section 5 defines label construction in seven ordered steps: (1–2) `share_per_million`, (3) 20th/80th percentiles across eligible books, (4) noise-separation widening (`c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)` to 10th/90th, 5th/95th, or dropping the stratum), (5) minimum 50 books per class, (6) author cap (at most 2 books per author per genre, `set.seed(42)` over a sorted author list), and (7) band unlabelled, plus section 9's artefacts rule (*"No book with 0 downloads may enter the labelled set"*). The amendment text specifies none of this:
  1. **Step 4 (noise-separation widening)** is completely unmentioned. Whether each resample re-evaluates step 4 (against the filed pre-window `s(m)` table) or holds the full set's chosen percentile pair fixed is the single largest determinant of `mean_move`. In a simulation at Novels scale ($N = 5,000$, log-normal counts) where the full-set gap sits 0.8% above the step-4 threshold, holding 20/80 fixed yields `mean_move = 2.19%` (`p95 = 4.37%`), whereas re-evaluating step 4 inside each resample yields `mean_move = 18.53%` (`p95 = 50.05%`) while `mean_flip` remains `0.00%`. Holding step 4 fixed hides cut-selection instability (the same defect flagged in round 005, F2); leaving the choice unstated creates an open researcher degree of freedom in 2029.
  2. **Step 6 (author cap)** is explicitly left open, yet re-deriving step 6 inside a book-level bootstrap with replacement is mathematically broken for four reasons: (a) in section 5's fixed order, cuts (steps 3–5) are computed on eligible books *before* step 6, so the cap never alters `c_lo` or `c_hi`; (b) a bootstrap draw with replacement draws ~6.1% of books three times and ~1.9% four or more times, so a single-book author drawn three times trips the 2-book cap and loses a copy of their sole book; (c) `set.seed(42)` iterates sequentially over the sorted author list, so any early author's multiplicity crossing 2 shifts the RNG stream for every subsequent prolific author, turning `mean_move` into RNG desynchronisation noise; and (d) cap-excluded books are dropped from the dataset, not placed in the unlabelled band, so coding them as `NA` corrupts `labelMoveRate()`.
  3. **Eligibility pool and step 5 / zero-download rule** are unstated: running the bootstrap on post-cap books instead of pre-cap eligible books would re-derive step 3's percentiles on the wrong population, and it is unstated whether step 5 (50 per class) and the zero-download exclusion run per resample.
- **Why it matters:** Without pinning which steps of section 5 run per resample and on which pool, two analysts executing the amended registration on the 2029 wave can legitimately produce move rates that differ by an order of magnitude (e.g., 2% vs 19%).

#### F2 — Open Question A unresolved: which of the 11 strata/tracks are audited and which decides pass/fail

- **Severity:** *blocking*
- **Where:** Draft front matter #3 (lines 25–29); Draft point 6 (lines 74–78); `PREREGISTRATION.md` section 5.6 (lines 267–276), section 9 (line 349), and amendment of 2026-11-20 points 2–3 (lines 858–890).
- **What is wrong:** Section 9 still says *"The five tests in `data-raw/label-audit.R` are run on the constructed label before any modelling. A wave that fails a gate is reported, not silently fixed."* Since the 2026-11-20 amendment, there is no single "constructed label": there are ten overlapping strata (seven content genres, Fiction, Novels, All) plus section 5.6's Children/YA secondary track—eleven datasets, each with its own percentile cuts and sample size. Draft point 6 edits only section 9's table row and leaves the stratum scope completely silent.
- **Why it matters:** In 2029, the analyst will face eleven separate stability outputs with very different sample sizes (expected ~5,000 eligible Novels down to ~694 Historical Fiction and smaller strata). Without a pre-specified rule stating that every surviving stratum (plus Children/YA) is audited and that Novels decides the wave's gate status, whether a failure in one exploratory stratum counts as "the wave failed the stability gate" is left to post-hoc discretion.

#### F3 — Silent dropping of empty-denominator resamples in `R/labelStability.R` contradicts the draft and can hide complete rule collapse

- **Severity:** *blocking*
- **Where:** `R/labelStability.R` lines 34–36, 69–70, 95–107; Draft point 2 (lines 52–54).
- **What is wrong:** Draft point 2 states *"The gate is met if its mean over 200 resamples is at most 2%."* In `R/labelStability.R`, however, `labelSwapRate()` returns `NA_real_` whenever `both <- !is.na(base) & !is.na(resampled)` is empty (for instance, if a resample fails step 4 at 5/95 or step 5's 50-per-class minimum and returns all `NA`), and `summarise()` computes `mean(x, na.rm = TRUE)` without even returning how many resamples were dropped. Verified directly against `R/labelStability.R`:
  - When a rule labels `base` cleanly but returns all `NA` on 90% of resamples, `auditStability()` returns `mean_flip = 0`, `sd_flip = 0`, `p95_flip = 0`, `reps = 200`—silently passing the 2% gate while `mean_move = 0.917`.
  - When a rule returns all `NA` on 100% of resamples, `auditStability()` returns `mean_flip = NaN`, `sd_flip = NA`, `p95_flip = NA`, `reps = 200`—making `mean_flip <= 0.02` evaluate to `NA` without error or warning.
- **Why it matters:** This reproduces the exact failure mode of round 005 F9.4 (`na.rm = TRUE` silently hiding instability) one level higher—across resamples rather than across books. If step 4 or step 5 is inside `rule` (as required by **F1**), a stratum sitting on the 5/95 or 50-per-class cliff can fail to produce a label on the majority of resamples while its swap gate reports `0.00% (PASS)` over `reps = 200`.

#### F4 — The 2% swap gate is mathematically vacuous on any valid banded label, and point 5's "no bar without peeking" rationale is mathematically inaccurate

- **Severity:** *important*
- **Where:** Draft points 2, 4, 5, and 6 (lines 50–54, 61–78); `PREREGISTRATION.md` section 5 step 4 (lines 145–155) and section 9 (lines 352–358).
- **What is wrong:**
  1. **Vacuous gate vs section 9's standard:** Draft point 4 acknowledges that on a banded label swaps are rare, but understates the extreme: under any monotone percentile rule passing section 5 step 4 (`c_lo < c_hi`) with a 20/80 band (or wider: 10/90, 5/95), a single swap in a resample requires at least 80% of the bootstrap draw to come from the bottom 20% (or top 20%). By exact binomial tail probability ($2 \cdot P(\text{Bin}(N, 0.20) \ge 0.80N)$), the probability of *even one swap* in a resample is $6.6 \times 10^{-92}$ at the minimum legal stratum size ($N = 250$), $3.6 \times 10^{-275}$ at $N = 756$, $10^{-724}$ at $N = 2,000$, and $10^{-1808}$ at Novels' expected $N \approx 5,000$ (and $< 10^{-191}$ even at $N = 250$ for 10/90). The only distribution that produces swaps under `quantileRule` is a tie block collapsing `c_lo == c_hi` (verified in R: 62% tied at one value gives `mean_flip = 16.3%`), which section 5 step 4 (`c_hi - c_lo >= 20 * s(c_lo / 25) > 0`) already prohibits. Thus `mean swap rate ≤ 2%` can fail *only* on a coding bug (a unit-test concern, not a data audit). Keeping it as a pass/fail gate in section 9 conflicts with section 9's own discipline on `agreement` (*"Reported as absent, not as passed"*) and on `reliability` and `predictability` (reported diagnostics with no pass mark).
  2. **Inaccurate rationale in point 5:** Point 5 states: *"Applying it to moves would hold the wave to a bar never calibrated for them: the 2013 corpus itself fails it, at 6.9% (3.1% of all books). Choosing a new bar for moves now would be choosing it with that number in view."* The first sentence is right for a deeper, purely mathematical reason: for *any* tie-free continuous distribution of size $N$ with fixed symmetric cuts $(p, 1-p)$, the bootstrap move rate is a **distribution-free** function of $(N, p)$ scaling as $\approx \sqrt{\frac{2(1-p)}{\pi p N}}$—specifically **4×** the median flip rate at 20/80, **6×** at 10/90, and **8.7×** at 5/95. Evaluated exactly via `auditStability(seq_len(N), cuts_only, reps = 1000L, seed = 1L)`:
     - $N = 250$: median `2.46%`, 20/80 `9.49%`, 10/90 `14.01%`
     - $N = 756$: median `1.41%`, 20/80 `5.49%`, 10/90 `8.22%` (vs 2013's `6.90%` and `11.68%`, elevated by 29 ties at `download_count == 9` and 24 ties at `download_count == 6`)
     - $N = 2,000$: median `0.94%`, 20/80 `3.55%`, 10/90 `5.23%`
     - $N = 5,000$: median `0.58%`, 20/80 `2.20%`, 10/90 `3.25%`
     Thus even a completely smooth 5,000-book stratum fails a 2% raw-move bar—and conversely, a **data-free** reference yardstick (`ref_move = auditStability(seq_len(N), fixed_cuts)`) exists without looking at 2013 or wave data at all.
- **Why it matters:** A sceptical reviewer of the published paper will rightly object to a table recording `PASS (0.00% ≤ 2%)` on a test with $10^{-1800}$ failure probability, and without the tie-free reference `ref_move` beside `mean_move`, readers have no way to tell whether a reported move rate (say 2.5% on Novels or 6% on Romance) is normal $O(N^{-1/2})$ sampling variance or a sign of tie-clumping or step-4 instability.

#### F5 — `data-raw/label-audit.R` does not implement the draft's reporting requirements

- **Severity:** *important*
- **Where:** `data-raw/label-audit.R` lines 251–252 and 337–338; Draft points 3–4 (lines 55–60, 67–68).
- **What is wrong:** Draft point 3 requires reporting the move rate's *"mean, standard deviation and 95th percentile ... with the share of books in the band"*, and point 4 requires that *"Both are reported together"*. Yet `data-raw/label-audit.R` prints only `mean_move` on stdout (line 251, omitting `sd_move`, `p95_move`, and `base_band_share`) and writes only `mean_flip`, `sd_flip`, `p95_flip` to the `--out=` CSV summary (lines 337–338), omitting all move metrics and `base_band_share`.
- **Why it matters:** Section 9 explicitly names `data-raw/label-audit.R` as the script running the audit gates; any automated summary generated with `--out=` currently drops the very numbers the amendment promises will always accompany the swap rate.

#### F6 — Reproducibility parameters unpinned in the amendment text

- **Severity:** *important*
- **Where:** Draft points 2 and 3 (lines 50–60); `R/labelStability.R` lines 72, 103; `data-raw/label-audit.R` lines 192–195.
- **What is wrong:** Unlike the 2026-12-04 amendment (point 4, which explicitly pinned `1,000 resamples with seed 20261207` and commit `98ce453`), this draft omits four implementation details that change the numerical output:
  1. **Bootstrap seed:** `R/labelStability.R` defaults to `seed = 1L`, but the draft names no seed.
  2. **Quantile estimator:** `stats::quantile(..., type = 7)` is implicit in code and unstated in the draft.
  3. **Boundary tie inequalities (`<=`/`>=` vs `<`/`>`):** `data-raw/label-audit.R`'s `quantileRule()` uses inclusive `x <= q[1]` and `x >= q[2]`. Verified on the 2013 counts (756 unique books, `reps = 200L`, `seed = 1L`), switching to strict `<` / `>` shifts 20/80 `base_band_share` from `56.08%` to `60.05%` and 10/90 `mean_move` from `11.68%` to `9.87%`.
  4. **Band share definition:** Draft point 3 says *"with the share of books in the band"*, without specifying that it is `base_band_share` on the full set (`R/labelStability.R` line 103) rather than averaged across resamples.
- **Why it matters:** A pre-registration that prides itself on mechanical reproducibility should pin the seed, quantile rule, and full-set band-share definition before the data exist.

#### F7 — Minor administrative, freeze-deadline, precision, and wording issues

- **Severity:** *minor*
- **Where:** Draft header (lines 3–6), line 37, point 2 (lines 51–53), point 6 (lines 74–78); `PREREGISTRATION.md` section 9 (line 349) and section 13 (line 1028).
- **What is wrong:**
  1. **Text-freeze date:** Draft line 4–6 says *"It must be filed before the wave's first snapshot S is retrieved (2027-03-07 at the earliest)"*, ignoring `PREREGISTRATION.md` section 13 (line 1028), which freezes the registration's text on **2026-12-31** (reserving the T-to-S window for filing 2026-12-04 point 4's pre-window numbers).
  2. **Amendment date:** Lines 37 and 78 hard-code `2026-12-06`; when filed into `PREREGISTRATION.md`, both must match the actual commit date.
  3. **Monte Carlo jitter at `reps = 200`:** Across 10 seeds on 2013 20/80 counts, `reps = 200` yields `mean_move` in `6.25%–7.33%` (SD `0.40%`) and `p95_move` in `13.12%–15.10%` (SD `0.76%`), because the 95th percentile rests on only 10 draws. Raising `reps` to `1,000` (matching 2026-12-04 point 4, runtime <0.1 s) halves this jitter (`mean_move` SD `0.14%`, `p95_move` SD `0.37%`).
  4. **Wording of "each drawn copy counted once":** Literally accurate to `R/labelStability.R` (a book drawn $m$ times in `idx` contributes $m$ elements to `base[idx]` and `drawn`), but readers often misread "counted once" as deduplicating repeated books. Saying "each drawn occurrence counted (multiplicity-weighted: a book drawn $m$ times counts $m$ times)" removes the misreading.
  5. **Section 9 opening sentence:** Point 6 edits only the stability table row, leaving line 349 singular (*"on the constructed label"*).
- **Why it matters:** Filing before 2026-12-31 avoids an unnecessary post-freeze text edit; tightening the phrasing and `reps` removes avoidable friction with careful readers.

---

### 3. Fixes

#### Mandatory fixes

##### M1 — Define the exact rule re-derived per resample and settle Open Question B (resolves F1)

Insert a new sub-point (between current points 1 and 2, renumbering subsequent points) in the amendment text:

> 2. *What is resampled and what is re-derived.* Within each audited stratum, the bootstrap resamples the stratum's **pre-cap eligible books** with replacement (the pool on which section 5, step 3 defines the cuts). In each resample, the rule re-derived on the drawn vector of 25-window download sums (equivalently `share_per_million`, since the site total is constant across books) comprises section 5's **steps 3, 4, 5 and 7** plus section 9's zero-download exclusion: compute the 20th and 80th percentiles, apply step 4's noise-separation widening (10th/90th, then 5th/95th) against the filed pre-window `s(m)` table (held fixed at its pre-S values), exclude 0-download books from the labelled classes, require at least 50 drawn books per class (step 5; a resample that fails step 4 at 5th/95th or step 5 labels no books, returning all `NA`), and leave the band unlabelled. **Step 6 (the author cap) is excluded** from the stability bootstrap: step 6 runs after the cuts are set and never changes them, duplicate draws of a single-book author in a book-level resample would spuriously trip the 2-book cap, `set.seed(42)` over a sorted author list would cascade RNG shifts across unrelated authors whenever an earlier author's multiplicity changed, and cap-excluded books are omitted rather than placed in the band. Alongside the move rate, report the share of resamples choosing each band width (20th/80th, 10th/90th, 5th/95th, or failing to label).

##### M2 — Settle Open Question A: audit all surviving strata/tracks; Novels decides the wave (resolves F2, and F7 item 5)

Add a new sub-point (and update point 6's section edits):

> - *Which labels are audited.* The stability audit runs separately on every stratum of the 2026-11-20 amendment that survives section 5, steps 4 and 5, and on the Children and Young Adult track (section 5.6) if it survives. Every audited stratum's swap rate, move rate and band share are reported beside its results. **Novels** (the primary stratum, amendment of 2026-11-20, point 3) decides whether the wave meets section 9's stability criterion; a failure in another stratum is reported beside that stratum's exploratory results and does not fail the wave.

And in point 6 (*Sections edited in this commit*), add:

> Section 9's opening sentence reads *"The five tests in `data-raw/label-audit.R` are run on each stratum's constructed label before any modelling; Novels decides pass/fail for the wave, and every other stratum's result is reported beside its exploratory analyses (amendment of YYYY-MM-DD)."*

##### M3 — Handle empty-denominator resamples explicitly in both the amendment and `R/labelStability.R` (resolves F3)

1. **Replacement wording for Draft point 2 (last two sentences):**

   > The gate is met only if **zero** resamples fail to produce at least one book labelled in both the full set and the resample (i.e. empty swap denominator) *and* the mean swap rate across all resamples is at most 2%. If any resample has an empty swap denominator (for example, by failing step 4 at 5th/95th or step 5), its count is reported explicitly (`n_empty_flip`) and the stratum fails the stability gate rather than dropping failed resamples silently.

2. **Required code change in `R/labelStability.R` (before filing):**
   - Return `n_empty_flip = sum(is.na(rates["flip", ]))` and `n_empty_move = sum(is.na(rates["move", ]))` from `auditStability()`, and add unit tests in `tests/testthat/test-labelStability.R` covering (a) a rule returning all `NA` on some resamples and (b) a rule returning all `NA` on all resamples (ensuring `n_empty_flip` is exact and callers never mistake `mean_flip = 0` with `n_empty_flip > 0`, or `NaN`, for a pass).

##### M4 — Pin reproducibility parameters in the draft (resolves F6)

Add to point 2 / point 3:

> Percentiles use R's default `stats::quantile(..., type = 7)` with inclusive outer boundaries (`x <= c_lo` for failure, `x >= c_hi` for success, matching `quantileRule()` in `data-raw/label-audit.R`, and excluding `x == 0` under section 9's artefacts rule). Resampling uses `auditStability()` in `R/labelStability.R` with fixed `seed = 1L` (pinned by commit SHA at filing). "The share of books in the band" is `base_band_share`, computed on the full pre-cap stratum.

---

#### Optional fixes

##### O1 — Retire the vacuous 2% pass/fail gate on banded labels in favour of a reported sanity check plus the data-free tie-free continuous reference (resolves F4; *strongly recommended*)

- **Why it is worth doing:** Brings section 9's stability row into line with `agreement` (*"Reported as absent, not as passed"*), removes the false claim in point 5 that no move-rate yardstick exists without peeking at 2013, and gives readers an exact, zero-peeking benchmark (`ref_move = auditStability(seq_len(N), fixed_cuts)`) to separate normal $O(N^{-1/2})$ sampling variance from excess tie-clumping or step-4 instability.
- **Ready-to-paste replacement for Draft points 4–6 (if adopted):**

  > 4. *What the swap rate and move rate measure.* On any monotone banded rule passing section 5, step 4 (`c_lo < c_hi`) at 20th/80th or wider, a swap requires at least 80% of a resample to be drawn from one 20% tail, which has probability $\le 6.6 \times 10^{-92}$ even at the smallest legal stratum ($N = 250$) and $< 10^{-1800}$ at Novels' expected scale ($N \approx 5,000$). The 2% swap bar therefore cannot fail on valid banded data and is **not** cited as evidence of label stability: on a banded label it is a sanity check against a defective or collapsed rule (and any empty-denominator resample flags a step-4/step-5 cliff under M3). Stability of the banded cuts is measured by the move rate, reported beside its **tie-free continuous reference** `ref_move = auditStability(seq_len(N), fixed_cuts)` at the stratum's size $N$ and chosen percentiles (computed on unique ranks `1:N` with the same `reps` and `seed`, depending on no corpus counts). On 2013 ($N = 756$), `ref_move` is 5.49% at 20th/80th and 8.22% at 10th/90th (1,000 resamples), against observed 6.90% and 11.68% (elevated by 29 ties at count 9 and 24 ties at count 6). At Novels' scale ($N \approx 5,000$), `ref_move` is 2.20% at 20th/80th. Note that a tie block centred on a cut can pin the cut and pull `mean_move` *below* `ref_move`; `base_band_share` deviating from $1 - 2p$ flags that case.
  > 5. *Why moves carry no pass/fail bar.* A fixed 2% bar on raw moves is mathematically mis-scaled for a banded rule: by pure $O(N^{-1/2})$ binomial variance of two cuts divided by the $2p$ labelled share, even a smooth tie-free distribution has a move rate 4× the median split's at 20th/80th (6× at 10th/90th), failing 2% even at $N = 5,000$. While a relative gate such as `mean_move <= 2 * ref_move` would use a data-free reference, its multiplier (`2`) would still be an arbitrary new cut-off chosen after seeing the 2013 ratios (1.28× and 1.48×). Stability on a banded label is therefore reported as a diagnostic—swap rate (expected 0%, with `n_empty_flip`), move rate (mean, SD, p95), `ref_move`, band-width frequencies across resamples, and `base_band_share`—rather than a pass/fail gate that passes by construction.
  > 6. *Sections edited in this commit.* Section 9's stability row reads: *"bootstrap over pre-cap eligible books, steps 3–5 and 7 re-derived per resample (step 6 excluded): on an unbanded split, mean swap rate ≤ 2%; on the wave's banded label, swap rate (expected 0%; sanity check only, not cited as a passed stability test) and failed-resample count (`n_empty_flip`) reported beside the move rate (mean, SD, p95), its tie-free continuous reference `ref_move` on `1:N`, resample band-width shares, and full-set band share, with no pass mark on moves (amendment of YYYY-MM-DD)."*

  *(If the owner prefers to retain the literal `mean swap rate ≤ 2%` gate wording from 2026-12-06, at minimum correct point 5's inaccurate claim about 2013 peeking and add `ref_move` beside `mean_move` so readers have an honest scale.)*

##### O2 — Fix `data-raw/label-audit.R` stdout and CSV export (resolves F5)

Update `data-raw/label-audit.R` lines 251–252 to print `mean_move`, `sd_move`, `p95_move`, `base_band_share`, and `n_empty_flip`, and lines 337–338 (`--out=` CSV) to include all of those metrics alongside `mean_flip`, `sd_flip`, and `p95_flip`. Worth doing immediately so the script referenced by section 9 obeys the amendment.

##### O3 — Housekeeping: file by 2026-12-31, match commit date, clarify multiplicity wording, and raise `reps` to 1,000 (resolves F7)

- File on or before **2026-12-31** (section 13's text freeze) and set the amendment date in lines 37 and 78 to the actual commit date.
- Replace *"each drawn copy counted once"* with *"multiplicity-weighted: a book drawn $m$ times in a resample counts $m$ times"*.
- Raise `reps` from `200` to `1,000` (matching 2026-12-04 point 4; cuts `p95_move` Monte Carlo SD in half at <0.1 s runtime).

---

### 4. Answers to Questions 1 to 7

1. **Clarification or change?**
   It is **not** a change to *"the outcome definition, the percentile rule, the folds or the endpoint"*, so section 11's report-both-ways rule does **not** trigger. Forensically, `git show e10acd9^:data-raw/label-audit.R` confirms that the original 2026-11-07 `auditStability()` used `mean(rule(downloads[idx]) != base[idx], na.rm = TRUE)`—literally computing the swap rate only—so claiming the swap rate was already what the code computed is factually true. That said, the old code also returned `base_success_rate = mean(base == 1)` (which gave `NA` on any banded rule), proving it had never been exercised on a banded label; the draft is appropriately candid about this in point 1. Adding move-rate reporting is an addition to section 9, not a silent weakening of an active gate.

2. **Does a gate that cannot fail mean anything? Concrete alternative and cost.**
   No (**F4**). On any valid banded rule passing section 5 step 4 (`c_lo < c_hi`), a single swap has probability $\le 6.6 \times 10^{-92}$ at $N = 250$ and $< 10^{-1800}$ at $N = 5,000$. Keeping `mean swap rate ≤ 2%` as a pass/fail gate in section 9 lets the audit table record "PASS" by mathematical necessity, contradicting section 9's own refusal to call `agreement` "passed". Two concrete alternatives:
   - **Recommended (`O1`):** Demote stability on banded labels from a pass/fail gate to a reported diagnostic: report `swap` (sanity check, expected 0%) and `n_empty_flip` (fails/flags if $>0$, **M3**) beside `move` (mean, SD, p95), its **data-free tie-free continuous reference** `ref_move = auditStability(seq_len(N), fixed_cuts)`, resample band-width frequencies (**M1**), and `base_band_share`. *Cost:* retiring the 2% pass/fail threshold requires a clear explanation so readers do not mistake retiring a mathematically vacuous bar for moving the goalposts.
   - **Alternative pass/fail gate:** Gate on `n_empty_flip == 0`, `mean_flip == 0`, and `mean_move <= 2 * ref_move`. *Cost:* while `ref_move` itself is data-free, the multiplier `2` is still a new arbitrary threshold chosen after viewing 2013's ratios (1.28× at 20/80, 1.48× at 10/90), and on a very large stratum ($N = 5,000$, `2 * ref_move = 4.4%`) a modest benign tie clump near an integer cut could trip a noisy failure—whereas a tie block *centred* on a cut pulls `mean_move` *down* (verified in R: 5% centered tie at $N = 5,000$ lowers `mean_move` from 2.19% to 1.06%, ratio 0.48×) and would pass undetected unless `base_band_share` is also checked. Hence `O1` (diagnostic + `ref_move`, no arbitrary new multiplier) is cleaner.

3. **Researcher degrees of freedom.**
   Deciding after seeing the 2013 rates—and before any wave counts exist—to keep moves un-gated rather than forcing them under the uncalibrated 2% bar is acceptable, especially because pure mathematics (not just 2013) shows even a tie-free 5,000-book stratum fails 2% on moves (**F4**). The *real* researcher degrees of freedom currently left open by the draft are **not** the 2% decision, but the three items left unspecified until 2029: whether step 4 widening runs per resample (**F1**), which of 11 strata decides pass/fail (**F2**), and boundary tie handling / empty-resample handling (**F3**, **F6**). Fixing **M1–M4** closes all of them before any wave count exists.

4. **The statistic, denominators, and code match.**
   - *Mean vs p95:* Gating on the mean (when gated) and reporting SD and p95 is reasonable—especially since on 2013's median split `mean_flip = 1.30%` passes 2% whereas `p95_flip = 3.05%` already fails 2% (so gating on p95 would contradict the 2013 calibration of 2%). For moves, reporting mean, SD, and p95 (with `reps = 1,000`, **O3**) is good practice, particularly because step-4 widening instability shows up sharply in `p95_move` (jumping to ~50%).
   - *Denominators vs `R/labelStability.R`:* Verified line by line. `labelSwapRate()` uses `both <- !is.na(base) & !is.na(resampled)` and `mean(base[both] != resampled[both])`; `labelMoveRate()` uses `either <- !(is.na(base) & is.na(resampled))` and `mean(xor(is.na(base), is.na(resampled))[either])` (swaps sit in `either` and count 0 in the numerator). Because `base[idx]` and `drawn` have length `length(idx)` with replacement, a book drawn $m$ times counts $m$ times—matching *"each drawn copy counted once"*, though clearer phrasing is suggested in **O3**.
   - *Mismatches found:* (i) `R/labelStability.R` silently drops resamples with empty denominators via `na.rm = TRUE`, contradicting "mean over 200 resamples" (**F3**); (ii) `data-raw/label-audit.R` omits move SD/p95 and band share from stdout and omits all move metrics from `--out=` CSV (**F5**); (iii) band share is `base_band_share` (full set), which the draft should state explicitly (**F6**).

5. **Open Question A: which label(s) the gate runs on.**
   Yes, the amendment **must** fix this (**F2**, **M2**). Audit and report every surviving stratum of the 2026-11-20 amendment plus the Children/YA track (section 5.6); **Novels** (the primary stratum) decides the wave's stability status, and any other stratum's result is reported beside its exploratory analysis.

6. **Open Question B: the author cap (section 5, step 6).**
   **Exclude step 6** from the stability bootstrap, and run the bootstrap on each stratum's **pre-cap eligible books**, re-deriving **steps 3–5 and 7** plus the zero-download exclusion (**F1**, **M1**). Step 6 runs after the cuts are set and never changes `c_lo` or `c_hi`; re-running it inside a book-level bootstrap with replacement breaks single-book authors drawn $\ge 3$ times, cascades `set.seed(42)` RNG shifts across the sorted author list, and conflates cap exclusions with unlabelled band members.

7. **Other objections a sceptical reader of the published result would raise.**
   - *Theatre of a "passed" gate:* Seeing `Stability: PASS (0.00% ≤ 2%)` when swaps have $10^{-1800}$ probability (**F4**), or when step 4 was held fixed rather than re-derived (**F1**), or when failed resamples were silently dropped by `na.rm = TRUE` (**F3**).
   - *Book-level vs author-level bootstrap:* Section 7's primary inference resamples *whole authors* to respect author clustering, whereas section 9's stability audit resamples *books*. Because prolific authors' books have correlated download counts, a book-level bootstrap slightly understates cut sampling variance compared with an author-level bootstrap. That is inherited from the original 2026-11-07 registration (so keeping "bootstrap over books" is faithful to section 9), but the paper should not over-interpret the book-level move rate as an author-clustered confidence bound.
   - *Post-freeze timing:* Filing after 2026-12-31 while claiming pre-S timing would clash with section 13's `2026-12-31` text-freeze row (**F7**)—easily avoided by filing this month.
   - *Unstated 2013 basis for quoted numbers:* Draft point 4's `6.9%` and `11.7%` (verified: `6.90%`, `11.68%`) are computed on the 756 pooled unique books of `novels` (including recovered ids 23177 and 23178), not per genre (where $N \approx 100$ gives 20/80 move rates of `10.1%–15.7%`). Stating "pooled across the 756 unique 2013 books" prevents a reader from expecting ~7% in a 100-book stratum.

# Part 4: registration excerpts (`PREREGISTRATION.md`, verbatim)

## Status paragraph

**Status.** Written 2026-11-07, before any download series exists for the
window it describes. The commit that adds this file is the registration. Any
change made after the window opens is an amendment under section 11, dated and
published, and the analysis is reported both ways. As registered, the window
was 2027-01-01 to 2028-12-31; the amendment of 2026-12-04 (section 11) opens
it after four pre-window windows instead, with the snapshot of 2027-03-07
unless snapshots are missing, and by that of 2027-06-05 at the latest.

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

## Section 11 (excerpts)

From the general rules:

- An amendment that changes the outcome definition, the percentile rule, the
  folds or the endpoint means the wave is reported **both** as registered and
  as amended.

The amendment of 2026-12-04, point 4(c) (the noise rule and `s(m)`):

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

The amendment of 2026-11-20, points 2 to 5:

- **2026-11-20 — genres from subject headings; Novels is the primary stratum.**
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

# Part 5: the code at `b55eef9`

## `R/labelStability.R`

```r
#' How labels change between two labellings of the same books
#'
#' A label rule with a band (section 5, step 7 of PREREGISTRATION.md) has
#' three outcomes: failure (0), success (1) and unlabelled (`NA`), so a book
#' can change in two ways, measured separately:
#'
#' * `labelSwapRate()`: the share of the books labelled in both whose class
#'   is reversed. This is the flip rate the stability gate (section 9) holds
#'   to 2%, the rate the 2% was set on: with a median split, which has no
#'   band, it is the only way a label can change.
#' * `labelMoveRate()`: the share of the books labelled in at least one
#'   whose label is in one and the band in the other. Reported beside the
#'   gate, with no pass mark. A book in the band both times is not a
#'   decision the rule made twice, so it is in neither denominator.
#'
#' Before review/005 (F9.4) the audit reported only swaps and dropped every
#' pair with an `NA` without saying so, so moves into and out of the band
#' were invisible. On the 2013 counts with a 20th/80th band, swaps are 0% and
#' moves about 7% (2026-12-06).
#'
#' @param base,resampled labels of the same books in the same order: 0, 1 or
#'   `NA`
#' @returns a single number in \[0, 1\], or `NA` when its denominator is
#'   empty
#' @name labelChangeRates
#' @noRd
NULL

#' @rdname labelChangeRates
#' @noRd
labelSwapRate <- function(base, resampled) {
  checkLabelPair(base, resampled)
  both <- !is.na(base) & !is.na(resampled)
  if (!any(both)) {
    return(NA_real_)
  }
  mean(base[both] != resampled[both])
}

#' @rdname labelChangeRates
#' @noRd
labelMoveRate <- function(base, resampled) {
  checkLabelPair(base, resampled)
  either <- !(is.na(base) & is.na(resampled))
  if (!any(either)) {
    return(NA_real_)
  }
  mean(xor(is.na(base), is.na(resampled))[either])
}

#' Stability of a label rule under resampling the corpus
#'
#' The label audit's second test (section 9's stability gate): draw the
#' corpus with replacement, re-derive the rule on the draw (a fixed threshold
#' applied to a different corpus is not the same rule), and compare each
#' drawn book's label with its label on the full corpus. Books are compared
#' by identity, not position: the resampled label for book `idx[j]` is
#' compared with that book's base label.
#'
#' @param downloads the counts the rule is applied to, numeric, no `NA`
#' @param rule a function of the count vector returning one label per count:
#'   0, 1 or `NA` (the band). It may attach two attributes, as [bandRule()]
#'   does: `band`, a name for the band width it chose (`"20/80"`, or
#'   `"none"` when it labels nothing), and `cuts`, the two cut values.
#' @param reps number of resamples
#' @param seed seed for the resamples
#' @returns a list: `base_success_rate` (share of the labelled books that are
#'   successes), `base_band_share` (share of all books in the band, on the
#'   full set); the mean, SD and 95th percentile over resamples of the swap
#'   rate (`*_flip`) and of the move rate (`*_move`); `n_empty_flip` and
#'   `n_empty_move`, the resamples whose denominator was empty (for the swap
#'   rate, a resample labelling no book that the full set labels); and
#'   `reps`. **The mean, SD and 95th percentile are over the non-empty
#'   resamples only**, so a caller must read the counts first: a rule that
#'   collapses on most resamples would otherwise report a swap rate of 0
#'   (review/006, F3 and G3).
#'
#'   When the rule reports its band width, also: `base_band`, the width
#'   chosen on the full set; `band_shares`, the share of resamples choosing
#'   each width; and `mean_move_same_width` with `n_same_width`, the move
#'   rate over the resamples that chose the full set's width, which is what
#'   [referenceMoveRate()] at that width is the yardstick for (review/006,
#'   G2). Otherwise these are `NA`. When it reports its cuts, `base_at_cut`
#'   is the number of books whose count equals a cut on the full set: the
#'   books whose label depends on the cuts being inclusive (G5). It can be
#'   above 0 without ties: when `(n - 1) * p` is a whole number, type 7 puts
#'   the cut on a count, one book's. `base_tied_at_cut` counts only the
#'   books on a **tied** cut, one that two or more books sit on: those are
#'   the blocks the inclusive convention moves together, and the case in
#'   which the amendment reports a stratum both ways.
#' @noRd
auditStability <- function(downloads, rule, reps = 1000L, seed = 1L) {
  if (!is.numeric(downloads) || anyNA(downloads) || length(downloads) == 0) {
    stop("downloads must be a non-empty numeric vector without NA.",
         call. = FALSE)
  }
  if (!is.function(rule)) {
    stop("rule must be a function of the count vector returning 0, 1 or NA.",
         call. = FALSE)
  }
  base <- rule(downloads)
  checkLabels(base, "rule(downloads)", length(downloads))
  if (all(is.na(base))) {
    stop("the rule labels no book: every count fell in its band.",
         call. = FALSE)
  }
  bandOf <- function(labels) {
    band <- attr(labels, "band")
    if (is.null(band)) NA_character_ else as.character(band)
  }
  set.seed(seed)
  draws <- lapply(seq_len(reps), function(i) {
    idx <- sample.int(length(downloads), replace = TRUE)
    drawn <- rule(downloads[idx])
    checkLabels(drawn, "rule() on a resample", length(idx))
    list(flip = labelSwapRate(base[idx], drawn),
         move = labelMoveRate(base[idx], drawn),
         band = bandOf(drawn))
  })
  rates <- rbind(flip = vapply(draws, `[[`, numeric(1), "flip"),
                 move = vapply(draws, `[[`, numeric(1), "move"))
  bands <- vapply(draws, `[[`, character(1), "band")
  base_band <- bandOf(base)
  same <- !is.na(bands) & !is.na(base_band) & bands == base_band
  cuts <- attr(base, "cuts")
  summarise <- function(x) {
    c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE),
      p95 = stats::quantile(x, 0.95, names = FALSE, na.rm = TRUE))
  }
  flip <- summarise(rates["flip", ])
  move <- summarise(rates["move", ])
  list(
    base_success_rate = mean(base == 1, na.rm = TRUE),
    base_band_share = mean(is.na(base)),
    mean_flip = flip[["mean"]], sd_flip = flip[["sd"]], p95_flip = flip[["p95"]],
    mean_move = move[["mean"]], sd_move = move[["sd"]], p95_move = move[["p95"]],
    n_empty_flip = sum(is.na(rates["flip", ])),
    n_empty_move = sum(is.na(rates["move", ])),
    base_band = base_band,
    band_shares = if (anyNA(bands)) NA else c(table(bands)) / reps,
    mean_move_same_width = if (any(same)) mean(rates["move", same], na.rm = TRUE) else NA_real_,
    n_same_width = sum(same),
    base_at_cut = if (is.null(cuts)) NA_integer_ else sum(downloads %in% cuts),
    base_tied_at_cut = if (is.null(cuts)) NA_integer_ else {
      on <- vapply(unique(cuts), function(cut) sum(downloads == cut), integer(1))
      sum(on[on >= 2])
    },
    reps = reps
  )
}

#' A percentile band rule, as section 5 of PREREGISTRATION.md cuts it
#'
#' Cuts at the `lower` and `upper` percentiles of the counts, by R's default
#' estimator (`stats::quantile()`, type 7). A count at or below the lower cut
#' is a failure (0), at or above the upper cut a success (1), and anything
#' between is the unlabelled band (`NA`): the cuts themselves are labelled.
#'
#' @param lower,upper the percentiles, as proportions, `0 < lower < upper < 1`
#' @returns a function of a numeric count vector returning 0, 1 or `NA` per
#'   count, with attributes `band` (e.g. `"20/80"`) and `cuts`, which
#'   [auditStability()] reads
#' @noRd
bandRule <- function(lower, upper) {
  if (!is.numeric(lower) || !is.numeric(upper) || length(lower) != 1 ||
      length(upper) != 1 || !(0 < lower && lower < upper && upper < 1)) {
    stop("lower and upper must be single proportions with ",
         "0 < lower < upper < 1, e.g. 0.2 and 0.8.", call. = FALSE)
  }
  band <- sprintf("%g/%g", 100 * lower, 100 * upper)
  function(x) {
    q <- stats::quantile(x, c(lower, upper), names = FALSE, type = 7)
    out <- ifelse(x <= q[1], 0L, ifelse(x >= q[2], 1L, NA_integer_))
    structure(out, band = band, cuts = q)
  }
}

#' The move rate a band rule shows on untied counts
#'
#' Without ties, [bandRule()] depends on the counts only through their
#' ranks, so its bootstrap move rate is a function of the number of books
#' and the percentiles alone: running it on `1:n` gives the rate any untied
#' stratum of that size would show. It reads no data, so it can be fixed
#' before any count exists, and set beside a stratum's own move rate:
#' above it, ties or a wobbling band width unsettle the label more than
#' resampling alone (review/006, F4). On 756 books, 5.5% at the 20th/80th
#' percentiles and 8.2% at the 10th/90th; on 5,000, 2.2% and 3.3%.
#'
#' @param n number of books
#' @inheritParams bandRule
#' @param reps,seed as [auditStability()]
#' @returns a list: the reference `mean_move` and `p95_move`
#' @noRd
referenceMoveRate <- function(n, lower, upper, reps = 1000L, seed = 1L) {
  if (!is.numeric(n) || length(n) != 1 || n < 2 || n != round(n)) {
    stop("n must be a single whole number of books, at least 2.",
         call. = FALSE)
  }
  got <- auditStability(as.numeric(seq_len(n)), bandRule(lower, upper),
                        reps = reps, seed = seed)
  list(mean_move = got$mean_move, p95_move = got$p95_move)
}

checkLabelPair <- function(base, resampled) {
  checkLabels(base, "base")
  checkLabels(resampled, "resampled")
  if (length(base) != length(resampled)) {
    stop("base and resampled must label the same books: lengths ",
         length(base), " and ", length(resampled), ".", call. = FALSE)
  }
  invisible(NULL)
}

checkLabels <- function(x, what, n = length(x)) {
  ok <- (is.numeric(x) || is.logical(x)) && length(x) == n &&
    all(x[!is.na(x)] %in% c(0, 1))
  if (!ok) {
    stop(what, " must be ", n, " labels, each 0, 1 or NA. Check the rule ",
         "returns one label per count.", call. = FALSE)
  }
  invisible(x)
}
```

## `tests/testthat/test-labelStability.R`

```r
test_that("labelSwapRate counts reversed classes among books labelled in both", {
  expect_equal(labelSwapRate(c(0, 1), c(1, 0)), 1)
  expect_equal(labelSwapRate(c(0, 1, NA, 1), c(1, 1, 0, NA)), 0.5)
  expect_true(is.na(labelSwapRate(c(0, NA), c(NA, 1))))
})

test_that("labelMoveRate counts a move between a class and the band", {
  # Regression for review/005 F9.4: the audit dropped every pair with an NA,
  # so the first book (failure -> band) was invisible.
  expect_equal(labelMoveRate(c(0, NA, 1), c(NA, NA, 1)), 0.5)
  expect_equal(labelMoveRate(c(NA, 1), c(0, 1)), 0.5)
  # A swap is not a move, and band-to-band books are in neither denominator.
  expect_equal(labelMoveRate(c(0, 1, NA), c(1, 1, NA)), 0)
  expect_true(is.na(labelMoveRate(c(NA, NA), c(NA, NA))))
})

test_that("the change rates reject mismatched or malformed labels", {
  expect_error(labelSwapRate(c(0, 1), c(0, 1, 1)), "same books")
  expect_error(labelMoveRate(c(0, 2), c(0, 1)), "0, 1 or NA")
  expect_error(labelSwapRate("a", 0), "0, 1 or NA")
})

counts <- c(3, 8, 15, 21, 30, 44, 52, 67, 80, 95, 120, 150, 200, 260, 400,
            550, 700, 900, 1200, 2000)
medianRule <- function(x) as.integer(x > stats::median(x))
quartileRule <- bandRule(0.25, 0.75)
oldRates <- function(rule, reps, seed) {
  set.seed(seed)
  base <- rule(counts)
  vapply(seq_len(reps), function(i) {
    idx <- sample.int(length(counts), replace = TRUE)
    mean(rule(counts[idx]) != base[idx], na.rm = TRUE)
  }, numeric(1))
}

test_that("auditStability's flip rate is the rate it always gave", {
  # The gate's number is unchanged for a median split and for a band rule.
  got <- auditStability(counts, medianRule, reps = 50L, seed = 7L)
  expect_equal(got$mean_flip, mean(oldRates(medianRule, 50L, 7L)))
  expect_equal(got$mean_move, 0)
  expect_equal(got$base_success_rate, 0.5)
  expect_equal(got$base_band_share, 0)
  banded <- auditStability(counts, quartileRule, reps = 50L, seed = 7L)
  expect_equal(banded$mean_flip, mean(oldRates(quartileRule, 50L, 7L)))
})

test_that("auditStability with a band reports its moves and rates, not NA", {
  # Regression: base_success_rate was mean(base == 1), NA with any band, and
  # moves into and out of the band were not reported.
  got <- auditStability(counts, quartileRule, reps = 50L, seed = 7L)
  expect_equal(got$base_success_rate, 0.5)
  expect_equal(got$base_band_share, 0.5)
  expect_gt(got$mean_move, 0)
  expect_lte(got$p95_move, 1)
})

test_that("auditStability fails fast on bad input", {
  expect_error(auditStability(c(1, NA), medianRule), "without NA")
  expect_error(auditStability(counts, "median"), "must be a function")
  expect_error(auditStability(counts, function(x) 1:3), "labels")
  expect_error(auditStability(counts, function(x) rep(NA_integer_, length(x))),
               "labels no book")
})

test_that("auditStability counts the resamples a rule leaves unlabelled", {
  # Regression for review/006 F3: resamples with an empty denominator were
  # dropped from the summaries without a count, so a rule that collapsed on
  # most resamples reported a swap rate of 0.
  calls <- 0
  collapsing <- function(x) {
    calls <<- calls + 1
    if (calls == 1 || calls %% 10 == 0) quartileRule(x) else rep(NA_integer_, length(x))
  }
  got <- auditStability(counts, collapsing, reps = 50L, seed = 7L)
  expect_equal(got$n_empty_flip, 45)
  expect_equal(got$n_empty_move, 0)
  calls <- 0
  never <- function(x) {
    calls <<- calls + 1
    if (calls == 1) quartileRule(x) else rep(NA_integer_, length(x))
  }
  none <- auditStability(counts, never, reps = 20L, seed = 7L)
  expect_equal(none$n_empty_flip, 20)
  expect_true(is.nan(none$mean_flip))
  healthy <- auditStability(counts, quartileRule, reps = 50L, seed = 7L)
  expect_equal(healthy$n_empty_flip, 0)
})

test_that("bandRule labels the cuts themselves and leaves the middle unlabelled", {
  rule <- bandRule(0.2, 0.8)
  x <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11)  # type 7: cuts at 3 and 9
  expect_equal(as.vector(rule(x)), c(0, 0, 0, NA, NA, NA, NA, NA, 1, 1, 1))
  expect_equal(attr(rule(x), "band"), "20/80")
  expect_equal(attr(rule(x), "cuts"), c(3, 9))
  tied <- c(1, 2, 2, 2, 2, 3, 4, 5, 6, 7, 8)  # lower cut 2, tied four ways
  expect_equal(rule(tied)[1:5], rep(0L, 5))
  expect_true(is.na(rule(tied)[6]))
})

test_that("bandRule rejects percentiles out of order or out of range", {
  expect_error(bandRule(0.8, 0.2), "0 < lower < upper < 1")
  expect_error(bandRule(0, 0.8), "0 < lower < upper < 1")
  expect_error(bandRule(c(0.1, 0.2), 0.8), "single proportions")
})

test_that("referenceMoveRate depends on ranks only, not on the counts", {
  # Untied counts in any order of magnitude give the reference rate exactly.
  ref <- referenceMoveRate(200, 0.2, 0.8, reps = 100L, seed = 3L)
  skewed <- auditStability(exp(seq(0, 12, length.out = 200)), bandRule(0.2, 0.8),
                           reps = 100L, seed = 3L)
  expect_equal(ref$mean_move, skewed$mean_move)
  expect_equal(ref$p95_move, skewed$p95_move)
  expect_gt(ref$mean_move, 0)
})

test_that("referenceMoveRate shrinks as the stratum grows", {
  small <- referenceMoveRate(100, 0.2, 0.8, reps = 200L)
  large <- referenceMoveRate(2000, 0.2, 0.8, reps = 200L)
  expect_lt(large$mean_move, small$mean_move)
})

test_that("referenceMoveRate rejects a malformed size", {
  expect_error(referenceMoveRate(1, 0.2, 0.8), "whole number")
  expect_error(referenceMoveRate(10.5, 0.2, 0.8), "whole number")
  expect_error(referenceMoveRate(c(10, 20), 0.2, 0.8), "whole number")
})

test_that("auditStability reports band widths and the same-width move rate", {
  # Regression for review/006 G2: with a rule that widens, the move rate
  # mixed the cuts' wobble with the width's; the same-width rate separates
  # them, and the shares say how often each width was chosen.
  same <- auditStability(counts, bandRule(0.2, 0.8), reps = 50L, seed = 7L)
  expect_equal(same$base_band, "20/80")
  expect_equal(same$band_shares, c("20/80" = 1))
  expect_equal(same$n_same_width, 50)
  expect_equal(same$mean_move_same_width, same$mean_move)
  calls <- 0
  widening <- function(x) {
    calls <<- calls + 1
    rule <- if (calls == 1 || calls %% 4 != 0) bandRule(0.2, 0.8) else bandRule(0.1, 0.9)
    rule(x)
  }
  mixed <- auditStability(counts, widening, reps = 40L, seed = 7L)
  expect_equal(mixed$band_shares, c("10/90" = 0.25, "20/80" = 0.75))
  expect_equal(mixed$n_same_width, 30)
  expect_lt(mixed$mean_move_same_width, mixed$mean_move)
})

test_that("auditStability leaves width and cut outputs NA for a plain rule", {
  plain <- auditStability(counts, medianRule, reps = 20L, seed = 7L)
  expect_true(is.na(plain$base_band))
  expect_true(is.na(plain$band_shares))
  expect_true(is.na(plain$mean_move_same_width))
  expect_true(is.na(plain$base_at_cut))
  expect_true(is.na(plain$base_tied_at_cut))
})

test_that("auditStability counts the books sitting exactly on a cut", {
  # review/006 G5: these are the books whose label depends on the cuts
  # being inclusive.
  tied <- c(1, 2, 2, 2, 2, 3, 4, 5, 6, 7, 8)   # 20/80 cuts at 2 and 6
  got <- auditStability(tied, bandRule(0.2, 0.8), reps = 20L, seed = 7L)
  expect_equal(got$base_at_cut, 5)
  expect_equal(got$base_tied_at_cut, 4)              # the 2s; the 6 is alone
  # Untied, a cut falls between two counts unless (n - 1) * p is whole:
  # then type 7 puts it on a count, and that one book is on the cut.
  between <- auditStability(counts, bandRule(0.2, 0.8), reps = 20L)
  expect_equal(between$base_at_cut, 0)               # n = 20: 3.8 and 15.2
  on <- auditStability(c(1.5, counts), bandRule(0.2, 0.8), reps = 20L)
  expect_equal(on$base_at_cut, 2)                    # n = 21: 4 and 16
  expect_equal(on$base_tied_at_cut, 0)               # one book each: no tie
})
```

## `data-raw/label-audit.R`: the rules it defines and its stability section

```r
medianRule <- function(x) as.integer(x > stats::median(x))

# Trim the middle and label only the extremes, which is what the original
# dataset did per genre (threshold bands in the paper's Table 1).
quantileRule <- function(x, lower = 0.25, upper = 0.75) {
  q <- stats::quantile(x, c(lower, upper), names = FALSE)
  ifelse(x <= q[1], 0L, ifelse(x >= q[2], 1L, NA_integer_))
}
# ...
  section("2. Stability under resampling (median split)")
  stab <- auditStability(books$download_count, medianRule)
  cat(sprintf("books relabelled: mean %.2f%%  sd %.2f  p95 %.2f  (%d resamples)\n",
              100 * stab$mean_flip, 100 * stab$sd_flip, 100 * stab$p95_flip,
              stab$reps))
  cat(sprintf("moved to or from the band: mean %.2f%%  sd %.2f  p95 %.2f  (a median split has no band)\n",
              100 * stab$mean_move, 100 * stab$sd_move, 100 * stab$p95_move))
  cat(sprintf("in the band: %.2f%% of books   resamples labelling nothing: %d of %d\n",
              100 * stab$base_band_share, stab$n_empty_flip, stab$reps))
  cat(sprintf("median is %.1f with %d tie(s), so the rule itself is unambiguous\n",
              art$median, art$ties_at_median))

```
