# Round 006 brief, version 3: review the third draft of the stability-audit amendment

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
