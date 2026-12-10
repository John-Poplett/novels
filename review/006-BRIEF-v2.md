# Round 006 brief, version 2: review the revised stability-audit amendment

**What to review:** `review/006-DRAFT-amendment-stability-gate-v2.md`, version
2 of a draft amendment to sections 5 and 9 of `PREREGISTRATION.md`, the
registration of a label wave. A book's success is its share of Project
Gutenberg downloads, summed over 25 snapshots of a trailing 30-day counter.
Within each genre stratum, the label is the top fifth against the bottom
fifth, and the middle is an unlabelled band (section 5, step 7).

Version 1 was reviewed in `review/006-REVIEW-Gemini-Neon-Latest.md`
(recommendation: ADOPT WITH FIXES; findings F1 to F7, fixes M1 to M4 and O1
to O3). Version 2 answers that review. Its front section maps each change to
a finding. The amendment text proper is everything below the `---` rule.

**Your role:** an independent, sceptical methods reviewer. You did not write
either version or the first review, and you owe neither anything. Check
whether version 2 resolves what the first review found, and whether its
fixes introduced new problems. Do not re-argue a point the first review
settled unless version 2 gets it wrong.

**Deadline you are judging against:** the amendment must be filed by
**2026-12-31**, when section 13 freezes the registration's text. No count
from the wave exists, and none will before then. A fix may take some work,
for example code or a computation on the 2013 corpus, but none may need
wave data.

## What the owner decided after the first review (2026-12-09)

- **The swap gate is demoted (the first review's O1).** On the wave's
  banded label, stability becomes a reported diagnostic. A stratum fails
  only if a resample labels nothing, or if its mean swap rate exceeds 2%,
  which a valid banded rule cannot produce. Neither failure condition is
  cited as evidence of stability. The evidence is the move rate beside a
  reference rate computed on `1:N`, which reads no data.
- **A book at a cut is labelled, and cuts are R's default percentile (type
  7).** This is added to section 5, step 3, which had not said either.
- **The first review's M1 to M4 are adopted as the basis for points 2, 3
  and 7.** The wording is the owner's, not the review's.

## What changed in the code

The changes are in `R/labelStability.R` at commit `f15abfb`, tested in
`tests/testthat/test-labelStability.R`:

- `auditStability()` returns `n_empty_flip` and `n_empty_move` and defaults
  to 1,000 resamples.
- `bandRule(lower, upper)` is the section 5 cut as pinned.
- `referenceMoveRate(n, lower, upper)` runs the audit on `1:n`.
- `data-raw/label-audit.R` prints and writes every stability metric.

**Not yet written:** the wave's own label rule, which re-runs section 5,
steps 3 to 5 inside each resample against the filed `s(m)` and records the
band width each resample chose. Version 2's point 6 promises those
band-width shares. The rule is needed by the wave's audit, which is years
away, not by the filing.

**Numbers, recomputed at 1,000 resamples (2026-12-09).** These are the
2013 corpus pooled over its 756 books:

| percentiles | move rate | reference on `1:756` | ratio | band share | swaps | empty resamples |
|---|---|---|---|---|---|---|
| 20th/80th | 6.61% | 5.49% | 1.20 | 56.1% | 0.00% | 0 |
| 10th/90th | 12.70% | 8.22% | 1.55 | 79.6% | 0.00% | 0 |

The median split reads 1.38% swaps (p95 3.31%). Version 1 and the first
review quoted 6.9% and 11.7% moves and 1.30% swaps, all from 200
resamples. The band shares sit below the nominal 60% and 80% because books
tied at a cut are labelled; this bears on question 5 below.

## Questions

1. **Did version 2 resolve the first review's findings?** Go through F1 to
   F7 and M1 to M4. For each, say whether it is resolved, partly resolved
   or not, and why. Pay attention to wording that says something other than
   the review asked for.
2. **The new failure rule** (point 5). A single empty resample fails the
   stratum. Is that too harsh or too lenient? Out of 1,000 resamples, a
   stratum sitting near section 5, step 5's minimum of 50 per class could
   fail on a handful of unlucky draws. Should the bar be "any", a share, or
   something else? Remember that a bar chosen now is fixed before the data
   exist.
3. **Step 4 inside each resample** (point 3), read against the `s(m)` held
   at its filed values. Is holding `s(m)` fixed right, given that `s(m)`
   was estimated from the pre-window snapshots and not from the stratum's
   books? Does re-deriving step 4 make the move rate mix two different
   things, the band's position and its width? If so, is the band-width
   share an adequate way to separate them?
4. **The reference rate** (point 5). It assumes no ties and fixed
   percentiles. When the full set chose 10th/90th and resamples choose
   among widths, at which percentiles should the reference be read? Is
   "the percentiles the full set chose" right? Is the claim that a move
   rate below the reference "can mean a tie block holding a cut", flagged
   by the band share, sound and sufficient?
5. **The section 5 edit** (point 7). Labelling books at a cut changes no
   rule that had been stated, but it fixes a detail that decides some
   labels when counts tie. Is it a clarification, or a change to "the
   percentile rule" that section 11 says must be reported both ways? On
   the 2013 counts, ties put 56% of books in a nominal 60% band at
   20th/80th. Is inclusive the better choice for the wave, where summed
   counts are larger and ties rarer?
6. **Consistency.** Does version 2 contradict or forget any passage of
   sections 5, 5.6, 7, 9, 10, 11 or 13? Do the section edits of point 7
   cover everything points 2 to 6 change? Do points 4 and 6 match the code
   at `f15abfb`?
7. **Anything a sceptical reader of the published result would object to.**

## What to deliver

Write `review/006-REVIEW-v2-<reviewer>.md` (or return the text) with
exactly these parts:

1. **Recommendation.** Exactly one of:
   - **ADOPT** as drafted.
   - **ADOPT WITH FIXES**: filed only after the mandatory fixes of part 3.
   - **REJECT**: not filed. Name the findings that make it wrong, or worse
     than leaving section 9 as it stands, and say what should be filed
     instead.

   Follow it with one paragraph of reasons that cites finding IDs.
2. **Findings.** Number them G1, G2, … (to keep them apart from the first
   review's F-numbers) and order them most severe first. For each:
   - severity: *blocking* (the amendment must not be filed with it),
     *important*, or *minor*;
   - where: the draft point, the registration section, or the code line;
   - what is wrong, concretely, with the passage quoted or cited;
   - why it matters to the result or to its credibility.

   A finding is a defect or a risk, not a preference. Agreement with a
   choice is not a finding; put it under part 4 if it is worth saying.
3. **Fixes** (for ADOPT WITH FIXES; for REJECT, only if a fix would reverse
   the recommendation).
   - **Mandatory fixes N1, N2, …**: each names the finding(s) it resolves
     (every *blocking* finding needs one) and gives replacement wording for
     the draft, ready to paste, or the code change.
   - **Optional fixes P1, P2, …**: each names its finding(s), with wording or
     a one-line description, and why it is worth doing.
   - Every fix cites at least one finding, and every *blocking* or
     *important* finding is either fixed or explicitly left alone with a
     reason.
4. **Answers** to questions 1 to 7, briefly, citing finding IDs where they
   overlap. For question 1, a table of F1–F7 and M1–M4 with a verdict each.

Be concrete; cite passages. Do not restate the draft, and do not pad. Check
arithmetic and the code rather than assume them. If you cannot verify a
claim from what you have, say so rather than guess.
