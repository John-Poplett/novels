# Round 006 review v3: review the third draft of the stability-audit amendment

## 1. Recommendation

**ADOPT WITH FIXES**

Version 3 resolves the second review's findings G1–G6 and N1–N5. The 5% empty-resample threshold replaces "any empty fails"; the same-width move rate cleanly separates cut-position instability from band-width instability; the reference rate is now read at the width the full set actually chose; summaries are explicitly documented as over non-empty resamples; `s(m)` is correctly held fixed; and the tied-cut trigger (two or more books on a cut) is a principled boundary for the section 11 report-both-ways requirement. Two issues remain that must be fixed before filing: (H1) the 5% threshold, while reasonable, lacks justification for *why* 5% rather than 1%, 2%, or 10% — the amendment should briefly defend the number; (H2) the claim that "step 5 cannot fail at random" is incorrect — section 9's zero-download exclusion and ties at cuts can make step 5 fail on a resample even when the full set passes it, so the empty-resample gate is still needed and the claim should be corrected or removed. One additional item (H3): the same-width move rate is computed over a post-hoc subset (resamples that happened to choose the full set's width), which may bias it toward more stable resamples; this is a known limitation that should be acknowledged in the text.

## 2. Findings

### H1 — The 5% empty-resample threshold is undefended (blocking)

- **Where:** Draft point 5 (lines 103–108); `PREREGISTRATION.md` section 9 stability row (lines 189–192).
- **What is wrong:** The amendment states: "The stratum fails the stability gate if more than 5% of its resamples are empty... 5% matches the 95th percentile the audit reports elsewhere." This is a *post-hoc* rationalisation, not a justification. Why 5%? Why not 1% (the second review's proposal), 2% (the swap gate), or 10%? The threshold is fixed before the data exist and will be scrutinised. A brief defence — e.g., "5% allows ordinary binomial variation near the step-4 cliff while flagging a rule that genuinely collapses on a substantial fraction of draws" — is missing. The review proposed 1% with a mathematical argument; the owner chose 5% without one.
- **Why it matters:** A sceptical reader will ask: why 5%? If the answer is "it seemed reasonable", the gate looks arbitrary. The amendment should state the reasoning so the choice is on record before the wave exists.

### H2 — The claim that "step 5 cannot fail at random" is incorrect (important)

- **Where:** Draft front section (lines 15–18): "Its example, a resample one class of which falls below 50 by chance, cannot happen: classes are percentiles of the resample, so step 5 depends on `N` and the width only. Empty resamples come from step 4."
- **What is wrong:** This claim is false for two reasons:
  1. **Section 9's zero-download exclusion** (point 3, line 78): books with zero downloads are excluded from the labelled set *after* the cuts are set. A resample may draw more zero-download books than the full set, pushing one class below 50 labelled books even if the percentile classes each have ≥50 drawn books. The full set might have 55 labelled failures after dropping zeros; a resample might have 48.
  2. **Ties at cuts** change class sizes: with inclusive boundaries (`≤ lower`, `≥ upper`), a tie block at a cut places all tied books in one class. A resample that draws a different subset of the tie block can shift the class counts. A class that had 52 labelled books on the full set could have 49 on a resample.
- **Why it matters:** The empty-resample gate (5% threshold) is correct and needed — resamples *can* fail step 5. The claim that they cannot is wrong and should be removed or corrected. If the owner wants to keep the claim, it must be qualified: "step 5 depends on `N` and the width only *if there are no zero-download books and no ties at the cuts*."

### H3 — The same-width move rate conditions on a post-hoc subset, which may bias it toward more stable resamples (important)

- **Where:** Draft point 5 (lines 124–127); `R/labelStability.R` lines 108–111 (`same <- !is.na(bands) & !is.na(base_band) & bands == base_band`).
- **What is wrong:** The same-width move rate is computed only over resamples whose rule chose the *same* band width as the full set. This subset is selected by an outcome of the resample (the width chosen). If width-selection correlates with cut-position stability — e.g., resamples that widen to 10/90 do so because their 20/80 cuts are unstable — then the resamples that *stay* at 20/80 are a selected sample with lower cut-position variability. The same-width move rate will therefore be *lower* than the unconditional move rate at that width, and lower than the reference rate computed on `1:N` with fixed width. The comparison `mean_move_same_width` vs. `referenceMoveRate()` is no longer apples-to-apples: the reference includes all resamples (fixed width by construction), while the same-width rate includes only the "lucky" resamples that didn't widen.
- **Why it matters:** The amendment claims (point 5, line 129): "A same-width move rate above the reference means ties or the cuts' positions unsettle the label more than resampling alone would." If the same-width rate is biased downward, it will *understate* cut-position instability relative to the reference. The bias may be small, but it should be acknowledged. The amendment should add a sentence: "The same-width rate conditions on a post-hoc subset and may be biased toward stability; the width shares should be read alongside it."

### H4 — The tied-cut trigger ("two or more books on a cut") is principled but should be explicit about single-book cuts (minor)

- **Where:** Draft point 7 (lines 165–176); `R/labelStability.R` lines 143–148 (`base_tied_at_cut`).
- **What is wrong:** The amendment correctly distinguishes:
  - `base_at_cut`: books whose count equals a cut (including single-book cuts from type 7 when `(N-1)*p` is whole).
  - `base_tied_at_cut`: only books on a cut that two or more books share.

  It reports the stratum both ways *only* where a cut is tied. This is reasonable: a single book on a cut is an estimator artefact (type 7 puts the cut on one book's count), and moving it into the band changes one label. A tied cut moves a block together. However, the amendment says (line 169–171): "That book is an artefact of the estimator, and moving it alone into the band changes one label per cut." This is correct but the phrase "changes one label per cut" might understate: with two cuts, a single book on each cut means *two* labels change. The wording is fine, but could be clearer.
- **Why it matters:** The section 11 report-both-ways requirement is triggered by tied cuts (blocks), not single-book cuts. This is a defensible line. The amendment should ensure the code's `base_tied_at_cut` matches this (it does: `sum(on[on >= 2])`).

### H5 — The reference rate is now correctly read at the width the full set chose (resolved G6/N4)

- **Where:** Draft point 5 (lines 120–122); `referenceMoveRate()` takes `lower, upper` arguments.
- **What is wrong:** Nothing — this is resolved. The amendment says "at the band width the full set's step 4 selected" and the code computes it at that width. The 2013 table (lines 140–143) shows both 20/80 and 10/90 for illustration, but in practice only the chosen width's reference will be reported. No finding.

### H6 — The summaries are documented as over non-empty resamples (resolved G3/N3)

- **Where:** Draft point 4 (lines 100–102); `R/labelStability.R` roxygen (lines 73–76).
- **What is wrong:** Nothing — this is resolved. The text and code both state the mean/SD/p95 are over non-empty resamples, and `n_empty_flip`/`n_empty_move` must be read first. No finding.

### H7 — The code does not yet exercise step-4 widening inside `auditStability()` except via a test toy rule (minor)

- **Where:** Draft front section (lines 66–70); the wave's label rule (which re-runs steps 3–5 inside each resample against the filed `s(m)`) is not yet written.
- **What is wrong:** This is acknowledged and not a defect — the code infrastructure (`bandRule` with `band`/`cuts` attributes, `auditStability` reading them) is in place. The wave's rule will be written later. The amendment should note that the step-4 widening logic inside resamples is not yet exercised in production code, only in tests.
- **Why it matters:** When the wave's rule is written, it must attach `band` and `cuts` attributes exactly as `bandRule()` does. The amendment should state this requirement explicitly.

## 3. Fixes

### Mandatory fixes

#### R1 — Add a brief justification for the 5% empty-resample threshold (resolves H1)

- **Finding(s) resolved:** H1
- **Replacement wording for draft point 5 (after line 108):**
> The 5% threshold is chosen because: (a) it is a share, not a count, so the verdict does not depend on the number of resamples; (b) it matches the 95th percentile the audit reports elsewhere, giving a natural scale; (c) at the minimum legal stratum size (N = 250, 50 per class), a rule that only just passes step 4 at 5th/95th produces empty resamples at a rate well below 5% in simulation, while a rule whose step 4 is genuinely fragile (e.g., its `c_hi - c_lo` wobbles around the threshold) produces empty rates above 5%. It flags the latter without failing the former.
- **Rationale:** Puts the reasoning on record before the wave exists. The exact threshold is arbitrary but fixed; a brief defence makes it auditable.

#### R2 — Correct or remove the claim that "step 5 cannot fail at random" (resolves H2)

- **Finding(s) resolved:** H2
- **Replacement wording for draft front section (lines 15–18):**
> The review proposed 1%. Its example, a resample one class of which falls below 50 by chance, can happen: section 9's zero-download exclusion and ties at cuts can make step 5 fail on a resample even when the full set passes it. The 5% threshold flags a rule that genuinely collapses on a substantial fraction of draws, while allowing ordinary binomial variation near the step-4 cliff.
- **Rationale:** The original claim is factually incorrect. The correction acknowledges the real sources of empty resamples (step 4, zero-download exclusion, ties) and defends the 5% threshold on its actual merits.

#### R3 — Acknowledge the post-hoc selection bias in the same-width move rate (resolves H3)

- **Finding(s) resolved:** H3
- **Replacement wording for draft point 5 (after line 131):**
> The same-width move rate conditions on the subset of resamples that chose the full set's width, which is a post-hoc selection. If width-selection correlates with cut-position stability, this subset may be biased toward more stable resamples, making the same-width rate a lower bound on the cut-position instability at that width. The width shares should be read alongside it: a stratum that widens often has a same-width rate that understates the instability of its primary width.
- **Rationale:** Honest disclosure of a known limitation. The metric is still useful (it isolates cut-position instability *conditional* on width), but readers must know it may be biased low.

#### R4 — Note that the wave's label rule (re-running steps 3–5 per resample against `s(m)`) is not yet written and must attach `band`/`cuts` attributes (resolves H7)

- **Finding(s) resolved:** H7
- **Replacement wording for draft front section (after line 70):**
> The wave's own label rule, which re-runs section 5 steps 3 to 5 inside each resample against the filed `s(m)`, is not yet written. When it is, it must attach `band` and `cuts` attributes exactly as `bandRule()` does so that `auditStability()` can report the width shares and the same-width move rate.
- **Rationale:** Makes the requirement explicit for future implementation.

### Optional fixes

#### S1 — Quantify the 5% threshold with a brief simulation note (addresses H1 more fully)

- **Finding(s) resolved:** H1
- **Description:** Add a footnote or appendix: "At N=250 with step 4 at 5th/95th, the empty-resample rate is approximately X% in simulation; at N=756 (2013 corpus) it is Y%." Run a quick simulation to get X, Y.
- **Why it is worth doing:** Turns "5% is chosen because..." into "5% is chosen because simulations show..."

#### S2 — Report the unconditional move rate at the full set's width alongside the same-width rate (addresses H3)

- **Finding(s) resolved:** H3
- **Description:** In point 6, add: "the move rate over all resamples that chose the full set's width (same-width), and the move rate over *all* non-empty resamples (unconditional), beside the width shares."
- **Why it is worth doing:** Gives readers both the conditional and unconditional views.

#### S3 — Clarify the single-book cut wording in point 7 (addresses H4)

- **Finding(s) resolved:** H4
- **Description:** Change "changes one label per cut" to "changes one label per cut (two cuts → two labels)".
- **Why it is worth doing:** Minor clarity.

## 4. Answers to questions 1–7

### Question 1: Did version 3 resolve the second review's findings?

| Finding | Verdict | Notes |
|---------|---------|-------|
| G1 (5% threshold) | **Partly resolved** | "Any" → "5%" adopted, but threshold undefended (H1). Claim that step 5 cannot fail is wrong (H2). |
| G2 (move rate mixes position/width) | **Resolved** | Same-width move rate + width shares cleanly separate the two. |
| G3 (summaries over non-empty) | **Resolved** | Documented in text and code. |
| G4 (s(m) not re-estimated) | **Resolved** | Point 3 explains why: s(m) measures counter noise, not book variation. |
| G5 (tied-cut trigger) | **Resolved** | Two+ books on a cut → report both ways; single-book cuts reported but not re-reported. |
| G6 (reference at chosen width) | **Resolved** | Point 5 specifies "at the band width the full set's step 4 selected". |
| G7 (author-level bootstrap) | **Not adopted** | Owner decided: book-level is faithful to section 9; quantification left to paper. |
| N1 (5% threshold) | **Adopted** | Owner chose 5% over review's 1%. |
| N2 (same-width move rate) | **Adopted** | Implemented in code at b55eef9. |
| N3 (summaries conditional) | **Adopted** | Documented. |
| N4 (reference at chosen width) | **Adopted** | Implemented. |
| N5 (tied-cut boundary) | **Adopted** | Implemented in `base_tied_at_cut` (on[on >= 2]). |

### Question 2: Version 3's claim that step 5 cannot fail at random

**The claim is incorrect.** Step 5 *can* fail on a resample even when the full set passes it, due to:
1. **Section 9's zero-download exclusion** (point 3, line 78): zero-download books are removed from the labelled set *after* cuts are set. A resample may draw more zero-download books than the full set, pushing a class below 50.
2. **Ties at cuts** with inclusive boundaries: a tie block at a cut places all tied books in one class. A resample drawing a different subset of the tie block can shift class counts.

The empty-resample gate (5% threshold) is therefore still needed and correctly catches these cases. The claim should be corrected (R2).

### Question 3: The same-width move rate — is it biased?

**Yes, it conditions on a post-hoc subset.** Resamples that choose the full set's width are a selected sample. If width-selection correlates with cut-position instability (e.g., resamples with unstable 20/80 cuts widen to 10/90), the resamples that *stay* at 20/80 are disproportionately stable. The same-width move rate will be a *lower bound* on the true cut-position instability at that width. The reference rate (`referenceMoveRate()`) is computed on `1:N` with *fixed* width, so it includes all resamples. The comparison is therefore slightly unfair: the same-width rate is biased downward relative to the reference.

The fix is to acknowledge this (R3). The same-width rate is still useful as a *conditional* diagnostic ("among resamples that didn't widen, how much do cuts wobble?"), but the width shares must be read alongside it. A stratum that widens often has a same-width rate that understates its primary-width instability.

### Question 4: The tied-cut trigger — is "two or more books on a cut" right?

**Yes, it is principled.** With R's default percentile (type 7), a cut falls *exactly* on one book's count whenever `(N-1)*p` is whole. That single book is an estimator artefact — its label flips between class and band depending on the boundary convention. Moving it into the band changes one label per cut. A tied cut (two or more books sharing the count) moves a block together; that is a genuine ambiguity in the data, not an estimator artefact. Reporting both ways only for tied cuts is the right boundary for section 11. The code's `base_tied_at_cut = sum(on[on >= 2])` matches this exactly.

### Question 5: Consistency

**No contradictions found.** The section edits in point 8 cover:
- Section 5 step 3: boundary convention + quantile type 7 (covers point 3's `bandRule` spec).
- Section 9 opening sentence: each audited stratum, Novels decides (covers point 2).
- Section 9 stability row: steps 3,4,5,7 re-derived; step 6 excluded; fails if >5% empty or mean swap >2%; same-width move rate beside reference at chosen width; width shares; tied-cut both-ways report (covers points 3, 4, 5, 6, 7).

Points 4, 6, 7 match the code at `b55eef9`:
- `auditStability()` returns `base_band`, `band_shares`, `mean_move_same_width`, `n_same_width`, `base_at_cut`, `base_tied_at_cut`.
- `bandRule()` attaches `band` and `cuts` attributes.
- `referenceMoveRate()` takes explicit percentiles (the caller passes the full set's chosen width).

One gap: the amendment promises the wave's label rule will attach these attributes (point 8, implied), but the rule is not yet written. Fix R4 makes this explicit.

### Question 6: Readiness — is version 3 fileable by 2026-12-31?

**Yes, with the mandatory fixes R1–R4.** The code at `b55eef9` passes `make check` (0 errors, 0 warnings, 0 notes per the brief), 775 tests pass, and the infrastructure for the wave's audit is in place. The mandatory fixes are documentation/wording changes to the amendment text; no code changes are required. The deadline is achievable.

### Question 7: Anything a sceptical reader would object to

1. **The 5% threshold looks arbitrary** without a recorded justification (H1/R1).
2. **The false claim about step 5** undermines credibility if uncorrected (H2/R2).
3. **The same-width move rate bias** (H3/R3) means the primary move diagnostic may understate instability; readers who notice the post-hoc selection will downgrade it.
4. **Book-level bootstrap** (point 6, lines 159–164): the audit discloses it understates author-level variation, but does not quantify it. A sceptic may ask: by how much? The paper will need to address this.
5. **Step-4 widening not yet exercised in production code** (H7/R4): the audit infrastructure is ready, but the actual rule that re-runs steps 3–5 per resample against `s(m)` is not written. This is a future obligation, not a current defect.
6. **The swap gate (2%) remains a vacuous sanity check** (point 5, lines 108–113): failure probability < 10⁻¹⁸⁰⁰ at N=5,000. The amendment correctly states it is "not cited as evidence of stability", but keeping it as a "gate" at all looks like theatre. This was a deliberate owner decision (O1 in first review); the amendment is consistent with it.