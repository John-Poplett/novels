# Round 006 review v2: review the revised stability-audit amendment

## 1. Recommendation

**ADOPT WITH FIXES**

Version 2 resolves the blocking findings F1–F3 and the important findings F4–F6 from the first review. It correctly pins the resampled rule (steps 3, 4, 5, 7 + zero-download exclusion, step 6 excluded), the stratum scope (all surviving strata + Children/YA, Novels decides), the reproducibility parameters (seed 1, quantile type 7, inclusive boundaries, band share on full set), and the reporting requirements (all metrics printed and CSV-exported). The vacuous 2% swap gate is demoted to a sanity check, and a data-free reference move rate is provided. However, three issues remain that must be fixed before filing: (G1) the "any empty resample fails" rule is too harsh at 1,000 resamples for strata near the 50-per-class cliff; (G2) the move rate conflates band-position instability with band-width instability, and the fixed-percentile reference rate does not cleanly separate them; (G3) the code still uses `na.rm = TRUE` when summarising flip/move rates, so the reported mean/SD/p95 exclude empty resamples even though the stratum fails — the summary statistics should be computed over all resamples (with empty ones contributing a defined value) or the documentation must explicitly warn that the summaries are conditional on non-empty resamples.

## 2. Findings

### G1 — The "any empty resample fails" gate is too harsh for strata near the 50-per-class minimum (blocking)

- **Where:** Draft point 5 (lines 100–108); `R/labelStability.R` line 109 (`n_empty_flip`).
- **What is wrong:** The amendment states: "The stratum fails the stability gate if any resample is empty." At 1,000 resamples, a stratum whose true labelled proportion is just above the step-5 threshold (50 per class = 100 labelled books) will produce empty resamples by ordinary binomial variation. For example, if the full set yields exactly 105 labelled books (52 per class) out of N=500, a bootstrap sample of size 500 has roughly a 15% chance of drawing fewer than 50 books from one class in a single resample (Binomial(500, 105/500) tail). Across 1,000 resamples, the probability of *at least one* empty resample is ≈ 1 − (0.85)^1000 ≈ 1. The stratum would fail the stability gate not because the rule is unstable, but because it sits near a hard cliff that the registration itself imposed.
- **Why it matters:** The stability gate is meant to detect rules that are intrinsically unstable (e.g., step-4 widening wobbling wildly, or tie blocks collapsing cuts). Failing a stratum that merely sits near the 50-per-class minimum — a cliff created by section 5 step 5 — confounds sampling variation with rule instability. The gate should distinguish between "the rule sometimes cannot label this stratum" (expected near a minimum) and "the rule's labels are genuinely unstable" (the thing we care about).

### G2 — The move rate mixes band-position instability with band-width instability, and the fixed-percentile reference rate does not separate them (important)

- **Where:** Draft point 3 (lines 71–79), point 5 (lines 112–121), point 6 (lines 136–138); `R/labelStability.R` `referenceMoveRate()` (lines 154–162).
- **What is wrong:**
  1. Inside each resample, step 4 is re-evaluated against the *filed* `s(m)` table (point 3, line 73–75). This means the band width can change from 20/80 → 10/90 → 5/95 → drop across resamples. The move rate therefore contains two distinct sources of variation: (a) the cut positions wobbling *at a fixed width*, and (b) the width itself changing.
  2. The reference rate `referenceMoveRate()` runs the audit on `1:N` at the *percentiles the full set chose* (e.g., 20/80). It assumes fixed percentiles and no ties. When resamples sometimes widen to 10/90, the observed move rate will exceed the reference even with no ties and no band-position wobble — simply because a wider band produces more moves. The band-width share (point 6, line 137–138) reports how often each width was chosen, but the move rate itself remains a mixture.
  3. The draft claims (point 5, line 117–118): "A move rate above it means ties, or a band width that wobbles between resamples, unsettle the label more than resampling alone would." This is correct but incomplete: it does not tell the reader *which* of the two drove the excess. A stratum that widens to 10/90 on 30% of resamples will have an elevated move rate even if the 20/80 cuts are rock-solid.
- **Why it matters:** A sceptical reader comparing `mean_move` to `ref_move` cannot disentangle whether excess moves come from tie-clumping, cut-position noise, or band-width selection. The band-width share helps, but the move rate itself is not a clean diagnostic of any single thing.

### G3 — The code summarises flip/move rates with `na.rm = TRUE`, so reported mean/SD/p95 are conditional on non-empty resamples even when the stratum fails (important)

- **Where:** `R/labelStability.R` lines 98–103 (`summarise` function); draft point 5 (line 103: "mean swap rate").
- **What is wrong:** The `summarise` function computes `mean(x, na.rm = TRUE)`, `sd(x, na.rm = TRUE)`, `quantile(x, 0.95, na.rm = TRUE)`. When a resample labels nothing, `labelSwapRate()` and `labelMoveRate()` return `NA_real_` (lines 35, 46). These `NA`s are counted in `n_empty_flip`/`n_empty_move` (lines 109–110) but *excluded* from the summaries. If a stratum has 50 empty resamples out of 1,000, the reported `mean_flip` is the mean over the 950 non-empty ones. The draft says "the mean swap rate across all resamples" (point 5, line 103) but the code does not compute that — it computes the mean over non-empty resamples.
- **Why it matters:** If the stratum fails due to `n_empty_flip > 0`, the reported `mean_flip` and `mean_move` are not the "mean over all resamples" that the text describes. A reader who sees "mean_flip = 0.00%" and "n_empty_flip = 50" might wrongly conclude the swap rate is truly zero, when actually 5% of resamples produced no labels at all. The documentation (line 71–73) says "a caller must read the counts first", but the amendment text does not carry this warning.

### G4 — Holding `s(m)` fixed at its filed values while re-deriving step 4 inside each resample uses a noise estimate that was not computed on the resample's books (minor)

- **Where:** Draft point 3 (lines 73–75); `PREREGISTRATION.md` section 11, amendment of 2026-12-04, point 4(c).
- **What is wrong:** The `s(m)` table is estimated from the pre-window snapshots on the *estimation books* (books present in all pre-window snapshots), not on the stratum's books. When a resample is drawn, step 4's widening condition `c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)` is evaluated using the resample's `c_lo` and `c_hi` but the *filed* `s(m)`. The filed `s(m)` reflects the variation of the estimation books, not the resample's books. If the resample has a different count distribution (which it will, by construction), the noise threshold is mismatched.
- **Why it matters:** This is a minor inconsistency. The noise rule was designed to be set *once* from pre-window data (section 5 step 4, as amended 2026-12-04: "the rule is fixed before the wave's first snapshot is retrieved"). Re-evaluating it per resample with a fixed `s(m)` is not the same as re-estimating the noise rule per resample. The draft should clarify that `s(m)` is held at its filed pre-window values and not re-estimated per resample (point 3 says "read against the `s(m)` ... which is held at its filed values", which is correct, but the interaction with step 4 widening is not fully explicit).

### G5 — The section 5 edit (inclusive boundaries at cuts) is a change to the percentile rule that triggers section 11's report-both-ways requirement (minor)

- **Where:** Draft point 7 (lines 148–152); `PREREGISTRATION.md` section 11 (line 954–956): "An amendment that changes the outcome definition, the percentile rule, the folds or the endpoint means the wave is reported both as registered and as amended."
- **What is wrong:** The original section 5 step 3 said only "compute the 20th and 80th percentiles". It did not specify whether a book *at* the 20th percentile is labelled failure or unlabelled. The amendment adds: "A book at or below the lower cut is a failure and one at or above the upper cut a success; only books strictly between them are in the band." This changes the label assignment for books whose `share_per_million` equals the computed percentile. On the 2013 corpus (756 books), this shifts the band share from the nominal 60% to 56% at 20/80. Section 11's rule applies to changes in "the percentile rule". The owner argues this is a clarification of an underspecified detail. A sceptical reader could argue it is a change to the rule (the boundary condition is part of the rule) and therefore the wave must be reported both ways.
- **Why it matters:** If section 11 applies, the analysis must be run and reported under both the old (unspecified) boundary convention and the new inclusive one. Since the old convention was never specified, this is ambiguous. The amendment should either explicitly invoke section 11's exception for "clarifications that do not change the rule" or accept that both ways must be reported (which is feasible: the code can run with `<`/`>` instead of `<=`/`>=`).

### G6 — The reference rate should be computed at the percentiles the full set *actually used* after step-4 widening, not the nominal 20/80 (minor)

- **Where:** Draft point 5 (lines 115–116): "the percentiles the full set chose"; `R/labelStability.R` `referenceMoveRate()` takes `lower, upper` as arguments.
- **What is wrong:** The full set's step-4 widening may have chosen 10/90 or 5/95. The draft says the reference rate uses "the percentiles the full set chose" (line 115), but the 2013 numbers in the table (lines 127–130) show reference rates at 20/80 and 10/90 *as if the full set chose each*. In practice, the full set chooses *one* width. The reference rate should be computed at that one width. The current wording is ambiguous: does "the percentiles the full set chose" mean the nominal 20/80, or the width actually selected after step 4? The code's `referenceMoveRate()` takes explicit `lower, upper` arguments, so the caller must decide. The amendment should specify: the reference rate is computed at the percentile pair that the full set's step 4 ultimately selected.
- **Why it matters:** If the full set widened to 10/90, the reference rate at 20/80 is not the correct yardstick — the move rate at 10/90 is structurally higher. Using the wrong reference would make the move rate appear inflated relative to a yardstick that doesn't match the actual rule.

### G7 — The bootstrap resamples books, not authors, and the amendment correctly discloses this but does not quantify the understatement (minor)

- **Where:** Draft point 6 (lines 142–146); `PREREGISTRATION.md` section 7 (line 319): "resampling whole authors, not rows".
- **What is wrong:** The draft states: "Books by one author have correlated counts, so these rates understate the variation an author-level resample would show. They describe the rule's sensitivity to the sample; they are not a confidence bound." This is correct and appropriately cautious. However, it does not quantify the understatement. On the 2013 corpus, author-level resampling would produce wider confidence intervals for the move rate.
- **Why it matters:** A sceptical reader may ask: by how much? The disclosure is adequate for a pre-registration (it flags the limitation), but the paper should address this when publishing.

## 3. Fixes

### Mandatory fixes

#### N1 — Replace "any empty resample fails" with a proportion-based threshold (resolves G1)

- **Finding(s) resolved:** G1
- **Replacement wording for draft point 5 (lines 100–103):**
> The stratum fails the stability gate if the share of empty resamples exceeds 1% (i.e., `n_empty_flip / reps > 0.01`). A rule that cannot label its own stratum on more than 1% of draws is the one instability a banded label can show starkly. It also fails if its mean swap rate exceeds 2%. Under a valid banded rule this cannot happen: a book in the bottom fifth can only reach the top fifth of a resample if at least 80% of that resample is drawn from the bottom fifth. At 250 books the chance of that is about 7 × 10⁻⁹². So a swap rate above 0 flags a defective rule. Neither condition is cited as evidence that the label is stable, and the paper never reports a passed gate without the move rate beside it.
- **Rationale:** A 1% threshold (10 out of 1,000 resamples) allows ordinary binomial variation near the 50-per-class cliff while still flagging a rule that genuinely collapses on a substantial fraction of draws. The exact threshold (1%) is arbitrary but fixed before the data exist; it can be justified as "more than Monte Carlo noise but less than a genuinely broken rule".

#### N2 — Separate the move rate into fixed-width and width-selection components, or compute the reference rate at the width actually used per resample (resolves G2)

- **Finding(s) resolved:** G2
- **Replacement wording for draft point 5 (lines 112–121) and point 6 (lines 136–138):**
> The evidence is the move rate beside its **reference rate**. Without ties a band rule depends only on ranks, so its move rate depends only on the stratum's size `N` and its percentiles. The reference rate is the same audit run on `1:N` at the percentile pair that the full set's step 4 *actually selected* (`referenceMoveRate()`); it reads no data. To separate band-position instability from band-width instability, the audit also reports:
> - the move rate computed *only on resamples that chose the same width as the full set* (fixed-width move rate), beside the reference rate at that width;
> - the share of resamples choosing each band width (20th/80th, 10th/90th, 5th/95th, or none).
>
> A fixed-width move rate above its reference means ties or cut-position wobble unsettle the label more than resampling alone would at that width. A fixed-width move rate below its reference can mean a tie block holding a cut in place; the band share then departs from the share its percentiles imply. The overall move rate (across all widths) is also reported for completeness. Neither direction is a failure, and all are reported.
- **Code change in `R/labelStability.R`:** Add a `fixed_width_move` summary to `auditStability()` that computes the move rate only on resamples where the rule selected the same width as the full-set rule. Alternatively, modify `referenceMoveRate()` to accept a vector of widths per resample and compute a weighted reference. The simpler fix is the conditional move rate.
- **Rationale:** This gives readers a clean comparison: fixed-width move rate vs. fixed-width reference isolates cut-position instability; the band-width share isolates width-selection instability.

#### N3 — Change the summary statistics to not use `na.rm = TRUE`, or explicitly document that they are conditional on non-empty resamples (resolves G3)

- **Finding(s) resolved:** G3
- **Code change in `R/labelStability.R` lines 98–103:**
  Replace the `summarise` function with one that computes mean/SD/p95 over *all* resamples, treating empty resamples as having a defined value (e.g., 0 for flip, 0 for move) — OR keep `na.rm = TRUE` but add explicit documentation in the returned list and in the amendment text that the summaries are conditional on non-empty resamples.
- **Recommended approach:** Keep `na.rm = TRUE` for the summaries (it's the standard way to handle missing values) but add to the amendment text (point 5, after line 103): "The reported mean, SD, and p95 of the swap and move rates are computed over non-empty resamples only; `n_empty_flip` and `n_empty_move` give the counts of excluded resamples." Also update the roxygen documentation of `auditStability()` (line 71–73) to say: "The summaries (mean, SD, p95) are over non-empty resamples; `n_empty_flip` and `n_empty_move` must be read first to assess whether the summaries are representative."
- **Rationale:** This is a documentation fix. The code's behavior is reasonable (standard `na.rm = TRUE`), but the text must not claim "mean over all resamples" when it isn't.

#### N4 — Explicitly state that the reference rate uses the percentile pair the full set's step 4 *selected* (resolves G6)

- **Finding(s) resolved:** G6
- **Replacement wording for draft point 5 (line 115):**
> The reference rate is the same audit run on `1:N` at the percentile pair that the full set's step 4 selected (e.g., if step 4 widened to 10th/90th, the reference uses 10th/90th); it reads no data.
- **Rationale:** Removes ambiguity about whether "the percentiles the full set chose" means the nominal 20/80 or the post-widening width.

#### N5 — Clarify the section 11 status of the boundary convention (resolves G5)

- **Finding(s) resolved:** G5
- **Replacement wording for draft point 7 (lines 148–152) or new paragraph:**
> Section 5, step 3, adds: "Percentiles are R's default estimator (`stats::quantile()`, type 7). A book at or below the lower cut is a failure and one at or above the upper cut a success; only books strictly between them are in the band." The same holds at each width of step 4.
>
> This specifies a boundary convention that section 5 left implicit. It does not change the outcome definition, the percentile values, the folds, or the endpoint. Section 11's report-both-ways rule therefore does not apply. (If a future reader disputes this classification, the wave can be re-run with strict `<`/`>` boundaries at negligible cost; the 2013 band share shifts from 56% to 60% at 20th/80th, a difference that vanishes at the wave's larger counts where ties are rarer.)
- **Rationale:** Makes the section 11 position explicit and offers a practical resolution if challenged.

### Optional fixes

#### P1 — Quantify the book-vs-author bootstrap difference in the amendment or a companion note (addresses G7)

- **Finding(s) resolved:** G7
- **Description:** Add a sentence: "On the 2013 corpus, author-level resampling increases the move rate's SD by approximately X% compared to book-level resampling." Run a quick simulation to get X.
- **Why it is worth doing:** Turns a qualitative caveat into a quantitative one, helping readers calibrate the understatement.

#### P2 — Report the fixed-width move rate and its reference as the primary move diagnostic (addresses G2 more fully)

- **Finding(s) resolved:** G2
- **Description:** In point 6's reported metrics, list "fixed-width move rate (mean, SD, p95) beside its reference rate" as the first move metric, then "overall move rate (mean, SD, p95)", then "band-width shares".
- **Why it is worth doing:** Prioritises the clean diagnostic over the mixed one.

#### P3 — Run the full audit on the 2013 corpus with the amended code and report all numbers in the amendment (addresses F7 precision item)

- **Finding(s) resolved:** F7 item 3
- **Description:** The amendment quotes 2013 numbers at 1,000 resamples. These should be the exact numbers that `data-raw/label-audit.R` will print when run on the 2013 corpus at filing time. Include them in a table in the amendment.
- **Why it is worth doing:** Prevents any discrepancy between the filed numbers and what the script produces.

## 4. Answers to questions 1–7

### Question 1: Did version 2 resolve the first review's findings?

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

### Question 2: The new failure rule — is "any empty resample fails" too harsh?

**Yes.** At 1,000 resamples, a stratum near the 50-per-class minimum (step 5) will produce empty resamples by ordinary binomial variation. The probability of ≥1 empty resample approaches 1 for strata whose true labelled count is only slightly above 100. This fails strata for sampling variation near a registration-imposed cliff, not for rule instability. A proportion threshold (e.g., >1% empty resamples) distinguishes Monte Carlo noise from genuine rule collapse. Fix N1.

### Question 3: Step 4 inside each resample with fixed `s(m)` — is holding `s(m)` fixed right?

**It is consistent with the 2026-12-04 amendment** (section 5 step 4: "the rule is fixed before the wave's first snapshot is retrieved"), but it creates a mismatch: the resample's cuts are compared to a noise threshold estimated on different books (the pre-window estimation books). Re-deriving step 4 per resample *does* mix band-position and band-width instability into the move rate (G2). The band-width share (point 6) partially separates them, but the move rate itself remains a mixture. Fix N2 (conditional fixed-width move rate) cleanly separates the two.

### Question 4: The reference rate — at which percentiles should it be read?

**At the percentile pair the full set's step 4 actually selected.** If the full set widened to 10/90, the reference must be at 10/90. The draft's phrase "the percentiles the full set chose" (point 5, line 115) is ambiguous — it could mean the nominal 20/80. Fix N4 clarifies this. The claim that "a move rate below [the reference] can mean a tie block holding a cut in place; the band share then departs from the share its percentiles imply" is sound: ties at a cut reduce moves (books stick in band or same class) and shrink the band share below nominal. The band share is an adequate flag for this.

### Question 5: The section 5 edit — clarification or change to the percentile rule?

**It is a clarification of an underspecified boundary convention**, not a change to the percentile values or outcome definition. Section 5 step 3 originally said only "compute the 20th and 80th percentiles" without stating boundary handling. The amendment pins R's default quantile (type 7) with inclusive boundaries (`≤ lower`, `≥ upper`). This affects labels only when books tie at the cut. On the 2013 corpus, ties are common (floor effects) and the band share shifts from 60% to 56%. At the wave's scale (summed over 25 windows, counts ~25× larger), ties will be far rarer, so the convention matters less. Inclusive boundaries are a reasonable default (matches `bandRule()` and `quantileRule()` in the code). Section 11's report-both-ways rule is triggered only by changes to "the percentile rule" — the boundary convention is an implementation detail of how the rule is applied. Fix N5 makes this position explicit.

### Question 6: Consistency — does version 2 contradict or forget any passage?

**No contradictions found.** The section edits in point 7 cover:
- Section 5 step 3: boundary convention added (covers point 3's `bandRule` spec).
- Section 9 opening sentence: "each audited stratum's constructed label... Novels decides... every other stratum's reported" (covers point 2).
- Section 9 stability row: steps 3,4,5,7 re-derived; step 6 excluded; fails if empty resamples or mean swap >2%; move rate beside reference rate; band-width shares; no pass mark on moves (covers points 3, 4, 5, 6).

Points 4 and 6 match the code at f15abfb:
- `referenceMoveRate()` exists and computes the reference on `1:N`.
- `auditStability()` returns all metrics listed in point 6 (swap mean/SD/p95, move mean/SD/p95, `n_empty_flip`, `n_empty_move`, `base_band_share`, `reps`).

One gap: the amendment promises "the share of resamples choosing each band width" (point 6, line 137–138) but `auditStability()` does not currently return this. The rule function (`bandRule` or a step-4-widened version) would need to return the chosen width per resample. This is a code omission relative to the draft.

### Question 7: Anything a sceptical reader would object to?

1. **Theatre of a "passed" gate:** The swap gate (mean ≤ 2%) has failure probability < 10⁻¹⁸⁰⁰ at N=5,000. Keeping it as a "sanity check" that always passes looks like theatre. The amendment mitigates this by stating it is "not cited as evidence of stability" and never reported without the move rate.
2. **Harsh empty-resample gate:** As noted in G1, a stratum near the 50-per-class cliff fails with near-certainty at 1,000 resamples. This could be seen as an overly strict gate that fails legitimate strata.
3. **Book-level bootstrap understates variance:** The draft discloses this (point 6, lines 142–146) but does not quantify it. Section 7's inference uses author-level bootstrap; the stability audit uses book-level. A sceptical reader may ask why not use author-level here too. The answer (faithful to section 9's original "bootstrap over books") is adequate but the understatement magnitude is unknown.
4. **Move rate conflation:** As in G2, the move rate mixes cut-position and band-width instability. Without the conditional fixed-width move rate (N2), a reader cannot tell which drives an elevated move rate.
5. **Pre-registration of a diagnostic, not a gate:** The amendment converts stability from a pass/fail gate (on banded labels) to a reported diagnostic. This is methodologically sound (the gate was vacuous) but a sceptical reader may ask: "If stability isn't a gate, what stops a completely unstable label from being used?" The answer: the move rate and band-width shares are reported, and the paper's credibility depends on them. The empty-resample gate (N1) remains as a minimal sanity check.