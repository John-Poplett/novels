# Round 006 review: draft clarification of the stability gate

## 1. Recommendation

**ADOPT WITH FIXES**

Filing a clarification of section 9 before the registration text freezes is clearly better than leaving `"flip rate ≤ 2%"` ambiguous on a banded label, and the core decision—keep swaps distinct from band moves, do not apply the uncalibrated 2% bar to raw moves, and do not trigger section 11's report-both-ways rule—is defensible. However, the draft must not be filed as written because three blocking gaps leave the stability audit mathematically undefined or silently broken at execution time: it never specifies which steps of section 5 constitute "the rule re-derived per resample"—leaving Open Question B (step 6's author cap) open and omitting step 4's noise-separation widening, step 5's 50-per-class minimum, the zero-download exclusion, and pre-cap vs post-cap eligibility (**F1**); it leaves Open Question A unresolved across the eleven overlapping strata and tracks (**F2**); and `R/labelStability.R` silently drops empty-denominator resamples via `na.rm = TRUE`, allowing a rule that fails to label any books on 90% of resamples to report `mean_flip = 0%` (and returning `NaN` at 100%) in direct contradiction of the draft's "mean over 200 resamples" (**F3**). Three important defects should also be resolved before or with filing: the 2% swap gate is mathematically impossible to fail on a valid banded rule ($P \le 6.6 \times 10^{-92}$ even at $N = 250$), clashing with section 9's own standard against claiming a pass on non-tests, and point 5 wrongly asserts that no move-rate yardstick exists without peeking at 2013 (**F4**); `data-raw/label-audit.R` omits move SD/p95 and band share from stdout and drops all move metrics from its `--out=` CSV (**F5**); and reproducibility parameters (seed, quantile type, boundary tie inequalities, and full-set vs resampled band share) are unpinned (**F6**), alongside minor date, freeze-deadline, wording, and Monte Carlo precision items (**F7**).

---

## 2. Findings

### F1 — Undefined scope of "rule re-derived per resample": step 6 left open; steps 4–5, zero-download exclusion, and pre-cap eligibility omitted

- **Severity:** *blocking*
- **Where:** Draft front matter #4 (lines 30–33); Draft points 2 and 6 (lines 50–54, 74–78); `PREREGISTRATION.md` section 5 (lines 133–164) and section 9 (lines 354–355).
- **What is wrong:** Section 9 reads *"bootstrap over books, rule re-derived per resample"*, and section 5 defines label construction in seven ordered steps: (1–2) `share_per_million`, (3) 20th/80th percentiles across eligible books, (4) noise-separation widening (`c_hi - c_lo >= 4 * sqrt(25) * s(c_lo / 25)` to 10th/90th, 5th/95th, or dropping the stratum), (5) minimum 50 books per class, (6) author cap (at most 2 books per author per genre, `set.seed(42)` over a sorted author list), and (7) band unlabelled, plus section 9's artefacts rule (*"No book with 0 downloads may enter the labelled set"*). The amendment text specifies none of this:
  1. **Step 4 (noise-separation widening)** is completely unmentioned. Whether each resample re-evaluates step 4 (against the filed pre-window `s(m)` table) or holds the full set's chosen percentile pair fixed is the single largest determinant of `mean_move`. In a simulation at Novels scale ($N = 5,000$, log-normal counts) where the full-set gap sits 0.8% above the step-4 threshold, holding 20/80 fixed yields `mean_move = 2.19%` (`p95 = 4.37%`), whereas re-evaluating step 4 inside each resample yields `mean_move = 18.53%` (`p95 = 50.05%`) while `mean_flip` remains `0.00%`. Holding step 4 fixed hides cut-selection instability (the same defect flagged in round 005, F2); leaving the choice unstated creates an open researcher degree of freedom in 2029.
  2. **Step 6 (author cap)** is explicitly left open, yet re-deriving step 6 inside a book-level bootstrap with replacement is mathematically broken for four reasons: (a) in section 5's fixed order, cuts (steps 3–5) are computed on eligible books *before* step 6, so the cap never alters `c_lo` or `c_hi`; (b) a bootstrap draw with replacement draws ~6.1% of books three times and ~1.9% four or more times, so a single-book author drawn three times trips the 2-book cap and loses a copy of their sole book; (c) `set.seed(42)` iterates sequentially over the sorted author list, so any early author's multiplicity crossing 2 shifts the RNG stream for every subsequent prolific author, turning `mean_move` into RNG desynchronisation noise; and (d) cap-excluded books are dropped from the dataset, not placed in the unlabelled band, so coding them as `NA` corrupts `labelMoveRate()`.
  3. **Eligibility pool and step 5 / zero-download rule** are unstated: running the bootstrap on post-cap books instead of pre-cap eligible books would re-derive step 3's percentiles on the wrong population, and it is unstated whether step 5 (50 per class) and the zero-download exclusion run per resample.
- **Why it matters:** Without pinning which steps of section 5 run per resample and on which pool, two analysts executing the amended registration on the 2029 wave can legitimately produce move rates that differ by an order of magnitude (e.g., 2% vs 19%).

### F2 — Open Question A unresolved: which of the 11 strata/tracks are audited and which decides pass/fail

- **Severity:** *blocking*
- **Where:** Draft front matter #3 (lines 25–29); Draft point 6 (lines 74–78); `PREREGISTRATION.md` section 5.6 (lines 267–276), section 9 (line 349), and amendment of 2026-11-20 points 2–3 (lines 858–890).
- **What is wrong:** Section 9 still says *"The five tests in `data-raw/label-audit.R` are run on the constructed label before any modelling. A wave that fails a gate is reported, not silently fixed."* Since the 2026-11-20 amendment, there is no single "constructed label": there are ten overlapping strata (seven content genres, Fiction, Novels, All) plus section 5.6's Children/YA secondary track—eleven datasets, each with its own percentile cuts and sample size. Draft point 6 edits only section 9's table row and leaves the stratum scope completely silent.
- **Why it matters:** In 2029, the analyst will face eleven separate stability outputs with very different sample sizes (expected ~5,000 eligible Novels down to ~694 Historical Fiction and smaller strata). Without a pre-specified rule stating that every surviving stratum (plus Children/YA) is audited and that Novels decides the wave's gate status, whether a failure in one exploratory stratum counts as "the wave failed the stability gate" is left to post-hoc discretion.

### F3 — Silent dropping of empty-denominator resamples in `R/labelStability.R` contradicts the draft and can hide complete rule collapse

- **Severity:** *blocking*
- **Where:** `R/labelStability.R` lines 34–36, 69–70, 95–107; Draft point 2 (lines 52–54).
- **What is wrong:** Draft point 2 states *"The gate is met if its mean over 200 resamples is at most 2%."* In `R/labelStability.R`, however, `labelSwapRate()` returns `NA_real_` whenever `both <- !is.na(base) & !is.na(resampled)` is empty (for instance, if a resample fails step 4 at 5/95 or step 5's 50-per-class minimum and returns all `NA`), and `summarise()` computes `mean(x, na.rm = TRUE)` without even returning how many resamples were dropped. Verified directly against `R/labelStability.R`:
  - When a rule labels `base` cleanly but returns all `NA` on 90% of resamples, `auditStability()` returns `mean_flip = 0`, `sd_flip = 0`, `p95_flip = 0`, `reps = 200`—silently passing the 2% gate while `mean_move = 0.917`.
  - When a rule returns all `NA` on 100% of resamples, `auditStability()` returns `mean_flip = NaN`, `sd_flip = NA`, `p95_flip = NA`, `reps = 200`—making `mean_flip <= 0.02` evaluate to `NA` without error or warning.
- **Why it matters:** This reproduces the exact failure mode of round 005 F9.4 (`na.rm = TRUE` silently hiding instability) one level higher—across resamples rather than across books. If step 4 or step 5 is inside `rule` (as required by **F1**), a stratum sitting on the 5/95 or 50-per-class cliff can fail to produce a label on the majority of resamples while its swap gate reports `0.00% (PASS)` over `reps = 200`.

### F4 — The 2% swap gate is mathematically vacuous on any valid banded label, and point 5's "no bar without peeking" rationale is mathematically inaccurate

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

### F5 — `data-raw/label-audit.R` does not implement the draft's reporting requirements

- **Severity:** *important*
- **Where:** `data-raw/label-audit.R` lines 251–252 and 337–338; Draft points 3–4 (lines 55–60, 67–68).
- **What is wrong:** Draft point 3 requires reporting the move rate's *"mean, standard deviation and 95th percentile ... with the share of books in the band"*, and point 4 requires that *"Both are reported together"*. Yet `data-raw/label-audit.R` prints only `mean_move` on stdout (line 251, omitting `sd_move`, `p95_move`, and `base_band_share`) and writes only `mean_flip`, `sd_flip`, `p95_flip` to the `--out=` CSV summary (lines 337–338), omitting all move metrics and `base_band_share`.
- **Why it matters:** Section 9 explicitly names `data-raw/label-audit.R` as the script running the audit gates; any automated summary generated with `--out=` currently drops the very numbers the amendment promises will always accompany the swap rate.

### F6 — Reproducibility parameters unpinned in the amendment text

- **Severity:** *important*
- **Where:** Draft points 2 and 3 (lines 50–60); `R/labelStability.R` lines 72, 103; `data-raw/label-audit.R` lines 192–195.
- **What is wrong:** Unlike the 2026-12-04 amendment (point 4, which explicitly pinned `1,000 resamples with seed 20261207` and commit `98ce453`), this draft omits four implementation details that change the numerical output:
  1. **Bootstrap seed:** `R/labelStability.R` defaults to `seed = 1L`, but the draft names no seed.
  2. **Quantile estimator:** `stats::quantile(..., type = 7)` is implicit in code and unstated in the draft.
  3. **Boundary tie inequalities (`<=`/`>=` vs `<`/`>`):** `data-raw/label-audit.R`'s `quantileRule()` uses inclusive `x <= q[1]` and `x >= q[2]`. Verified on the 2013 counts (756 unique books, `reps = 200L`, `seed = 1L`), switching to strict `<` / `>` shifts 20/80 `base_band_share` from `56.08%` to `60.05%` and 10/90 `mean_move` from `11.68%` to `9.87%`.
  4. **Band share definition:** Draft point 3 says *"with the share of books in the band"*, without specifying that it is `base_band_share` on the full set (`R/labelStability.R` line 103) rather than averaged across resamples.
- **Why it matters:** A pre-registration that prides itself on mechanical reproducibility should pin the seed, quantile rule, and full-set band-share definition before the data exist.

### F7 — Minor administrative, freeze-deadline, precision, and wording issues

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

## 3. Fixes

### Mandatory fixes

#### M1 — Define the exact rule re-derived per resample and settle Open Question B (resolves F1)

Insert a new sub-point (between current points 1 and 2, renumbering subsequent points) in the amendment text:

> 2. *What is resampled and what is re-derived.* Within each audited stratum, the bootstrap resamples the stratum's **pre-cap eligible books** with replacement (the pool on which section 5, step 3 defines the cuts). In each resample, the rule re-derived on the drawn vector of 25-window download sums (equivalently `share_per_million`, since the site total is constant across books) comprises section 5's **steps 3, 4, 5 and 7** plus section 9's zero-download exclusion: compute the 20th and 80th percentiles, apply step 4's noise-separation widening (10th/90th, then 5th/95th) against the filed pre-window `s(m)` table (held fixed at its pre-S values), exclude 0-download books from the labelled classes, require at least 50 drawn books per class (step 5; a resample that fails step 4 at 5th/95th or step 5 labels no books, returning all `NA`), and leave the band unlabelled. **Step 6 (the author cap) is excluded** from the stability bootstrap: step 6 runs after the cuts are set and never changes them, duplicate draws of a single-book author in a book-level resample would spuriously trip the 2-book cap, `set.seed(42)` over a sorted author list would cascade RNG shifts across unrelated authors whenever an earlier author's multiplicity changed, and cap-excluded books are omitted rather than placed in the band. Alongside the move rate, report the share of resamples choosing each band width (20th/80th, 10th/90th, 5th/95th, or failing to label).

#### M2 — Settle Open Question A: audit all surviving strata/tracks; Novels decides the wave (resolves F2, and F7 item 5)

Add a new sub-point (and update point 6's section edits):

> - *Which labels are audited.* The stability audit runs separately on every stratum of the 2026-11-20 amendment that survives section 5, steps 4 and 5, and on the Children and Young Adult track (section 5.6) if it survives. Every audited stratum's swap rate, move rate and band share are reported beside its results. **Novels** (the primary stratum, amendment of 2026-11-20, point 3) decides whether the wave meets section 9's stability criterion; a failure in another stratum is reported beside that stratum's exploratory results and does not fail the wave.

And in point 6 (*Sections edited in this commit*), add:

> Section 9's opening sentence reads *"The five tests in `data-raw/label-audit.R` are run on each stratum's constructed label before any modelling; Novels decides pass/fail for the wave, and every other stratum's result is reported beside its exploratory analyses (amendment of YYYY-MM-DD)."*

#### M3 — Handle empty-denominator resamples explicitly in both the amendment and `R/labelStability.R` (resolves F3)

1. **Replacement wording for Draft point 2 (last two sentences):**

   > The gate is met only if **zero** resamples fail to produce at least one book labelled in both the full set and the resample (i.e. empty swap denominator) *and* the mean swap rate across all resamples is at most 2%. If any resample has an empty swap denominator (for example, by failing step 4 at 5th/95th or step 5), its count is reported explicitly (`n_empty_flip`) and the stratum fails the stability gate rather than dropping failed resamples silently.

2. **Required code change in `R/labelStability.R` (before filing):**
   - Return `n_empty_flip = sum(is.na(rates["flip", ]))` and `n_empty_move = sum(is.na(rates["move", ]))` from `auditStability()`, and add unit tests in `tests/testthat/test-labelStability.R` covering (a) a rule returning all `NA` on some resamples and (b) a rule returning all `NA` on all resamples (ensuring `n_empty_flip` is exact and callers never mistake `mean_flip = 0` with `n_empty_flip > 0`, or `NaN`, for a pass).

#### M4 — Pin reproducibility parameters in the draft (resolves F6)

Add to point 2 / point 3:

> Percentiles use R's default `stats::quantile(..., type = 7)` with inclusive outer boundaries (`x <= c_lo` for failure, `x >= c_hi` for success, matching `quantileRule()` in `data-raw/label-audit.R`, and excluding `x == 0` under section 9's artefacts rule). Resampling uses `auditStability()` in `R/labelStability.R` with fixed `seed = 1L` (pinned by commit SHA at filing). "The share of books in the band" is `base_band_share`, computed on the full pre-cap stratum.

---

### Optional fixes

#### O1 — Retire the vacuous 2% pass/fail gate on banded labels in favour of a reported sanity check plus the data-free tie-free continuous reference (resolves F4; *strongly recommended*)

- **Why it is worth doing:** Brings section 9's stability row into line with `agreement` (*"Reported as absent, not as passed"*), removes the false claim in point 5 that no move-rate yardstick exists without peeking at 2013, and gives readers an exact, zero-peeking benchmark (`ref_move = auditStability(seq_len(N), fixed_cuts)`) to separate normal $O(N^{-1/2})$ sampling variance from excess tie-clumping or step-4 instability.
- **Ready-to-paste replacement for Draft points 4–6 (if adopted):**

  > 4. *What the swap rate and move rate measure.* On any monotone banded rule passing section 5, step 4 (`c_lo < c_hi`) at 20th/80th or wider, a swap requires at least 80% of a resample to be drawn from one 20% tail, which has probability $\le 6.6 \times 10^{-92}$ even at the smallest legal stratum ($N = 250$) and $< 10^{-1800}$ at Novels' expected scale ($N \approx 5,000$). The 2% swap bar therefore cannot fail on valid banded data and is **not** cited as evidence of label stability: on a banded label it is a sanity check against a defective or collapsed rule (and any empty-denominator resample flags a step-4/step-5 cliff under M3). Stability of the banded cuts is measured by the move rate, reported beside its **tie-free continuous reference** `ref_move = auditStability(seq_len(N), fixed_cuts)` at the stratum's size $N$ and chosen percentiles (computed on unique ranks `1:N` with the same `reps` and `seed`, depending on no corpus counts). On 2013 ($N = 756$), `ref_move` is 5.49% at 20th/80th and 8.22% at 10th/90th (1,000 resamples), against observed 6.90% and 11.68% (elevated by 29 ties at count 9 and 24 ties at count 6). At Novels' scale ($N \approx 5,000$), `ref_move` is 2.20% at 20th/80th. Note that a tie block centred on a cut can pin the cut and pull `mean_move` *below* `ref_move`; `base_band_share` deviating from $1 - 2p$ flags that case.
  > 5. *Why moves carry no pass/fail bar.* A fixed 2% bar on raw moves is mathematically mis-scaled for a banded rule: by pure $O(N^{-1/2})$ binomial variance of two cuts divided by the $2p$ labelled share, even a smooth tie-free distribution has a move rate 4× the median split's at 20th/80th (6× at 10th/90th), failing 2% even at $N = 5,000$. While a relative gate such as `mean_move <= 2 * ref_move` would use a data-free reference, its multiplier (`2`) would still be an arbitrary new cut-off chosen after seeing the 2013 ratios (1.28× and 1.48×). Stability on a banded label is therefore reported as a diagnostic—swap rate (expected 0%, with `n_empty_flip`), move rate (mean, SD, p95), `ref_move`, band-width frequencies across resamples, and `base_band_share`—rather than a pass/fail gate that passes by construction.
  > 6. *Sections edited in this commit.* Section 9's stability row reads: *"bootstrap over pre-cap eligible books, steps 3–5 and 7 re-derived per resample (step 6 excluded): on an unbanded split, mean swap rate ≤ 2%; on the wave's banded label, swap rate (expected 0%; sanity check only, not cited as a passed stability test) and failed-resample count (`n_empty_flip`) reported beside the move rate (mean, SD, p95), its tie-free continuous reference `ref_move` on `1:N`, resample band-width shares, and full-set band share, with no pass mark on moves (amendment of YYYY-MM-DD)."*

  *(If the owner prefers to retain the literal `mean swap rate ≤ 2%` gate wording from 2026-12-06, at minimum correct point 5's inaccurate claim about 2013 peeking and add `ref_move` beside `mean_move` so readers have an honest scale.)*

#### O2 — Fix `data-raw/label-audit.R` stdout and CSV export (resolves F5)

Update `data-raw/label-audit.R` lines 251–252 to print `mean_move`, `sd_move`, `p95_move`, `base_band_share`, and `n_empty_flip`, and lines 337–338 (`--out=` CSV) to include all of those metrics alongside `mean_flip`, `sd_flip`, and `p95_flip`. Worth doing immediately so the script referenced by section 9 obeys the amendment.

#### O3 — Housekeeping: file by 2026-12-31, match commit date, clarify multiplicity wording, and raise `reps` to 1,000 (resolves F7)

- File on or before **2026-12-31** (section 13's text freeze) and set the amendment date in lines 37 and 78 to the actual commit date.
- Replace *"each drawn copy counted once"* with *"multiplicity-weighted: a book drawn $m$ times in a resample counts $m$ times"*.
- Raise `reps` from `200` to `1,000` (matching 2026-12-04 point 4; cuts `p95_move` Monte Carlo SD in half at <0.1 s runtime).

---

## 4. Answers to Questions 1 to 7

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
