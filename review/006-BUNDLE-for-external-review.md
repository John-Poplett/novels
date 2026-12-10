# Review request: a draft amendment to a pre-registration (round 006)

This file is self-contained: everything needed is below. You have no access
to the project's files and cannot run code, so do not ask for either. Where
Part 1 names a file or section, its text is in Part 2 (the draft), Part 3
(verbatim excerpts of `PREREGISTRATION.md`) or Part 4 (the code). Return
your review as text, not as a file. The arithmetic in the table of Part 1
came from running the code of Part 4 on data you do not have. Treat it as
given, but check that it is consistent with the code's definitions.

# Part 1: the brief

**What to review:** `review/006-DRAFT-amendment-stability-gate.md`, a draft
amendment to section 9 of `PREREGISTRATION.md`, the registration of a label
wave. A book's success is its share of Project Gutenberg downloads, summed
over 25 snapshots of a trailing 30-day counter. Within each genre stratum,
the label is the top fifth against the bottom fifth. The middle is a band
that stays unlabelled (section 5, step 7).

**Your role:** an independent, sceptical methods reviewer. You did not write
the draft and owe it nothing. The project owner will decide on the strength
of your recommendation, so make it one they can act on.

**Deadline you are judging against:** the amendment must be filed before
the wave's first snapshot S is retrieved, which is 2027-03-07 at the
earliest. No count from the wave exists yet. Pre-window snapshots exist,
but the gate never reads them. So a fix may take a little work, for example
a computation on the 2013 corpus, but it must not need any wave data.

## Background

- **Section 9 (audit gates)**, the stability row: "bootstrap over books, rule
  re-derived per resample: flip rate ≤ 2%." Section 9 also says that a wave
  that fails a gate is reported, not silently fixed.
- **Section 5 (label construction):** steps 3 and 4 set the cuts and widen
  the band, step 5 is the 50-per-class minimum, step 6 the author cap (with
  `set.seed(42)`) and step 7 the unlabelled band.
- **Section 11**, the amendment of 2026-11-20, points 2 and 3: every stratum
  has its own cuts, and Novels is the primary stratum. Also section 11's
  rule that an amendment changing "the outcome definition, the percentile
  rule, the folds or the endpoint" is reported both ways.
- **Section 10 (multiplicity):** the audit gates are not hypotheses and are
  not corrected.
- `R/labelStability.R` implements the draft (`labelSwapRate()`,
  `labelMoveRate()`, `auditStability()`). `tests/testthat/test-labelStability.R`
  tests it, and `data-raw/label-audit.R` calls it. It landed on `dev` as
  `e10acd9`.

**How this came up:** a round-005 review (`review/005-REVIEW-Gemini-Neon-Latest.md`,
finding F9.4) found that the audit compared labels with `na.rm = TRUE`. That
silently dropped every book that moved between a class and the band. The
fix made those moves visible. It then turned out that the definition of a
flip decides whether the gate can pass at all. These are the rates on the
2013 counts (200 resamples; computed 2026-12-06):

| rule | swaps (class reversed) | moves, of books labelled at least once | any change, of all books |
|---|---|---|---|
| median split, no band | 1.30% | 0% | 1.30% |
| 20th/80th band | 0.00% | 6.90% | 3.13% |
| 10th/90th band | 0.00% | 11.68% | 2.98% |

**The owner's decision (2026-12-06):** the 2% applies to swaps, and moves
are reported beside it with no pass mark. Two other options were set aside:

- Gating on all changes: the 2013 corpus fails it, and the wave would
  almost certainly fail too.
- A new bar for moves: it would be chosen with the 2013 rates in view.

The draft's front section states which questions it settles and leaves two
of them open. The amendment text proper is everything below the `---`
rule.

## Questions

1. **Clarification or change?** Is this a clarification of an ambiguous
   term, as the draft claims, or a change to the percentile rule or the
   outcome definition, which section 11 would require to be reported both
   ways? Is the claim credible, given that the old code already counted
   swaps only?
2. **Does a gate that cannot fail mean anything?** On a banded label, swaps
   were 0% on the 2013 corpus, so the 2% mainly catches a defective rule.
   Is the draft's answer adequate? It reports the move rate beside the gate
   and never cites a passed gate without it. Or should the gate be replaced,
   or dropped from section 9 in favour of a reported statistic? Propose a
   concrete alternative if you have one, and say what it would cost.
3. **Researcher degrees of freedom.** The decision was made after the 2013
   rates were seen and before any wave count. Is that acceptable for a
   statistic with no pass mark (moves) and for a bar set long ago (2% on
   swaps)? Is anything else in the draft chosen with knowledge that could
   favour a result?
4. **The statistic.** The mean over 200 resamples is gated, and the 95th
   percentile is only reported. Is that the right choice? Do the
   denominators match `R/labelStability.R` exactly? The draft says "each
   drawn copy counted once", and a resample repeats books.
5. **Open question A: which label or labels the gate runs on.** Each
   stratum has its own cuts. Should the amendment fix this, and how? For
   example: every stratum's label is audited, and Novels' result decides
   whether the gate is passed.
6. **Open question B: the author cap.** Should the rule re-derived per
   resample include the author cap (section 5, step 6), whose draw uses
   `set.seed(42)` and meets repeated books in a resample? Or only the cuts
   and the band, as the code does today?
7. **Anything a sceptical reader of the published result would object to.**

## What to deliver

Write `review/006-REVIEW-<reviewer>.md` (or return the text) with exactly
these parts:

1. **Recommendation.** Exactly one of:
   - **ADOPT** as drafted.
   - **ADOPT WITH FIXES**: filed only after the mandatory fixes of part 3.
   - **REJECT**: not filed. Name the findings that make it wrong, or worse
     than leaving section 9 as it stands, and say what should be filed
     instead.

   Follow it with one paragraph of reasons that cites finding IDs.
2. **Findings.** Number them F1, F2, … and order them most severe first. For
   each:
   - severity: *blocking* (the amendment must not be filed with it),
     *important*, or *minor*;
   - where: the draft point, the registration section, or the code line
     concerned;
   - what is wrong, concretely, with the passage quoted or cited;
   - why it matters to the result or to its credibility.

   A finding is a defect or a risk, not a preference. Agreement with a
   choice is not a finding; put it under part 4 if it is worth saying.
3. **Fixes** (for ADOPT WITH FIXES; for REJECT, only if a fix would reverse
   the recommendation).
   - **Mandatory fixes M1, M2, …**: each names the finding(s) it resolves
     (every *blocking* finding needs one) and gives replacement wording for
     the draft, ready to paste. Answer open questions A and B here if your
     findings make them mandatory.
   - **Optional fixes O1, O2, …**: each names its finding(s), with wording or
     a one-line description, and why it is worth doing.
   - Every fix cites at least one finding, and every *blocking* or
     *important* finding is either fixed or explicitly left alone with a
     reason.
4. **Answers** to questions 1 to 7, briefly, citing finding IDs where they
   overlap.

Be concrete; cite passages. Do not restate the draft, and do not pad. Check
arithmetic and the code rather than assume them. If you cannot verify a
claim from what you have, say so rather than guess.

# Part 2: the draft under review (`review/006-DRAFT-amendment-stability-gate.md`)

## DRAFT amendment, version 1: what the stability gate's flip rate counts

Version 1 of 2026-12-06. Not yet part of PREREGISTRATION.md. It clarifies
section 9 and changes no label, outcome, cut or endpoint. It must be filed
before the wave's first snapshot S is retrieved (2027-03-07 at the
earliest); nothing in it depends on the snapshot of 2026-12-07.

### For review

The decision (2026-12-06, the project owner's): the 2% applies to class
swaps; moves between a class and the band are reported beside it, with no
pass mark. Implemented in `R/labelStability.R` (`fix/audit-stability-band`).
Questions the draft settles, and two it leaves open:

1. **Which statistic meets the 2%.** The draft says the mean over
   resamples, which is what the audit has always printed first. The 95th
   percentile is reported, not gated. Alternative: gate on the 95th
   percentile, which is stricter.
2. **The gate is weak with a band, and the draft says so.** With cuts at the
   20th and 80th percentiles a swap needs a book to cross the whole band in
   one resample. On the 2013 counts swaps were 0% at 20th/80th and at
   10th/90th. So on a banded label the 2% mainly guards against a defect,
   such as a reversed rule, and the move rate is what shows how settled the
   label is. Stating this keeps the gate from reading as evidence it isn't.
3. **Open: which label or labels the gate runs on.** Section 9 says "the
   constructed label". Every stratum has its own cuts (amendment of
   2026-11-20, point 2). The draft leaves this as it stands. A reviewer may
   want it fixed here, for example as "each stratum's label; Novels' decides
   whether the gate is passed".
4. **Open: whether the rule re-derived per resample includes the author cap
   (section 5, step 6).** The cap draws with `set.seed(42)`, and a resample
   repeats books. The audit's rule today is the cuts and the band only. The
   draft doesn't settle this.

---

- **2026-12-06 — the stability gate's flip rate counts class swaps;
  moves to and from the band are reported beside it.** A clarification of
  section 9. No label, outcome, cut, band or endpoint changes. Adopted after
  the 2013 rates below had been computed, and before any count of the
  wave's existed.
  1. *What was ambiguous.* Section 9's stability gate reads "bootstrap over
     books, rule re-derived per resample: flip rate ≤ 2%." It was written
     against the audit of the 2013 median split, which has no band, so a
     book's label can change in only one way, and the flip rate was 1.3%.
     The wave's label has a band (section 5, step 7). A book can then change
     in two ways: its class reversed (a **swap**) or a move between a class
     and the band (a **move**). The audit as written counted swaps only, and
     dropped moves without saying so (review/005, finding F9.4).
  2. *The gate.* The flip rate is the swap rate: among the drawn books
     labelled both on the full set and in the resample, the share whose
     class is reversed, each drawn copy counted once. The gate is met if its
     mean over 200 resamples is at most 2%. Its standard deviation and 95th
     percentile are reported.
  3. *Reported beside it, with no pass mark:* the move rate. Among the drawn
     books labelled on at least one of the full set and the resample, it is
     the share labelled in one and in the band in the other. Its mean,
     standard deviation and 95th percentile are reported, with the share of
     books in the band. A book in the band both times is in neither rate: it
     is not a decision the rule made twice.
  4. *What the gate can and cannot show.* With a band, a swap needs a book
     to cross the band within one resample. On the 2013 counts, with 200
     resamples, swaps were 0% with cuts at the 20th and 80th percentiles and
     at the 10th and 90th. Moves were 6.9% and 11.7% of the books labelled
     at least once. On a banded label the 2% therefore guards mainly against
     a defective rule, and the move rate is the measure of how far
     resampling unsettles the label. Both are reported together, and the
     paper does not cite a passed gate without the move rate beside it.
  5. *Why this reading and not another.* The 2% was set on swaps, the only
     change a median split allows. Applying it to moves would hold the wave
     to a bar never calibrated for them: the 2013 corpus itself fails it, at
     6.9% (3.1% of all books). Choosing a new bar for moves now would be
     choosing it with that number in view.
  6. *Sections edited in this commit.* Section 9: the stability row reads
     "bootstrap over books, rule re-derived per resample: mean swap rate
     ≤ 2% (class reversed, among books labelled in both); the move rate
     (class to band or back) reported beside it, with no pass mark
     (amendment of 2026-12-06)."

# Part 3: registration excerpts (`PREREGISTRATION.md`, verbatim)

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

# Part 4: the code

## `R/labelStability.R` (on `dev` at `e10acd9`)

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
#'   0, 1 or `NA` (the band)
#' @param reps number of resamples
#' @param seed seed for the resamples
#' @returns a list: `base_success_rate` (share of the labelled books that are
#'   successes), `base_band_share` (share of all books in the band); the
#'   mean, SD and 95th percentile over resamples of the swap rate
#'   (`*_flip`, the gate's number) and of the move rate (`*_move`); and
#'   `reps`. A resample whose denominator is empty is left out of that
#'   rate's summaries.
#' @noRd
auditStability <- function(downloads, rule, reps = 200L, seed = 1L) {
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
  set.seed(seed)
  rates <- vapply(seq_len(reps), function(i) {
    idx <- sample.int(length(downloads), replace = TRUE)
    drawn <- rule(downloads[idx])
    checkLabels(drawn, "rule() on a resample", length(idx))
    c(flip = labelSwapRate(base[idx], drawn),
      move = labelMoveRate(base[idx], drawn))
  }, numeric(2))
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
    reps = reps
  )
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

## The rules `data-raw/label-audit.R` audits

```r
medianRule <- function(x) as.integer(x > stats::median(x))

# Trim the middle and label only the extremes, which is what the original
# dataset did per genre (threshold bands in the paper's Table 1).
quantileRule <- function(x, lower = 0.25, upper = 0.75) {
  q <- stats::quantile(x, c(lower, upper), names = FALSE)
  ifelse(x <= q[1], 0L, ifelse(x >= q[2], 1L, NA_integer_))
}
```

## The finding that started it (`review/005-REVIEW-Gemini-Neon-Latest.md`, F9 item 4)

  4. In `data-raw/label-audit.R` (line 121), `auditStability()` computes `mean(rule(downloads[idx]) != base[idx], na.rm = TRUE)`. Because books in the unlabelled band are `NA`, books flipping between `0` and `NA` (or `1` and `NA`) across resamples are silently dropped rather than counted as flips; this existing behaviour becomes much more misleading if the band narrows sharply.
