# Round 006 brief: review the draft clarification of the stability gate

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
