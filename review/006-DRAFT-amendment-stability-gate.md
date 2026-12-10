# DRAFT amendment, version 1: what the stability gate's flip rate counts

Version 1 of 2026-12-06. Not yet part of PREREGISTRATION.md. It clarifies
section 9 and changes no label, outcome, cut or endpoint. It must be filed
before the wave's first snapshot S is retrieved (2027-03-07 at the
earliest); nothing in it depends on the snapshot of 2026-12-07.

## For review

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
