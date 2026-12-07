# DRAFT amendment, version 1: if the floor persists, the lower cut rises above it

Version 1 of 2026-12-05. Not yet part of PREREGISTRATION.md. It must be
filed, with the section edits of point 7 in the same commit, before the
snapshot of 2026-12-07 is retrieved (04:00 UTC on 2026-12-07, 22:00 CST on
2026-12-06), so that its first sentence stays true.

## Choices this draft makes, for review

The decision of 2026-12-04 fixed the idea: on a persistent reading, raise
only the lower cut to just above the calibration books' floor and leave the
upper cut alone, with the 4(d) analyses reported either way. It left four
choices open. Each is answered below; the alternatives are listed so a
reviewer can push back on the choice rather than only on the wording.

1. **Which percentile of the floor.** The 90th percentile of the calibration
   books' per-book mean count over W. Alternatives: the 75th (fewer books
   moved, more floor left in the band) or the median (only the floor's
   lower half is cleared, which hardly corrects anything). Rough scale, from
   the one window already analysed (2026-11-07, catalogue-wide, one window,
   no stratum, assuming a roughly normal spread): the English calibration
   books' median 423 and SD 173 put a 90th percentile near 645. With the
   catalogue's 20th percentile at 401 and its 80/20 ratio near 2, that is
   somewhere around the catalogue's 60th percentile. **So on a persistent
   reading the failure class could be most of a stratum, and the band
   between the cuts narrow.** That is what the correction means, not a
   by-product of it, but it should be chosen knowing the size.
2. **Which estimate, on which scale.** The floor is located on W, as point 4
   of the amendment of 2026-12-04 locates every other number, and carried
   into the wave as a **rank**, not a count: `q`, the share of a stratum's
   estimation books whose mean over W is at or below the floor level. The
   wave's lower cut is then the stratum's `q`th percentile of
   `share_per_million`. A rank is immune to a change in the site total and
   needs no conversion between W's counts and the wave's shares. Its cost:
   if a filter at source (amendment of 2026-11-23, point 6) lowers the floor
   during the wave, `q` is then too high, which costs coverage and band
   width, not bias. The alternative, locating the floor on the calibration
   books' counts in the wave itself, tracks such a step, but it sets a cut
   from wave data, which point 4 was written to avoid.
3. **A stratum that cannot be labelled after the cut moves.** Contrary to the
   note of 2026-12-04, raising the lower cut cannot shrink the failure class:
   it only adds books to it. What it can break is the band. With the lower
   cut pinned, section 5, step 4's widening moves the upper cut alone
   (90th, then 95th), and that shrinks the success class: at the 95th
   percentile a stratum needs about 1,000 eligible books before the author
   cap to reach 50 successes. A stratum that fails is reported and not
   analysed separately, as now. **For Novels this would leave the primary
   endpoint without a label;** the draft makes H2 *inconclusive* under
   section 8 in that case, with the uncorrected label's analysis reported as
   exploratory. The alternative, falling back to the uncorrected label for
   the primary, would test H2 on the label this amendment says is
   contaminated.
4. **What triggers it, and the both-ways reading.** The trigger is point
   4(b)'s reading (three lag-1 pairs on the regular timetable, including the
   December test's pair), not the December test's alone; the December test
   decides only if (b) cannot be computed. Only *persistent* (above 0.7)
   triggers; *between* does not, keeping the registered thresholds' meaning.
   Whatever the reading, both labels are constructed and reported: the
   corrected one is primary when the reading is persistent and exploratory
   otherwise, and the other way round for the uncorrected one.

Not changed: the upper cut's percentile (80th, widened only by step 4),
point 2 of the amendment of 2026-11-23 (no floor is subtracted from any
count), and the 4(d) analyses, which are run on every reading.

---

- **2026-12-05 — if the floor persists, the lower cut rises above it.**
  Committed before the snapshot of 2026-12-07 was retrieved and before
  `data-raw/december-test.R` was run: no count from any snapshot later than
  2026-11-07 had been seen when this was adopted. It completes point 4(d) of
  the amendment of 2026-12-04, which kept the label unchanged on a
  persistent reading and measured the damage; this amendment corrects the
  label by a rule fixed now, and keeps the measurements.
  1. *Why.* A persistent floor that varies between books puts in the failure
     class the books the counter's automated traffic visits least, whether
     or not anyone reads them, and lets a book with a high floor and no
     readers escape it. No band removes this (point 4(c) of the amendment of
     2026-12-04), and subtracting the floor is forbidden (point 2 of the
     amendment of 2026-11-23). Raising the lower cut above the floor changes
     what failure means, from "in the bottom fifth" to "not distinguishable
     from a book with no readers in 2018", which is the claim the label was
     meant to make. The upper cut is left alone: a success is still in the
     top fifth.
  2. *The trigger.* The rule applies when point 4(b) of the amendment of
     2026-12-04 reads *persistent*: the calibration books' lag-1 average over
     W, on its point estimate, above 0.7. If W allows no lag-1 pair, the
     December test's reading decides in its place. A reading of *noise* or
     *between* leaves section 5 as it stands.
  3. *The floor level, fixed on W.* `f` is the 90th percentile, over the
     calibration books among the estimation books of point 4 of the
     amendment of 2026-12-04, of each book's mean count over the windows of
     W. If fewer than 100 calibration books qualify, `f` is not computed, the
     rule does not apply, and that is reported. For each stratum, `q` is the
     percentage of the stratum's estimation books whose mean count over W is
     at or below `f`. `f`, each stratum's `q` and the number of books behind
     each are filed with point 4's numbers, before S is retrieved.
  4. *The cut.* In section 5, after step 3: if the rule applies and a
     stratum's `q` exceeds the percentile of its lower cut, the lower cut is
     the stratum's `q`th percentile of `share_per_million` across eligible
     books. It is never lowered. In step 4 the lower cut then stays at `q`,
     and the band widens by moving the upper cut alone, to the 90th and then
     the 95th percentile; if `q` is at or above the upper percentile tried,
     that step fails. A stratum whose band still fails, or whose classes
     fall below 50 under step 5, is reported and not analysed separately. If
     that stratum is Novels, the primary endpoint has no label: H2 is
     *inconclusive* under section 8, and the uncorrected label's analysis
     (point 5) is reported, exploratory. The audit's stability gate
     re-derives the cuts in each resample with `f` and `q` held at their
     filed values.
  5. *Reported both ways.* Both labels are constructed on every reading: the
     corrected one (this amendment) and the uncorrected one (section 5
     without point 4). The primary analysis uses the corrected label if the
     rule applies and the uncorrected one otherwise; the other is reported
     beside it, exploratory under section 10. If `q` is at or below the
     registered lower percentile the two labels are identical, and that is
     stated. Point 4(d) of the amendment of 2026-12-04 is run on each, and
     its statement in the paper (that failure may partly reflect the
     counter's floor) is made of the uncorrected label, and of the corrected
     one only as far as 4(d)(ii) finds the floor reaching above `f`.
  6. *What it assumes.* That a book's rank against the floor over W carries
     into the wave. A floor that fades during the wave (a filter at source,
     amendment of 2026-11-23, point 6) leaves `q` too high, which costs
     coverage, not validity; the step is dated and reported as that point
     requires. Books issued too late to be estimation books are labelled by
     the stratum's `q` all the same, since `q` is a percentile, not a
     per-book judgement. And a cut at the floor's 90th percentile leaves a
     tenth of the calibration books' floor above it: point 4(d)(ii) reports
     how far into the success class that tenth reaches.
  7. *Sections edited in this commit.* Section 5, step 3 (the raised lower
     cut, as point 4) and step 4 (on a raised lower cut, the band widens
     upward only); section 8 (H2 is *inconclusive* when Novels has no
     label); section 9 (the stability gate holds `f` and `q` fixed);
     section 10 (adds the second label of point 5 to the exploratory
     comparisons); section 13 (the row for point 4's numbers adds `f` and
     each stratum's `q`). Point 4(d) of the amendment of 2026-12-04 is
     edited to say "the label stands, unless the amendment of 2026-12-05
     applies".
