# Round 005 brief: review the draft amendment that raises the lower cut

**What to review:** `review/005-DRAFT-amendment-lower-cut.md`, a draft
amendment to `PREREGISTRATION.md`, the registration of a label wave. A
book's success is its share of Project Gutenberg downloads, summed over 25
snapshots of a trailing 30-day counter on an anchored 30-day grid. The
label is the top fifth against the bottom fifth of each genre stratum. The
middle is a band that stays unlabelled.

**Your role:** an independent, sceptical methods reviewer. You did not write
the draft and owe it nothing. The project owner will decide on the strength
of your recommendation, so make it one they can act on.

**Deadline you are judging against:** the amendment is either filed before
the snapshot of 2026-12-07 is retrieved (22:00 CST on 2026-12-06) or not
filed at all. After that, a rule fixed "without sight of the data" can no
longer be claimed. Judge it as something that has to be fileable today.
A fix that needs data, simulation or a week of work is not mandatory; it is
a reason to reject, or a note for later.

## Background, all in `PREREGISTRATION.md`

- Status paragraph (top): an amendment made after the window opens is
  reported both ways.
- Section 2 (outcome), section 3 (eligibility), section 5 (label
  construction: step 3 the percentile cuts, step 4 the noise-separation rule
  with its widening sequence, step 5 the 50-per-class minimum), section 7
  (primary endpoint, Novels stratum), section 8 (decision rules), section 9
  (audit gates, especially stability), section 10 (multiplicity),
  section 13 (timetable).
- Section 11, the amendment of **2026-12-04** (the wave opens after four
  pre-window windows). Point 4 fixes rules whose numbers come from the
  pre-window snapshots W. 4(b) is the persistence reading and 4(c) the noise
  rule. **4(d)** is what this draft completes: on a persistent reading the
  label stands and three analyses measure the damage.
- Section 11, the amendment of **2026-11-23**, "the counter's floor"
  (points 1 to 6). Point 2 forbids subtracting the floor. Point 4 is the
  December test, with thresholds 0.3 and 0.7. Point 6 covers a filter at
  source.
- Section 11, the amendment of **2026-11-20** (genre strata; Novels is
  primary).
- `data-raw/december-test.R` and `R/floorPersistence.R`: how the calibration
  books and the persistence correlation are defined.

**Facts to take as given:** the calibration set (English texts with no
downloads in 2018) is 339 books. In the 2026-11-07 snapshot, the only one
analysed so far, they have a median of 423 downloads and an SD of 173. The
catalogue's 20th percentile in that snapshot is 401, and its 80th/20th
ratio is about 2. No count from any later snapshot has been seen. The
draft's estimate that the floor's 90th percentile sits near the catalogue's
60th percentile assumes a normal spread. It is labelled rough, so check its
arithmetic and treat it as an order of magnitude.

**History you should know:** the owner decided on 2026-12-04 to add a
*mechanical* correction: a rule fixed in advance, with no analyst
discretion. An earlier idea of picking the corrected books from a closed list
was rejected because the list would have been chosen after seeing the data.
The draft's front section ("Choices this draft makes") states its four
choices and the alternatives considered. The amendment text proper is
everything below the `---` rule.

## Questions

1. **Consistency.** Does the draft contradict, or forget to edit, any passage
   of the registration, in particular sections 5, 8, 9, 10, 13 and points
   4(b) to 4(d) and 9 of the amendment of 2026-12-04? Its point 7 lists the
   sections it edits. Is that list complete?
2. **Does the correction correct?** On a persistent floor, does raising only
   the lower cut to the floor's 90th percentile make "failure" mean "not
   distinguishable from a book with no readers"? Consider books with a high
   floor and no readers, books with readers and a low floor, and the
   success class. Is leaving the upper cut alone defensible?
3. **Researcher degrees of freedom.** The 90th percentile, the minimum of
   100 calibration books, the 0.7 trigger and the "rank, not count" transfer
   are all fixed now. Was any of them chosen with knowledge that could favour
   a result, for example the 2026-11-07 numbers quoted in the draft? Is the
   hard switch at 0.7 a problem? A reading of 0.69 and one of 0.71 give very
   different labels.
4. **Carrying the floor from W into the wave as a rank `q`** (draft points 3
   and 4). Is it valid when the wave's eligible books include books that are
   not estimation books in W, when strata change composition between W and
   the wave, and when there is a filter at source (2026-11-23, point 6)? Is
   the 90th percentile of 339 books, or of fewer once restricted to
   estimation books, estimated precisely enough to set a cut?
5. **The band and class sizes** (draft point 4). With the lower cut pinned,
   widening moves the upper cut alone. Is that right, or should the noise
   rule be read differently on a raised cut? Is making H2 *inconclusive*
   when Novels cannot be labelled the right fallback, against the
   alternative of falling back to the uncorrected label?
6. **Reported both ways** (draft point 5). Is the primary/exploratory swap
   by reading sound? Does redefining failure count as a change of outcome
   definition under the Status paragraph and section 11, and does the draft
   handle it as one?
7. **Anything a sceptical reader of the published result would object to.**

## What to deliver

Write `review/005-REVIEW-<reviewer>.md` (or return the text) with exactly
these parts:

1. **Recommendation.** Exactly one of:
   - **ADOPT** as drafted.
   - **ADOPT WITH FIXES**: filed only after the mandatory fixes of part 3.
   - **REJECT**: not filed. Give the specific findings that make it unfixable
     by tonight, or that make the correction worse than leaving point 4(d)
     as it stands, and say what, if anything, should be done instead.

   Follow it with one paragraph of reasons that cites finding IDs.
2. **Findings.** Number them F1, F2, … and order them most severe first. For
   each:
   - severity: *blocking* (the amendment must not be filed with it),
     *important*, or *minor*;
   - where: the draft point, and the registration section or amendment point
     concerned;
   - what is wrong, concretely, with the passage quoted or cited;
   - why it matters to the result or to its credibility.

   A finding is a defect or a risk, not a preference. Agreement with a
   choice is not a finding; put it under part 4 if it is worth saying.
3. **Fixes** (for ADOPT WITH FIXES; for REJECT, only if a fix would reverse
   the recommendation).
   - **Mandatory fixes M1, M2, …**: each names the finding(s) it resolves
     (every *blocking* finding needs one) and gives replacement wording for
     the draft, ready to paste.
   - **Optional fixes O1, O2, …**: each names its finding(s), with wording or
     a one-line description, and why it is worth doing.
   - Every fix cites at least one finding, and every *blocking* or
     *important* finding is either fixed or explicitly left alone with a
     reason.
4. **Answers** to questions 1 to 7, briefly, citing finding IDs where they
   overlap.

Be concrete; cite passages. Do not restate the draft, and do not pad. Check
arithmetic rather than assume it. If you cannot verify a claim from the
files, say so rather than guess.
