# Round 004 brief: review a draft amendment that moves the wave's opening

**What to review:** `review/004-DRAFT-amendment-wave-opening.md`, a draft
amendment to `PREREGISTRATION.md` (the registration of a 2027–2028 label
wave: success is a book's share of Project Gutenberg downloads summed over
25 snapshots of a trailing 30-day counter on an anchored 30-day grid).

**Background, all in `PREREGISTRATION.md`:**
- Section 2 (outcome, the grid, the 25 snapshots), section 3 (eligibility),
  section 5 (label construction; step 4 is the Poisson noise-separation rule),
  section 11 (deviations: the rule that an amendment changing the outcome
  definition is reported both ways; the amendment of 2026-11-23 "the counter's
  floor", points 1–6, especially point 3 (monitoring), point 4 (the December
  test, thresholds 0.3/0.7) and point 5 (replacing the Poisson rule)),
  section 13 (timetable).
- `data-raw/december-test.R` and `R/floorPersistence.R`: the December test as
  committed on 2026-12-04, before the 2026-12-07 snapshot exists.
- The calibration set is 339 books (median 423 downloads, SD 173 in the
  2026-11-07 snapshot), so one pair of windows gives a Spearman correlation
  with a 95% interval of roughly ±0.09.

**The decision the draft implements (the project owner's):** instead of
opening the wave on the registered date, open it by a rule registered now:
the wave starts at the first grid snapshot after enough pre-window windows
exist to measure the floor's persistence at several lags and the rules have
been fixed from them, and no later than the snapshot of 2027-06-05.
Alternatives considered and set aside: (a) open as registered; (b) open on a
fixed later date. Choosing the start freely after seeing the data was
rejected as double-dipping.

**Questions:**
1. Is the draft internally consistent with the registration (sections 2, 3,
   5, 11, 13 and the amendment of 2026-11-23)? Name any passage it
   contradicts or forgets to edit.
2. Does the opening rule leave a researcher degree of freedom? In particular:
   can the timing of filing the floor amendment (3b) be used to choose the
   start, and does that matter given that the windows it would choose
   between are not yet observed?
3. Is the 7-day decision lag (point 3) sound, given that the first wave
   interval begins at T and is accruing while the decision is made?
4. Point 9 (reported both ways): is the registered-window reading worth
   reporting, and is the flag adequate?
5. The grid arithmetic: check the dates (grid anchored 2026-11-07, every 30
   days). Point 6's claim that the registered window counted late-December
   books' launch weeks: is it right?
6. Anything a sceptical reader of the published result would object to.

Be concrete: cite the draft's point and the registration's section. Severity
for each finding: blocking (must fix before filing), important, or minor.
