# Round 004 review: draft amendment "the wave opens by a rule"

Reviewer: Claude Sonnet 5.5, independent, sceptical. Reviewed:
`review/004-DRAFT-amendment-wave-opening.md` against `PREREGISTRATION.md`
(sections 2, 3, 5, 9, 11, 12, 13), `data-raw/december-test.R` and
`R/floorPersistence.R`. Grid dates recomputed (anchor 2026-11-07, step 30).

## Verdict

File after fixes. The idea is sound: the windows that choose the rules are
disjoint from the windows that score the outcome, and the opening rule has
no condition on a value. The date arithmetic is right. But the draft as
written (1) lets the owner's timing of one filing do the work its own
"no condition depends on a value" sentence disclaims, (2) sets a filing
deadline (2027-01-01) that its own points 6 and 9 show is after the
registered window effectively began, and the filing could follow sight of
the December result, (3) contradicts the monitoring clause of the
2026-11-23 amendment without saying so, and (4) leaves the content of the
rules it promises (what "the lags show the floor persisting" means; what
replaces section 5, step 4) wholly open. Items 1 to 3 are fixable in a few
sentences. The edit list in point 8 is also incomplete.

## Findings, most severe first

### 1. Blocking. Filing date: before the December result, not 2027-01-01

Draft header and point 7; registration section 11 (2026-11-23, point 4),
section 2.

The draft says it "must be before 2027-01-01" because the registered
window's first snapshot is 2027-01-06. But point 6 and point 9 say the
registered window's first counted interval begins 2026-12-07, and section 2
says the same (750 days beginning 2026-12-07). By the draft's own logic the
registered window opens 2026-12-07, not 2027-01-01. More important, the
December test reads the 2026-12-07 snapshot. An amendment filed after that
snapshot is retrieved (and after the script is run, as TODO.md plans) can
be filed, reworded or withheld in knowledge of the lag-1 value. The draft
then claims "no condition depends on the value of any count": true of the
rule's text, not of the decision to adopt it. A sceptic will ask for the
commit date to be before the data it is blind to, and today (2026-12-04)
that is still possible.

Fix: file before the 2026-12-07 snapshot is retrieved, and say so:
"This amendment is committed before the snapshot of 2026-12-07 is
retrieved; its commit time precedes the first retrieval of any count the
rule uses, and the December test has not been run." Replace the 2027-01-01
sentence in the header with the real constraint: the filing must precede
the retrieval of any snapshot the rule reads. If it slips past 12-07, it
must at least precede the first run of `data-raw/december-test.R`, and say
so as a stated weakness.

### 2. Blocking. The timing of 3b is a degree of freedom, and the stopping
rule rewards waiting

Draft point 3 (3b, the 7-day clause), point 4; section 11 (2026-11-23,
point 3).

Conditions 3a and 3c are mechanical. 3b is not: it is "the floor
amendment is filed", a discretionary act whose content is the owner's.
After T = 2027-02-05 the owner sees the lag-1..3 persistence values and
the rule says: if the amendment is not filed within 7 days, try again after
the next snapshot, up to 2027-05-06. Each retry brings more lags ("every
lag the snapshots up to T allow"). So an owner unhappy with the evidence
(a floor that persists, with no clean replacement rule) has a legitimate
move that delays the start by 30 days, up to four times, and gains more
evidence each time. That is a value-dependent stopping rule, however
innocent in intent. The draft's boldfaced sentence says no condition
depends on a value; the timing of 3b makes the start depend on a value in
practice. On Question 2 the point that the windows being chosen between
are unobserved is true and does lower the harm (the owner cannot pick a
favourable outcome window), but it does not make the choice harmless: the
chosen start also fixes which books' launch periods, which season and which
persistence evidence enter the rules, and a reader cannot tell the reason
for a delay from the commit alone.

Fix, either of:

(a) Make the start data-driven only by missing data. The wave opens with the
snapshot after the first T (not before 2027-02-05) at which 3a and 3c hold.
3b is a duty, not a condition, due before the retrieval of snapshot S
(30 days, not 7; nothing of the wave is observed until then). If late, it is
filed as a deviation and the wave is unaffected. Then S is 2027-03-07 unless
a snapshot is missing or mismatched, and the 06-05 deadline is only for
those failures.

(b) If the owner wants the wave to wait for a filed amendment, state that
the wave opens at the snapshot after the *first* T at which 3a and 3c hold
if the amendment is filed within the window of 7 days, and otherwise at the
deadline 2027-06-05, with no intermediate retries. One decision, two
possible dates, fixed in advance.

Also: each retry adds a "test" of the persistence condition; state how many
snapshots the rule may look at.

### 3. Important. Monitoring clause of 2026-11-23 is contradicted, not edited

Registration section 11, 2026-11-23, point 3 ("no window length, cut or rule
is changed on their evidence during the window") and point 5; draft points
5 and 7.

Under the registration, snapshots 2027-01-06 and 2027-02-05 are inside the
window (the registered window effectively begins 2026-12-07). Point 3 forbids
changing a rule on the evidence of monitoring "during the window", and
publishes counts after each snapshot. The draft changes the window and the
label rule on exactly that evidence (the first four windows). Point 7 moves
the "before 2027-01-01" deadlines but never mentions this clause. The
dependence is the reason point 9 flags the registered reading, but the
registration's own text is left standing against it.

Fix: add to point 7 a sentence: "Point 3 of the amendment of 2026-11-23 is
edited. 'The window' there means the wave of this amendment; snapshots
before S are pre-window evidence under point 5 of this amendment, and rules
may be set on them. Under the registered window those snapshots are inside
it, which is why the registered reading is flagged (point 9)." Also edit
point 3's "split-half reliability of the window so far": before S there is
no window; say the half-split starts at S, and the pre-S curve is the lag
profile.

### 4. Important. "The lags show the floor persisting" and the replacement of
step 4 are undefined

Draft 3b; registration section 11, 2026-11-23, points 4 and 5; section 5,
step 4.

The December test fixed 0.3/0.7 on the point estimate, in advance, on one
lag, to stop interpretation being free. The draft fixes no reading at all
for lags 1 to 3. "Or the lags show the floor persisting" is whatever the
owner says. The amendment "replaces section 5, step 4" and "states how the
label is reconsidered": its form is open. So the amendment moves the
discretion that the December thresholds removed. It is before the outcome
exists, which is the defensible part, but the exposure is that the label
construction (cuts, band, what to do about a persistent floor) is tuned on
counts for the very books the wave labels, and those counts predict the
wave counts if the floor persists.

Fix: register now, in this amendment, (i) a reading for the lag profile
(for example, read lag 3 against the same 0.3 and 0.7 thresholds, point
estimate on the calibration books, with the lag-1 to lag-3 values and
intervals reported); (ii) the *inputs* of the replacement rule (the
persistent share of variance estimated from the lag profile; the book sets;
the percentiles) so that its form is fixed and only its numbers come from
the data; (iii) what "reconsidered" may mean (a closed list: widen the
band, change the percentile pair, drop strata; subtraction of a floor stays
forbidden by point 2). The 7-day budget in point 3 is also unrealistic for
writing an amendment with a new rule; fixing the form now is what makes it
doable (see finding 2).

Also report the lags for all eligible books and the bottom quintile, as the
December test does, not only for the calibration books. The label is built
on all eligible books, and the calibration books are selected on 2018
zeros, a population the wave does not label.

### 5. Important. Statistical content of the lag evidence is thin and
partly mis-specified

Draft point 1 and 3a; brief (n = 339, interval roughly +/-0.09).

Four windows give three lag-1 pairs, two lag-2 pairs and one lag-3 pair.
Lag 3 is a single correlation with an interval of about +/-0.09; lag-1
pairs share windows (non-independent), so "the correlation at lags 1, 2 and
3 can tell a floor that persists from one that drifts" needs care: a decay
from, say, 0.80 to 0.74 across three lags is inside one pair's interval.
The draft should state what difference between lag 1 and lag 3 would count
as drift, with the bootstrap of the December script (books resampled, same
seed rule), and that pairs of equal lag are averaged or reported separately.
It also should say that lag persistence is an *input*, not the target: what
matters for the label is the persistent share of the 25-window sum, which
the split-half and Spearman-Brown curve of point 3 measures more directly.
Either drop the claim that four windows are "enough" or say what they are
enough for. Also note the existing caveat (a correlation above 0.7 cannot
tell automated traffic from gained readers) applies to every lag.

### 6. Important. Edit list in point 8 is incomplete

Point 8 against the registration text. Still saying the old window or an
unedited rule after adoption:

* Section 2, final bullet of the divisor paragraph: "the 2027-2028 window
  would be a measurement of Gutenberg's traffic growth" (and the Status
  paragraph's "the window it describes").
* Section 3, criterion 2 ("one month of its life ... precedes the window")
  and the "Books added during the window" paragraph. Point 6 repairs the
  flaw in substance but does not name the edit. State the replacement:
  "at least five weeks precede the first counted interval", for 2026-12-31
  to the earliest first interval 2027-02-05 (36 days).
* Section 5, step 4 (replaced by 3b but not struck) and the "Fixed order of
  operations ... after the window opens" line.
* Section 9, reliability gate ("first 12 snapshots") should read the wave's.
* Section 11, 2026-11-23, points 3, 4 and 5 (finding 3), and the
  amendment of 2026-11-20 (catalogue outage: "before any window data are
  used" now means before S is retrieved; say so).
* Section 12 ("before the window opens") and section 13 rows (freeze,
  2027-01-01 window opens, 2028-12-31 window closes, 2029-01-31), and the
  closing paragraph's "(2027 only)".
* `R/floorPersistence.R` (roxygen of `floorReading`) and TODO.md line 4
  state "before 2027-01-01". TODO.md also holds a second item due then
  (the continuous-response secondary outcome): move it, or it is due before
  the wave but not covered by point 7.

### 7. Important. Point 9, the registered-window reading: define it fully

Draft point 9; section 10, section 11 ("reported both ways"), 2026-11-23
point 4.

Whether to report it: yes, because section 11 requires it, and a reader
will want to know that the result does not hinge on the chosen start. But
note what it is: the registered window (snapshot indices 2 to 26) and the
wave (indices 4 to 28 up to 7 to 31) share 20 to 23 of 25 snapshots, so the
two labels are nearly the same data and agreement is expected, not a
robustness check of any strength. Its value is mostly that the wave could
not have been chosen to rescue a result; say that. The flag in point 9 is
adequate as a statement of the problem but not of the remedy. Missing:

* which step 4 applies in the registered reading (the registered Poisson
  rule, or its replacement): to isolate the window change, use the replaced
  rule in both, and say so; a "fully as registered" run is a third reading
  and should be named or ruled out;
* its status: exploratory under section 10, never the primary endpoint;
  where the two disagree, "the amended endpoint decides", as in
  2026-11-23 point 4;
* its eligibility is the same books, whose launch weeks (any book issued
  after 2026-12-07) are in its first counted interval: report how many
  books that is.
* the section 11 gap rule applies to it separately: a missing snapshot
  between 2027-01-06 and 2028-12-26 invalidates that reading, not the wave.

### 8. Important. Edge cases in the rule's wording

Draft points 2 to 4.

* 3a/3c: a late snapshot is written under its actual date (section 4), so
  one late run fails 3a "none missing / on grid date" and costs 30 days. If
  that is intended, say that it is; if not, define "on its grid date" to
  allow the section 4 catch-up (written, gap recorded).
* Point 4: "has not opened the wave by the snapshot of 2027-05-06" is
  ambiguous (S at or before 05-06, or decision at T = 05-06). The two coincide
  only because 7 days precede the next snapshot. Say "no decision has been
  recorded at T = 2027-04-06".
* "A rule not yet replaced by then stands as registered, and that is
  reported as a deviation": the registered rule is not a deviation. The
  deviation is the late replacement; the label then uses a rule the
  registration itself says assumes Poisson counting against a floor eight
  times wider. State that the wave nonetheless opens and the replacement is
  filed before S is retrieved.
* A missing or mismatched snapshot S itself: section 11's gap rule applies
  from S; the next wave then waits to 2030+. Say whether the wave restarts
  or is void.
* "within 7 days of T and before the next snapshot is retrieved": the
  second is implied by the first; keep one.

### 9. Minor. Point 6's claim is right, but understated and the rationale
was already broken

Point 6; section 3 criterion 2.

Correct: the registered first counted interval is 2026-12-07 to 2027-01-06
(snapshot 2027-01-06), so any book issued after 2026-12-07 has its launch
days counted, not only "late December". Section 3's rationale was already
unmet under the calendar reading: a book issued 2026-12-31 has one day, not
a month, before 2027-01-01. Say "any book issued in December". Under the
amendment, the shortest pre-wave life is 36 days (earliest S) and the
claim "at least five weeks" holds. Note that this still counts a launch
bump if it decays slower than five weeks; if known from the 2026 series,
say so (counts only).

### 10. Minor. Naming and bookkeeping

* The registration's title, Status paragraph and filename references say
  2027-2028; the wave is now "label wave 2027-2029" at the latest, but at
  the earliest S it ends 2029-02-24. Use "the wave" without years after
  edit, or the S-based name.
* The date for point 8's "12-month sensitivity analysis" (first 12 wave
  snapshots, 360 days) is fine; the 2027-only wording must go from
  section 13.
* Header uses "2026-12-??": put the date, and the hash, in the title when
  filed (the registration dates amendments by filing date).

## Arithmetic check (grid anchored 2026-11-07, step 30 days)

Grid index: 0 = 2026-11-07, 1 = 2026-12-07, 2 = 2027-01-06, 3 = 2027-02-05,
4 = 2027-03-07, 5 = 2027-04-06, 6 = 2027-05-06, 7 = 2027-06-05, 26 =
2028-12-26, 28 = 2029-02-24, 31 = 2029-05-25.

* Registered window: snapshots 2027-01-06 (idx 2) to 2028-12-26 (idx 26) =
  25 snapshots; windows cover 750 days from 2026-12-07. Matches section 2.
* Four disjoint windows at T = 2027-02-05: windows ending 11-07, 12-07,
  01-06, 02-05. Correct, with the 2026-11-07 trial snapshot counted as the
  first (it is not part of the registered window).
* Earliest S = idx 4 = 2027-03-07; wave idx 4 to 28; last 2029-02-24.
  Draft says the same. Latest S = idx 7 = 2027-06-05; last = idx 31 =
  2029-05-25 = S + 720 days. Correct.
* Section 13 intervals: 2028-12-26 + 36 days = 2029-01-31; + 95 days =
  2029-03-31. From 2029-05-25: + 36 = 2029-06-30; + 95 = 2029-08-28.
  Draft's "2029-08-28" is correct.
* Point 6's five weeks: 2026-12-31 to 2027-02-05 = 36 days. Correct.
* Point 9's registered window "2027-01-06 to 2028-12-26": correct.

## Answers to the six questions

1. Internal consistency. Mostly consistent; the numbers all agree. It
   contradicts the monitoring clause (2026-11-23 point 3, finding 3), forgets
   the passages listed in finding 6 (sections 2, 3, 5 step 4, 9, 11 earlier
   amendments, 12, 13 rows), and the "before 2027-01-01" filing limit
   conflicts with its own claim that the registered window starts 2026-12-07
   (finding 1).
2. Researcher degrees of freedom. Yes: the 7-day lag on a discretionary
   filing lets the owner pick among up to five starts, and later filing
   buys more lags (finding 2). The windows chosen between being unobserved
   greatly limits what can be gamed (no outcome favouritism is possible), so
   the issue is credibility and the data-dependent content of 3b, not
   outcome-fishing. It matters enough to fix because the fix is cheap
   (make 3b a duty, not a condition). The undefined reading of the lags
   (finding 4) is the larger freedom.
3. The 7-day lag. Sound in principle: the decision uses only snapshots up to
   T, and the first wave interval's counts are not retrieved until S. Two
   caveats: the live counter on the site shows part of the interval to
   anyone looking (say it is not consulted, and counts are only read from
   snapshots); and the real constraint is "before S is retrieved" (30
   days), so 7 days is arbitrary and, being tight for writing an
   amendment, pushes decisions to later T by default (finding 2).
4. Point 9. Worth reporting: required by section 11 and it shows the start
   was not chosen to rescue a result; but it overlaps the wave by 20 to 23
   of 25 snapshots, so it is weak as a robustness test. The flag is
   adequate as a statement of the contamination but needs the status,
   rule, and eligibility specifics of finding 7.
5. Grid arithmetic. Correct throughout (see the check above). Point 6's
   claim is right: any book issued after 2026-12-07 has launch days in the
   registered window's first interval, not only late-December books; and
   section 3's one-month rationale was already unmet for December issues.
6. Sceptical reader's other objections.
   * The label rule is tuned after seeing counts for the same books that
     the wave labels; if the floor persists, pre-S counts predict the wave
     label. Publish pre-S counts, and consider reporting a pre-S count
     predictor as an exploratory yardstick beside the bibliographic
     baseline, since it may beat the bibliographic baseline and the text.
   * Three and a half to six months of delay with an eligibility frozen on
     2026-12-31 means 2027 books wait for the next wave (stated); the
     population is about 200 books smaller than a Jan 2027 cut would have
     been; the amendment should say that is accepted.
   * Amending the outcome definition, label rule and window in one filing
     invites "forking paths" criticism; the answer is the fixed form of the
     rules (finding 4) and the both-ways reading (finding 7).
   * The December test's role is reduced to "the first of the lags", but its
     threshold actions (reconsider above 0.7) are moved to 3b; say what, if
     anything, is read from the December result alone.
