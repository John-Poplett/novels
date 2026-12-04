# DRAFT amendment: the wave opens by a rule, by the snapshot of 2027-06-05

Draft of 2026-12-04, for review (round 004). Not yet part of
PREREGISTRATION.md. If adopted, it is appended to section 11 under the date
it is committed, which must be before 2027-01-01: the registered window's
first counted interval begins on 2026-12-07 and its first snapshot is
2027-01-06, so after that the change is no longer made before the window.

---

- **2026-12-?? — the wave opens by a rule, no later than the snapshot of
  2027-06-05.**
  1. *Why.* The counter's floor (amendment of 2026-11-23) is either
     month-to-month noise, which the sum of 25 windows shrinks, or a
     persistent property of each book, which summing adds up instead of
     removing. The December test reads one pair of windows. One pair cannot
     tell a floor that persists from one that drifts and washes out over the
     wave; the correlation at lags 1, 2 and 3 can, and needs four disjoint
     windows. The registered window opens with the interval that begins
     2026-12-07, before any such evidence can exist. This amendment lets the
     evidence come first, under a rule fixed now.
  2. *The wave is 25 consecutive grid snapshots.* Its first snapshot, S, is
     the grid snapshot after the opening decision (point 3), and its 750
     days begin at the grid snapshot before S. Section 2 otherwise stands:
     the per-book sum, the site-total divisor, the anchored grid. S falls
     between 2027-03-07 (the first decision is possible after the snapshot
     of 2027-02-05) and 2027-06-05, so the wave's last snapshot falls between
     2029-02-24 and 2029-05-25.
  3. *The opening rule.* After each grid snapshot T from 2027-02-05 on, the
     wave opens with the next grid snapshot if all of these hold at T:
     a. The series holds every grid snapshot from 2026-11-07 to T, none
        missing: at T = 2027-02-05, four complete disjoint windows, enough
        for lags 1 to 3.
     b. The floor amendment is filed. It reports the floor's persistence on
        the calibration books (English texts with no downloads in 2018) at
        every lag the snapshots up to T allow: the Spearman correlation of
        each pair of windows, grouped by lag. It replaces section 5, step 4
        (the amendment of 2026-11-23, point 5). If the December test read
        above 0.7, or the lags show the floor persisting, it states how the
        label is reconsidered (point 4 of that amendment). Every number in it
        comes from snapshots up to T and from counts only.
     c. Snapshot T was taken on its grid date and its copies agree, by
        SHA-256, on every machine that holds one.
     The decision is a dated, published commit, made within 7 days of T and
     before the next snapshot is retrieved. **No condition depends on the
     value of any count, correlation or label:** the rule waits for the
     evidence and the rules to exist, not for them to say anything in
     particular.
  4. *The deadline.* If the rule has not opened the wave by the snapshot of
     2027-05-06, the wave opens with the snapshot of 2027-06-05 whatever
     holds. A rule not yet replaced by then stands as registered, and that
     is reported as a deviation.
  5. *Snapshots before S are evidence, never outcome.* They may be used to
     set rules and are published as point 3 of the amendment of 2026-11-23
     publishes its monitoring: counts only, no label built, nothing paired
     with a text or a feature. None is ever summed into the label.
  6. *Eligibility is unchanged:* `Issued` on or before 2026-12-31, from the
     catalogue frozen then (amendment of 2026-11-20 for an outage). Books
     issued in 2027 before S join the next wave. This also repairs a flaw in
     the registered window: section 3 admits books issued up to 2026-12-31
     "so that at least one month of its life on the platform precedes the
     window", but the registered window's first interval begins 2026-12-07,
     so a book issued in late December would have had its launch weeks
     counted. Under this amendment every eligible book has at least five
     weeks on the platform before the wave's first interval begins.
  7. *Deadlines that move.* The amendments of 2026-11-23 due "before
     2027-01-01" (point 4's reconsidered label, point 5's replacement rule)
     are due with the floor amendment of point 3b instead. The December test
     runs as committed (`data-raw/december-test.R`, `98ce453`), and its
     reading stands as registered; it is the first of the lags.
  8. *Sections edited.* The title becomes "label wave 2027–2029". Section 2:
     the window is point 2's, and "attention during two named years" becomes
     "attention during the wave's 750 days". Section 11's gap rule: "the next
     eligible window is 2030–2031" becomes "the next wave". Section 13's
     timetable is stated from S: the window closes with the wave's 25th
     snapshot (S plus 720 days); the label is constructed within 36 days of
     it and the results published within 95 days of it, the registered
     intervals (2028-12-26 to 2029-01-31, and to 2029-03-31). At the latest
     S that is 2029-08-28. The 12-month sensitivity analysis becomes the
     wave's first 12 snapshots (360 days), as "2027 only" was the registered
     window's first 12.
  9. *Reported both ways.* The window is part of the outcome definition, so
     section 11 requires the wave to be reported both as registered and as
     amended. The series keeps collecting, so the registered window
     (snapshots 2027-01-06 to 2028-12-26) can be summed too. It is the
     secondary reading, and it is flagged: its first months are the ones
     this amendment uses as evidence for the rules, so in that reading the
     same windows set the rules and score the outcome.
