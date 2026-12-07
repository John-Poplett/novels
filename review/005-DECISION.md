# Round 005 decision: the lower-cut amendment is not filed

Decided 2026-12-06 by the project owner, before the snapshot of 2026-12-07
was retrieved. `005-DRAFT-amendment-lower-cut.md` (version 1) is **rejected**,
as `005-REVIEW-Gemini-Neon-Latest.md` recommends. PREREGISTRATION.md is not
changed: point 4(d) of the amendment of 2026-12-04 stands. On a persistent
reading the label stands and its three analyses measure the damage. That
meets the requirement of the amendment of 2026-11-23 (point 4) to
reconsider the label by amendment before 2027-01-01, as point 7 of the
amendment of 2026-12-04 already says.

## Why

The review's claims were checked against the repository. Three of them
decide it on their own:

- **F3.1: the primary stratum's cut could not be computed in time.**
  Novels is fiction over 50,000 words counted on the normalised text
  (amendment of 2026-11-20, point 2). The texts are not fetched before the
  wave's first snapshot S, so `q` for Novels could not be filed before S as
  the draft required.
- **F2.2: the trigger cannot identify what the cut corrects.** The
  registration says a reading above 0.7 cannot tell automated traffic from
  readers the calibration books have gained since 2018 (amendment of
  2026-11-23, point 4). The floor's 90th percentile is the point most
  exposed to the second.
- **F4: the draft misstated point 4(d)(ii).** That point computes a
  correlation and an R², and neither `f` nor any label. The draft's
  reporting rule depended on a quantity nobody computes.

The draft's claim that a stale `q` "costs coverage, not validity" was also
wrong (F3.3). F5, F6, F8 and F9 stand as written. One qualification of F1:
its example, two books with equal readership sent to opposite classes by
their floors, applies with more force to the uncorrected label. It shows
that no single cut removes a persistent floor, not that this cut is worse
than none. Its other point stands: the noise rule measures within-book
variation, so it would let a narrow band through on a persistent floor.

## Deferred, not dropped

- The review's O1 is a descriptive report of where the calibration books
  fall in the wave (failure, band, success; overall and per stratum). It
  reads only wave counts, so it can be filed honestly as an exploratory
  addition at any time before S. It is in TODO.md.
- F9.4 is a pre-existing defect in `auditStability()`
  (`data-raw/label-audit.R`), and it is in TODO.md.
- A floor correction, if one is wanted after the December test and W, would
  be a new amendment designed on both cuts and on stratum survival. It would
  be filed before S and would state that the December result had been seen.
