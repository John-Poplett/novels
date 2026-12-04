# Round 004 review of version 2: DeepSeek 4.1 flash (via OpenRouter)

Reviewer: DeepSeek 4.1 flash, given `004-BUNDLE-for-external-review.md`
(version 2 of the draft, pasted; no file access). The final answer only; the
full transcript, with its reasoning trace, was not kept in the repository.

## 1. Verdict

**File after fixes.** The substantive decision — delay the start until at least four pre-window windows exist, and make the floor amendment a duty with its form fixed now — is sound, and point 3 is, with one exception, a genuine improvement on the earlier discretionary version: S depends on presence and hashes, not on counts. But the draft cannot be filed as written. Five items are blocking, and all are edits that can be made today without new data. The most serious is that 4(b) reads a lag-3 (or lag-6) correlation against thresholds defined for lag 1, so a floor the registration calls persistent will be read as "between" and 4(d) will not trigger; the amendment would fail at the one thing it exists to do. The others are the independence assumption in 4(c), a false blindness claim in the preamble, a logic error in point 3's gap/cap rule, and a "registered reading" that is not as registered.

## 2. Findings

### Blocking

**B1 — 4(b): the largest lag is read against lag-1 thresholds.**
4(b) says the calibration books' estimate "at the largest lag available (lag 3 when S is 2027-03-07)" is read against "the December test's thresholds". Those thresholds are lag-1 quantities: 2026-11-23 point 4 says the correlation "estimates how much of the floor persists from one month to the next", and the December test reads it at lag 1. A stationary AR(1) floor with monthly ρ = 0.7 has ρ₃ = 0.34; with ρ = 0.8, ρ₃ = 0.51. Both are "between 0.3 and 0.7" under the draft, so 4(d) is not triggered even though the registration itself calls 0.7 persistent and summing does not remove it. To reach "persistent" at lag 3 under AR(1), the monthly correlation must be about 0.9. With four windows the largest lag is always 3, so the design's central choice puts the reading exactly where the threshold is least applicable. The lag is not even fixed: at the 2027-06-05 cap it is 6, so the same thresholds are applied to a different quantity.

The "±0.09" is the standard error, not the power. At lag 3 the expected signal is smaller and the estimate is a single pair (the noisiest point), while lag 1 averages three pairs, so the same precision buys less.

*Fix:* read **lag 1** against 0.3/0.7, since that is what the December test anchors; fit the decay across the profile (AR(1) or exponential); report the implied lag-24 correlation and/or the variance-inflation factor that 4(c) needs. If the longest lag is to be read, make the threshold lag-specific and state the mapping (e.g. "persistent if ρ_k ≥ 0.7^k"). Use the lower CI bound for "persistent", or state that the point estimate decides.

**B2 — 4(c): `sqrt(25)` assumes zero within-book serial correlation, and the lag profile does not measure the quantity it needs.**
The formula is arithmetically the right *generalisation*: if `s(m) = sqrt(m)` it reduces to `4*sqrt(c_lo)`, and `sqrt(25)*s` is the SD of the 25-window sum under independence. The independence is the problem. `s` is the within-book SD of one window; the sum's SD is `sqrt(25)*s` only if a book's within-window deviations are uncorrelated. The lag profile of 4(a) does not measure that: it is a **between-book** rank correlation, dominated by persistent differences between books (the floor). For a within-book AR(1) with ρ = 0.5 the sum's SD is 1.7× larger; with ρ = 0.8, 3× larger. So in the persistent case the criterion is too lax by up to a factor of three.

Second, a persistent floor is a **between-book** component. It is invisible to a within-book `s`, and no band width removes it. That is not a defect of (c) if (c) is understood as the within-book noise rule, but point 1 says the noise rule is "set from measured month-to-month variation" as if that addressed persistence. Say explicitly that (c) handles within-book noise only and that 4(d) is the response to persistence.

On the inputs: each book's SD from four windows has a relative SE of about 41%, so the decile average is doing real work; with ~200 books per decile it is stable. But the decile is assigned on the same four windows used for the SD, and the wave's `m = c_lo/25` may lie above the pre-S range (an extrapolation). Assign deciles on the first two windows and estimate `s` on the last two, and report the range.

Finally, with the registered numbers (`s/sqrt(m) ≈ 8.4`, 80/20 ratio ≈ 2), the requirement is about `0.33*c_lo`, which the 20/80 band probably already exceeds: (c) may be a correctness fix that does not change the label. Say so, so the reader does not expect it to.

**B3 — the preamble's blindness claim is false.**
The preamble says the amendment was committed "before the snapshot of 2026-12-07 was retrieved and before `data-raw/december-test.R` was run, so no count this amendment's rules read had been seen when it was adopted." The last clause is false: 4(a)'s lag profile includes the 2026-11-07 window, and the calibration books and the floor are defined from that snapshot, which was retrieved and analysed in the 2026-11-23 amendment (the 395/423/173 figures, `floor-calibration.R`).

*Fix:* "no count from any snapshot later than 2026-11-07 had been seen when this was adopted; the 2026-11-07 snapshot was already analysed in the amendment of 2026-11-23 and is the first window of the profile." The narrower claim is true and sufficient.

**B4 — point 3: a permanent early gap makes (a) unsatisfiable and fires the cap; "each failure moves S one grid date later" is then false.**
Point 3(a) requires "every grid snapshot from 2026-11-07 to T" to be present, with "a missed date with no catch-up ... absent". If 2026-12-07 (or any early snapshot) is permanently missed, no T ≥ 2027-02-05 can satisfy (a), so the cap fires and S = 2027-06-05 — not one grid date later. The wave then has up to seven pre-S windows and the reading is at lag 6, contradicting "four windows ... and no more" and the title "after four pre-window windows". Given that Project Gutenberg has served a maintenance page since at least 2026-11-17 (2026-11-20 amendment), this is not hypothetical.

*Fix:* distinguish a failure at T (which moves T one grid) from a permanent gap in the pre-S series (which reduces the available lags and should be reported, not force the cap); or define (a) as "the four windows ending at T are present" and the fallback as "the first T with four consecutive present snapshots". Change the title to "at least four".

**B5 — point 9: the "registered reading" applies the amended rules, so the registered analysis is never reported.**
Point 9 uses "the same eligible books, and the same rules as the wave (point 4(c) and (d)), so that it isolates the change of window." That isolates the window, but it is not "as registered". Section 11: "An amendment that changes the outcome definition, the percentile rule, the folds or the endpoint means the wave is reported **both** as registered and as amended"; the Status says "the analysis is reported both ways." The registered analysis is the registered window with the registered step 4 (`4*sqrt(c_lo)`) and the registered eligibility. Applying (c)/(d) to the registered window gives a bridging analysis, not the registered one, and it is doubly contaminated because its first months are the evidence 4 sets the rules on (the draft flags this).

*Fix:* report (i) the literal registered reading, (ii) the wave with (c)/(d), and optionally (iii) the bridging reading, labelled as such. Also resolve the status: a 2026-12-04 change is before the 2026-12-31 freeze; if this is a pre-freeze edit to the registration, say that the both-ways requirement is voluntary rather than claim section 11 compliance for something section 11 does not ask for.

### Important

**I1 — 3(b): the machine set is not fixed, and (b) is checked only at T.**
"Snapshot T's copies agree, by SHA-256, on every machine that holds one." The set of machines is not fixed in the amendment, and the analyst decides where copies live; adding or not adding a copy changes whether (b) holds and therefore S. That contradicts "Nothing else moves S". Also, (b) is checked only at T: an earlier snapshot (2026-11-07 … T−30) may disagree across machines and still count as "present" under (a), yet point 4 uses those snapshots to set the rules.

*Fix:* name the canonical copies (the collector's upload and the analysis copy) and fix the set now; require (b) for every snapshot 2026-11-07…T, or treat a disagreement as absence under (a).

**I2 — 4(d) is an unconstrained choice made after seeing persistence; it can remove the primary endpoint, and it does not "decide which it is".**
The list does not map the reading to the choice. "Widen ... to a stated percentile pair" leaves the pair open (and section 5's sequence widens symmetrically, which lowers `c_lo` deeper into the floor); "leave a stratum unanalysed" can remove the Novels stratum, which section 7 makes the primary endpoint; "no change" means 2026-11-23 point 4's promise that the triggered amendment "decides which it is" — persistent automated traffic or new readers — is not kept.

*Fix:* (i) pre-commit the mapping, e.g. persistent at lag 1 → widen to a named pair and report the floor share; drifting → exclude the bottom decile; between → no change; (ii) state that Novels cannot be dropped as primary — if it is, H2 is reported as not estimable and no other stratum is promoted; (iii) require the limitation to be quantified by point 5's predictor (AUC) and the R² of the wave label on the pre-S mean; (iv) use the calibration-versus-eligible difference in the lag profile as the traffic-versus-readers test: if books with no 2018 readers show the same persistence as books with readers, it is a common floor, not readership. "No change, reported as a limitation" is acceptable **in principle** — subtracting the floor would put bibliographic information into the outcome (2026-11-23 point 2) — but only with (iii).

**I3 — the late-filing route makes 4(c) optional.**
"If it is not filed before S is retrieved, the wave opens anyway with the registered rules." That makes the mechanical replacement contingent on the analyst's filing, so an analyst who dislikes the measured spread can be late and keep the Poisson rule. The timestamps make it transparent, but it is a needless choice and it undermines "the rules are fixed now."

*Fix:* "(c) applies to the wave from this amendment's commit whether or not the floor amendment is filed; only the 4(d) choice depends on the filing."

**I4 — point 5 contradicts itself.**
Point 5 says "no label is built, nothing is paired with a text or a feature", then "A predictor built from pre-S counts alone is reported, exploratory, beside the bibliographic baseline". The predictor pairs pre-S counts with the wave label, which is a pairing.

*Fix:* state that the prohibition is on using pre-S counts as an outcome, and carve out the predictor; specify its training target and evaluation (e.g. a model on the pre-S mean, cross-validated by author, evaluated on the wave label, reported as AUC beside the baseline, no significance claims).

**I5 — the 2026-11-20 catalogue-outage clause still allows the start to be "revisited", contradicting point 3.**
Point 6 reinterprets "before any window data are used" as "before S is retrieved", but leaves "the wave's start is revisited and amended" standing. Point 3 says "Nothing else moves S: no condition depends on ... any act of the analyst." If no qualifying catalogue is retrieved by 2027-01-31, the start is revisited by amendment — a discretionary act — so the two cannot both stand.

*Fix:* make the catalogue failure deterministic: "If no qualifying catalogue is retrieved by 2027-01-31, the wave is suspended (no eligibility, no label) until one is; S is not moved by the catalogue."

**I6 — section 9's reliability gate still compares to Poisson.**
The gate says "if it exceeds Poisson, the band is widened under section 5 step 4". Once (c) replaces the Poisson criterion, "exceeds Poisson" is the wrong reference. Point 8 edits only the "first 12 snapshots" phrase.

*Fix:* "if the wave's first-12 within-book dispersion exceeds the pre-S estimate (point 4(c)), the band is widened under section 5 step 4 as amended", and say whether this is applied before or after (c) — or drop the gate as redundant, since (c) already uses the measured spread.

### Minor

- **"Drifting"** at 0.2 is about 1.5–2 SE of the difference between a three-pair average and a one-pair estimate, and it has no stated consequence. Either make it a trigger (and say what follows) or mark it descriptive.
- **4(d)'s "stated percentile pair":** say whether asymmetric pairs (e.g. 10th/80th) are allowed; if only symmetric, the lower cut moves deeper into the floor, and that should be stated.
- **Point 8's "the next wave"** is undefined — when it starts, what population, what rules. Keep 2030–2031 or define it.
- **Section 5's widening sequence** stops at 5/95 and has no terminal action; (c) makes exhaustion more likely. State what happens (e.g. the stratum is reported and not analysed under step 5).
- **Section 4's "late catch-up":** verify that a catch-up is taken on the grid date; if taken later, its trailing 30 days overlap the next window, and the disjointness the label relies on fails. The draft treats a catch-up as satisfying (a) without saying which.
- **Pin the hash of `R/floorPersistence.R`** in the amendment; "as `R/floorPersistence.R`" is not a fixed form if the script can change.
- **"An accepted loss of roughly 200 books"** is relative to a hypothetical later-start wave, not to the registration, which never admitted 2027 books; rephrase.

## 3. Answers to the six questions

**1. Researcher degrees of freedom.** Yes, two remain, both in the amendment's machinery. (i) 4(d): the analyst sees the December test and the lag profile before choosing among widen/drop/no change, and the pair and the stratum are open; the mapping must be pre-committed (see I2). (ii) The filing date: late filing reverts to the Poisson rule, so the analyst can choose the rule by choosing when to file; make (c) unconditional (I3). Point 3 is otherwise well designed — S depends on presence and hashes, not counts — but the machine set and the catch-up rule are not fixed, and the lag at which (b) is read varies with S, so "nothing else moves S" is not quite true. Fixing the four-window minimum now is exactly the right place to fix it.

**2. The replacement noise rule, 4(c).** The formula is arithmetically sound as a generalisation (it reduces to `4*sqrt(c_lo)` when `s(m)=sqrt(m)`), but not as written for a floor: `sqrt(25)` assumes zero within-book serial correlation, and the lag profile measures between-book persistence, not within-book autocorrelation, so the assumption is untested and the sum's SD is understated by up to 3× in the persistent case. Its inputs are estimable in aggregate from four windows (the per-book SD is noisy, the decile average is stable), but the decile assignment and the SD use the same four windows, and the wave's `m` may be an extrapolation. It does not handle a persistent floor and should not claim to: a persistent floor is a between-book component, invisible to a within-book SD; 4(d) is the response. With the registered numbers it probably does not bind at all. Recommend: estimate residual autocorrelation and inflate, or state the assumption; report the expected non-effect; and say explicitly that (c) is the noise rule, not the floor rule.

**3. The reading, 4(b).** Not defensible as written. The 0.3/0.7 thresholds are lag-1 quantities; a monthly ρ of 0.7 reads 0.34 at lag 3, and 0.8 reads 0.51, both "between", so a floor the registration calls persistent is not acted on. The ±0.09 is the SE, not the power; the lag-3 signal is smaller, so the same SE is less useful, and the largest lag is a single pair while lag 1 averages three. The 0.2 "drift" is about 1.5–2 SE and has no consequence. Read lag 1 against 0.3/0.7, fit the decay, report the implied long-lag persistence or variance inflation, use the lower CI bound for "persistent", and either give "drifting" a consequence or mark it descriptive.

**4. The closed list, 4(d).** The list is the wrong lever for a persistent floor and is incomplete. Widening the band removes near-cut ambiguity, not the floor; symmetric widening lowers `c_lo` deeper into the floor. Add "raise the lower cut only" (asymmetric pair) and "exclude the bottom decile"; protect the Novels primary endpoint; and make "no change" acceptable only with a quantified limitation (point 5's predictor, R² of the wave label on the pre-S mean). "No change, reported as a limitation" is defensible in principle because subtracting the floor is forbidden (2026-11-23 point 2), but the limitation must be measured, not asserted.

**5. Consistency.** Several. Section 11's both-ways requirement vs point 9 (B5); 2026-11-23 point 4's "decides which it is" vs 4(d) (I2); section 9's "exceeds Poisson" not edited (I6); 2026-11-20's "start is revisited" vs point 3 (I5); point 5's internal contradiction (I4); point 8's "next wave" undefined; and the status question (pre-freeze edit vs amendment). Point 8's list is otherwise good, but it is a list of edits, not a statement that the document is inconsistent until the second commit — say which text governs in the interval.

**6. A sceptical reader of the published result.** They would object to: the narrow blindness claim (the 2026-11-07 snapshot was already analysed; the decision to move was informed by it); the fact that pre-S data are a proxy for the outcome, so rule-setting is not substantively outcome-blind; four windows cannot identify long-lag persistence; the lower cut sits inside the floor, so the failure class is partly "low automated traffic" and H2 may be about robot behaviour; the baseline partly models the floor (id, date added), so H2 is conservative but the paper must say so; "both ways" shares 20–23 of 25 snapshots and uses the same amended rules, so it is not an independent check; and the December test is underpowered at 0.7 (±0.09), so "persistent" may be missed. The draft answers some of this (point 5's predictor, point 9's flags) but not the floor-share quantification, the independence of the comparator, or why the start was not moved at registration when the floor was already known.
