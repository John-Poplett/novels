# Pipeline build benchmarks

`bench.sh LABEL`, run from the project root, invalidates every target,
rebuilds from scratch, and reports wall time, peak memory over all R
processes, and the CV baseline check. Set `NOVELS_WORKERS` in `.env` to
choose the worker count.

## 2026-12-03, gpu-box

AMD Threadripper 1920X (12 cores / 24 threads), 32 GB (2 × 16 GB at
2133 MT/s), R 4.6.2, targets 1.12.1, crew 1.3.3. Each build is from
scratch, all 216 targets.

| build | format | wall | peak RAM | baseline |
| --- | --- | --- | --- | --- |
| serial (3 runs) | rds | 13:51, 14:29, 14:31 | 2.6 GB | — |
| 12 crew workers | rds | 3:50 | 13.9 GB | max \|delta\| = 0 |
| 12 crew workers (3 runs) | qs | 3:02, 3:06, 3:08 | 14.2 GB | max \|delta\| = 0 |

So the build takes about 3 minutes instead of about 14: crew gives ~3.8×
and `qs` takes off another ~20%. The CV results are bit-identical to
`baselines/cv_summary.csv`. The serial peak is the main process's maximum
RSS (`/usr/bin/time`); the parallel peaks are summed over all R processes,
sampled every 2 s.

Memory, not cores, sets the worker count: ~14 GB at 12 workers is about
1.1 GB per worker, plus the main session. Leave `NOVELS_WORKERS` unset (serial)
on small machines such as the 4 GB Pi.

Hardware notes from the same session, not yet acted on: the DIMMs are rated
3200 MT/s but run at 2133 (the XMP/DOCP profile is not enabled), and only
two of the four memory channels are populated. As a result NUMA node 1
(CPUs 6–11, 18–23) has no local memory.
