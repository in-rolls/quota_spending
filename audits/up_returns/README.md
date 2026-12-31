# Separate UP reservation corrections from changes in spending links

The 2005 quota coefficient for completed projects moves from −0.293 to −0.382 projects per council. On 23,688 common observations it moves from −0.259 to −0.333. The full-sample standard error is about 0.64 in each run.

| Measure | Original | Five checked | All linked |
|---|---:|---:|---:|
| Completed projects, 2005 quota | -0.2925 | -0.3049 | -0.3818 |
| Completed projects, standard error | 0.6428 | 0.6428 | 0.6410 |
| Completed projects, sample | 23,700 | 23,700 | 23,917 |
| Completed projects, common links | -0.2588 | -0.2711 | -0.3326 |
| Common links, sample | 23,688 | 23,688 | 23,688 |
| Completed roads, 2005 quota | 0.4098 | 0.4053 | 0.3686 |

The regressions cover 2011–14 and include both election years. The common sample holds the council and spending identifiers fixed across the original and broad runs. The full sample reruns the district name matches. The rural road estimate falls from 0.410 to 0.369. The reader for archived SHRUG files is documented in the shared replay.

The [UP source audit](https://github.com/in-rolls/local_elections_up/pull/19)
reads the seat column separately from the winner. The five checked changes
are statewide. The broad scenario uses all 98,150 linked rows, changing
119 known flags and filling 745 missing ones. The other rows retain their
original coding. The broad run tests sensitivity because 114 disagreements
still need visual review. Percentages marked pp are percentage points.

## Reproduce the comparison

Run `Rscript --vanilla audits/up_returns/check.R` at the repository root.
It checks the [comparison](comparison.csv) against the aggregate tables
for the [original](results/base), [five checked](results/five) and
[broader](results/all) runs using base R.

The [shared replay](https://github.com/in-rolls/quota_spending_review/tree/2acfc526f05a3773f1fb4e3d8c758fdc008554aa/audits/up_returns) records the source versions, input requirements
and commands for rebuilding the estimates from the study snapshots.
