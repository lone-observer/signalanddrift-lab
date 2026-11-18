# What the Dark Tells: the numbers, in R

Scripts that count the numbers in *What the Dark Tells* from the data in `../data/`, and print each beside what the posts say. The posts' numbers were first counted in Python; these count them again, independently, in R.

## Running them

R 4.1 or later. From this write-up's folder, `what-the-dark-tells/` (or any other, with the path to the script):

```
Rscript r/part1-runs.R        # Part 1's numbers from runs.csv
Rscript r/part2-runs.R        # Part 2's numbers from runs.csv alone
Rscript r/part2-turns.R       # Part 2's numbers from the turn tables
Rscript r/setdown.R           # setting down the Heart: how often, what it cost, how those runs ended
Rscript r/paired-tests.R      # batch against batch on the hundred labyrinths, and the heuristic against each
Rscript r/paired-intervals.R  # every paired comparison: the gap, its 95% interval, the labyrinths disagreed on
Rscript r/mixed-model.R       # one model of the whole table (a few minutes)
```

Each finds its data in `data/`, beside `r/`. To point one elsewhere, give the folder as the first argument, or, for the scripts that read only `runs.csv`, the file. `paired-intervals.R` and `mixed-model.R` also write their tables as CSV files to a folder given as the second argument; without one they only print.

No packages are needed, except by `mixed-model.R`, which needs `lme4`. `paired-intervals.R` also checks its intervals against the `PropCIs` package when it is installed, and says so when it isn't.

## The scripts

| Script | Reads | What it prints |
|---|---|---|
| `stats.R` | | Nothing: the helpers the others use, each commented. Wilson intervals and the margin of error, the exact McNemar test, Holm's correction, concordance and its bootstrap range. |
| `part1-runs.R` | `runs.csv` | Part 1: the runs, calls and bill; the hundred labyrinths, and Sol's range; the margins of error; the twenty labyrinths a person played, and each of the sixteen other players against them; how runs lasted and ended; fighting, taming and sending; concordance, and a model played against itself; and reasoning against the baseline, model by model. |
| `part2-runs.R` | `runs.csv` | Part 2: Table 1, and Sol's baseline against the heuristic; Finding 1's escapes with the Heart, and how the runs that lifted it ended; Finding 2's escapes and tests by condition, the hazards walked into, and the four smaller models taken together; Finding 3's pace against the heuristic, the medians, the shortest escape, and turn 30; Finding 4's cost (Table 2) and tokens (Table 3); the counts in Failures 1 and 2. |
| `part2-turns.R` | `runs.csv`, `part2-turns.csv`, `part2-labyrinths.csv`, `part2-rooms.csv` | Part 2: Finding 5's replay of where the thing was on the thirty labyrinths no model escaped, and why they are counted by labyrinth; Finding 1's catches, steps home and turns left at the lift; Finding 2's steps home by batch; Finding 3's lifts; Finding 6's retreat priced as part of an escape; and Failure 3's journal lines, said and read, with its first look at what a model did next. |
| `setdown.R` | `part2-turns.csv`, `runs.csv` | Part 2's set-downs. Every time a model set the Heart down: the turn it took, the count by batch, and how those runs ended. |
| `paired-tests.R` | `runs.csv` | The statistics note's model against model: all 91 pairs of the fourteen batches, and the heuristic against each, with Holm's correction. |
| `paired-intervals.R` | `runs.csv` | The note's "How big is the gap?" and "What decides how much a pair can show": every pair's difference in escape rate with Tango's 95% score interval, the labyrinths the two disagreed on, and the split an exact test needs. |
| `mixed-model.R` | `runs.csv` | The note's second opinion: a logistic model with the labyrinth as a random effect, how much the labyrinths differ, each batch's chance on a typical labyrinth, and the 91 pairs tested again inside the model. |

## What they don't cover

A few numbers in the posts come from records that aren't published, so no script here prints them: the hazards walked into, by hazard (the last column of Part 1's Table 1, its Table A1, and the counts in its Failure 1); revisits; the coin; the gap between what a model said and the number it typed (Part 1's Fig 5); the calls that carried a stale line; the operations in Part 2's Failure 2; Part 1's measures of the thirty labyrinths' layouts; and the first-call token counts in Part 2's Fig 3.

The bootstrap ranges use R's random generator, and the posts' were drawn in Python, so they can differ in the second decimal: the heuristic's concordance comes out 0.62 to 0.83 here, against 0.63 to 0.83 in Part 1.

Checked with R 4.3 and 4.5, and lme4 1.1 and 2.0: every number they print that the posts give matches the posts, but for those ranges.

The scripts are under the MIT License (`../../LICENSE`). The data they read is under CC BY 4.0 (`../data/LICENSE`).
