# What the Dark Tells: the data and the R

The data and the R behind *What the Dark Tells*, a two-part essay on Signal & Drift about seven language models playing *The Lantern and the Lair*, a dungeon game whose clues never lie:

- [Part 1: The Exploration](https://signalanddrift.dev/essays/what-the-dark-tells/)
- [Part 2: The Escape](https://signalanddrift.dev/essays/what-the-dark-tells-the-escape/)
- [The statistics, in plain words](https://signalanddrift.dev/notes/what-the-dark-tells-statistics/)

## What's here

- **`data/`:** every run of the benchmark (`runs.csv`, 1,620 runs), and three tables for Part 2, made by replaying each model run in the game's engine. `data/README.md` says what every column means, and what to keep in mind before leaning on a number.
- **`r/`:** R scripts that count the essays' numbers from those files and print each beside what the essays say. `r/README.md` says which script prints what.

## Running it

R 4.1 or later. From this folder:

```
Rscript r/part2-runs.R
```

No packages are needed, except by `r/mixed-model.R`, which needs `lme4`.

## Licenses

The code in `r/` is under the MIT License (`../LICENSE`). The data in `data/` is under CC BY 4.0 (`data/LICENSE`): use it for anything, with credit to *What the Dark Tells*, Signal & Drift.
