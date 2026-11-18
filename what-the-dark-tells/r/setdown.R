# Setting down the Heart: what the rules said, and what it cost.
#
# The rules every model read say twice that setting down the Heart takes no
# turn: "Setting down the Heart and leaving take none", and "\"Set down the
# Heart\" (no turn, no roll)". The game charged a turn for it every time. The
# game's words change to match; the rules of play don't, so every recorded run
# still replays as it was played.
#
# This counts, from the turn table, every time a model set the Heart down,
# what turn it was taken on and what turn followed, and how those runs ended.
#
#   Rscript setdown.R [path/to/data]
#
# Base R only. Reads part2-turns.csv and runs.csv where stats.R's data_dir_of
# finds them.

script_dir <- function() {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg) == 0) "." else dirname(normalizePath(sub("^--file=", "", arg)))
}
here <- script_dir()
source(file.path(here, "stats.R"))
args <- commandArgs(trailingOnly = TRUE)
data_dir <- data_dir_of(here, args)

t <- read.csv(file.path(data_dir, "part2-turns.csv"), stringsAsFactors = FALSE)
runs <- read.csv(file.path(data_dir, "runs.csv"), stringsAsFactors = FALSE)

d <- t[t$action == "dropHeart", ]
cat("Set-downs:", nrow(d), "in", nrow(unique(d[, c("player", "seed")])), "of",
    nrow(unique(t[, c("player", "seed")])), "runs\n")

cost <- table(d$turn_after - d$turn)
cat("Turns each one cost (turn after minus turn taken):\n"); print(cost)

n_set <- table(d$player)
n_runs <- tapply(d$seed, d$player, function(s) length(unique(s)))
by <- data.frame(player = names(n_set), set_downs = as.vector(n_set), runs = as.vector(n_runs[names(n_set)]))
by <- by[order(-by$set_downs, by$player), ]
cat("\nBy batch:\n"); print(by, row.names = FALSE)
batches <- unique(runs$player[runs$kind == "model"])
cat("\nBatches that never set it down:", paste(sort(setdiff(batches, by$player)), collapse = ", "), "\n")

keys <- unique(d[, c("player", "seed")])
ended <- merge(keys, runs[, c("player", "seed", "outcome")], by = c("player", "seed"))
cat("\nHow those runs ended:\n"); print(table(ended$outcome))
