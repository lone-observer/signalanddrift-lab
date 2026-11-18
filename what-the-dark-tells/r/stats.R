# The statistics behind "What the Dark Tells", in base R.
#
# Sourced by every other script here. No packages needed: R 4.1 or later
# (R 3.6 would do too).

# ---------------------------------------------------------------------------
# Reading the runs table
# ---------------------------------------------------------------------------

# One row per run. The twenty runs a person played are found by
# `kind == "human"`; the published table names their player "The Observer".
read_runs <- function(path) {
  runs <- read.csv(path, stringsAsFactors = FALSE)
  runs$escaped <- runs$outcome == "escaped"
  runs$heart   <- runs$heart_taken == 1
  runs$name    <- short_name(runs$player, runs$kind)
  runs
}

# A short label for each player: "Sol b", "Gemini r", "heuristic", "random",
# "human". b is the baseline condition and r the reasoning one.
short_name <- function(player, kind) {
  model <- sub(",.*$", "", player)                       # "GPT-6.1 Sol, baseline" -> "GPT-6.1 Sol"
  model <- sub("^(Claude|GPT-6\\.1|GPT-6) ", "", model)  # -> "Sol"
  model <- sub(" .*$", "", model)                        # "Gemini 3.7 Flash" -> "Gemini"
  out   <- paste(model, ifelse(grepl("baseline", player), "b", "r"))
  out[kind == "human"]           <- "human"
  out[grepl("Heuristic", player)] <- "heuristic"
  out[grepl("Random", player)]    <- "random"
  out
}

# Seeds down, players across: TRUE where that player escaped that seed.
escape_matrix <- function(runs, seeds, players) {
  m <- sapply(players, function(p) {
    r <- runs[runs$name == p, ]
    r$escaped[match(seeds, r$seed)]
  })
  rownames(m) <- seeds
  m
}

# ---------------------------------------------------------------------------
# Finding the data
# ---------------------------------------------------------------------------

# Every script takes an optional first argument: the folder that holds the
# data or, for the scripts that read only the runs table, a path to a
# runs.csv. With none, it looks in ../data beside its own folder, where the
# published copy keeps the data, and failing that in ../data/out, where the
# game's repository keeps it.
published_data <- function(here) file.path(here, "..", "data")
is_published <- function(here) file.exists(file.path(published_data(here), "runs.csv"))
data_dir_of <- function(here, args) {
  if (length(args) >= 1) return(if (grepl("\\.csv$", args[1])) dirname(args[1]) else args[1])
  if (is_published(here)) return(published_data(here))
  file.path(here, "..", "data", "out")
}
runs_path_of <- function(here, args) {
  if (length(args) >= 1 && grepl("\\.csv$", args[1])) return(args[1])
  file.path(data_dir_of(here, args), "runs.csv")
}

# Where the two scripts that write tables write them: a folder given as the
# second argument; else ../data/out in the game's repository. A published copy
# is never written into unasked: there they only print.
out_dir_of <- function(here, args) {
  if (length(args) >= 2) return(args[2])
  repo <- file.path(here, "..", "data", "out")
  if (!is_published(here) && dir.exists(repo)) return(repo)
  NA_character_
}

# ---------------------------------------------------------------------------
# Margins of error
# ---------------------------------------------------------------------------

# Wilson 95% score interval for k escapes in n runs, as proportions.
wilson <- function(k, n, z = qnorm(0.975)) {
  p      <- k / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(lower = centre - half, upper = centre + half)
}

# "The margin of error": half the Wilson interval's width at a 50% rate,
# where it is widest.
wilson_margin <- function(n) unname(diff(wilson(n / 2, n)) / 2)

# ---------------------------------------------------------------------------
# Paired comparisons
# ---------------------------------------------------------------------------

# Exact McNemar test, two-sided. Two players played the same labyrinths:
# only_a counts the ones only A escaped, only_b the ones only B escaped. The
# labyrinths both escaped, or both failed, carry no information about who is
# better, and the test leaves them out. If A and B were equally good, each of
# the rest would be a coin flip: binom.test asks how often a fair coin splits
# at least this unevenly, either way.
mcnemar_exact <- function(only_a, only_b) {
  n <- only_a + only_b
  if (n == 0) return(1)
  binom.test(only_a, n, p = 0.5)$p.value
}

# One paired comparison of two columns of an escape matrix.
paired <- function(esc, a, b) {
  only_a <- sum(esc[, a] & !esc[, b])
  only_b <- sum(esc[, b] & !esc[, a])
  data.frame(a = a, b = b, escapes_a = sum(esc[, a]), escapes_b = sum(esc[, b]),
             both = sum(esc[, a] & esc[, b]), only_a = only_a, only_b = only_b,
             neither = sum(!esc[, a] & !esc[, b]),
             p = mcnemar_exact(only_a, only_b))
}

# Holm's correction is base R's p.adjust(p, method = "holm"): the smallest p
# is held to 5% / m, the next to 5% / (m - 1), and so on, stopping at the
# first that misses.

# ---------------------------------------------------------------------------
# Concordance
# ---------------------------------------------------------------------------

# Who counts as "the others" for a player: all sixteen non-human players
# (fourteen batches, the heuristic and random play), less the player's own
# model in both its conditions, or, for a bot, less itself. For the human, all
# sixteen.
others_of <- function(player, nonhuman) {
  if (player == "human") return(nonhuman)
  own <- if (player %in% c("heuristic", "random")) player else
    nonhuman[sub(" [br]$", "", nonhuman) == sub(" [br]$", "", player)]
  setdiff(nonhuman, own)
}

# Concordance: of every pair made of a labyrinth the player escaped and one it
# did not, the share where more of the others escaped the first. A tie counts
# half. 0.5: its escapes have nothing to do with how hard the others found
# each labyrinth. 1: every labyrinth it escaped was easier for the others than
# every labyrinth it lost.
concordance <- function(escaped, hardness) {
  won  <- hardness[escaped]
  lost <- hardness[!escaped]
  if (length(won) == 0 || length(lost) == 0) return(NA_real_)
  mean(outer(won, lost, function(x, y) (x > y) + 0.5 * (x == y)))
}

# A 95% range for a concordance: redraw the labyrinths at random, with
# repeats, `reps` times, and keep the middle 95% of the scores. A seed fixes
# the draws, so the range is the same every run. R's generator is not
# Python's, and the posts' ranges were drawn in Python, so these can differ
# from the posts' in the second decimal.
boot_range <- function(escaped, hardness, reps = 2000, seed = 20261108) {
  set.seed(seed)
  n <- length(escaped)
  vals <- replicate(reps, {
    i <- sample.int(n, n, replace = TRUE)
    concordance(escaped[i], hardness[i])
  })
  vals <- sort(vals[!is.na(vals)])
  c(lower = vals[floor(0.025 * length(vals)) + 1], upper = vals[floor(0.975 * length(vals))])
}

# ---------------------------------------------------------------------------
# Printing
# ---------------------------------------------------------------------------

say <- function(...) cat(..., "\n", sep = "")
pct <- function(x, digits = 0) paste0(format(round(100 * x, digits), nsmall = digits), "%")
heading <- function(text) cat("\n== ", text, " ", strrep("=", max(0, 70 - nchar(text))), "\n", sep = "")
