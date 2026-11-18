# Every paired comparison, with the difference in escape rate and a 95%
# interval for it, and how many labyrinths the two disagreed on, which is
# what sets how much a pair can show.
#
#   Rscript paired-intervals.R [path/to/runs.csv]
#
# Base R only. It also writes the table as p2-paired-intervals.csv to the
# folder given as a second argument (in the game's repository, ../data/out).
# If the PropCIs package is installed, it also checks every interval against
# PropCIs::scoreci.mp, a published implementation of the same interval.
#
# Three families, as the posts test them, each with Holm's correction across
# its own members:
#   - the 91 pairs of the fourteen batches, on the hundred shared labyrinths;
#   - the heuristic against each of the fourteen, on the same hundred;
#   - the human (The Observer) against each of the sixteen others, on seeds 1
#     to 20, the twenty labyrinths they all played. The sixteen reuse the
#     human's same twenty results, so they are not independent; Holm's method
#     does not need them to be.
#
# THE TEST is the exact McNemar test, two-sided (stats.R, mcnemar_exact): only
# the labyrinths where exactly one of the two escaped carry information.
#
# THE INTERVAL is Tango's score interval for a difference of paired
# proportions (Tango 1998, Statistics in Medicine 17:891-908): the set of
# differences the score test would not reject at 5%. It is the paired
# counterpart of the Wilson interval the posts use for a single rate, and like
# it keeps close to 95% coverage when the counts are small, where the textbook
# Wald interval does not. Being a score interval and not an exact one, it can
# disagree with the exact test at the edge: a pair whose interval just
# excludes zero can have an exact p a little above 5%, or the reverse. The
# script counts those pairs.

script_dir <- function() {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg) == 0) "." else dirname(normalizePath(sub("^--file=", "", arg)))
}
here <- script_dir()
source(file.path(here, "stats.R"))
args <- commandArgs(trailingOnly = TRUE)
path <- runs_path_of(here, args)
runs <- read_runs(path)

# ---------------------------------------------------------------------------
# Tango's score interval for p_a - p_b, from the paired counts: only_a
# labyrinths only A escaped, only_b only B, out of n.
#
# Under the hypothesis that the difference is d, the probability of an
# only-B labyrinth has a closed-form maximum-likelihood value q (the root of a
# quadratic), and the score statistic is
#     z(d) = (only_a - only_b - n d) / sqrt(n (2 q + d (1 - d))).
# z falls as d rises; the interval runs between the two d where |z| = 1.96.
# ---------------------------------------------------------------------------
tango_ci <- function(only_a, only_b, n, level = 0.95) {
  z <- qnorm(1 - (1 - level) / 2)
  score <- function(d) {
    A <- 2 * n
    B <- -only_b - only_a + (2 * n - only_a + only_b) * d
    C <- -only_b * d * (1 - d)
    q <- (sqrt(B^2 - 4 * A * C) - B) / (2 * A)
    (only_a - only_b - n * d) / sqrt(n * (2 * q + d * (1 - d)))
  }
  est <- (only_a - only_b) / n
  near <- 1e-9                          # the score is 0/0 at est itself when nobody disagreed
  lower <- if (only_b == n) -1 else
    uniroot(function(d) score(d) - z, c(-1 + 1e-12, est - near), tol = 1e-12)$root
  upper <- if (only_a == n) 1 else
    uniroot(function(d) score(d) + z, c(est + near, 1 - 1e-12), tol = 1e-12)$root
  c(lower = lower, upper = upper)
}

# One comparison of two columns of an escape matrix, with its interval.
paired_ci <- function(esc, a, b) {
  d <- paired(esc, a, b)                # stats.R: escapes, both, only_a, only_b, neither, exact p
  n <- nrow(esc)
  ci <- tango_ci(d$only_a, d$only_b, n)
  cbind(d, n = n, discordant = d$only_a + d$only_b, diff = (d$only_a - d$only_b) / n,
        lower = ci[["lower"]], upper = ci[["upper"]])
}

batches  <- unique(runs$name[runs$kind == "model"])
nonhuman <- c(batches, "heuristic", "random")
esc100   <- escape_matrix(runs, 1:100, c(batches, "heuristic"))
esc20    <- escape_matrix(runs, 1:20, c("human", nonhuman))
stopifnot(!anyNA(esc100), !anyNA(esc20))
batches  <- batches[order(-colSums(esc100[, batches]))]  # most escapes first

fam <- function(rows, family) {
  rows$holm <- p.adjust(rows$p, method = "holm")
  rows$clear <- rows$holm < 0.05
  rows$family <- family
  rows$a[rows$a == "human"] <- "The Observer"   # as the public table names the human
  rows
}
pairs <- fam(do.call(rbind, lapply(seq_along(batches), function(i)
  do.call(rbind, lapply(batches[-seq_len(i)], function(b) paired_ci(esc100, batches[i], b))))), "batch pairs")
heur  <- fam(do.call(rbind, lapply(batches, function(b) paired_ci(esc100, "heuristic", b))), "heuristic v batch")
human <- fam(do.call(rbind, lapply(nonhuman, function(p) paired_ci(esc20, "human", p))), "The Observer v the sixteen")
all <- rbind(pairs, heur, human)

show <- function(d) print(data.frame(
  a = d$a, b = d$b, n = d$n, only_a = d$only_a, only_b = d$only_b, disagreed = d$discordant,
  diff = sprintf("%+.2f", d$diff), ci95 = sprintf("%+.2f to %+.2f", d$lower, d$upper),
  p = signif(d$p, 3), holm = signif(d$holm, 3), clear = ifelse(d$clear, "yes", "")), row.names = FALSE)

# ---------------------------------------------------------------------------
heading("The interval, checked")
say("Tango's score interval. On a textbook case, 50 only-A and 20 only-B of 500 (difference +0.06):")
ci <- tango_ci(50, 20, 500)
say(sprintf("  %+.4f to %+.4f", ci[1], ci[2]))

# ---------------------------------------------------------------------------
heading("The 91 batch pairs, on the hundred labyrinths (Holm across the 91)")
show(pairs)
heading("The heuristic against each batch (Holm across the 14)")
show(heur)
heading("The Observer against each of the sixteen, seeds 1 to 20 (Holm across the 16)")
show(human[order(human$p), ])

# ---------------------------------------------------------------------------
heading("What sets the power: the labyrinths two players disagreed on")
for (f in unique(all$family)) {
  d <- all[all$family == f, ]
  say(sprintf("%s: disagreed on %d to %d labyrinths (median %.0f) of %d", f,
              min(d$discordant), max(d$discordant), median(d$discordant), d$n[1]))
}
say("")
say("The split an exact test needs, before any correction: with k labyrinths disagreed on,")
say("the fewest one side must win for p < 0.05 (two-sided):")
need <- sapply(c(5, 10, 15, 20, 25, 30, 40, 50), function(k) {
  w <- which(sapply(0:k, function(x) mcnemar_exact(x, k - x)) < 0.05 & (0:k) > k / 2)
  if (length(w) == 0) NA else (0:k)[min(w)]
})
say(paste(sprintf("  %2d disagreed: %s", c(5, 10, 15, 20, 25, 30, 40, 50),
                  ifelse(is.na(need), "no split is enough", paste0(need, " to ", c(5, 10, 15, 20, 25, 30, 40, 50) - need))),
          collapse = "\n"))

# ---------------------------------------------------------------------------
heading("Where the interval and the exact test disagree")
excl0 <- all$lower > 0 | all$upper < 0
say("Pairs whose interval excludes zero: ", sum(excl0), "; with an exact p below 5%: ", sum(all$p < 0.05),
    "; the two disagree on ", sum(excl0 != (all$p < 0.05)), ":")
if (any(excl0 != (all$p < 0.05))) show(all[excl0 != (all$p < 0.05), ])

# ---------------------------------------------------------------------------
heading("The interval, checked against PropCIs")
if (requireNamespace("PropCIs", quietly = TRUE)) {
  # scoreci.mp(b, c, n) gives the interval for (c - b) / n, so B's count goes in as b.
  ref <- t(mapply(function(oa, ob, n) as.numeric(PropCIs::scoreci.mp(b = ob, c = oa, n = n, conf.level = 0.95)$conf.int),
                  all$only_a, all$only_b, all$n))
  say(sprintf("PropCIs::scoreci.mp against this script, all %d intervals: the largest gap is %.1e", nrow(all),
              max(abs(ref[, 1] - all$lower), abs(ref[, 2] - all$upper))))
} else say("PropCIs is not installed, so this check is skipped: install.packages(\"PropCIs\") to run it.")

# ---------------------------------------------------------------------------
out_dir <- out_dir_of(here, args)
if (!is.na(out_dir)) {
out <- file.path(out_dir, "p2-paired-intervals.csv")
write.csv(data.frame(family = all$family, a = all$a, b = all$b, labyrinths = all$n,
                     escapes_a = all$escapes_a, escapes_b = all$escapes_b, both = all$both,
                     only_a = all$only_a, only_b = all$only_b, neither = all$neither,
                     disagreed = all$discordant, diff = round(all$diff, 4),
                     ci95_lower = round(all$lower, 4), ci95_upper = round(all$upper, 4),
                     p_exact = signif(all$p, 4), p_holm = signif(all$holm, 4), clear_after_holm = all$clear),
          out, row.names = FALSE)
say("\nWrote ", normalizePath(out))
}
