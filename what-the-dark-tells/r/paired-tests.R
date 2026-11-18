# Batch against batch, on the same hundred labyrinths: the paired test that
# Part 1's margins stood in for.
#
#   Rscript paired-tests.R [path/to/runs.csv]
#
# Every batch and the heuristic played seeds 1 to 100, so two players can be
# compared labyrinth by labyrinth: an exact McNemar test, two-sided, on the
# labyrinths where exactly one of the two escaped, with Holm's correction
# across each family of comparisons.

script_dir <- function() {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg) == 0) "." else dirname(normalizePath(sub("^--file=", "", arg)))
}
here <- script_dir()
source(file.path(here, "stats.R"))
args <- commandArgs(trailingOnly = TRUE)
path <- runs_path_of(here, args)
runs <- read_runs(path)

batches <- unique(runs$name[runs$kind == "model"])
top     <- c("Sol b", "Sol r", "Gemini b", "Gemini r", "Sonnet b", "Sonnet r")
esc     <- escape_matrix(runs, 1:100, c(batches, "heuristic"))
stopifnot(!anyNA(esc))                                  # every player played all hundred
batches <- batches[order(-colSums(esc[, batches]))]     # most escapes first

# ---------------------------------------------------------------------------
heading("All 91 pairs of the fourteen batches (Holm across the 91)")
pairs <- do.call(rbind, lapply(seq_along(batches), function(i) {
  do.call(rbind, lapply(batches[-seq_len(i)], function(b) paired(esc, batches[i], b)))
}))
pairs$holm <- p.adjust(pairs$p, method = "holm")
pairs$group <- ifelse(pairs$a %in% top & pairs$b %in% top, "strong v strong",
               ifelse(pairs$a %in% top | pairs$b %in% top, "strong v weak", "weak v weak"))
say("Pairs: ", nrow(pairs), "; below 5% on their own: ", sum(pairs$p < 0.05),
    "; clear after Holm: ", sum(pairs$holm < 0.05))
print(aggregate(cbind(pairs = 1, clear_alone = p < 0.05, clear_after_holm = holm < 0.05) ~ group,
                data = pairs, FUN = sum), row.names = FALSE)

show <- function(d) print(data.frame(a = d$a, escapes_a = d$escapes_a, b = d$b, escapes_b = d$escapes_b,
                                     only_a = d$only_a, only_b = d$only_b,
                                     p = signif(d$p, 3), holm = signif(d$holm, 3)), row.names = FALSE)
say("")
say("Among the six strong batches (all 15 pairs):")
show(pairs[pairs$group == "strong v strong", ])
say("")
say("Strong against weak, the pairs that miss after Holm:")
show(pairs[pairs$group == "strong v weak" & pairs$holm >= 0.05, ])
say("")
say("Weak against weak, the pairs that clear after Holm:")
show(pairs[pairs$group == "weak v weak" & pairs$holm < 0.05, ])

# ---------------------------------------------------------------------------
heading("The heuristic against each batch (Holm across the 14)")
heur <- do.call(rbind, lapply(batches, function(b) paired(esc, "heuristic", b)))
heur$holm <- p.adjust(heur$p, method = "holm")
show(heur)
all105 <- p.adjust(c(pairs$p, heur$p), method = "holm")
say("Held to one family of all 105 instead: batch pairs clear ", sum(all105[seq_len(nrow(pairs))] < 0.05),
    ", heuristic pairs clear ", sum(all105[-seq_len(nrow(pairs))] < 0.05))

# ---------------------------------------------------------------------------
heading("The sentence: 41 escapes against 32")
s41 <- batches[colSums(esc[, batches]) == 41]
s32 <- c(batches[colSums(esc[, batches]) == 32], "heuristic")
for (b in s32) {
  d <- if (b == "heuristic") heur[heur$b == s41, ] else pairs[(pairs$a == s41 & pairs$b == b) | (pairs$a == b & pairs$b == s41), ]
  say(sprintf("  %s (41) against %s (32): %d and %d, p = %.3f, after Holm %.3f", s41, b,
              if (d$a == s41) d$only_a else d$only_b, if (d$a == s41) d$only_b else d$only_a, d$p, d$holm))
}
strong <- pairs[pairs$group == "strong v strong", ]
say("")
say("Does \"a hundred runs cannot rank the strong models against each other, or against my heuristic\" hold?")
say("  Strong pairs below 5% even before any correction: ", sum(strong$p < 0.05), " of 15 (smallest p ",
    signif(min(strong$p), 2), "); heuristic against a strong batch: ",
    sum(heur$p[heur$b %in% top] < 0.05), " of 6 (smallest p ", signif(min(heur$p[heur$b %in% top]), 2), ").")
