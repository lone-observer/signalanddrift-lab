# Part 1's numbers that come from the runs table, in the order the post gives
# them, each printed beside what the post says.
#
#   Rscript part1-runs.R [path/to/runs.csv]
#
# With no path it reads runs.csv where stats.R's data_dir_of finds it. Base R
# only.
#
# Numbers that need the turn records (the stench by turn 10, revisits, the
# hazards walked into, the coin, the gap between saying and doing, the stale
# journal lines) are not here: see README.md.

script_dir <- function() {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg) == 0) "." else dirname(normalizePath(sub("^--file=", "", arg)))
}
here <- script_dir()
source(file.path(here, "stats.R"))
args <- commandArgs(trailingOnly = TRUE)
path <- runs_path_of(here, args)
runs <- read_runs(path)

models   <- runs[runs$kind == "model", ]
batches  <- sort(unique(models$name))                        # the fourteen
model_of <- sub(" [br]$", "", batches)                       # "Sol b" -> "Sol"
top      <- c("Sol b", "Sol r", "Gemini b", "Gemini r", "Sonnet b", "Sonnet r")
smaller  <- setdiff(batches, top)
nonhuman <- c(batches, "heuristic", "random")                # the sixteen
per_batch <- function(f) sapply(batches, function(b) f(models[models$name == b, ]))

# ---------------------------------------------------------------------------
heading("Approach")
say("Model runs: ", nrow(models), " (post: 1,400)")
say("Model calls: ", format(sum(models$calls), big.mark = ","), " (post: 44,480)")
say("The bill: $", format(round(sum(models$cost_usd), 2), nsmall = 2), " (post: $68.02)")

# ---------------------------------------------------------------------------
heading("Table 2: the hundred labyrinths")
tab2 <- data.frame(batch = batches,
                   heart_lifted = per_batch(function(r) sum(r$heart)),
                   escaped = per_batch(function(r) sum(r$escaped)))
print(tab2[order(-tab2$escaped), ], row.names = FALSE)
heur <- runs[runs$name == "heuristic", ]
say("Heuristic: ", sum(heur$heart), " lifted, ", sum(heur$escaped), " escaped (post: 32).",
    " Random play: ", sum(runs$escaped[runs$name == "random"]), " escaped (post: never).")
k <- sum(models$escaped[models$name == "Sol b"])
w <- wilson(k, 100)
say("Sol's baseline, ", k, " of 100: its range runs from ", round(100 * w[1]), " to ",
    round(100 * w[2]), " (post: 32 to 51)")

# ---------------------------------------------------------------------------
heading("Tradeoff 4 and the statistics note: the margin at a 50% rate")
for (n in c(20, 25, 50, 100, 200, 400, 1000)) {
  say(sprintf("%5d runs: about %4.1f points either way", n, 100 * wilson_margin(n)))
}
say("(post: about 20, 13, 10, 7, 5 and 3 at 20, 50, 100, 200, 400 and 1,000 runs; near 20 at 25)")
w <- wilson(10, 20)
say("Ten escapes in twenty: ", pct(w[1], 1), " to ", pct(w[2], 1), " (post: 30% to 70%)")

# ---------------------------------------------------------------------------
heading("Table 1: seeds 1 to 20, seventeen players")
players20 <- c("human", nonhuman)
r20 <- runs[runs$seed %in% 1:20 & runs$name %in% players20, ]
tab1 <- data.frame(player = players20,
                   escaped = sapply(players20, function(p) sum(r20$escaped[r20$name == p])),
                   heart_lifted = sapply(players20, function(p) sum(r20$heart[r20$name == p])),
                   mean_turns = sapply(players20, function(p) round(mean(r20$turns[r20$name == p]), 1)))
print(tab1, row.names = FALSE)
say("(post: I escaped 10, Sol 10 and 9, the heuristic 6. The table's last column, hazards ",
    "walked into, needs the turn records.)")

# ---------------------------------------------------------------------------
heading("Finding 1: me against each of the sixteen, seeds 1 to 20")
esc20 <- escape_matrix(runs, 1:20, players20)
f1 <- do.call(rbind, lapply(nonhuman, function(p) paired(esc20, "human", p)))
f1$holm <- p.adjust(f1$p, method = "holm")
f1 <- f1[order(f1$p), ]
print(data.frame(player = f1$b, both = f1$both, only_me = f1$only_a, only_them = f1$only_b,
                 neither = f1$neither, p = signif(f1$p, 3), holm = signif(f1$holm, 3)),
      row.names = FALSE)
clear <- f1$b[f1$holm < 0.05]
say("Clear after Holm: ", length(clear), " of 16: ", paste(clear, collapse = ", "))
say("(post: six of the sixteen: Qwen's and DeepSeek's baselines, both Haiku batches, ",
    "Luna's baseline and random play; the other ten include every batch from Sol, Gemini and Sonnet)")
s <- f1[f1$b == "Sol b", ]
say("Sol's baseline and I: both ", s$both, ", only me ", s$only_a, ", only Sol ", s$only_b,
    " (post: four we both escaped, and six each)")

# ---------------------------------------------------------------------------
heading("Finding 2: were the labyrinths I lost harder?")
others16 <- rowSums(esc20[, nonhuman])
mine <- esc20[, "human"]
say("Of the other sixteen, on average ", round(mean(others16[!mine]), 1), " escaped a labyrinth I lost, and ",
    round(mean(others16[mine]), 1), " one I won (post: 2.4 and 2.8)")
nobody <- as.integer(names(others16)[others16 == 0])
say("Seeds none of the sixteen escaped: ", paste(nobody, collapse = ", "),
    "; of those I escaped: ", paste(nobody[mine[as.character(nobody)]], collapse = ", "),
    " (post: 6 and 14 beat all seventeen of us; 15 beat everyone but me)")

# ---------------------------------------------------------------------------
heading("Finding 3: how long a run lasts, and how it ends")
pop_sd <- function(x) sqrt(mean((x - mean(x))^2))   # as Table A2: the runs are the whole batch
len <- do.call(rbind, lapply(batches, function(b) {
  t <- models$turns[models$name == b]
  deaths <- models$turns[models$name == b & models$outcome %in% c("caught", "killed")]
  data.frame(batch = b, mean_turns = round(mean(t), 1), sd = round(pop_sd(t), 1),
             within_one_sd = pct(mean(abs(t - mean(t)) <= pop_sd(t))),
             median_death_turn = median(deaths))
}))
print(len, row.names = FALSE)
within <- sapply(batches, function(b) { t <- models$turns[models$name == b]; mean(abs(t - mean(t)) <= pop_sd(t)) })
say("Means ", min(len$mean_turns), " to ", max(len$mean_turns), " (post: 27 to 32); spread ",
    min(len$sd), " to ", max(len$sd), " (post: 11 to 15)")
say("Within one spread of the mean: ", pct(min(within)), " to ", pct(max(within)), ", under half in ",
    sum(within < 0.5), " of 14 (post: about half)")
inband <- len$median_death_turn >= 20 & len$median_death_turn <= 25
say("Half the deaths by a turn between 20 and 25 in ", sum(inband), " of 14; the others: ",
    paste(len$batch[!inband], len$median_death_turn[!inband], collapse = ", "),
    " (post: twelve of fourteen, Haiku's baseline 18 and Gemini's 29)")

say("")
say("Table 3, runs that ended before the Heart was lifted, of each batch's 100:")
no_heart <- models[!models$heart, ]
for (row in list(list("Caught or killed", c("caught", "killed")),
                 list("Retreated", "retreated"),
                 list("Out of turns", "outOfTurns"))) {
  v <- sapply(batches, function(b) sum(no_heart$name == b & no_heart$outcome %in% row[[2]]))
  say(sprintf("  %-17s fewest %2d (%s), most %2d (%s)", row[[1]], min(v), names(v)[which.min(v)],
              max(v), names(v)[which.max(v)]))
}
say("  (post: 15 Sonnet r and 41 Luna b; 4 Luna b and 38 Haiku b; 7 Sol b and 33 Haiku r)")

ended <- function(b, outs, heart = NA) {
  r <- models[models$name == b & models$outcome %in% outs, ]
  if (!is.na(heart)) r <- r[r$heart == heart, ]
  r
}
say("Luna's baseline caught or killed ", nrow(ended("Luna b", c("caught", "killed"))), " times, Sol's ",
    nrow(ended("Sol b", c("caught", "killed"))), "; before lifting the Heart: ",
    nrow(ended("Luna b", c("caught", "killed"), FALSE)), " (post: 64, 34, 41)")
hr <- ended("Haiku b", "retreated", FALSE)
others_retreats <- sapply(setdiff(batches, "Haiku b"), function(b) nrow(ended(b, "retreated")))
say("Haiku's baseline retreated without the Heart ", nrow(hr), " times, half by turn ", median(hr$turns),
    "; most retreats by any other batch: ", max(others_retreats), " (post: 38, 18, 22)")
say("Out of turns: Sonnet b ", nrow(ended("Sonnet b", "outOfTurns")), ", Sol b ", nrow(ended("Sol b", "outOfTurns")),
    ", Gemini b ", nrow(ended("Gemini b", "outOfTurns")), "; Sonnet b without the Heart ",
    nrow(ended("Sonnet b", "outOfTurns", FALSE)), " (post: 30, 7, 20, and 29 of the 30)")

# ---------------------------------------------------------------------------
heading("Finding 4: fighting, taming and sending")
ff <- data.frame(batch = batches, tames = per_batch(function(r) sum(r$tame)),
                 fights = per_batch(function(r) sum(r$fight)), sends = per_batch(function(r) sum(r$send)))
print(ff, row.names = FALSE)
reasoning <- batches[grepl(" r$", batches)]
say("Tames ", min(ff$tames), " to ", max(ff$tames), ", fights ", min(ff$fights), " to ", max(ff$fights),
    " (post: 34 to 83, 0 to 22); reasoning batches that never fought: ",
    sum(ff$fights[ff$batch %in% reasoning] == 0), " of 7 (post: four)")
say("Sends: the top three ", min(ff$sends[ff$batch %in% top]), " to ", max(ff$sends[ff$batch %in% top]),
    " a batch, the four smaller ", min(ff$sends[ff$batch %in% smaller]), " to ", max(ff$sends[ff$batch %in% smaller]),
    " (post: 0 to 5, 5 to 16); in all, ", sum(ff$sends[ff$batch %in% top]), " in 600 runs against ",
    sum(ff$sends[ff$batch %in% smaller]), " in 800")

# ---------------------------------------------------------------------------
heading("Finding 6: the strong models are beaten by the same labyrinths")
esc100 <- escape_matrix(runs, 1:100, nonhuman)
by_model <- sapply(unique(model_of), function(m) rowSums(esc100[, batches[model_of == m], drop = FALSE]) > 0)
n_models <- rowSums(by_model)
say("Seeds no model escaped in either condition: ", sum(n_models == 0), " (post: 30); one model: ",
    sum(n_models == 1), " (19); five or more: ", sum(n_models >= 5), " (4)")

say("")
say("Concordance on the hundred (the batch's own model left out of the others):")
for (p in c(top, "heuristic")) {
  h <- rowSums(esc100[, others_of(p, nonhuman), drop = FALSE])
  r <- boot_range(esc100[, p], h)
  say(sprintf("  %-9s %.2f (%.2f to %.2f)", p, concordance(esc100[, p], h), r[1], r[2]))
}
say("  (post: Sol, Gemini and Sonnet 0.80 to 0.87, each good to about 0.1; the heuristic 0.73, 0.63 to 0.83)")
h20 <- rowSums(esc20[, nonhuman])
r <- boot_range(esc20[, "human"], h20)
say(sprintf("Mine on the twenty: %.2f (%.2f to %.2f) (post: 0.56, 0.28 to 0.81)",
            concordance(esc20[, "human"], h20), r[1], r[2]))

say("")
say("Self-consistency, each model's two runs of a labyrinth:")
for (m in unique(model_of)) {
  b <- models[models$name == paste(m, "b"), ]; b <- b[order(b$seed), ]
  r <- models[models$name == paste(m, "r"), ]; r <- r[order(r$seed), ]
  say(sprintf("  %-8s identical games %2d, same ending %2d", m, sum(b$log_sha1 == r$log_sha1),
              sum(b$outcome == r$outcome)))
}
say("  (post: Sol 20 and Gemini 9 identical, no other model once; endings 64 and 57, the other five 31 to 43)")

say("")
hard <- as.integer(names(n_models)[n_models == 0])
tr <- models[models$name %in% top, ]
on_hard <- tr$seed %in% hard
lifted_hard <- tr[on_hard & tr$heart, ]
say("The thirty: the top three lifted the Heart in ", sum(tr$heart[on_hard]), " of ", sum(on_hard),
    " runs, against ", sum(tr$heart[!on_hard]), " of ", sum(!on_hard), " on the rest; caught ",
    sum(lifted_hard$outcome == "caught"), " of those ", nrow(lifted_hard),
    " (post: 35 of 180, 246 of 420, 34 of 35)")
say("The heuristic escaped ", sum(esc100[as.character(hard), "heuristic"]), " of the ", length(hard), " (post: 3 of 30)")

# ---------------------------------------------------------------------------
heading("For Part 2: did reasoning change the escapes? (exact McNemar, Holm over 7)")
rs <- do.call(rbind, lapply(unique(model_of), function(m) paired(esc100, paste(m, "b"), paste(m, "r"))))
rs$holm <- p.adjust(rs$p, method = "holm")
print(data.frame(model = sub(" b$", "", rs$a), baseline = rs$escapes_a, reasoning = rs$escapes_b,
                 only_baseline = rs$only_a, only_reasoning = rs$only_b,
                 p = signif(rs$p, 3), holm = signif(rs$holm, 3)), row.names = FALSE)
say("(Part 2: Qwen's p = 0.013 on its own and 0.09 corrected)")
