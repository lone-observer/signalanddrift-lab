# Part 2's numbers that come from the runs table alone, in the order the post
# gives them, each printed beside what the post says.
#
#   Rscript part2-runs.R [path/to/runs.csv]
#
# With no path it reads runs.csv where stats.R's data_dir_of finds it. Base R
# only.
#
# Numbers that need the turn records (the steps home, the catches, the lifts,
# the thing's room, a retreat's worth, the journal, the set-downs) are in
# part2-turns.R and setdown.R; the paired tests and their intervals in
# paired-tests.R and paired-intervals.R; the mixed model in mixed-model.R.
#
# Words used below:
#   the top three     Sol, Gemini and Sonnet, both conditions (six batches);
#   the smaller four  Qwen, DeepSeek, Haiku and Luna, both conditions (eight).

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
models$model <- sub(" [br]$", "", models$name)
batches  <- sort(unique(models$name))
top3     <- c("Sol", "Gemini", "Sonnet")
small4   <- c("Qwen", "DeepSeek", "Haiku", "Luna")
models$top <- models$model %in% top3
heur     <- runs[runs$name == "heuristic", ]
rand     <- runs[runs$name == "random", ]
n_esc    <- function(r) sum(r$escaped)
comma    <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

# ---------------------------------------------------------------------------
heading("Table 1: the Heart lifted, and escaped with")
for (m in c(top3, small4)) {
  b <- models[models$name == paste(m, "b"), ]; r <- models[models$name == paste(m, "r"), ]
  say(sprintf("  %-9s lifted %2d / %2d, escaped %2d / %2d", m, sum(b$heart), sum(r$heart), n_esc(b), n_esc(r)))
}
say(sprintf("  heuristic lifted %d, escaped %d; random play lifted %d, escaped %d",
    sum(heur$heart), n_esc(heur), sum(rand$heart), n_esc(rand)))
say("  (post: Sol 55/53 and 41/40 ... Luna 34/39 and 1/5; heuristic 46 and 32; random 6 and 0)")
esc <- escape_matrix(runs, 1:100, c("Sol b", "heuristic"))
p <- paired(esc, "Sol b", "heuristic")
say(sprintf("Sol's baseline against the heuristic: %d labyrinths only Sol escaped, %d only the heuristic, p = %.3f, about one time in %.0f",
    p$only_a, p$only_b, p$p, 1 / p$p))
say("  (post: 21 and 12 of 33, about one time in six)")

# ---------------------------------------------------------------------------
heading("Finding 1: finding the Heart, and getting home with it")
for (b in c("Sol b", "Gemini b", "Sonnet b")) {
  x <- models[models$name == b, ]
  say(sprintf("  %-8s escaped with %d of the %d Hearts it lifted", b, n_esc(x), sum(x$heart)))
}
say(sprintf("  heuristic: %d of %d (post: 41 of 55, 32 of 45, 30 of 39; the heuristic 32 of 46)", n_esc(heur), sum(heur$heart)))
for (b in c("Luna b", "Qwen b")) {
  x <- models[models$name == b & models$heart, ]
  say(sprintf("  %-8s %d runs with the Heart: %d caught, %d out of turns, %d escaped",
      b, nrow(x), sum(x$outcome == "caught"), sum(x$outcome == "outOfTurns"), n_esc(x)))
}
say("  (post: Luna's 34, 20 caught and 9 out of turns; Qwen's 42, 22 and 14)")
for (g in c(TRUE, FALSE)) {
  x <- models[models$top == g & models$heart, ]
  o <- table(factor(x$outcome, levels = c("escaped", "caught", "outOfTurns", "killed", "retreated", "invalid")))
  say(sprintf("  %s, both conditions: %d runs lifted the Heart; %s", ifelse(g, "The top three", "The smaller four"),
      nrow(x), paste(o, names(o), collapse = ", ")))
}
say("  (post: the smaller four lifted it in 225 runs and 118 were caught; the top three 281 and 69)")
x <- models[models$top, ]
say(sprintf("  The top three converted %d of their %d lifts (%s)", n_esc(x), sum(x$heart), pct(n_esc(x) / sum(x$heart))))

# ---------------------------------------------------------------------------
heading("Finding 2: reasoning, baseline against reasoning")
say("Escapes, and each model's two conditions labyrinth by labyrinth (exact McNemar, Holm across the seven):")
cond <- do.call(rbind, lapply(c(top3, small4), function(m) {
  e <- escape_matrix(runs, 1:100, paste(m, c("b", "r")))
  q <- paired(e, paste(m, "r"), paste(m, "b"))
  data.frame(model = m, b = sum(e[, 1]), r = sum(e[, 2]), only_r = q$only_a, only_b = q$only_b, p = q$p)
}))
cond$holm <- p.adjust(cond$p, method = "holm")
for (i in seq_len(nrow(cond))) {
  with(cond[i, ], say(sprintf("  %-9s %2d to %2d; only with reasoning %2d, only without %2d; p %.4f, Holm %.4f",
      model, b, r, only_r, only_b, p, holm)))
}
say("  (post: Qwen 4 to 14, DeepSeek 2 to 10, Luna 1 to 5; Qwen 12 and 2, about once in 77, and once in 11 after the correction)")
say("Hazards walked into, as a share of the chances (Part 1's measure), baseline to reasoning:")
for (m in c(top3, small4)) {
  r <- sapply(c("b", "r"), function(cn) {
    x <- models[models$name == paste(m, cn), ]
    sum(x$tell_ignored) / sum(x$tell_opportunities)
  })
  say(sprintf("  %-9s %s to %s", m, pct(r[1]), pct(r[2])))
}
say(sprintf("  heuristic %s (post: Qwen, DeepSeek and Luna from about half to 19%%-31%%; the top three 10%%-17%%; the heuristic 17%%)",
    pct(sum(heur$tell_ignored) / sum(heur$tell_opportunities))))
# The four smaller models as one group, counted by labyrinth: a labyrinth's
# runs share its dice, so the labyrinth is the unit. For each labyrinth, add
# up (escaped with reasoning) - (escaped without) over the group's models, and
# ask, with a sign test, whether reasoning comes out ahead more often than
# behind. Under no effect the two are equally likely.
by_lab <- function(ms) {
  d <- sapply(ms, function(m) {
    e <- escape_matrix(runs, 1:100, paste(m, c("b", "r")))
    as.integer(e[, 2]) - as.integer(e[, 1])
  })
  net <- rowSums(d)
  up <- sum(net > 0); down <- sum(net < 0)
  c(up = up, down = down, level = sum(net == 0), p = binom.test(up, up + down)$p.value)
}
for (g in list(small4, top3)) {
  s <- by_lab(g)
  say(sprintf("  %s together, by labyrinth: reasoning ahead on %d, behind on %d, level on %d; sign test p %.4f%s",
      ifelse(identical(g, small4), "The smaller four", "The top three"), s["up"], s["down"], s["level"], s["p"],
      ifelse(s["p"] < 0.5, sprintf(" (about once in %.0f)", 1 / s["p"]), "")))
}

# ---------------------------------------------------------------------------
heading("Finding 3: how fast the escapes were")
for (b in c("Sol b", "Gemini b", "Sonnet b")) {
  e <- models[models$name == b & models$escaped, ]
  h <- heur[heur$escaped, ]
  s <- intersect(e$seed, h$seed)
  d <- e$turns[match(s, e$seed)] - h$turns[match(s, h$seed)]
  say(sprintf("  %-8s and the heuristic both escaped %d seeds: %s sooner on %d, level on %d, slower on %d",
      b, length(s), b, sum(d < 0), sum(d == 0), sum(d > 0)))
}
say("  (post: Sol's baseline sooner on 13 of 20 and level on 5; Gemini's slower on 15 of 20; Sonnet's on 9 of 17)")
med <- sapply(batches, function(b) median(models$turns[models$name == b & models$escaped]))
say("Median escape turn: ", paste(sprintf("%s %.1f", names(med), med), collapse = ", "),
    sprintf("; heuristic %.1f", median(heur$turns[heur$escaped])))
say("  (post: Sol 19 in both conditions, the heuristic 19, Gemini 21.5 and 21, Sonnet 24.5 and 24)")
all_esc <- runs[runs$kind != "human" & runs$escaped, ]
fast <- all_esc[all_esc$turns == min(all_esc$turns), ]
say(sprintf("The shortest escape: %d turns, %s on seed %s (post: 9 turns, Sol's baseline on seed 79)",
    min(all_esc$turns), paste(fast$name, collapse = ", "), paste(fast$seed, collapse = ", ")))
x <- models[models$top, ]
say(sprintf("The top three: %d of %d escapes over by turn 30; of their %d runs still going after turn 30, %d escaped (post: 165 of 207; 42 of 298)",
    sum(x$escaped & x$turns <= 30), n_esc(x), sum(x$turns > 30), sum(x$escaped & x$turns > 30)))

# ---------------------------------------------------------------------------
heading("Finding 4 and Table 2: cost")
for (m in c("Sonnet", "Gemini", "Sol", "Qwen", "Luna", "Haiku", "DeepSeek")) {
  x <- models[models$model == m, ]
  say(sprintf("  %-9s $%6.2f for %2d escapes: $%.2f an escape", m, sum(x$cost_usd), n_esc(x), sum(x$cost_usd) / n_esc(x)))
}
say(sprintf("  all seven $%.2f for %d escapes: $%.2f an escape", sum(models$cost_usd), n_esc(models), sum(models$cost_usd) / n_esc(models)))
say("  (post: Sonnet $25.31 and $0.41 ... DeepSeek $1.11 and $0.09; all seven $68.02, 248, $0.27)")

heading("Finding 4 and Table 3: tokens")
models$tokens <- models$input_tokens + models$output_tokens
say("All fourteen batches: ", comma(sum(models$tokens)), " tokens (post: 305,167,457)")
share <- sapply(batches, function(b) { x <- models[models$name == b, ]; sum(x$input_tokens) / sum(x$tokens) })
say(sprintf("Input's share of a batch's tokens: %s to %s (post: 83%% to 99.97%%)", pct(min(share)), pct(max(share), 2)))
rho <- sapply(batches, function(b) { x <- models[models$name == b, ]
  suppressWarnings(cor(x$turns, x$tokens, method = "spearman")) })
say(sprintf("Turns against tokens, rank correlation within each batch: %.3f to %.3f (post: 0.95 to 0.99)", min(rho), max(rho)))
slope <- unname(coef(lm(log(input_tokens) ~ log(turns), data = models))[2])
say(sprintf("Twice the turns takes %.2f times the input (all model runs, log-log slope %.2f) (post: about 2.3)", 2^slope, slope))
s82 <- models[models$name == "Sol b" & models$seed == 82, ]
oot <- models[models$name == "Sol b" & models$outcome == "outOfTurns", ]
say(sprintf("Sol's baseline on seed 82: %s, %d turns, %s tokens; its %d runs out of turns, a median of %s (post: 88,091 over 18; seven, 290,631)",
    s82$outcome, s82$turns, comma(s82$tokens), nrow(oot), comma(median(oot$tokens))))
tpe <- sapply(c(top3, small4), function(m) { x <- models[models$model == m, ]; sum(x$tokens) / n_esc(x) })
say(sprintf("Tokens per escape, both conditions: Sol %s, DeepSeek %s, %.1f times as many (post: 400,000 and 3.2 million, eight times)",
    comma(round(tpe["Sol"])), comma(round(tpe["DeepSeek"])), tpe["DeepSeek"] / tpe["Sol"]))
say("Table 3, medians over each batch's 100 runs (R's median; the post rounds a half to the even neighbour):")
for (b in batches) {
  x <- models[models$name == b, ]
  say(sprintf("  %-10s %2d escaped; input %9s, output %7s, hidden reasoning %7s; input from cache %s; tokens per escape %s",
      b, n_esc(x), comma(median(x$input_tokens)), comma(median(x$output_tokens)), comma(median(x$reasoning_tokens)),
      pct(sum(x$cached_tokens) / sum(x$input_tokens)), comma(round(sum(x$tokens) / n_esc(x)))))
}
pe <- sapply(batches, function(b) { x <- models[models$name == b, ]; sum(x$tokens) / n_esc(x) })
say(sprintf("Tokens per escape, by batch: %s to %s, %.0f times apart (post: 380,053 and 17,812,619, 47 times)",
    comma(round(min(pe))), comma(round(max(pe))), max(pe) / min(pe)))
cache <- sapply(batches, function(b) { x <- models[models$name == b, ]; sum(x$cached_tokens) / sum(x$input_tokens) })
say(sprintf("Input from cache: %s to %s (post: 9%% to 94%%)", pct(min(cache)), pct(max(cache))))
grow <- sapply(c(top3, small4), function(m) {
  sum(models$output_tokens[models$name == paste(m, "r")]) / sum(models$output_tokens[models$name == paste(m, "b")])
})
say("Output, reasoning over baseline, batch totals: ", paste(sprintf("%s %.2f", names(grow), grow), collapse = ", "))

# ---------------------------------------------------------------------------
heading("Failures 1 and 2")
zero <- batches[sapply(batches, function(b) grepl(" r$", b) && sum(models$reasoning_tokens[models$name == b]) == 0)]
say("Reasoning batches reporting no hidden reasoning: ", paste(zero, collapse = ", "),
    sprintf("; their output grew %s to %s times, to two figures (post: five; 3.5 to 680)",
    signif(min(grow[sub(" r$", "", zero)]), 2), signif(max(grow[sub(" r$", "", zero)]), 2)))
bad <- table(models$name[models$outcome == "invalid"])
say("Runs lost to replies the harness couldn't use: ", paste(bad, names(bad), collapse = ", "),
    " (post: eleven of Qwen's reasoning runs, seven of Haiku's, one in each of DeepSeek's)")
