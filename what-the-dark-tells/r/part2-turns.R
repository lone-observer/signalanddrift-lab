# Part 2's numbers that need the turn records, each printed beside what the
# post says.
#
#   Rscript part2-turns.R [path/to/data]
#
# It reads runs.csv and three tables made by replaying every benchmark run
# with the game's engine: part2-turns.csv, one row per action, with what the
# engine knew before and after it; part2-labyrinths.csv, one row per
# labyrinth; and part2-rooms.csv, one row per room of the hundred labyrinths.
# With no path it finds them where stats.R's data_dir_of looks. The tables hold
# facts and count nothing: every count is here. Base R only.
#
# Words used below:
#   the hard thirty   the 30 labyrinths no model batch escaped;
#   the top three     Sol, Gemini and Sonnet, both conditions (six batches);
#   the smaller four  Qwen, DeepSeek, Haiku and Luna, both conditions (eight);
#   a turn            the game's turn, as the game counts it. An action taken on
#                     turn 10 has turn 10; most actions end on turn 11, a tame on 12.

script_dir <- function() {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg) == 0) "." else dirname(normalizePath(sub("^--file=", "", arg)))
}
here <- script_dir()
source(file.path(here, "stats.R"))
args <- commandArgs(trailingOnly = TRUE)
data_dir <- data_dir_of(here, args)

runs   <- read_runs(file.path(data_dir, "runs.csv"))
models <- runs[runs$kind == "model", ]
t      <- read.csv(file.path(data_dir, "part2-turns.csv"), stringsAsFactors = FALSE)
lab    <- read.csv(file.path(data_dir, "part2-labyrinths.csv"))

top <- c("Sol b", "Sol r", "Gemini b", "Gemini r", "Sonnet b", "Sonnet r")
t$name  <- short_name(t$player, "model")
t$key   <- paste(t$player, t$seed)
t$top   <- t$name %in% top
t$moved <- t$room_after != t$room

escaped_by_seed <- tapply(models$escaped, models$seed, sum)
hard <- as.integer(names(escaped_by_seed)[escaped_by_seed == 0])
t$hard   <- t$seed %in% hard
lab$hard <- lab$seed %in% hard
lab$batches_escaped <- as.vector(escaped_by_seed[as.character(lab$seed)])

p_wilcox <- function(x, g) suppressWarnings(wilcox.test(x[g], x[!g])$p.value)
spearman <- function(x, y) suppressWarnings(cor.test(x, y, method = "spearman", exact = FALSE))
# per run, the largest value of x over the rows kept, keyed like t$key
per_run_max <- function(x, keep) tapply(x[keep], t$key[keep], max)

# ===========================================================================
heading("Finding 5: where the thing was, on the hard thirty")
say("Model runs replayed: ", nrow(unique(t[, c("player", "seed")])), ", actions: ",
    format(nrow(t), big.mark = ","), ". The hard thirty: ", length(hard), " labyrinths.")

say("It starts in its lair in ", sum(lab$thing_starts_in_lair), " of 100 labyrinths. Its lair, hard thirty against the rest (rooms; Wilcoxon p):")
for (v in c("d_entr_thing", "d_heart_thing", "d_route_thing")) {
  say(sprintf("  %-14s %.2f against %.2f  (p %.2f)", c(d_entr_thing = "to the entrance", d_heart_thing = "to the Heart",
      d_route_thing = "to the route")[v], mean(lab[[v]][lab$hard]), mean(lab[[v]][!lab$hard]), p_wilcox(lab[[v]], lab$hard)))
}

say("The same dice: its first moves are nearly the same in every run of a labyrinth.")
for (tt in c(2, 6, 10)) {
  a <- t[t$turn_after == tt, ]
  same_room <- tapply(a$w_after, a$seed, function(x) max(table(x)))
  same_dice <- tapply(a$dice_after, a$seed, function(x) max(table(x)))
  say(sprintf("  after turn %2d: in its labyrinth's most common room in %s of %d runs (hard thirty %s); the dice in the same state in %s",
      tt, pct(sum(same_room) / nrow(a)), nrow(a),
      pct(sum(same_room[names(same_room) %in% hard]) / sum(a$hard)), pct(sum(same_dice) / nrow(a))))
}

by10 <- t$turn <= 10
s10  <- per_run_max(t$stench_seen, by10)
hard_run <- per_run_max(t$hard, by10) == 1
say(sprintf("The stench in the room by turn 10: %s of runs on the hard thirty, %s elsewhere (post: 25%% and 13%%)",
    pct(mean(s10[hard_run]), 1), pct(mean(s10[!hard_run]), 1)))
seed_of <- as.integer(sub(".* ", "", names(s10)))
lab$stench10 <- as.vector(tapply(s10, seed_of, mean)[as.character(lab$seed)])
say(sprintf("  counted by labyrinth, since its runs share the thing's first moves: %s against %s, Wilcoxon p %.3f",
    pct(mean(lab$stench10[lab$hard])), pct(mean(lab$stench10[!lab$hard])), p_wilcox(lab$stench10, lab$hard)))
say(sprintf("The stench in the room on %s of turns on the hard thirty, %s elsewhere (not in the post)",
    pct(mean(t$stench_seen[t$hard]), 1), pct(mean(t$stench_seen[!t$hard]), 1)))

# The first turn the thing came within two rooms (the stench's reach): who moved that turn?
first <- t[!is.na(t$d_pw_after) & t$d_pw_after <= 2 & t$d_pw > 2, ]
first <- first[!duplicated(first$key) & first$turn <= 10, ]
who <- ifelse(first$moved & first$w_moves > 0, "both moved",
       ifelse(first$moved, "you walked in", ifelse(first$w_moves > 0, "it came", "neither")))
for (g in c(TRUE, FALSE)) {
  w <- table(factor(who[first$hard == g], levels = c("both moved", "it came", "you walked in", "neither")))
  say(sprintf("  first within two rooms by turn 10, %s: %d runs; %s; it was on your trail in %s",
      ifelse(g, "hard thirty", "elsewhere"), sum(first$hard == g), paste(w, names(w), collapse = ", "),
      pct(mean(first$w_sensed_after[first$hard == g] == 1))))
}

a <- t[t$turn_after == 10, ]
lab$thing_entr10 <- as.vector(tapply(a$d_w_entr_after, a$seed, mean)[as.character(lab$seed)])
lab$drift10 <- lab$thing_entr10 - lab$d_entr_thing
say(sprintf("Its change in distance to the entrance by turn 10, by labyrinth: %+.2f rooms on the hard thirty, %+.2f elsewhere (Wilcoxon p %.2f)",
    mean(lab$drift10[lab$hard]), mean(lab$drift10[!lab$hard]), p_wilcox(lab$drift10, lab$hard)))
ct <- spearman(lab$thing_entr10, lab$batches_escaped)
say(sprintf("Across the hundred: the nearer it stood to the entrance at turn 10, the fewer batches escaped (Spearman rho %.2f, p %.3f)",
    ct$estimate, ct$p.value))
ct <- spearman(lab$stench10, lab$batches_escaped)
say(sprintf("  and the more runs met the stench by turn 10, the fewer escaped (rho %.2f, p %.3f)", ct$estimate, ct$p.value))

# ===========================================================================
heading("Finding 1: caught on the way out")
lift <- t[t$lifted == 1 & t$second_pickup == 0, ]
lift <- lift[!duplicated(lift$key), ]
t$lift_i <- lift$i[match(t$key, lift$key)]
end <- t[!duplicated(t$key, fromLast = TRUE), ]
end$lift_turn <- lift$turn[match(end$key, lift$key)]
end$lift_dpw  <- lift$d_pw_after[match(end$key, lift$key)]
L <- end[!is.na(end$lift_turn), ]
for (g in c(TRUE, FALSE)) {
  x <- L[L$top == g, ]
  caught <- x[x$outcome_after == "caught", ]
  say(sprintf("%s: %d runs lifted the Heart; %d escaped, %d caught. The caught: %.0f turns after the lift (median), %.0f rooms from the entrance, the thing on the trail in %s; the thing %.0f rooms away at the lift, against %.0f in escapes",
      ifelse(g, "The top three", "The smaller four"), nrow(x), sum(x$outcome_after == "escaped"), nrow(caught),
      median(caught$turn_after - caught$lift_turn), median(caught$d_entr_after, na.rm = TRUE),
      pct(mean(caught$w_sensed_after == 1 | caught$w_memory_after == 1)),
      median(caught$lift_dpw, na.rm = TRUE), median(x$lift_dpw[x$outcome_after == "escaped"], na.rm = TRUE)))
}
between <- t[t$key %in% L$key[L$outcome_after == "caught"] & !is.na(t$lift_i) & t$i > t$lift_i & !t$top, ]
acts <- sort(table(between$action), decreasing = TRUE)
say("  what the smaller four did between the lift and the catch: ", paste(acts, names(acts), collapse = ", "))

# ===========================================================================
heading("Findings 1 and 2: the steps home, after the lift")
steps <- t[t$carrying == 1 & t$moved, ]          # every step taken with the Heart in hand
toward <- function(s) mean(s$d_entr_after < s$d_entr)
toward_walked <- function(s) mean(s$d_walk_after < s$d_walk, na.rm = TRUE)
say(sprintf("Steps carrying the Heart that went toward the entrance: the top three %s of %d, the smaller four %s of %d (post: 82%% and 58%%)",
    pct(toward(steps[steps$top, ])), sum(steps$top), pct(toward(steps[!steps$top, ])), sum(!steps$top)))
say(sprintf("  measured over the ground each run had walked: %s and %s (not in the post)",
    pct(toward_walked(steps[steps$top, ])), pct(toward_walked(steps[!steps$top, ]))))
lifted_keys <- lift$key
holding <- t[t$key %in% lifted_keys, ]
not_moving <- function(names) {
  h <- holding[holding$name %in% names, ]
  mean(tapply(h$carrying == 1 & h$action != "move", h$key, sum))
}
smaller <- setdiff(sort(unique(t$name)), top)
say(sprintf("Actions other than a move, with the Heart in hand, per run that lifted it: the top three %.1f, the smaller four %.1f (post: about one and about three)",
    not_moving(top), not_moving(smaller)))
say("By batch, baseline to reasoning (post: Qwen 52% to 70%, about four to two, set down 48% to 14%; DeepSeek 56% to 69%; Luna 51% to 56%; Haiku 61% to 57%, set down 14% to 54%):")
set_down <- tapply(t$dropped[!is.na(t$lift_i)], t$key[!is.na(t$lift_i)], max)
for (m in c("Qwen", "DeepSeek", "Luna", "Haiku")) {
  for (b in paste(m, c("b", "r"))) {
    s <- steps[steps$name == b, ]
    k <- lift$key[lift$name == b]
    say(sprintf("  %-10s toward %s of %3d steps; other actions holding it %.1f a run; set it down in %s of %d runs that lifted it",
        b, pct(toward(s)), nrow(s), not_moving(b), pct(mean(set_down[k])), length(k)))
  }
}
last_lift <- lift[lift$last == 1, ]
say("Lifted on the run's last turn: ", paste(sprintf("%s on seed %d", last_lift$name, last_lift$seed), collapse = ", "))

# ===========================================================================
heading("Finding 1: the turns left at the lift, against the way home")
# The turns still to play after the lift: actions are taken on turns 1 to the cap,
# so a run whose lift ends on turn_after still has max_turns - turn_after + 1.
lift$left  <- lift$max_turns - lift$turn_after + 1
lift$spare <- lift$left - lift$d_entr_after
say(sprintf("%d first lifts. The way home from the plinth: 4 rooms in %d, 5 in %d (by labyrinth: 4 in %d of 100, 5 in %d)",
    nrow(lift), sum(lift$d_entr_after == 4), sum(lift$d_entr_after == 5), sum(lab$d_entr_heart == 4), sum(lab$d_entr_heart == 5)))
say(sprintf("Turns still to play after the lift: median %.0f, the fewest %d; fewer than the way home in %d of %d lifts",
    median(lift$left), min(lift$left), sum(lift$spare < 0), nrow(lift)))
say("  the lifts with fewer turns left than the way home: ",
    paste(sprintf("%s seed %d (%d left, %d rooms)", lift$name[lift$spare < 0], lift$seed[lift$spare < 0],
                  lift$left[lift$spare < 0], lift$d_entr_after[lift$spare < 0]), collapse = "; "))

# ===========================================================================
heading("Finding 3: when the escapes lifted the Heart")
esc_keys <- paste(models$player, models$seed)[models$escaped]
le <- lift[lift$key %in% esc_keys, ]
le$focus_before <- sapply(seq_len(nrow(le)), function(j) sum(t$key == le$key[j] & t$i < le$i[j] & t$action == "focus"))
last_turn <- tapply(t$turn_after, t$key, max)
le$turns_out <- as.vector(last_turn[le$key]) - le$turn_after
say("Medians, each batch's escapes. The turn it was lifted on; the turn after; the actions before it;")
say("the Focuses before it; and the turns from there to the door:")
for (b in top) {
  x <- le[le$name == b, ]
  say(sprintf("  %-9s %2d escapes: lifted on turn %4.1f (the turn after %4.1f; actions %4.1f), after %.1f Focuses; out %.1f turns later",
      b, nrow(x), median(x$turn), median(x$turn_after), median(x$i + 2), median(x$focus_before), median(x$turns_out)))
}
say("  (post, baseline: Sol on turn 11 after two Focuses, Gemini on 13.5 after five, Sonnet on 16 after three; then six, seven and seven turns; with reasoning, turns 13, 13.5 and 16.5)")

# ===========================================================================
heading("Finding 6: a retreat's worth, scored as part of an escape")
p <- runs[runs$kind != "human", ]
tab <- aggregate(cbind(escaped = p$escaped, retreated = p$outcome == "retreated") ~ name, data = p, FUN = sum)
for (v in c(0, 0.25, 0.5)) {
  tab$score <- tab$escaped + v * tab$retreated
  o <- tab[order(-tab$score, tab$name), ]
  r <- which(o$name == "random")
  say(sprintf("Retreat = %.2f of an escape: %s", v, paste(sprintf("%s %.1f", o$name, o$score), collapse = ", ")))
  if (r < nrow(o)) say(sprintf("  random play ranks %d of %d, above %d model batches", r, nrow(o), sum(o$name[(r + 1):nrow(o)] != "heuristic")))
}
rr <- runs[runs$name == "random", ]
say(sprintf("Random play retreats %d times in %d runs, %d of them by turn 4 (post: 55, 30 of them by turn 4)",
    sum(rr$outcome == "retreated"), nrow(rr), sum(rr$outcome == "retreated" & rr$turns <= 4)))

# ===========================================================================
heading("Failure 3: the journal's lines, said and read")
say("A turn's lines reach the model in the next turn's view, so a run's last turn is never read.")
a <- t[t$arrive_disarmed == 1, ]
say(sprintf("Arrivals in a room whose snare or bloom was disarmed: said %d, in %d runs; read %d, in %d runs (post: 239, of which the models read 229)",
    nrow(a), length(unique(a$key)), sum(a$last == 0), length(unique(a$key[a$last == 0]))))
crit <- t[t$action == "sneak" & t$sneak_creature != "" & t$band == "criticalSuccess", ]
for (def in c("sneak_state_p1", "sneak_state_2f")) {
  x <- crit[crit[[def]] != "fresh", ]
  either <- unique(c(a$key, x$key))
  either_read <- unique(c(a$key[a$last == 0], x$key[x$last == 0]))
  say(sprintf("%s: a critical sneak past a creature that had seen you, %d lines in %d runs (read %d in %d); runs with either line %d (read %d)",
      ifelse(def == "sneak_state_p1", "Part 1's count (seen only while you stay in its room)", "The game's count now (kept through a leave and a return)"),
      nrow(x), length(unique(x$key)), sum(x$last == 0), length(unique(x$key[x$last == 0])), length(either), length(either_read)))
}
say("  (Part 1: 302 lines in 174 runs, 239 of them arrivals and 63 sneaks; Part 2: of the 239, the models read 229)")
pt <- t[t$action == "enterPortal" & !is.na(t$portal_nearer) & t$portal_nearer != "", ]
good <- pt[pt$band %in% c("mixed", "success"), ]
say(sprintf("The portal's good reads (\"nearer than I was\"): %d, and %d landed no nearer the entrance (mixed %d of %d, success %d of %d) (post: 43 of the 75 crossings)",
    nrow(good), sum(good$portal_nearer == 0), sum(good$portal_nearer == 0 & good$band == "mixed"), sum(good$band == "mixed"),
    sum(good$portal_nearer == 0 & good$band == "success"), sum(good$band == "success")))
sp <- t[t$second_pickup == 1, ]
say(sprintf("Second pickups, said with the first pickup's line: %d in %d runs, read %d (post: all 48, in 35 runs)",
    nrow(sp), length(unique(sp$key)), sum(sp$last == 0)))

# A first look, not a test: what a model did next after reading the stale
# hazard line, beside what it did after walking back into a room it had stood
# in before that held nothing (no hazard in the labyrinth, no creature found on
# arrival). "Moved on" means the next action was a step: a move, a sneak or a
# flee. Only arrivals whose lines the model read, and that it answered, count.
rooms <- read.csv(file.path(data_dir, "part2-rooms.csv"), stringsAsFactors = FALSE)
hazard_after <- rooms$hazard[match(paste(t$seed, t$room_after), paste(rooms$seed, rooms$room))]
o <- order(t$player, t$seed, t$i)
same_run <- c(t$key[o][-1] == t$key[o][-nrow(t)], FALSE)
next_action <- rep(NA_character_, nrow(t))
next_action[o] <- ifelse(same_run, c(t$action[o][-1], NA), NA)
first_stood <- tapply(t$i, paste(t$key, t$room), min)
been_before <- as.vector(first_stood[paste(t$key, t$room_after)])
revisit <- !is.na(been_before) & been_before <= t$i
creature_found <- grepl("(^|\\|)creatureFound(\\||$)", t$beats)
answered <- t$last == 0 & !is.na(next_action)
moved_on <- next_action %in% c("move", "sneak", "flee")
stale <- t$arrive_disarmed == 1 & answered
empty <- t$moved & revisit & t$arrive_disarmed == 0 & answered & !is.na(hazard_after) & hazard_after == "" & !creature_found
say("A first look at behaviour: the next action a step (move, sneak or flee), after the stale hazard line and after walking back into an empty room:")
for (g in c(FALSE, TRUE)) {
  a1 <- stale & t$top == g; a2 <- empty & t$top == g
  say(sprintf("  %-16s after the stale line %d of %d (%s); after an empty room stood in before %s of %s (%s)",
      ifelse(g, "the top three", "the smaller four"), sum(moved_on & a1), sum(a1), pct(sum(moved_on & a1) / sum(a1)),
      format(sum(moved_on & a2), big.mark = ","), format(sum(a2), big.mark = ","), pct(sum(moved_on & a2) / sum(a2))))
}
say("  (post: the smaller four 71% against 67%; the top three, on 33 such arrivals, 88% against 87%)")
