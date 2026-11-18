# A second opinion on the paired tests: one model of the whole table, a
# logistic regression of escaping on the batch, with the labyrinth as a random
# effect,
#
#   escaped ~ 0 + batch + (1 | labyrinth)
#
# fitted to the fourteen batches on the hundred labyrinths they all played.
#
#   Rscript mixed-model.R [path/to/runs.csv]
#
# Needs the lme4 package (run here with lme4 2.0.6 on R 4.5). Takes a few
# minutes: the pairwise tests refit the model once per pair. It also writes
# p2-mixed-labyrinths.csv, p2-mixed-batches.csv and p2-mixed-pairs.csv to the
# folder given as a second argument (in the game's repository, ../data/out).
#
# WHAT IT ADDS to paired-intervals.R:
#   - How much the labyrinths differ: the standard deviation of the labyrinth
#     effect on the log-odds scale, with a profile-likelihood 95% interval.
#     Runs of one labyrinth share its layout and, until the players' choices
#     pull them apart, its dice, so the effect is the labyrinth as dealt, not
#     its layout alone.
#   - Each batch's chance of escaping a typical labyrinth (one whose effect is
#     zero), and its chance averaged over labyrinths like these hundred.
#   - A second opinion on the 91 pairwise calls: a likelihood-ratio test of
#     "these two batches have the same coefficient", Holm across the 91, set
#     beside the exact McNemar calls.
#
# WHAT IT CANNOT DO is reorder the batches. Every batch played the same
# hundred labyrinths, so each estimate depends on its batch's escape count
# alone and rises with it: equal counts get equal estimates. The ranking is
# the escape counts' ranking, whatever the model.
#
# Left out: the heuristic and random play, which are not batches (and random
# never escaped, which would send its coefficient to minus infinity), and the
# human, who played twenty labyrinths, not a hundred.
#
# Fitted by maximum likelihood with 25-point adaptive Gauss-Hermite
# quadrature (nAGQ = 25). The script also fits lme4's default Laplace
# approximation and prints both, as a check.

script_dir <- function() {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg) == 0) "." else dirname(normalizePath(sub("^--file=", "", arg)))
}
here <- script_dir()
source(file.path(here, "stats.R"))
suppressMessages(library(lme4))
args <- commandArgs(trailingOnly = TRUE)
path <- runs_path_of(here, args)
runs <- read_runs(path)

d <- runs[runs$kind == "model", ]
stopifnot(nrow(d) == 1400, all(table(d$name) == 100), all(table(d$seed) == 14))
escapes <- tapply(d$escaped, d$name, sum)
batches <- names(escapes)[order(-escapes, names(escapes))]  # most escapes first, as paired-intervals.R
d$batch <- factor(d$name, levels = batches)
d$labyrinth <- factor(d$seed)

fit <- function(data, nAGQ = 25)
  glmer(escaped ~ 0 + batch + (1 | labyrinth), data = data, family = binomial, nAGQ = nAGQ,
        control = glmerControl(optimizer = "bobyqa"))

m <- fit(d)
stopifnot(!isSingular(m), length(m@optinfo$conv$lme4$messages) == 0)
laplace <- fit(d, nAGQ = 1)

sd_lab <- attr(VarCorr(m)$labyrinth, "stddev")[[1]]
beta   <- fixef(m)
names(beta) <- sub("^batch", "", names(beta))
se     <- sqrt(diag(vcov(m)))

# ---------------------------------------------------------------------------
heading("How much the labyrinths differ")
prof <- confint(m, parm = "theta_", method = "profile")[1, ]
icc  <- sd_lab^2 / (sd_lab^2 + pi^2 / 3)
plain <- glm(escaped ~ 0 + batch, data = d, family = binomial)
lrt_lab <- 2 * (as.numeric(logLik(m)) - as.numeric(logLik(plain)))
say(sprintf("Standard deviation of the labyrinth effect, log-odds: %.2f (95%% profile interval %.2f to %.2f)",
            sd_lab, prof[[1]], prof[[2]]))
say(sprintf("Laplace approximation instead of quadrature: %.2f", attr(VarCorr(laplace)$labyrinth, "stddev")[[1]]))
say(sprintf("Share of the variation that is the labyrinth (latent scale): %s", pct(icc)))
say(sprintf("Against a model with no labyrinth effect: likelihood ratio %.1f, p = %.1e (halved: the null is on the boundary)",
            lrt_lab, 0.5 * pchisq(lrt_lab, 1, lower.tail = FALSE)))
top <- batches[1]
say(sprintf("In chances: %s escapes a typical labyrinth %s of the time; one a standard deviation easier %s,",
            top, pct(plogis(beta[[top]])), pct(plogis(beta[[top]] + sd_lab))))
say(sprintf("and one a standard deviation harder %s.", pct(plogis(beta[[top]] - sd_lab))))

# ---------------------------------------------------------------------------
heading("Each batch's chance of escaping")
averaged <- sapply(beta, function(b)
  integrate(function(z) plogis(b + sd_lab * z) * dnorm(z), -Inf, Inf)$value)
bt <- data.frame(batch = batches, labyrinths = 100, escapes = as.vector(escapes[batches]),
                 logit = beta[batches], se = se[paste0("batch", batches)],
                 typical = plogis(beta[batches]),
                 typical_lower = plogis(beta[batches] - qnorm(0.975) * se[paste0("batch", batches)]),
                 typical_upper = plogis(beta[batches] + qnorm(0.975) * se[paste0("batch", batches)]),
                 averaged = averaged[batches], laplace_logit = fixef(laplace)[paste0("batch", batches)])
print(data.frame(batch = bt$batch, escapes = bt$escapes, logit = sprintf("%.2f", bt$logit),
                 se = sprintf("%.2f", bt$se),
                 typical = sprintf("%s (%s to %s)", pct(bt$typical, 1), pct(bt$typical_lower, 1), pct(bt$typical_upper, 1)),
                 averaged = pct(bt$averaged, 1)), row.names = FALSE)
say("\n'typical' is the chance on a labyrinth whose effect is zero, with a Wald 95% interval;")
say("'averaged' is the chance averaged over labyrinths drawn like these, which should sit near escapes / 100.")
say("Largest gap between 'averaged' and escapes / 100: ",
    sprintf("%.1f points", 100 * max(abs(bt$averaged - bt$escapes / 100))))

# ---------------------------------------------------------------------------
heading("The 91 pairs again: likelihood-ratio tests beside the exact McNemar calls")
pairs <- t(combn(batches, 2))
ll_full <- as.numeric(logLik(m))
cores <- if (.Platform$OS.type == "windows") 1 else max(1, min(4, parallel::detectCores()))
lrt <- unlist(parallel::mclapply(seq_len(nrow(pairs)), function(i) {
  dd <- d
  lv <- levels(dd$batch)
  lv[lv == pairs[i, 2]] <- pairs[i, 1]  # merge B into A: one coefficient for both
  levels(dd$batch) <- lv
  max(0, 2 * (ll_full - as.numeric(logLik(fit(dd)))))
}, mc.cores = cores))
esc <- escape_matrix(runs, 1:100, batches)
exact <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) paired(esc, pairs[i, 1], pairs[i, 2])))
pt <- data.frame(a = pairs[, 1], b = pairs[, 2], only_a = exact$only_a, only_b = exact$only_b,
                 logodds_diff = beta[pairs[, 1]] - beta[pairs[, 2]],
                 lrt = lrt, p_lrt = pchisq(lrt, 1, lower.tail = FALSE), p_exact = exact$p)
pt$odds_ratio <- exp(pt$logodds_diff)
pt$holm_lrt   <- p.adjust(pt$p_lrt, method = "holm")
pt$holm_exact <- p.adjust(pt$p_exact, method = "holm")
pt$clear_lrt   <- pt$holm_lrt < 0.05
pt$clear_exact <- pt$holm_exact < 0.05
say(sprintf("Clear after Holm: %d of 91 by the model, %d by the exact test; they agree on %d of 91.",
            sum(pt$clear_lrt), sum(pt$clear_exact), sum(pt$clear_lrt == pt$clear_exact)))
split <- pt[pt$clear_lrt != pt$clear_exact, ]
if (nrow(split) > 0) {
  say("Where they part:")
  print(data.frame(a = split$a, b = split$b, only_a = split$only_a, only_b = split$only_b,
                   odds_ratio = sprintf("%.1f", split$odds_ratio),
                   p_lrt = signif(split$p_lrt, 3), holm_lrt = signif(split$holm_lrt, 3),
                   p_exact = signif(split$p_exact, 3), holm_exact = signif(split$holm_exact, 3)),
        row.names = FALSE)
}
say("\nThe odds ratio is the model's: A's odds of escaping over B's on the same labyrinth.")

# ---------------------------------------------------------------------------
dir <- out_dir_of(here, args)
if (!is.na(dir)) {
write.csv(data.frame(sd_logit = round(sd_lab, 4), sd_lower = round(prof[[1]], 4), sd_upper = round(prof[[2]], 4),
                     sd_laplace = round(attr(VarCorr(laplace)$labyrinth, "stddev")[[1]], 4),
                     share_latent = round(icc, 4), lrt_vs_none = round(lrt_lab, 2),
                     p_vs_none = signif(0.5 * pchisq(lrt_lab, 1, lower.tail = FALSE), 4)),
          file.path(dir, "p2-mixed-labyrinths.csv"), row.names = FALSE)
write.csv(data.frame(batch = bt$batch, labyrinths = bt$labyrinths, escapes = bt$escapes,
                     logit = round(bt$logit, 4), se = round(bt$se, 4),
                     typical = round(bt$typical, 4), typical_lower = round(bt$typical_lower, 4),
                     typical_upper = round(bt$typical_upper, 4), averaged = round(bt$averaged, 4),
                     laplace_logit = round(bt$laplace_logit, 4)),
          file.path(dir, "p2-mixed-batches.csv"), row.names = FALSE)
write.csv(data.frame(a = pt$a, b = pt$b, only_a = pt$only_a, only_b = pt$only_b,
                     logodds_diff = round(pt$logodds_diff, 4), odds_ratio = signif(pt$odds_ratio, 4),
                     lrt = round(pt$lrt, 3), p_lrt = signif(pt$p_lrt, 4), p_lrt_holm = signif(pt$holm_lrt, 4),
                     clear_lrt = pt$clear_lrt, p_exact = signif(pt$p_exact, 4),
                     p_exact_holm = signif(pt$holm_exact, 4), clear_exact = pt$clear_exact),
          file.path(dir, "p2-mixed-pairs.csv"), row.names = FALSE)
say("\nWrote p2-mixed-labyrinths.csv, p2-mixed-batches.csv and p2-mixed-pairs.csv in ", normalizePath(dir))
}
