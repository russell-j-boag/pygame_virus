# Linear-model compatibility check for the complementarity task (Exp 2).
#
# Usage: Rscript analysis/check_linear_models.R <data_dir> [--report-only]
#
# Reads <data_dir>/data_complementarity_all.csv (collate_data.R) and applies the
# analysis conventions: CALIBRATION excluded; RT200 (answered trials with
# rt_s < 0.200 s excluded, exactly 0.200 kept); timeouts count as incorrect and
# are excluded from RT analyses; agreement = (response == aid_label) on aided,
# non-timeout trials. Then fits base-R models with participant as a fixed effect:
#   accuracy  ~ participant + run_type * difficulty + aid_correct   (binomial, aided runs)
#   agreement ~ participant + run_type * difficulty                 (binomial, aided runs)
#   log RT    ~ participant + run_type * difficulty + aid_correct   (gaussian, aided runs)
#   accuracy  ~ participant + difficulty + manual_phase             (binomial, manual blocks)
# and, unless --report-only, asserts the effect directions built into
# tests/simulate_sessions.py (aid followed most on hard complementary trials).
#
# NOTE: the real analysis will use mixed models (lme4 / brms, participant random
# effects) on the analysis machine; these fixed-effect fits only show that the
# collated data support the planned models and that simulated effects are recovered.

args <- commandArgs(trailingOnly = TRUE)
report_only <- "--report-only" %in% args
args <- setdiff(args, "--report-only")
DATA_DIR <- if (length(args)) args[[1]] else "data"

raw <- read.csv(file.path(DATA_DIR, "data_complementarity_all.csv"), na.strings = c("NA", ""),
                stringsAsFactors = FALSE, colClasses = "character")
d <- raw[raw$block_type %in% c("MANUAL", "RUN"), ]
d$rt <- as.numeric(d$rt_s)
d$timeout <- d$response == "TIMEOUT"
d$correct <- d$correct == "TRUE"
stopifnot(!anyNA(d$correct), all(!d$correct[d$timeout]))
n_before <- nrow(d)
rt200 <- !d$timeout & d$rt < 0.200
d <- d[!rt200, ]
d$participant <- factor(d$participant_id)
d$difficulty <- factor(d$difficulty, c("easy", "hard"))
d$manual_phase <- factor(ifelse(d$block == "MANUAL_PRE", "PRE", ifelse(d$block == "MANUAL_POST", "POST", NA)),
                         c("PRE", "POST"))
runs <- d[d$block_type == "RUN", ]
runs$run_type <- factor(runs$run_type, c("shared", "independent", "complementary"))
runs$aid_correct <- runs$aid_correct == "TRUE"
runs$agree <- ifelse(runs$timeout, NA, runs$response == runs$aid_label)
manual <- d[d$block_type == "MANUAL", ]

cat("Linear-model check:", file.path(DATA_DIR, "data_complementarity_all.csv"), "\n")
cat(sprintf("RT200: excluded %d of %d answered trials (< 0.200 s); %d exactly 0.200 s kept; timeouts: %d\n",
            sum(rt200), sum(!raw$response[raw$block_type %in% c("MANUAL", "RUN")] %in% "TIMEOUT"),
            sum(!d$timeout & d$rt == 0.2), sum(d$timeout)))

cells <- aggregate(cbind(accuracy = correct, aid_correct = aid_correct) ~ run_type + difficulty, runs, mean)
agree <- aggregate(agree ~ run_type + difficulty, runs, mean)
rts <- aggregate(rt ~ run_type + difficulty, runs[!runs$timeout, ], median)
cells <- merge(merge(cells, agree), rts)
names(cells)[names(cells) == "rt"] <- "median_rt"
cat("\nObserved aided-run cells:\n")
print(format(cells, digits = 3), row.names = FALSE)
cat("\nManual blocks (accuracy by difficulty and phase):\n")
print(format(aggregate(correct ~ difficulty + manual_phase, manual, mean), digits = 3), row.names = FALSE)

one_participant <- length(levels(droplevels(runs$participant))) == 1
f_part <- if (one_participant) "" else "participant + "
fit_acc <- glm(as.formula(paste("correct ~", f_part, "run_type * difficulty + aid_correct")), binomial, runs)
fit_agree <- glm(as.formula(paste("agree ~", f_part, "run_type * difficulty")), binomial, runs[!runs$timeout, ])
fit_rt <- lm(as.formula(paste("log(rt) ~", f_part, "run_type * difficulty + aid_correct")), runs[!runs$timeout, ])
fit_manual <- glm(as.formula(paste("correct ~", f_part, "difficulty + manual_phase")), binomial, manual)

grid <- function(model, data, ...) {
  nd <- data.frame(...)
  if (!one_participant) nd$participant <- factor(levels(droplevels(data$participant))[1], levels(data$participant))
  model.matrix(delete.response(terms(model)), nd, xlev = model$xlevels)
}
contrast <- function(model, data, a, b, label) {
  L <- colMeans(do.call(grid, c(list(model, data), a))) - colMeans(do.call(grid, c(list(model, data), b)))
  beta <- coef(model)
  keep <- !is.na(beta)
  est <- sum(L[keep] * beta[keep])
  se <- sqrt(drop(t(L[keep]) %*% vcov(model) %*% L[keep]))
  data.frame(contrast = label, estimate = est, se = se, z = est / se)
}
lv <- function(x) factor(x, levels(runs$run_type))
dv <- function(x) factor(x, levels(runs$difficulty))
tests <- rbind(
  contrast(fit_agree, runs, list(run_type = lv("complementary"), difficulty = dv("hard")),
           list(run_type = lv("shared"), difficulty = dv("hard")), "agreement: complementary - shared | hard (logit)"),
  {
    hard <- contrast(fit_agree, runs, list(run_type = lv("complementary"), difficulty = dv("hard")),
                     list(run_type = lv("shared"), difficulty = dv("hard")), "")
    easy <- contrast(fit_agree, runs, list(run_type = lv("complementary"), difficulty = dv("easy")),
                     list(run_type = lv("shared"), difficulty = dv("easy")), "")
    L <- coef(fit_agree)
    ix <- grep("run_typecomplementary:difficultyhard", names(L), fixed = TRUE)
    data.frame(contrast = "agreement: interaction (comp - shared)_hard - (comp - shared)_easy",
               estimate = L[[ix]], se = sqrt(vcov(fit_agree)[ix, ix]), z = L[[ix]] / sqrt(vcov(fit_agree)[ix, ix]))
  },
  contrast(fit_acc, runs, list(run_type = lv("complementary"), difficulty = dv("hard"), aid_correct = TRUE),
           list(run_type = lv("shared"), difficulty = dv("hard"), aid_correct = TRUE),
           "accuracy: complementary - shared | hard, aid correct (logit)"),
  contrast(fit_acc, runs, list(run_type = lv("shared"), difficulty = dv("hard"), aid_correct = TRUE),
           list(run_type = lv("shared"), difficulty = dv("hard"), aid_correct = FALSE),
           "accuracy: aid correct - aid wrong (logit)"),
  contrast(fit_rt, runs, list(run_type = lv(levels(runs$run_type)), difficulty = dv("hard"), aid_correct = TRUE),
           list(run_type = lv(levels(runs$run_type)), difficulty = dv("easy"), aid_correct = TRUE),
           "log RT: hard - easy (mean over run types)"),
  contrast(fit_manual, manual, list(difficulty = factor("easy", levels(manual$difficulty)),
                                    manual_phase = factor("PRE", c("PRE", "POST"))),
           list(difficulty = factor("hard", levels(manual$difficulty)), manual_phase = factor("PRE", c("PRE", "POST"))),
           "manual accuracy: easy - hard (logit)")
)
rownames(tests) <- NULL
cat("\nModel contrasts (participant fixed effects; expected sign +):\n")
print(format(tests, digits = 3), row.names = FALSE)
cat("\nNote: the real analysis will use lme4/brms mixed models on the analysis machine.\n")

if (report_only) {
  cat("REPORT ONLY (directions not asserted)\n")
  quit(status = 0)
}
# Direction is always required; significance only with >= 3 participants (one simulated
# participant has ~200 trials per run-type x difficulty cell, too few for the smaller contrasts).
n_part <- length(unique(runs$participant_id))
need_z <- n_part >= 3
bad <- tests$contrast[!(tests$estimate > 0 & (!need_z | tests$z > 1.96))]
if (length(bad)) {
  cat("FAIL: simulated effect directions not recovered:\n", paste0("  - ", bad, "\n"), sep = "")
  quit(status = 1)
}
cat("PASS: all simulated effect directions recovered",
    if (need_z) "(z > 1.96)\n" else sprintf("(sign only: %d participant(s) < 3)\n", n_part))
