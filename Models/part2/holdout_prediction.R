# =============================================================================
# holdout_prediction.R: Part 2, Section 2. Apply the saved Part 1 pipeline
# (median random forest, large feature set) to the untouched holdout and report
# the same metrics as Part 1 (MAE primary; RMSE, bias secondary).
#
# Uses the saved model exactly as frozen: no refitting or retuning.
# Prints and saves AGGREGATE results only; no individual holdout rows.
# Run from the project root: source("Models/part2/holdout_prediction.R")
# Output: Models/part2/results/holdout_metrics.csv, holdout_context.csv
# =============================================================================
suppressMessages({source(file.path("Models", "config.R")); source(file.path("Models", "R", "pipeline.R"))})

HOLDOUT_PATH <- file.path("docs", "holdout_raw.rds")      # gitignored location
OUT_DIR <- file.path("Models", "part2", "results"); dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

hold <- readRDS(HOLDOUT_PATH)
stopifnot(nrow(hold) == 5809, all(hold$MIL == "2"), all(hold$VPSP == "01"))
dev_raw <- readRDS(DEV_PATH); stopifnot(nrow(dev_raw) == 23233)

final <- load_final_model()
stopifnot(final$meta$model == "qrf", final$meta$features == "large")
y    <- hold$PERNP_adj
pred <- predict_final(hold, final)
base <- rep(median(dev_raw$PERNP_adj), nrow(hold))       # Part 1 baseline: median of the development data

metrics <- function(y, p) { e <- p - y
  c(MAE = mean(abs(e)), MAE_SE = sd(abs(e)) / sqrt(length(e)), RMSE = sqrt(mean(e^2)),
    Bias = mean(e), MedAE = median(abs(e)), R2 = 1 - sum(e^2) / sum((y - mean(y))^2),
    Within10k = mean(abs(e) <= 10000)) }
m_model <- metrics(y, pred); m_base <- metrics(y, base)

# Household-cluster bootstrap 95% CI for the holdout MAE (households kept together, as in Part 1)
set.seed(32)
hh <- split(seq_along(y), hold$SERIALNO); ae <- abs(pred - y); ae_b <- abs(base - y)
boot <- replicate(2000, { i <- unlist(hh[sample(length(hh), replace = TRUE)], use.names = FALSE)
  c(model = mean(ae[i]), gain = 1 - mean(ae[i]) / mean(ae_b[i])) })
ci_mae  <- quantile(boot["model", ], c(0.025, 0.975))
ci_gain <- quantile(boot["gain", ],  c(0.025, 0.975))

# Part 1 cross-validated results for comparison
st <- read.csv(file.path("Models", "results", "summary_table.csv"))
cv_m <- st[st$Model == "Random forest (median)" & st$Features == "large", ]
cv_b <- st[st$Features == "-", ]

out <- data.frame(
  quantity = c("MAE", "MAE SE", "MAE 95% CI (household bootstrap)", "RMSE", "Bias", "Median abs. error", "R2", "Share within $10k",
               "MAE gain vs baseline", "Gain 95% CI", "Baseline MAE", "Baseline RMSE", "n"),
  part1_cv = c(cv_m$MAE, cv_m$MAE_SE, NA, cv_m$RMSE, cv_m$Bias, cv_m$MedAE, cv_m$R2, cv_m$Within10k,
               cv_m$Gain_vs_baseline, NA, cv_b$MAE, cv_b$RMSE, 23233),
  holdout  = c(m_model["MAE"], m_model["MAE_SE"], NA, m_model["RMSE"], m_model["Bias"], m_model["MedAE"], m_model["R2"],
               m_model["Within10k"], 1 - m_model["MAE"] / m_base["MAE"], NA, m_base["MAE"], m_base["RMSE"], nrow(hold)),
  holdout_ci = c(NA, NA, sprintf("%.0f to %.0f", ci_mae[1], ci_mae[2]), NA, NA, NA, NA, NA, NA,
                 sprintf("%.3f to %.3f", ci_gain[1], ci_gain[2]), NA, NA, NA))
write.csv(out, file.path(OUT_DIR, "holdout_metrics.csv"), row.names = FALSE)
cat("\n== Saved pipeline on the holdout vs Part 1 cross-validation ==\n"); print(out, row.names = FALSE, digits = 4)

# Context: is the holdout's outcome distribution like the development data's? (aggregates only)
desc <- function(v) c(n = length(v), mean = mean(v), median = median(v), sd = sd(v), pct_zero = mean(v == 0),
                      p99 = unname(quantile(v, 0.99)), max = max(v), pct_over_250k = mean(v > 250000))
ctx <- rbind(development = desc(dev_raw$PERNP_adj), holdout = desc(y))
shared_hh <- length(intersect(unique(hold$SERIALNO), unique(dev_raw$SERIALNO)))
cat("\n== Earnings distribution, development vs holdout ==\n"); print(round(ctx, 3))
cat(sprintf("\nHoldout households also present in development data: %d of %d (%.1f%%); veterans in them: %d\n",
            shared_hh, length(unique(hold$SERIALNO)), 100 * shared_hh / length(unique(hold$SERIALNO)),
            sum(hold$SERIALNO %in% dev_raw$SERIALNO)))
cat(sprintf("Holdout MAE excluding those veterans: %.0f\n", mean(ae[!hold$SERIALNO %in% dev_raw$SERIALNO])))

# Where the error comes from (aggregates by group)
grp <- function(g) { a <- tapply(ae, g, mean); n <- tapply(ae, g, length); data.frame(group = names(a), n = as.vector(n), MAE = round(as.vector(a))) }
cat("\n== Holdout MAE by work status and by earnings band ==\n")
print(grp(ifelse(hold$WKHP == 0, "did not work", ifelse(hold$WKHP >= 35 & hold$WKWN >= 50, "full-time year-round", "part-time/part-year"))), row.names = FALSE)
print(grp(cut(y, c(-Inf, 0, 50000, 100000, 250000, Inf), labels = c("$0 or less", "$1-50k", "$50-100k", "$100-250k", "over $250k"))), row.names = FALSE)

write.csv(data.frame(sample = rownames(ctx), ctx, row.names = NULL), file.path(OUT_DIR, "holdout_context.csv"), row.names = FALSE)
