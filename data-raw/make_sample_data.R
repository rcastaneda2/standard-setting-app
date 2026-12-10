# Builds the demo CSVs in data/ from the original 2023 sample files.
# Run from the project root:  Rscript data-raw/make_sample_data.R
# All demo data are SYNTHETIC and exist only to show how the app works.

set.seed(20230224)

# ---- Angoff ratings ---------------------------------------------------------
# Round 2: the ratings saved in 2023 (data/rater_data.rds, % of minimally
# competent candidates expected to answer each item correctly).
r2 <- as.data.frame(readRDS("data/rater_data.rds"))
names(r2)[1] <- "Item"
write.csv(r2, "data/angoff_round2.csv", row.names = FALSE)

# Round 1: synthetic, more spread out than round 2 (panelists usually
# converge after discussion and impact data; Hurtz & Auerbach, 2003).
r1 <- r2
for (j in 2:ncol(r1)) {
  r1[[j]] <- pmin(99, pmax(5, round(r2[[j]] + rnorm(nrow(r2), 0, 9))))
}
write.csv(r1, "data/angoff_round1.csv", row.names = FALSE)

# ---- Item parameters (3PL, from docs/standard_setting_sample.xlsx Sheet1) ---
b <- c(0.06, -1.21, -0.9, -1.51, -0.33, -0.37, -0.67, -1.44, -0.81, -0.78,
       -0.61, -1.02, 1.36, -0.41, -0.06, -0.35, 2.27, 2.34, -0.79, -0.28,
       -0.12, 0.92, 0.37, 0.29, 0.33, 0.59, 1.04, -1.58, 0.76, -0.13)
items <- data.frame(Item = paste0("item", 1:30), a = 1, b = b, c = 0)
write.csv(items, "data/item_parameters.csv", row.names = FALSE)

# ---- Examinee scores (simulated from the 3PL item parameters) ---------------
n <- 2000
theta <- rnorm(n, 0.3, 1)
P <- sapply(seq_len(nrow(items)), function(i)
  items$c[i] + (1 - items$c[i]) / (1 + exp(-1.7 * items$a[i] * (theta - items$b[i]))))
resp <- matrix(rbinom(length(P), 1, P), nrow = n)
raw <- rowSums(resp)

# Teacher/expert judgement of each examinee, with judgement error, for the
# examinee-centred methods (contrasting groups, borderline group).
judged <- theta + rnorm(n, 0, 0.45)
group <- ifelse(abs(judged - 0.8) < 0.2, "Borderline",
                ifelse(judged >= 0.8, "Master", "Nonmaster"))
scores <- data.frame(Examinee = sprintf("E%04d", 1:n), Score = raw, Group = group)
write.csv(scores, "data/examinee_scores.csv", row.names = FALSE)

cat("Wrote data/angoff_round1.csv, angoff_round2.csv, item_parameters.csv, examinee_scores.csv\n")
