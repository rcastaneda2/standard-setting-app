# Demo data for several cuts, from the synthetic data in the standardsetting
# package. Run from the project root: Rscript data-raw/make_multiple_data.R
library(standardsetting)
set.seed(20261227)
wide <- function(x, round) do.call(rbind, lapply(names(x), function(k)
  data.frame(round = round, cut = k, item = rownames(x[[k]]), x[[k]], row.names = NULL)))

# Round 1 is the package's ratings with more noise and more spread between
# panelists, since panels usually converge after discussion.
severity <- rnorm(ncol(angoff3[[1]]), 0, 0.3)
round1 <- lapply(angoff3, function(m) {
  z <- qlogis(m) + rep(severity, each = nrow(m)) + rnorm(length(m), 0, 0.4)
  m[] <- round(pmin(pmax(plogis(z), 0.01), 0.99), 2); m
})
write.csv(rbind(wide(round1, 1), wide(angoff3, 2)), "data/multiple_angoff.csv", row.names = FALSE)
write.csv(angoff3_items, "data/multiple_items.csv", row.names = FALSE)

# Examinees whose noisy judged score falls near a boundary are called borderline.
judged <- exam_scores$score + rnorm(nrow(exam_scores), 0, 1.5)
at <- coef(contrasting_groups(exam_scores$score, exam_scores$level, c("Below", "Basic", "Proficient", "Advanced")))
exam_scores$borderline <- ""
for (k in names(at)) exam_scores$borderline[abs(judged - at[[k]]) < 0.5] <- k
write.csv(exam_scores, "data/multiple_scores.csv", row.names = FALSE)
