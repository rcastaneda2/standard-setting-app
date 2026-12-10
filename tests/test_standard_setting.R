# Run from the project root:  Rscript tests/test_standard_setting.R
source("R/standard_setting.R")
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
near <- function(a, b, tol = 1e-6) isTRUE(all.equal(unname(a), unname(b), tolerance = tol))

# Angoff: 3 items x 2 raters, percentages converted to proportions
d <- data.frame(Item = c("i1", "i2", "i3"), A = c(50, 60, 70), B = c(70, 80, 90))
m <- ratings_matrix(d)
ok(near(m[1, 1], 0.5), "percent ratings rescaled to 0-1")
a <- angoff_summary(m)
ok(near(a$rater_cuts, c(1.8, 2.4)), "panelist cuts are column sums")
ok(near(a$cut, 2.1), "panel cut is mean of panelist cuts")
ok(near(a$se, sd(c(1.8, 2.4)) / sqrt(2)), "SE = SD/sqrt(J)")

# Rounding
ok(apply_rounding(21.2, "up") == 22 && apply_rounding(21.0, "up") == 21, "round up")
ok(apply_rounding(21.5, "down") == 21, "round down")
ok(apply_rounding(20.5, "nearest") == 21 && apply_rounding(21.5, "nearest") == 22, "nearest rounds halves up")

# Scale detected per panelist; missing ratings filled with the item mean
mx <- ratings_matrix(data.frame(Item = c("i1", "i2"), A = c(0.5, 0.7), B = c(60, 80)))
ok(near(mx[, "A"], c(0.5, 0.7)) && near(mx[, "B"], c(0.6, 0.8)), "per-panelist scale detection")
mm <- cbind(A = c(0.5, 0.6, 0.7), B = c(0.7, NA, 0.9), C = c(0.6, 0.8, 0.8))
am <- angoff_summary(mm)
ok(near(am$rater_cuts["B"], 0.7 + 0.7 + 0.9) && am$n_imputed == 1, "missing rating imputed, not zero")
ok(near(am$ci[2] - am$cut, qt(0.975, 2) * am$se), "t-based 95% interval")

# Items-fixed G-theory error equals SD/sqrt(J); items-random adds item variance
g2 <- rater_agreement(m <- ratings_matrix(read.csv("data/angoff_round2.csv")))
a2 <- angoff_summary(m)
ms <- two_way_ms(m)
ok(near(nrow(m) * sqrt((ms$msc - ms$mse) / ms$n / ms$k + ms$mse / (ms$n * ms$k)), a2$se), "items-fixed G SE = SD/sqrt(J)")
ok(g2$se_cut_items_random > a2$se, "items-random SE is larger")

# One panelist: diagnostics do not error
ok(nrow(rater_diagnostics(mm[, 1, drop = FALSE])) == 1, "diagnostics with one panelist")

# ICC against Shrout & Fleiss's (1979) worked example (6 targets x 4 judges): ICC(2,1) = .29, ICC(2,4) = .62
sf <- matrix(c(9,2,5,8, 6,1,3,2, 8,4,6,8, 7,1,2,6, 10,5,6,9, 6,2,4,7), ncol = 4, byrow = TRUE)
g <- rater_agreement(sf)
ok(abs(g$icc_single - 0.29) < 0.005, "ICC(2,1) matches Shrout & Fleiss (.29)")
ok(abs(g$icc_average - 0.62) < 0.005, "ICC(2,k) matches Shrout & Fleiss (.62)")

# IRT: with b = 0, a = 1, c = 0, P(theta = 0) = .5; TCC inversion round-trips
it <- data.frame(Item = paste0("i", 1:5), a = 1, b = c(-1, -0.5, 0, 0.5, 1), c = 0)
ok(near(irt_p(0, 1, 0, 0), 0.5), "3PL probability at b")
th <- theta_for_raw(3.1, it)
ok(near(tcc(th, it), 3.1, 1e-6), "inverse TCC round-trips")
ok(near(rp_location(data.frame(a = 1, b = 0, c = 0), 2/3), log(2) / 1.7), "RP67 location")

# Bookmark: pages map to RP locations of the ordered booklet
bk <- bookmark_cut(it, c(3, 3, 3), rule = "page")
ok(near(bk$theta, rp_location(it)[3]), "bookmark cut at page 3")

# Impact
ok(near(impact(c(1, 2, 3, 4), 3)["pass_pct"], 50), "impact pass rate")

# Hofstee: uniform scores 0..100, line from (40, 60) to (60, 40) meets fail curve at 50
sp <- seq(0, 100, length.out = 10001)
h <- hofstee_cut(sp, 40, 60, 40, 60)
ok(abs(h$cut_pct - 50) < 0.1, "Hofstee intersection")
h3 <- hofstee_cut(sp, 20, 40, 20, 40)  # line f = 40 - (k - 20) meets f = k at 30
ok(abs(h3$cut_pct - 30) < 0.05 && abs(h3$fail_pct - 30) < 0.05, "Hofstee asymmetric-direction check")
h4 <- hofstee_cut(sp, 10, 50, 0, 40)  # line f = 40 - (k - 10) meets f = k at 25;
# a reversed line (f = k - 10) would never cross, so this catches a direction error
ok(abs(h4$cut_pct - 25) < 0.05, "Hofstee line direction")
ok(is.na(hofstee_cut(sp, 60, 90, 0, 20)$cut_pct), "Hofstee no-crossing handled")
ok(is.null(hofstee_cut(sp, NA, 50, 0, 40)), "Hofstee blank input")

# Beuk: uniform scores (pass curve 100 - k), panel means (50, 60), equal SDs:
# line 60 + (k - 50) meets 100 - k at k = 45
b <- beuk_cut(sp, c(40, 60), c(50, 70))
ok(abs(b$cut_pct - 45) < 0.1 && abs(b$pass_pct - 55) < 0.2, "Beuk intersection")

# Contrasting groups: perfectly separated groups -> cut between them
s <- c(1:10, 11:20); grp <- rep(c("Nonmaster", "Master"), each = 10)
cg <- contrasting_groups_cut(s, grp)
ok(cg$cut == 11 && cg$false_pos == 0 && cg$false_neg == 0, "contrasting groups cut")
cgw <- contrasting_groups_cut(c(1:20, 5:25), rep(c("Nonmaster", "Master"), c(20, 21)), fp_weight = 3)
ok(is.finite(cgw$logit_cut), "weighted logistic cut computed")
ok(is.null(beuk_cut(sp, c(50, 50), c(40, 40))), "Beuk undefined when panel fully agrees")
ok(borderline_cut(c(5, 6, 7), rep("Borderline", 3))$cut == 6, "borderline median")

cat("All tests passed.\n")
