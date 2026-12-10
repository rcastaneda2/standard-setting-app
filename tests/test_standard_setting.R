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

# ICC against Shrout & Fleiss (1979) Table 2 data: ICC(2,1) = .29, ICC(2,4) = .62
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

# Beuk: uniform scores (pass curve 100 - k), panel means (50, 60), equal SDs:
# line 60 + (k - 50) meets 100 - k at k = 45
b <- beuk_cut(sp, c(40, 60), c(50, 70))
ok(abs(b$cut_pct - 45) < 0.1 && abs(b$pass_pct - 55) < 0.2, "Beuk intersection")

# Contrasting groups: perfectly separated groups -> cut between them
s <- c(1:10, 11:20); grp <- rep(c("Nonmaster", "Master"), each = 10)
cg <- contrasting_groups_cut(s, grp)
ok(cg$cut == 11 && cg$false_pos == 0 && cg$false_neg == 0, "contrasting groups cut")
ok(borderline_cut(c(5, 6, 7), rep("Borderline", 3))$cut == 6, "borderline median")

cat("All tests passed.\n")
