# Run from the project root:  Rscript tests/test_several_cuts.R
# 1) The single-cut formulas of the app agree with the package engine.
# 2) The "One or several cuts" page works from its inputs to its tables.
library(shiny); library(shinydashboard)
source("R/standard_setting.R"); source("R/several_cuts.R")
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
near <- function(a, b, tol = 1e-6) isTRUE(all.equal(unname(a), unname(b), tolerance = tol))
E <- load_engine()

d <- read.csv("data/angoff_round2.csv"); it <- read.csv("data/item_parameters.csv"); sc <- read.csv("data/examinee_scores.csv")
m <- ratings_matrix(d); a <- angoff_summary(m); x <- E$angoff(m)
ok(near(coef(x), a$cut) && near(x$cuts$se, a$se) && near(x$cuts$upper, a$ci[2]), "Angoff agrees with the engine")
g <- rater_agreement(m); h <- E$agreement(x)
ok(near(h$icc_average, g$icc_average) && near(h$se_items_random, g$se_cut_items_random), "agreement agrees with the engine")
its <- E$irt_items(it, D = 1.7); pg <- c(18, 19, 20, 17, 21, 19, 18, 20)
b <- bookmark_cut(it, pg); y <- E$bookmark(cbind(cut = pg), E$ordered_booklet(its), items = its)
ok(near(coef(y), b$theta) && near(y$raw$estimate, b$raw) && near(y$cuts$se, b$se_theta, 1e-3), "Bookmark agrees with the engine")
s <- 100 * sc$Score / 30
ok(near(coef(E$hofstee(s, 55, 80, 10, 50)), hofstee_cut(s, 55, 80, 10, 50)$cut_pct, 1e-3), "Hofstee agrees with the engine")
k <- c(70, 65, 72, 68, 75, 66, 70, 73); p <- c(40, 50, 35, 45, 30, 55, 40, 35)
ok(abs(coef(E$beuk(s, k, p)) - beuk_cut(s, k, p)$cut_pct) < 0.05, "Beuk agrees with the engine")
ok(near(coef(E$contrasting_groups(sc$Score, sc$Group, c("Nonmaster", "Master"))), contrasting_groups_cut(sc$Score, sc$Group)$cut), "contrasting groups agrees with the engine")

# Long ratings to one table per cut
long <- read.csv("data/several_angoff.csv")
r <- ratings_from_long(long)
ok(identical(names(r), c("basic", "proficient", "advanced")) && identical(dim(r$basic), c(30L, 12L)), "long ratings split into cuts in file order")
ok(inherits(try(ratings_from_long(long[c(1, 1:5), ]), silent = TRUE), "try-error"), "duplicate ratings are refused")
one <- ratings_from_long(long[long$cut == "basic", c("item", "panelist", "rating")])
ok(length(one) == 1, "a file without a cut column is one cut")
tabbed <- parse_table("panelist\tbasic\nP1\t5\nP2\t6")
ok(identical(tabbed$basic, 5:6), "tables pasted from a spreadsheet are read")

testServer(several_server, {
  session$setInputs(ang_scale = "points", ang_variant = "modified", ang_center = "mean", ang_missing = "additive", rounding = "up",
                    bm_text = demo_bookmarks, bm_rp = 0.67, bm_D = "1.7", bm_convention = "last_mastered", bm_center = "median", bm_rule = "page",
                    hof_text = demo_hofstee, beuk_text = demo_beuk, cg_levels = "Below, Basic, Proficient, Advanced",
                    cg_method = "misclassification", cg_cost = 1, scores_name = "")
  ok(near(coef(ang()), coef(E$angoff(r))), "page: Angoff cuts")
  ok(nrow(E$cut_gaps(ang())) == 2, "page: gaps between three cuts")
  ok(length(coef(bm())) == 3 && !is.null(bm()$raw), "page: Bookmark cuts with raw equivalents")
  ok(!anyNA(coef(hof())) && !anyNA(coef(bk())), "page: Hofstee and Beuk cuts")
  ok(!is.unsorted(coef(cg())), "page: contrasting groups cuts in order")
  tab <- all_cuts()
  ok(nrow(tab) == 15, "page: five methods by three cuts")
  session$setInputs(bm_text = "panelist,pass\nA,9\nB,11\nC,10")
  ok(length(coef(bm())) == 1 && !any(all_cuts()$method == "Bookmark" & all_cuts()$cut != "pass"), "page: one cut works the same way")
  session$setInputs(bm_text = "panelist,pass\nA,99")
  ok(inherits(try(bm(), silent = TRUE), "try-error") && nrow(all_cuts()) == 12, "page: a bad table drops out of the summary")
})
cat("All tests passed.\n")
