# Single cut score mode. Run from the project root: Rscript tests/test_single.R
# The expected numbers were calculated by the app's own formulas before the
# standardsetting package replaced them (December 2026).
library(shiny)
source("R/engine.R")
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
near <- function(a, b, tol = 1e-6) isTRUE(all.equal(unname(a), unname(b), tolerance = tol))

testServer(shinyAppDir("."), {
  session$setInputs(mode = "single", round = "r1", missing = "additive", rounding = "up", why = "One <pass/fail> decision", sd_flag = 0.15,
    rp = 0.67, rp_huynh = FALSE, bookmarks = "18, 19, 20, 17, 21, 19, 18, 20", bm_rule = "page",
    h_kmin = 55, h_kmax = 80, h_fmin = 10, h_fmax = 50,
    beuk_cuts = "70, 65, 72, 68, 75, 66, 70, 73", beuk_pass = "40, 50, 35, 45, 30, 55, 40, 35", fp_weight = 1)
  ok(near(c(ang()$cut, ang()$se, ang()$ci), c(21.94375, 0.5881719182, 20.5529444181, 23.3345555819)), "Angoff round 1")
  session$setInputs(round = "r2")
  ok(near(c(ang()$cut, ang()$se, ang()$ci), c(22.2525, 0.5450941924, 20.9635570533, 23.5414429467)), "Angoff round 2")
  ok(near(unlist(agr()[c("icc_single", "icc_average", "var_panelist", "var_item", "var_residual", "se_items_random")]),
          c(0.860687461315, 0.980168503564, 0.002546876026, 0.033205106732, 0.002827766831, 1.137225079103)), "agreement")
  th <- ss$theta_from_raw(ang()$cut, items_aligned())
  ok(near(c(th, ss$csem(th, items_aligned())), c(0.7543993695, 1.9256828261)), "theta and CSEM at the cut")
  ok(near(c(bm()$cuts$estimate, bm()$raw$estimate), c(0.35657944584, 19.46885619209)) && near(bm()$cuts$se, 0.06340618641, 1e-3), "Bookmark")
  ok(near(c(hof()$cut_pct, hof()$fail_pct), c(59.65625, 42.55), 1e-3), "Hofstee")
  ok(near(c(beuk()$cut_pct, beuk()$pass_pct, beuk()$mean_cut, beuk()$mean_pass, beuk()$slope), c(70, 42.4, 69.875, 41.25, 2.42535625), 1e-3), "Beuk")
  ok(near(c(cg()$cuts$estimate, cg_logit(), cg()$details$false_pass, cg()$details$false_fail), c(24, 22.47071997841, 0.03700657895, 0.24854368932)), "contrasting groups")
  ok(near(c(bgc()$cuts$estimate, bgc()$cuts$n), c(22, 269)) && near(bgc()$cuts$se, 0.2620913638, 1e-3), "borderline group")
  ok(cut_applied() == 23 && near(pass_pct(cut_applied()), 31.25), "rounding and pass rate")
  ok(nrow(summary_tab()) == 6 && !anyNA(summary_tab()$Pass_pct), "six methods in the summary")
  ok(nrow(rounds_tab()) == 2, "two rounds compared")
  html <- paste(readLines(output$dl_report, encoding = "UTF-8"), collapse = "")
  ok(grepl("One &lt;pass/fail&gt; decision", html) && grepl("Single cut score", html), "report states the design and reason")
  dir <- tempfile(); unzip(output$dl_demo, exdir = dir)
  ok(length(list.files(dir)) == 7 && identical(read.csv(file.path(dir, "angoff_round2.csv")), rv$r2) &&
       near(read.csv(file.path(dir, "bookmarks.csv"))$page, bm_pages()), "demo data download is complete and reads back")
  invisible(lapply(c("angoff_rater_plot", "angoff_item_plot", "round_plot", "impact_plot", "bm_plot", "hofstee_plot", "beuk_plot", "cg_plot", "bg_plot", "summary_plot"), function(o) output[[o]]))
  invisible(list(output$angoff_text, output$agreement_text, output$bm_text, output$hofstee_text, output$beuk_text, output$cg_text, output$bg_text,
                 output$item_tbl, output$rater_tbl, output$round_tbl, output$oib_tbl, output$summary_tbl))
  ok(TRUE, "every plot and text draws")

  session$setInputs(h_kmin = 90, h_kmax = 95, h_fmin = 0, h_fmax = 5)
  ok(is.na(hof()$cut_pct) && nrow(summary_tab()) == 5, "Hofstee without a crossing leaves the summary")
  session$setInputs(h_kmin = NA, bookmarks = "99")
  ok(nrow(summary_tab()) == 4, "blank limits and pages outside the booklet are handled")
  session$setInputs(include = "Rater1"); one <- names(rv$r2)[2]; session$setInputs(include = one)
  ok(ang()$n_raters == 1 && is.na(ang()$se) && nrow(summary_tab()) == 4, "one panelist gives a cut without an SE")
  output$angoff_rater_plot; output$angoff_text; output$rater_tbl; output$round_tbl
  session$setInputs(include = names(rv$r2)[-1])
  d <- rv$r2; d[2, 3] <- NA; d$Empty <- NA_real_; rv$r2 <- d
  ok(ang()$n_imputed == 1 && ang()$n_raters == 8, "missing rating filled, empty panelist left out")
  rv$scores <- NULL
  ok(nrow(summary_tab()) == 1 && is.na(summary_tab()$Pass_pct), "works without examinee scores")
})
m <- local({ source("R/helpers.R", local = TRUE); ratings_matrix(data.frame(Item = c("i1", "i2"), A = c(0.5, 0.7), B = c(60, 80))) })
ok(near(m, matrix(c(.5, .7, .6, .8), 2)), "0-1 and 0-100 ratings are both read")
cat("All tests passed.\n")
