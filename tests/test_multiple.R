# Multiple cut score mode. Run from the project root: Rscript tests/test_multiple.R
library(shiny); library(shinydashboard)
for (f in list.files("R", "[.]R$", full.names = TRUE)) source(f)
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("ok -", msg, "\n") }
near <- function(a, b, tol = 1e-6) isTRUE(all.equal(unname(a), unname(b), tolerance = tol))
fails <- function(expr, pattern) { e <- tryCatch({ expr; "" }, error = conditionMessage); grepl(pattern, e) }
data("angoff3", "exam_scores", package = "standardsetting")
truth <- standardsetting::angoff(angoff3)

raw <- read.csv("data/multiple_angoff.csv"); r <- ratings_by_round(raw)
ok(identical(names(r), c("1", "2")) && near(r[["2"]]$proficient, angoff3$proficient), "wide ratings read by round and cut")
long <- do.call(rbind, lapply(names(raw)[-(1:3)], function(p) data.frame(raw[1:3], panelist = p, rating = raw[[p]])))
ok(isTRUE(all.equal(ratings_by_round(long), r)), "long ratings give the same tables")
ok(fails(ratings_by_round(rbind(raw, raw[1, ])), "twice"), "duplicate ratings are refused")
ok(fails(parse_levels("Fail, Pass"), "at least three"), "two levels are sent to single mode")

text <- reactiveVal("Below, Basic, Proficient, Advanced"); miss <- reactiveVal("additive")
testServer(multiple_server, args = list(level_text = text, rounding = reactive("up"), missing = miss, why = reactive("Four levels")), {
  session$setInputs(round = "2", scale = "points", variant = "modified", center = "mean", sd_flag = 0.15,
    bm_text = demo_bookmarks, rp = 0.67, rp_huynh = FALSE, D = "1.7", convention = "last_mastered", bm_center = "median", rule = "page",
    hof_text = demo_hofstee, beuk_text = demo_beuk, cg_method = "misclassification", cg_cost = 1, impact_method = "Angoff")
  ok(near(ang()$cuts$estimate, coef(truth)) && near(ang()$vcov, vcov(truth)), "Angoff cuts equal a direct package call")
  ok(identical(ang()$levels, c("Basic", "Proficient", "Advanced")), "cuts take the names given on Start here")
  ok(nrow(all_cuts()) == 18 && !anyNA(all_cuts()$raw), "six methods by three cuts")
  ok(near(sum(impact_table()$percent), 100) && nrow(impact_table()) == 4, "impact covers four levels")
  ok(near(impact_table()$percent, standardsetting::impact(truth, exam_scores$score, rounding = "up")$percent), "impact equals a direct package call")
  ok(near(coef(cg()), coef(standardsetting::contrasting_groups(exam_scores$score, exam_scores$level, c("Below", "Basic", "Proficient", "Advanced")))), "contrasting groups")
  outs <- c("ang_plot", "ang_cuts", "ang_note", "items_tbl", "panelists_tbl", "agree_tbl", "rounds_tbl", "gap_ang", "gap_bm", "order_text", "order_pans",
            "order_items", "bm_plot", "bm_cuts", "booklet", "hof_tbl", "beuk_tbl", "cg_tbl", "bg_tbl", "compare", "compare_plot", "impact", "impact_plot", "ratings_tbl")
  for (o in outs) { e <- tryCatch({ output[[o]]; "" }, error = conditionMessage); if (nzchar(e)) stop("FAIL: ", o, ": ", e) }
  ok(TRUE, "every plot and table draws")
  html <- paste(readLines(output$dl_report, encoding = "UTF-8"), collapse = "")
  ok(all(vapply(c("Multiple cut scores", "Four levels", "Distance between", "Proficient"), grepl, NA, html, fixed = TRUE)), "report states the design, reason and distances")
  dir <- tempfile(); unzip(output$dl_demo, exdir = dir); demo <- function(f) file.path(dir, paste0("multiple_", f, ".csv"))
  ok(length(list.files(dir)) == 6 && identical(ratings_by_round(read.csv(demo("angoff"))), rv$ratings) &&
       identical(readLines(demo("beuk")), strsplit(demo_beuk, "\n")[[1]]), "demo data download is complete and reads back")
  session$setInputs(round = "1")
  ok(!near(ang()$cuts$estimate, coef(truth)), "round 1 can be analysed")
  session$setInputs(round = "2", include = c("P01", "P02", "P03"))
  ok(nrow(ang()$panelist) == 3, "panelists can be left out")
  session$setInputs(include = colnames(angoff3$basic))

  text("Low, Mid, High"); session$flushReact()
  ok(fails(ang(), "Change one of them") && fails(bm(), "Change one of them"), "names that do not match are explained")
  text("Below, Advanced, Basic, Proficient"); session$flushReact()
  ok(identical(ang()$levels, c("Advanced", "Basic", "Proficient")) && nrow(reversed()$panel) == 1, "level order comes from Start here, and reversals are found")
  ok(fails(impact_table(), "increasing order"), "impact is refused for reversed cuts")
  output$order_text
  text("Below, Basic, Proficient, Advanced"); session$flushReact()
  session$setInputs(bm_text = "panelist,Advanced,Basic,Proficient\nA,17,7,12\nB,18,8,13")
  ok(!is.unsorted(coef(bm())), "columns are matched by name, not position")
  session$setInputs(bm_text = "")
  ok(nrow(all_cuts()) == 15, "an empty table drops out of the summary")
  x <- rv$ratings; x[["2"]]$basic[1, 1] <- NA; rv$ratings <- x
  ok(ang()$n_missing == 1, "missing ratings are filled")
  miss("fail"); session$flushReact()
  ok(fails(ang(), "missing"), "or refused, as chosen")
})
cat("All tests passed.\n")
