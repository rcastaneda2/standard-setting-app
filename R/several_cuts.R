# "One or several cuts" page. The calculations come from the standardsetting
# package, copied into R/engine by tools/sync_engine.R so that the page also
# runs in the browser. They live in their own environment to keep their names
# apart from the functions of the single-cut pages.
load_engine <- function(path = "R/engine/standardsetting.R") {
  env <- new.env(parent = globalenv())
  sys.source(path, env)
  for (g in c("coef", "vcov", "confint")) registerS3method(g, "cutscores", env[[paste0(g, ".cutscores")]], asNamespace("stats"))
  registerS3method("plot", "cutscores", env$plot.cutscores, baseenv())
  env
}

# ---- Input helpers ----------------------------------------------------------

# A small table typed, or pasted from a CSV file or a spreadsheet.
parse_table <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) stop("The table is empty.", call. = FALSE)
  d <- utils::read.table(text = text, sep = if (grepl("\t", text)) "\t" else ",", header = TRUE,
                         strip.white = TRUE, check.names = FALSE, stringsAsFactors = FALSE)
  if (!nrow(d)) stop("The table has no rows.", call. = FALSE)
  d
}
need_columns <- function(d, cols) {
  miss <- setdiff(cols, names(d))
  if (length(miss)) stop("Missing column: ", paste(miss, collapse = ", "), call. = FALSE)
}

# Long ratings (cut, item, panelist, rating) to one items x panelists matrix
# per cut, with cuts in file order. Without a cut column there is one cut.
ratings_from_long <- function(d) {
  names(d) <- tolower(names(d))
  need_columns(d, c("item", "panelist", "rating"))
  if (is.null(d$cut)) d$cut <- "cut"
  if (!is.numeric(d$rating)) stop("The rating column must be numeric.", call. = FALSE)
  if (anyDuplicated(d[c("cut", "item", "panelist")])) stop("Some panelists rated an item twice for the same cut.", call. = FALSE)
  items <- unique(as.character(d$item)); pans <- unique(as.character(d$panelist)); cuts <- unique(as.character(d$cut))
  sapply(cuts, function(k) {
    z <- d[d$cut == k, ]
    m <- matrix(NA_real_, length(items), length(pans), dimnames = list(items, pans))
    m[cbind(match(z$item, items), match(z$panelist, pans))] <- z$rating
    m
  }, simplify = FALSE)
}

demo_bookmarks <- paste(c("panelist,table,basic,proficient,advanced",
  "P01,1,7,12,16", "P02,1,7,12,17", "P03,1,8,13,17", "P04,1,6,12,15",
  "P05,2,8,13,18", "P06,2,8,13,17", "P07,2,7,13,18", "P08,2,8,12,18",
  "P09,3,6,11,15", "P10,3,7,12,16", "P11,3,6,12,16", "P12,3,7,11,15"), collapse = "\n")
demo_hofstee <- paste(c("cut,min_cut,max_cut,min_fail,max_fail", "basic,6,12,5,35", "proficient,12,18,30,65",
                        "advanced,18,25,60,95"), collapse = "\n")
demo_beuk <- paste(c("cut,panelist,score,pass_rate",
  "basic,P1,8,85", "basic,P2,9,80", "basic,P3,10,75", "basic,P4,9,88",
  "proficient,P1,14,55", "proficient,P2,15,50", "proficient,P3,16,45", "proficient,P4,15,60",
  "advanced,P1,20,25", "advanced,P2,21,20", "advanced,P3,22,15", "advanced,P4,21,25"), collapse = "\n")

# ---- UI ---------------------------------------------------------------------

several_ui <- function(id) {
  ns <- NS(id)
  table_input <- function(name, value, rows, help) tagList(
    textAreaInput(ns(name), NULL, value, rows = rows, width = "100%"), helpText(help))
  fluidRow(
    box(width = 12, status = "primary", solidHeader = TRUE, title = "One or several cut scores",
      p("Set one cut (pass/fail) or several (for example basic, proficient and advanced) from the same panel.",
        "The cuts are analysed together, so you also see how precisely the distance between them is known and which judgments are in the wrong order.",
        "The page opens with synthetic data and is separate from the Data page."),
      fluidRow(
        column(4, fileInput(ns("up_ratings"), "Angoff ratings CSV (cut, item, panelist, rating)", accept = ".csv")),
        column(4, fileInput(ns("up_items"), "Item parameters CSV (item, a, b, c, or b1, b2 ... with model)", accept = ".csv")),
        column(4, fileInput(ns("up_scores"), "Examinee scores CSV (score, optional level)", accept = ".csv"))),
      fluidRow(
        column(4, selectInput(ns("rounding"), "Rounding before applying the cuts",
                              c("Round up" = "up", "Nearest integer" = "nearest", "Round down" = "down", "No rounding" = "none"))),
        column(8, helpText("Leave out the cut column for a single cut. Several cuts are taken in file order, lowest first.")))
    ),
    tabBox(width = 12,
      tabPanel("Angoff",
        fluidRow(
          column(3, selectInput(ns("ang_variant"), "Ratings", c("Probabilities or expected points" = "modified", "Yes/no (1 or 0)" = "yesno")),
                    helpText("Yes/no ratings push low cuts lower and high cuts higher, so they exaggerate the distance between levels.")),
          column(3, selectInput(ns("ang_scale"), "Scale", c("0 to 1, or points" = "points", "0 to 100 percent" = "percent"))),
          column(3, selectInput(ns("ang_center"), "Panel cut", c("Mean" = "mean", "Median" = "median"))),
          column(3, selectInput(ns("ang_missing"), "Missing ratings",
                                c("Fill, allowing for severity" = "additive", "Fill with the item mean" = "item_mean", "Do not allow" = "fail")))),
        helpText("A max_points column in the item file sets the maximum for items worth more than one point (extended Angoff)."),
        plotOutput(ns("ang_plot"), height = 360),
        h4("Cut scores"), tableOutput(ns("ang_cuts")),
        h4("Distance between cuts"), tableOutput(ns("ang_gaps")),
        h4("Ratings in the wrong order"), uiOutput(ns("ang_order")), tableOutput(ns("ang_order_items"))),
      tabPanel("Panel diagnostics",
        h4("Agreement"), tableOutput(ns("agree")),
        p("ICCs describe how alike the item ratings are. The SEs describe the cut: with these items, and with items sampled from a larger pool."),
        h4("Panelists"), tableOutput(ns("panelists")),
        p("influence: how far the panel cut moves because of this panelist. r_panel: correlation with the rest of the panel.",
          "consistency: 1 when ratings follow the item parameters exactly (after van der Linden, 1982). Use these to guide discussion, not to remove people."),
        h4("Items with wide disagreement"), tableOutput(ns("items_flag"))),
      tabPanel("Bookmark",
        fluidRow(
          column(3, h4("Bookmark pages"),
                 table_input("bm_text", demo_bookmarks, 13, "One row per panelist and one column per cut, lowest first. The table column is optional; with it, the standard errors allow for discussion within tables.")),
          column(3, sliderInput(ns("bm_rp"), "Response probability", 0.5, 0.8, 0.67, 0.01),
                    selectInput(ns("bm_D"), "Scaling constant D", c("1.7", "1")),
                    selectInput(ns("bm_convention"), "The bookmark marks", c("the last page mastered" = "last_mastered", "the first page not mastered" = "first_not_mastered")),
                    selectInput(ns("bm_center"), "Panel cut", c("Median" = "median", "Mean" = "mean")),
                    selectInput(ns("bm_rule"), "Location", c("The page" = "page", "Midpoint to the next page" = "midpoint"))),
          column(6, style = "overflow-x: auto;", h4("Cut scores"), tableOutput(ns("bm_cuts")), h4("Distance between cuts (theta)"), tableOutput(ns("bm_gaps")))),
        plotOutput(ns("bm_plot"), height = 360)),
      tabPanel("Compromise",
        fluidRow(
          column(6, h4("Hofstee"), table_input("hof_text", demo_hofstee, 5, "Panel means, one row per cut. Cuts are on the score scale and fail rates are the percentage below that cut."),
                 tableOutput(ns("hof_cuts"))),
          column(6, h4("Beuk"), table_input("beuk_text", demo_beuk, 8, "One row per panelist and cut. pass_rate is the percentage expected at or above that cut."),
                 tableOutput(ns("beuk_cuts"))))),
      tabPanel("Contrasting groups",
        fluidRow(
          column(4, textInput(ns("cg_levels"), "Levels, lowest first", "Below, Basic, Proficient, Advanced"),
                    helpText("These must match the level column of the scores file. Two levels give one cut.")),
          column(4, selectInput(ns("cg_method"), "Method", c("Fewest misplaced examinees" = "misclassification", "Logistic regression" = "logistic"))),
          column(4, sliderInput(ns("cg_cost"), "Cost of placing an examinee too high relative to too low", 0.25, 4, 1, 0.25))),
        tableOutput(ns("cg_cuts"))),
      tabPanel("Compare and impact",
        h4("All methods"), tableOutput(ns("compare")),
        downloadButton(ns("dl"), "Download (CSV)"),
        h4("Examinees in each level"), selectInput(ns("impact_method"), "Method", c("Angoff", "Bookmark", "Hofstee", "Beuk", "Contrasting groups")),
        tableOutput(ns("impact")), plotOutput(ns("impact_plot"), height = 320))
    )
  )
}

# ---- Server -----------------------------------------------------------------

several_server <- function(id) moduleServer(id, function(input, output, session) {
  E <- load_engine()
  demo <- function(f) utils::read.csv(file.path("data", f), stringsAsFactors = FALSE)
  rv <- reactiveValues(ratings = demo("several_angoff.csv"), items = demo("several_items.csv"), scores = demo("several_scores.csv"))

  upload <- function(name, slot, cols) observeEvent(input[[name]], {
    tryCatch({
      d <- utils::read.csv(input[[name]]$datapath, stringsAsFactors = FALSE)
      names(d) <- tolower(names(d)); need_columns(d, cols); rv[[slot]] <- d
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  upload("up_ratings", "ratings", c("item", "panelist", "rating"))
  upload("up_items", "items", "item")
  upload("up_scores", "scores", "score")

  # Show the engine's own message in place of the output it blocks.
  try_calc <- function(expr) tryCatch(expr, shiny.silent.error = function(e) stop(e),
                                      error = function(e) validate(need(FALSE, conditionMessage(e))))

  ang <- reactive(try_calc({
    r <- ratings_from_long(rv$ratings)
    mp <- rv$items$max_points[match(rownames(r[[1]]), rv$items$item)]
    if (is.null(mp)) mp <- 1
    if (anyNA(mp)) stop("The item file needs a max_points value for every rated item.", call. = FALSE)
    E$angoff(r, max_points = mp, scale = input$ang_scale, variant = input$ang_variant, center = input$ang_center, missing = input$ang_missing)
  }))
  irt <- reactive(try_calc(E$irt_items(rv$items, D = as.numeric(input$bm_D))))
  bm <- reactive(try_calc({
    d <- parse_table(input$bm_text); names(d)[tolower(names(d)) %in% c("panelist", "table")] <- tolower(names(d)[tolower(names(d)) %in% c("panelist", "table")])
    pages <- as.matrix(d[setdiff(names(d), c("panelist", "table"))])
    if (!is.null(d$panelist)) rownames(pages) <- d$panelist
    E$bookmark(pages, E$ordered_booklet(irt(), input$bm_rp), items = irt(), convention = input$bm_convention,
               rule = input$bm_rule, center = input$bm_center, table = d$table)
  }))
  hof <- reactive(try_calc({
    d <- parse_table(input$hof_text); need_columns(d, c("cut", "min_cut", "max_cut", "min_fail", "max_fail"))
    suppressWarnings(E$hofstee(rv$scores$score, d$min_cut, d$max_cut, d$min_fail, d$max_fail, levels = d$cut))
  }))
  bk <- reactive(try_calc({
    d <- parse_table(input$beuk_text); need_columns(d, c("cut", "panelist", "score", "pass_rate"))
    wide <- function(v) { r <- ratings_from_long(data.frame(cut = d$cut, item = d$panelist, panelist = "x", rating = d[[v]])); do.call(cbind, r) }
    E$beuk(rv$scores$score, wide("score"), wide("pass_rate"), levels = unique(d$cut))
  }))
  cg <- reactive(try_calc({
    if (is.null(rv$scores$level)) stop("The scores file needs a level column.", call. = FALSE)
    lev <- trimws(strsplit(input$cg_levels, ",")[[1]])
    E$contrasting_groups(rv$scores$score, rv$scores$level, lev, method = input$cg_method, false_pass_cost = input$cg_cost)
  }))

  results <- reactive({
    x <- list(Angoff = tryCatch(ang(), error = function(e) NULL), Bookmark = tryCatch(bm(), error = function(e) NULL),
              Hofstee = tryCatch(hof(), error = function(e) NULL), Beuk = tryCatch(bk(), error = function(e) NULL),
              "Contrasting groups" = tryCatch(cg(), error = function(e) NULL))
    Filter(Negate(is.null), x)
  })
  all_cuts <- reactive({
    validate(need(length(results()) > 0, "No method has usable data yet."))
    do.call(E$compare_cuts, c(results(), list(scores = rv$scores$score, rounding = input$rounding)))
  })

  tab <- function(expr, digits = 2) renderTable(expr(), digits = digits, na = "–")
  cuts <- function(x, extra = NULL) { d <- x$cuts[c("cut", "estimate", "se", "lower", "upper")]; if (!is.null(extra)) d[[extra[[1]]]] <- extra[[2]]; d }
  gaps <- function(x) { validate(need(length(x$levels) > 1, "There is only one cut.")); E$cut_gaps(x) }

  output$ang_cuts <- tab(function() cuts(ang(), list("sd_panelists", ang()$cuts$sd)))
  output$ang_gaps <- tab(function() gaps(ang()))
  output$ang_plot <- renderPlot(plot(ang()))
  ord <- reactive({ validate(need(length(ang()$levels) > 1, "There is only one cut.")); E$order_check(ang()) })
  output$ang_order <- renderUI({
    o <- ord(); n <- nrow(o$items); total <- length(ang()$ratings[[1]]) * (length(ang()$levels) - 1)
    p(if (nrow(o$panel)) strong("The panel's cuts are not in increasing order. Take them back to the panel. "),
      sprintf("%d of %d pairs of ratings (%.1f%%) give a higher level a lower rating.", n, total, 100 * n / total),
      if (n > 10) " The ten largest reversals are listed.")
  })
  output$ang_order_items <- tab(function() { i <- ord()$items; if (!nrow(i)) return(NULL); utils::head(i[order(i$difference), ], 10) })

  output$agree <- tab(function() try_calc(E$agreement(ang())), 3)
  output$panelists <- tab(function() {
    it <- tryCatch(irt(), error = function(e) NULL)
    tryCatch(E$panelist_summary(ang(), items = it), error = function(e) E$panelist_summary(ang()))
  })
  output$items_flag <- tab(function() {
    i <- E$item_summary(ang()); i <- i[i$flag, setdiff(names(i), "flag")]
    validate(need(nrow(i) > 0, "No item has an SD above 0.15 of its maximum.")); i
  })

  output$bm_cuts <- tab(function() cuts(bm(), list("raw", bm()$raw$estimate)))
  output$bm_gaps <- tab(function() gaps(bm()))
  output$bm_plot <- renderPlot(plot(bm()))
  output$hof_cuts <- tab(function() data.frame(cut = hof()$levels, estimate = hof()$cuts$estimate, percent_below = hof()$details$observed_fail,
    note = ifelse(is.na(hof()$cuts$estimate), "The line does not cross the scores inside these limits.", "")))
  output$beuk_cuts <- tab(function() cuts(bk(), list("percent_at_or_above", bk()$details$observed_pass)))
  output$cg_cuts <- tab(function() data.frame(cut = cg()$levels, estimate = cg()$cuts$estimate,
    placed_too_high_pct = 100 * cg()$details$false_pass, placed_too_low_pct = 100 * cg()$details$false_fail, examinees = as.integer(cg()$cuts$n)))

  output$compare <- tab(all_cuts)
  output$dl <- downloadHandler("cut_scores.csv", function(f) utils::write.csv(all_cuts(), f, row.names = FALSE))
  chosen <- reactive({
    x <- results()[[input$impact_method]]
    validate(need(!is.null(x), "That method has no usable data yet.")); x
  })
  output$impact <- tab(function() try_calc(E$impact(chosen(), rv$scores$score, rounding = input$rounding)), 1)
  output$impact_plot <- renderPlot(try_calc(plot(chosen(), type = "scores", scores = rv$scores$score)))
})
