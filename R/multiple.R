# Pages for several cut scores. One panel's cuts are analysed together, so the
# engine can report how precisely the distance between them is known.

demo_bookmarks <- paste(c("panelist,table,Basic,Proficient,Advanced",
  "P01,1,7,12,16", "P02,1,7,12,17", "P03,1,8,13,17", "P04,1,6,12,15",
  "P05,2,8,13,18", "P06,2,8,13,17", "P07,2,7,13,18", "P08,2,8,12,18",
  "P09,3,6,11,15", "P10,3,7,12,16", "P11,3,6,12,16", "P12,3,7,11,15"), collapse = "\n")
demo_hofstee <- paste(c("cut,min_cut,max_cut,min_fail,max_fail", "Basic,6,12,5,35", "Proficient,12,18,30,65",
                        "Advanced,18,25,60,95"), collapse = "\n")
demo_beuk <- paste(c("cut,panelist,score,pass_rate",
  "Basic,P1,8,85", "Basic,P2,9,80", "Basic,P3,10,75", "Basic,P4,9,88",
  "Proficient,P1,14,55", "Proficient,P2,15,50", "Proficient,P3,16,45", "Proficient,P4,15,60",
  "Advanced,P1,20,25", "Advanced,P2,21,20", "Advanced,P3,22,15", "Advanced,P4,21,25"), collapse = "\n")

cut_cols <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#56B4E9", "#E69F00")

# ---- UI ---------------------------------------------------------------------

multiple_menu <- function() list(
  menuItem("Data", tabName = "m_data", icon = icon("table")),
  menuItem("Angoff", tabName = "m_angoff", icon = icon("users")),
  menuItem("Order & distance of cuts", tabName = "m_order", icon = icon("layer-group")),
  menuItem("Bookmark", tabName = "m_bookmark", icon = icon("bookmark")),
  menuItem("Compromise (Hofstee/Beuk)", tabName = "m_compromise", icon = icon("scale-balanced")),
  menuItem("Examinee-centred", tabName = "m_examinee", icon = icon("user-check")),
  menuItem("Levels, summary & report", tabName = "m_summary", icon = icon("file-lines"))
)

multiple_sidebar <- function(id) {
  ns <- NS(id)
  selectInput(ns("round"), "Angoff round to analyse", c("Round 2" = "2", "Round 1" = "1"))
}

multiple_tabs <- function(id) {
  ns <- NS(id)
  panel <- function(width, title, ...) box(width = width, title = title, status = "primary", solidHeader = TRUE, ...)
  text_table <- function(name, value, rows, help) tagList(
    textAreaInput(ns(name), NULL, value, rows = rows, width = "100%"), helpText(help))
  list(
    tabItem("m_data",
      fluidRow(box(width = 12, status = "primary",
        actionButton(ns("load_demo"), "Load demo data", icon = icon("database"), class = "btn-primary"),
        downloadButton(ns("dl_demo"), "Download demo data (ZIP)"),
        span(style = "margin-left: 12px;", textOutput(ns("status"), inline = TRUE)))),
      fluidRow(
        panel(6, "Angoff ratings",
          p("One file for all cuts: columns ", code("cut"), " and ", code("item"), ", then one column per panelist.",
            "Add a ", code("round"), " column to compare rounds. A long file with ", code("cut, item, panelist, rating"), " also works."),
          p("Cut names must match the performance levels you named on Start here."),
          fileInput(ns("up_ratings"), "Ratings CSV", accept = ".csv"),
          downloadLink(ns("tpl_ratings"), "Download template")),
        panel(6, "Optional data",
          fileInput(ns("up_items"), "Item parameters CSV (item, a, b, c; or b1, b2 ... with model)", accept = ".csv"),
          fileInput(ns("up_scores"), "Examinee scores CSV (score, optional level and borderline)", accept = ".csv"),
          downloadLink(ns("tpl_items"), "Item template"), " · ", downloadLink(ns("tpl_scores"), "Scores template"),
          helpText("level: the performance level judges gave the examinee. borderline: the name of the cut the examinee sits on, blank for the others."))),
      fluidRow(box(width = 12, title = "Include panelists", status = "warning", solidHeader = TRUE,
        p("Untick a panelist to see how the cuts change without them (sensitivity analysis). Report any exclusion and the reason for it. With none ticked, all are used."),
        uiOutput(ns("include_ui")))),
      fluidRow(box(width = 12, title = "Ratings in the selected round", tbl_output(ns("ratings_tbl"))))
    ),

    tabItem("m_angoff",
      fluidRow(panel(12, "Settings", fluidRow(
        column(4, selectInput(ns("variant"), "Ratings", c("Probabilities or expected points" = "modified", "Yes/no (1 or 0)" = "yesno"))),
        column(4, selectInput(ns("scale"), "Scale", c("0 to 1, or points" = "points", "0 to 100 percent" = "percent"))),
        column(4, selectInput(ns("center"), "Panel cut", c("Mean" = "mean", "Median" = "median")))),
        helpText("Yes/no ratings push low cuts lower and high cuts higher, so they exaggerate the distance between levels.",
                 "For items worth more than one point (extended Angoff), add a max_points column to the item file."))),
      fluidRow(tabBox(width = 12,
        tabPanel("Cut scores", plotOutput(ns("ang_plot"), height = 380), tbl_output(ns("ang_cuts")), uiOutput(ns("ang_note"))),
        tabPanel("Items",
          sliderInput(ns("sd_flag"), "Flag items whose rating SD exceeds this share of the item maximum", 0.05, 0.30, 0.15, 0.01),
          p("Flagged items are the ones to discuss before the next round (Cizek & Bunch, 2007)."), tbl_output(ns("items_tbl"))),
        tabPanel("Panelists",
          p("z: distance from the panel mean in SDs. influence: how far the panel cut moves because of this panelist.",
            "r_panel: correlation with the rest of the panel. rmsd: typical difference from the rest.",
            "consistency: 1 when ratings follow the item parameters exactly (after van der Linden, 1982).",
            "Use these to guide discussion, not to remove people."),
          tbl_output(ns("panelists_tbl"))),
        tabPanel("Agreement",
          p("The ICCs describe how alike the item ratings are (Shrout & Fleiss, 1979). The SEs describe the cut: with these items,",
            "and with items sampled from a larger pool (Brennan & Lockwood, 1980)."), tbl_output(ns("agree_tbl"))),
        tabPanel("Rounds",
          p("Panelists usually converge after discussion, so the SD of their cuts should shrink (Hurtz & Auerbach, 2003)."),
          tbl_output(ns("rounds_tbl")))))
    ),

    tabItem("m_order",
      fluidRow(panel(12, "Distance between cuts",
        p("The same panelists set every cut, so the cuts are correlated. These standard errors allow for that.",
          "If an interval reaches zero, the panel has not clearly separated the two levels."),
        h4("Angoff (raw score)"), tbl_output(ns("gap_ang")), h4("Bookmark (θ)"), tbl_output(ns("gap_bm")))),
      fluidRow(panel(12, "Judgments in the wrong order",
        p("Each higher level should ask for a higher rating on every item. Take reversals back to the panel for discussion."),
        uiOutput(ns("order_text")), h4("Panelists whose own Angoff cuts are reversed"), tbl_output(ns("order_pans")),
        h4("Item ratings that are reversed"), tbl_output(ns("order_items"))))
    ),

    tabItem("m_bookmark", fluidRow(
      panel(4, "Settings",
        sliderInput(ns("rp"), "Response probability (RP)", 0.5, 0.8, 0.67, 0.01),
        checkboxInput(ns("rp_huynh"), "Adjust RP for guessing: (2 + c) / 3 per item (Huynh, 2006)", FALSE),
        selectInput(ns("D"), "Scaling constant D of the item parameters", c("1.7", "1")),
        selectInput(ns("convention"), "The bookmark marks", c("the last page mastered" = "last_mastered", "the first page not mastered" = "first_not_mastered")),
        selectInput(ns("rule"), "Panelist cut location", c("The page" = "page", "Midpoint to the next page" = "midpoint")),
        selectInput(ns("bm_center"), "Panel cut", c("Median" = "median", "Mean" = "mean")),
        h4("Bookmark pages"),
        text_table("bm_text", demo_bookmarks, 13, "One row per panelist and one column per cut. The table column is optional. With it, the standard errors allow for discussion within tables.")),
      panel(8, "Cut scores", plotOutput(ns("bm_plot"), height = 360), tbl_output(ns("bm_cuts"))),
      box(width = 8, title = "Ordered item booklet", tbl_output(ns("booklet"))))),

    tabItem("m_compromise", fluidRow(
      panel(6, "Hofstee (1983)",
        text_table("hof_text", demo_hofstee, 5, "Panel means, one row per cut. Cuts are raw scores. Fail rates are the percentage of examinees below that cut."),
        tbl_output(ns("hof_tbl"))),
      panel(6, "Beuk (1984)",
        text_table("beuk_text", demo_beuk, 13, "One row per panelist and cut. Scores are raw scores. pass_rate is the percentage expected at or above that cut."),
        tbl_output(ns("beuk_tbl"))))),

    tabItem("m_examinee", fluidRow(
      panel(6, "Contrasting groups",
        p("Judges place examinees in performance levels without seeing scores (Livingston & Zieky, 1982). Uses the level column of the scores file."),
        selectInput(ns("cg_method"), "Method", c("Fewest misplaced examinees" = "misclassification", "Logistic regression" = "logistic")),
        sliderInput(ns("cg_cost"), "Cost of placing an examinee too high relative to too low", 0.25, 4, 1, 0.25),
        tbl_output(ns("cg_tbl")),
        p(em("Counts are used, so this assumes the judged groups are in their population proportions."))),
      panel(6, "Borderline groups",
        p("Each cut is the median score of the examinees judged to sit on it (Livingston & Zieky, 1982). Uses the borderline column of the scores file."),
        tbl_output(ns("bg_tbl"))))),

    tabItem("m_summary",
      fluidRow(panel(12, "Cut scores from all methods",
        p("A spread across methods is evidence about the uncertainty of the standard (Hambleton & Pitoniak, 2006)."),
        plotOutput(ns("compare_plot"), height = 300), tbl_output(ns("compare")), br(),
        downloadButton(ns("dl_csv"), "Download summary (CSV)"), downloadButton(ns("dl_report"), "Download report (HTML)"))),
      fluidRow(panel(12, "Examinees in each performance level",
        selectInput(ns("impact_method"), "Method", c("Angoff", "Bookmark", "Hofstee", "Beuk", "Contrasting groups", "Borderline groups")),
        tbl_output(ns("impact")), plotOutput(ns("impact_plot"), height = 320))))
  )
}

# ---- Server -----------------------------------------------------------------

# level_text, rounding, missing and why are reactives from the main app.
multiple_server <- function(id, level_text, rounding, missing, why) moduleServer(id, function(input, output, session) {
  rv <- reactiveValues(ratings = NULL, items = NULL, scores = NULL, msg = "")
  load_demo <- function() {
    read <- function(f) utils::read.csv(file.path("data", f), stringsAsFactors = FALSE)
    rv$ratings <- ratings_by_round(read("multiple_angoff.csv"))
    rv$items <- read("multiple_items.csv"); rv$scores <- read("multiple_scores.csv")
    rv$msg <- "Demo data loaded (synthetic: 30 items, 12 panelists, 3 cuts, 2 rounds, 2,000 examinees)."
  }
  load_demo()
  observeEvent(input$load_demo, load_demo())
  output$status <- renderText(rv$msg)
  output$dl_demo <- demo_download("demo_data_multiple_cuts.zip", c("multiple_angoff.csv", "multiple_items.csv", "multiple_scores.csv"),
                                  list(multiple_bookmarks = demo_bookmarks, multiple_hofstee = demo_hofstee, multiple_beuk = demo_beuk))

  upload <- function(name, what, store) observeEvent(input[[name]], tryCatch({
    store(utils::read.csv(input[[name]]$datapath, stringsAsFactors = FALSE, check.names = FALSE))
    rv$msg <- paste(what, "uploaded.")
  }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10)))
  lower <- function(d, cols) { names(d) <- tolower(names(d)); need_columns(d, cols); d }
  upload("up_ratings", "Ratings", function(d) rv$ratings <- ratings_by_round(d))
  upload("up_items", "Item parameters", function(d) rv$items <- lower(d, "item"))
  upload("up_scores", "Examinee scores", function(d) rv$scores <- lower(d, "score"))

  levels <- reactive(try_calc(parse_levels(level_text())))
  cut_names <- reactive(levels()[-1])
  template <- function(file, make) downloadHandler(file, function(f) utils::write.csv(make(), f, row.names = FALSE, na = ""))
  output$tpl_ratings <- template("ratings_template.csv", function()
    data.frame(round = 1, cut = rep(cut_names(), each = 3), item = paste0("item", 1:3), Panelist1 = NA, Panelist2 = NA))
  output$tpl_items <- template("item_parameters_template.csv", function() data.frame(item = paste0("item", 1:3), a = 1, b = 0, c = 0))
  output$tpl_scores <- template("examinee_scores_template.csv", function()
    data.frame(score = seq_along(levels()), level = levels(), borderline = c("", cut_names())))

  # ---- Angoff
  observeEvent(rv$ratings, {
    r <- names(rv$ratings)
    updateSelectInput(session, "round", choices = stats::setNames(rev(r), paste("Round", rev(r))), selected = r[length(r)])
  })
  round_used <- reactive({
    r <- names(rv$ratings)
    if (isTRUE(input$round %in% r)) input$round else r[length(r)]
  })
  panel_names <- reactive(unique(unlist(lapply(rv$ratings, function(r) colnames(r[[1]])))))
  output$include_ui <- renderUI(checkboxGroupInput(session$ns("include"), NULL, panel_names(), selected = panel_names(), inline = TRUE))

  angoff_round <- function(r) {
    m <- rv$ratings[[r]]
    m <- stats::setNames(m[match_cuts(names(m), cut_names(), "The ratings file")], cut_names())
    keep <- colnames(m[[1]])
    if (any(input$include %in% keep)) keep <- intersect(keep, input$include)
    m <- lapply(m, function(x) x[, keep, drop = FALSE])
    mp <- rv$items$max_points[match(rownames(m[[1]]), rv$items$item)] %||% 1
    if (anyNA(mp)) stop("The item file needs a max_points value for every rated item.", call. = FALSE)
    ss$angoff(m, max_points = mp, scale = input$scale, variant = input$variant, center = input$center, missing = missing())
  }
  ang <- reactive(try_calc(angoff_round(round_used())))
  irt <- reactive(try_calc({
    if (is.null(rv$items)) stop("Upload item parameters on the Data page.", call. = FALSE)
    ss$irt_items(rv$items, D = as.numeric(input$D))
  }))
  # Parameters of the rated items only, or NULL when some are missing.
  rated_irt <- reactive({
    i <- match(rownames(ang()$ratings[[1]]), rv$items$item)
    if (!length(i) || anyNA(i)) NULL else or_null(ss$irt_items(rv$items[i, ], D = as.numeric(input$D)))
  })
  cut_table <- function(x, ...) data.frame(x$cuts[c("cut", "estimate", "se", "lower", "upper")], ..., check.names = FALSE)

  output$ratings_tbl <- tbl_render(function() {
    r <- rv$ratings[[round_used()]]
    do.call(rbind, lapply(names(r), function(k) data.frame(cut = k, item = rownames(r[[k]]), r[[k]], check.names = FALSE, row.names = NULL)))
  })
  angoff_table <- reactive({
    x <- ang(); d <- cut_table(x, sd_panelists = x$cuts$sd, percent_correct = 100 * x$cuts$estimate / x$max_score)
    if (!is.null(it <- rated_irt())) { d$theta <- ss$theta_from_raw(d$estimate, it); d$csem <- ss$csem(d$theta, it) }
    d
  })
  output$ang_cuts <- tbl_render(angoff_table)
  output$ang_plot <- renderPlot(plot(ang()))
  output$ang_note <- renderUI(tagList(
    p("se is the standard error of each cut, and lower and upper are its 95% limits.",
      if (!is.null(rated_irt())) "csem is the measurement error of an examinee's raw score at the cut. Compare it with the distance between cuts: when neighbouring cuts are only a csem or so apart, many examinees near them could land in either level."),
    if (ang()$n_missing > 0) p(style = "color:#dd4b39;", ang()$n_missing, " missing ratings were filled. Complete them before reporting.")))
  output$items_tbl <- tbl_render(function() {
    d <- ss$item_summary(ang(), input$sd_flag); d$flag <- ifelse(d$flag, "Discuss", ""); d[order(d$flag == ""), ]
  })
  output$panelists_tbl <- tbl_render(function() ss$panelist_summary(ang(), items = rated_irt()), page = 12)
  output$agree_tbl <- tbl_render(function() try_calc(ss$agreement(ang())), digits = 3)
  output$rounds_tbl <- tbl_render(function() {
    validate(need(length(rv$ratings) > 1, "The ratings file has one round. Add a round column to compare rounds."))
    try_calc(ss$round_change(sapply(names(rv$ratings), angoff_round, simplify = FALSE)))
  })

  # ---- Bookmark
  bm <- reactive(try_calc({
    d <- parse_table(input$bm_text)
    k <- tolower(names(d)) %in% c("panelist", "table"); names(d)[k] <- tolower(names(d)[k])
    pages <- as.matrix(d[!k]); pages <- pages[, match_cuts(colnames(pages), cut_names(), "The bookmark table"), drop = FALSE]
    colnames(pages) <- cut_names(); if (!is.null(d$panelist)) rownames(pages) <- d$panelist
    ss$bookmark(pages, ss$ordered_booklet(irt(), if (isTRUE(input$rp_huynh)) "huynh" else input$rp), items = irt(),
                convention = input$convention, rule = input$rule, center = input$bm_center, table = d$table)
  }))
  output$bm_cuts <- tbl_render(function() cut_table(bm(), raw = bm()$raw$estimate, raw_se = bm()$raw$se))
  output$bm_plot <- renderPlot(plot(bm()))
  output$booklet <- tbl_render(function() bm()$booklet, digits = 3)

  # ---- Order and distance
  output$gap_ang <- tbl_render(function() try_calc(ss$cut_gaps(ang())))
  output$gap_bm <- tbl_render(function() try_calc(ss$cut_gaps(bm())))
  reversed <- reactive(ss$order_check(ang()))
  output$order_text <- renderUI({
    n <- nrow(reversed()$items); total <- length(ang()$ratings[[1]]) * (length(cut_names()) - 1)
    p(if (nrow(reversed()$panel)) strong("The panel's Angoff cuts are not in increasing order. "),
      sprintf("%d of %d pairs of Angoff ratings (%.1f%%) give a higher level a lower rating.", n, total, 100 * n / total))
  })
  none <- function(d) if (NROW(d)) d[order(d$difference), ] else data.frame(Result = "None")
  output$order_pans <- tbl_render(function() none(reversed()$panelists))
  output$order_items <- tbl_render(function() none(reversed()$items))

  # ---- Compromise and examinee-centred
  scores <- reactive({
    validate(need(!is.null(rv$scores), "Upload examinee scores on the Data page."))
    rv$scores$score
  })
  hof <- reactive(try_calc({
    d <- parse_table(input$hof_text, c("cut", "min_cut", "max_cut", "min_fail", "max_fail"))
    d <- d[match_cuts(d$cut, cut_names(), "The Hofstee table"), ]
    suppressWarnings(ss$hofstee(scores(), d$min_cut, d$max_cut, d$min_fail, d$max_fail, levels = cut_names()))
  }))
  output$hof_tbl <- tbl_render(function() data.frame(cut = cut_names(), estimate = hof()$cuts$estimate, percent_below = hof()$details$observed_fail,
    note = ifelse(is.na(hof()$cuts$estimate), "The line does not cross the scores inside these limits.", "")))
  bk <- reactive(try_calc({
    d <- parse_table(input$beuk_text, c("cut", "panelist", "score", "pass_rate"))
    match_cuts(unique(d$cut), cut_names(), "The Beuk table")
    if (anyDuplicated(d[c("cut", "panelist")])) stop("The Beuk table has a panelist twice for the same cut.", call. = FALSE)
    pans <- unique(d$panelist)
    wide <- function(v) vapply(cut_names(), function(k) { z <- d[tolower(d$cut) == tolower(k), ]; as.numeric(z[[v]][match(pans, z$panelist)]) }, numeric(length(pans)))
    ss$beuk(scores(), wide("score"), wide("pass_rate"), levels = cut_names())
  }))
  output$beuk_tbl <- tbl_render(function() cut_table(bk(), percent_at_or_above = bk()$details$observed_pass))
  recode <- function(x, to) to[match(tolower(trimws(x)), tolower(to))]
  cg <- reactive(try_calc({
    scores(); if (is.null(rv$scores$level)) stop("The scores file needs a level column.", call. = FALSE)
    ss$contrasting_groups(scores(), recode(rv$scores$level, levels()), levels(), method = input$cg_method, false_pass_cost = input$cg_cost)
  }))
  output$cg_tbl <- tbl_render(function() data.frame(cut = cg()$levels, estimate = cg()$cuts$estimate,
    placed_too_high_pct = 100 * cg()$details$false_pass, placed_too_low_pct = 100 * cg()$details$false_fail))
  bg <- reactive(try_calc({
    scores(); if (is.null(rv$scores$borderline)) stop("The scores file needs a borderline column.", call. = FALSE)
    ss$borderline_group(scores(), recode(rv$scores$borderline, cut_names()), cut_names())
  }))
  output$bg_tbl <- tbl_render(function() cut_table(bg(), examinees = bg()$cuts$n))

  # ---- Summary
  results <- reactive({
    levels()
    Filter(Negate(is.null), list(Angoff = or_null(ang()), Bookmark = or_null(bm()), Hofstee = or_null(hof()), Beuk = or_null(bk()),
                                 "Contrasting groups" = or_null(cg()), "Borderline groups" = or_null(bg())))
  })
  all_cuts <- reactive({
    validate(need(length(results()) > 0, "No method has usable data yet."))
    try_calc(do.call(ss$compare_cuts, c(results(), list(scores = rv$scores$score, rounding = rounding()))))
  })
  output$compare <- tbl_render(all_cuts, page = 18)
  output$compare_plot <- renderPlot({
    d <- all_cuts(); m <- unique(d$method); y <- length(m) + 1 - match(d$method, m)
    col <- rep_len(cut_cols, length(cut_names()))[match(d$cut, cut_names())]
    lo <- d$raw - 2 * d$se; hi <- d$raw + 2 * d$se; ok <- !is.na(lo) & d$se > 0
    op <- par(mar = c(4, 10, 2.5, 1)); on.exit(par(op))
    plot(d$raw, y, xlim = range(d$raw, lo, hi, na.rm = TRUE), ylim = c(0.5, length(m) + 0.5), yaxt = "n", pch = 19, cex = 1.4, col = col,
         xlab = "Raw cut score (line: ±2 SE where available)", ylab = "")
    segments(lo[ok], y[ok], hi[ok], y[ok], col = col[ok], lwd = 2)
    axis(2, at = rev(seq_along(m)), labels = m, las = 1)
    legend("top", cut_names(), pch = 19, col = rep_len(cut_cols, length(cut_names())), horiz = TRUE, bty = "n", inset = c(0, -0.14), xpd = TRUE)
  })
  chosen <- reactive({
    x <- results()[[input$impact_method]]
    validate(need(!is.null(x), "That method has no usable data yet.")); x
  })
  impact_table <- reactive(try_calc(ss$impact(chosen(), scores(), levels = levels(), rounding = rounding())))
  output$impact <- tbl_render(impact_table, digits = 1)
  output$impact_plot <- renderPlot(try_calc(plot(chosen(), type = "scores", scores = scores())))

  output$dl_csv <- downloadHandler("standard_setting_summary.csv", function(f) utils::write.csv(all_cuts(), f, row.names = FALSE))
  output$dl_report <- downloadHandler("standard_setting_report.html", function(f) {
    section <- function(title, make) { d <- or_null(make()); if (!is.null(d)) paste0("<h2>", title, "</h2>", html_table(d)) }
    write_report(f, paste0("Multiple cut scores. Performance levels, lowest first: ", paste(levels(), collapse = ", "), "."), why(), c(
      section(paste("Angoff cuts, round", esc(round_used())), angoff_table),
      section("Distance between the Angoff cuts", function() ss$cut_gaps(ang())),
      section("Agreement among panelists", function() ss$agreement(ang())),
      paste0("<h2>All methods</h2><p>Rounding rule: ", rounding(), ".</p>", html_table(all_cuts())),
      section(paste("Examinees in each level,", input$impact_method), impact_table)))
  })
})
