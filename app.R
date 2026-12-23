# Standard Setting
# A shinydashboard app for computing and evaluating cut scores.
# Methods: modified Angoff, Bookmark, Hofstee, Beuk, contrasting groups,
# borderline group. Computations live in R/standard_setting.R.

library(shiny)
library(shinydashboard)

if (!exists("angoff_summary")) source("R/standard_setting.R", local = TRUE)
if (!exists("several_ui")) source("R/several_cuts.R", local = TRUE)

HAS_DT <- requireNamespace("DT", quietly = TRUE)

tbl_output <- function(id) if (HAS_DT) DT::DTOutput(id) else tableOutput(id)
tbl_render <- function(expr, digits = 2, page = 10) {
  if (HAS_DT) {
    DT::renderDT({
      d <- expr()
      num <- vapply(d, is.numeric, logical(1))
      d[num] <- lapply(d[num], round, digits)
      DT::datatable(d, rownames = FALSE,
                    options = list(pageLength = page, scrollX = TRUE, dom = "tip"))
    })
  } else {
    renderTable(expr(), digits = digits)
  }
}

read_demo <- function(f) read.csv(file.path("data", f), stringsAsFactors = FALSE,
                                  check.names = FALSE)

# Pass boundary on an integer-score histogram: pass if score >= cut, so the
# line sits half a point below the lowest passing integer score.
pass_line <- function(cut) ceiling(cut - 1e-9) - 0.5

fmt <- function(x, d = 2) ifelse(is.na(x), "–", formatC(x, format = "f", digits = d))

# ---- UI ---------------------------------------------------------------------

header <- dashboardHeader(title = "Standard Setting", titleWidth = 260)

sidebar <- dashboardSidebar(
  width = 260,
  sidebarMenu(
    id = "tabs",
    menuItem("Start here", tabName = "start", icon = icon("compass")),
    menuItem("Data", tabName = "data", icon = icon("table")),
    menuItem("Angoff", tabName = "angoff", icon = icon("users")),
    menuItem("Bookmark", tabName = "bookmark", icon = icon("bookmark")),
    menuItem("Compromise (Hofstee/Beuk)", tabName = "compromise", icon = icon("scale-balanced")),
    menuItem("Examinee-centred", tabName = "examinee", icon = icon("user-check")),
    menuItem("One or several cuts", tabName = "several", icon = icon("layer-group")),
    menuItem("Summary & report", tabName = "summary", icon = icon("file-lines")),
    menuItem("References", tabName = "refs", icon = icon("book"))
  ),
  hr(),
  conditionalPanel("input.tabs != 'several'", style = "padding: 0 15px;",
      selectInput("round", "Angoff round to analyse", c("Round 2" = "r2", "Round 1" = "r1")),
      selectInput("rounding", "Rounding of raw cut",
                  c("Round up (conservative)" = "up", "Nearest integer" = "nearest",
                    "Round down" = "down", "No rounding" = "none")),
      helpText("Examinees pass when their raw score is at or above the rounded cut.")
  )
)

# Download links under shinylive (static site): see the comment in the script.
shinylive_download_fix <- tags$script(HTML(r"---(
// Shinylive: browser-initiated downloads bypass the in-browser server, so fetch the file
// from the page (which the service worker does serve) and save it as a blob.
(function () {
  if (!/\/app_[^/]+\//.test(window.location.pathname)) return;
  document.addEventListener("click", async function (e) {
    var a = e.target.closest && e.target.closest("a.shiny-download-link");
    if (!a || !a.getAttribute("href") || a.classList.contains("disabled")) return;
    e.preventDefault(); e.stopImmediatePropagation();
    try {
      var r = await fetch(a.href);
      if (!r.ok) throw new Error("HTTP " + r.status);
      var cd = r.headers.get("content-disposition") || "";
      var m = /filename\*=UTF-8''([^;]+)|filename="?([^";]+)"?/i.exec(cd);
      var name = m ? decodeURIComponent(m[1] || m[2]) : (a.id || "download");
      var url = URL.createObjectURL(await r.blob());
      var tmp = document.createElement("a");
      tmp.href = url; tmp.download = name; document.body.appendChild(tmp); tmp.click(); tmp.remove();
      setTimeout(function () { URL.revokeObjectURL(url); }, 10000);
    } catch (err) {
      alert("Download failed: " + err.message);
    }
  }, true);
})();
)---"))

body <- dashboardBody(
  tags$head(shinylive_download_fix),
  tags$head(tags$style(HTML("
    .content-wrapper { background-color: #f4f6f9; }
    .small-box h3 { font-size: 30px; }
    .ref p { margin-bottom: 8px; padding-left: 2em; text-indent: -2em; }
    .box-title { font-weight: 600; }
  "))),
  tabItems(
    # ---- Start ---------------------------------------------------------------
    tabItem("start",
      fluidRow(
        box(width = 8, title = "What this app does", status = "primary", solidHeader = TRUE,
          p("Standard setting turns expert judgement into a cut score on a test.",
            "This app computes cut scores with several established methods,",
            "reports how precise they are, and shows what each cut would mean for examinees."),
          tags$ol(
            tags$li(strong("Data:"), " load the demo data or upload your own CSVs (templates on the Data page)."),
            tags$li(strong("Angoff:"), " cut score, standard error, inter-rater agreement, items and panelists to discuss, and round-to-round change."),
            tags$li(strong("Bookmark:"), " ordered item booklet from IRT parameters and the cut implied by panelists' bookmarks."),
            tags$li(strong("Compromise:"), " Hofstee and Beuk cuts that balance an absolute standard against acceptable failure rates."),
            tags$li(strong("Examinee-centred:"), " contrasting-groups and borderline-group cuts from judged examinees."),
            tags$li(strong("One or several cuts:"), " set several performance levels from one panel, with the precision of the distance between cuts and a check on their order."),
            tags$li(strong("Summary:"), " all cuts side by side with impact, and a downloadable report.")
          ),
          p(em("The demo data are synthetic and exist only to illustrate the methods."))
        ),
        box(width = 4, title = "Good-practice checklist", status = "info", solidHeader = TRUE,
          p("Drawn from Cizek & Bunch (2007), Hambleton & Pitoniak (2006) and the",
            em("Standards"), " (AERA, APA & NCME, 2014, Standards 5.21–5.23)."),
          tags$ul(
            tags$li("Write the performance level descriptor and describe the borderline (minimally competent) candidate before rating."),
            tags$li("Train panelists and let them take the test; run a practice round."),
            tags$li("Use at least two rounds, with normative feedback (other panelists' ratings) and discussion between rounds."),
            tags$li("Show impact data (pass rates) before the final round."),
            tags$li("Report the standard error of the cut and inter-rater agreement."),
            tags$li("Collect panelist evaluations of the process (procedural validity; Kane, 1994)."),
            tags$li("Compare against a second method or external evidence where possible."),
            tags$li("The policy body, not the panel, adopts the final cut, informed by the SE and impact.")
          )
        )
      )
    ),

    # ---- Data ----------------------------------------------------------------
    tabItem("data",
      fluidRow(
        box(width = 12, status = "primary",
          actionButton("load_demo", "Load demo data", icon = icon("database"), class = "btn-primary"),
          span(style = "margin-left: 12px;", textOutput("data_status", inline = TRUE))
        )
      ),
      fluidRow(
        box(width = 6, title = "Angoff ratings", status = "primary", solidHeader = TRUE,
          p("One row per item, one column per panelist. First column is the item ID.",
            "Values are the probability (0–1) or percentage (0–100) that a borderline candidate answers correctly."),
          fileInput("up_r1", "Round 1 CSV", accept = ".csv"),
          fileInput("up_r2", "Round 2 CSV", accept = ".csv"),
          downloadLink("tpl_angoff", "Download template")
        ),
        box(width = 6, title = "Optional data", status = "primary", solidHeader = TRUE,
          fileInput("up_items", "Item parameters CSV (Item, a, b, c; 3PL, D = 1.7)", accept = ".csv"),
          fileInput("up_scores", "Examinee scores CSV (Score, optional Group = Master / Nonmaster / Borderline)", accept = ".csv"),
          downloadLink("tpl_items", "Item template"), " · ",
          downloadLink("tpl_scores", "Scores template")
        )
      ),
      fluidRow(
        box(width = 6, title = "Add a panelist", status = "warning", solidHeader = TRUE,
          collapsible = TRUE, collapsed = TRUE,
          p("Type one panelist's ratings and add them to the selected round."),
          fluidRow(
            column(6, textInput("new_rater", "Panelist name")),
            column(6, selectInput("new_round", "Round", c("Round 2" = "r2", "Round 1" = "r1")))
          ),
          uiOutput("new_rater_inputs"),
          actionButton("add_rater", "Add panelist", icon = icon("plus"))
        ),
        box(width = 6, title = "Include panelists", status = "warning", solidHeader = TRUE,
          p("Untick a panelist to see how the cut changes without them (sensitivity analysis).",
            "Report any exclusion and the reason for it."),
          uiOutput("include_ui")
        )
      ),
      fluidRow(
        box(width = 12, title = "Ratings in the selected round", tbl_output("ratings_tbl"))
      )
    ),

    # ---- Angoff --------------------------------------------------------------
    tabItem("angoff",
      fluidRow(
        valueBoxOutput("vb_cut", width = 3),
        valueBoxOutput("vb_se", width = 3),
        valueBoxOutput("vb_icc", width = 3),
        valueBoxOutput("vb_impact", width = 3)
      ),
      fluidRow(
        tabBox(width = 12,
          tabPanel("Cut score",
            fluidRow(
              column(7, plotOutput("angoff_rater_plot", height = 330)),
              column(5, uiOutput("angoff_text"))
            )
          ),
          tabPanel("Items",
            sliderInput("sd_flag", "Flag items whose rating SD exceeds", 0.05, 0.30, 0.15, 0.01),
            p("Flagged items are the ones to discuss before the next round (Cizek & Bunch, 2007)."),
            plotOutput("angoff_item_plot", height = 300),
            tbl_output("item_tbl")
          ),
          tabPanel("Panelists",
            p("z: distance of the panelist's cut from the panel mean in SDs.",
              "r_panel: correlation of the panelist's ratings with the rest of the panel.",
              "r_easiness: correlation with item easiness from IRT b-parameters, a simple consistency check inspired by van der Linden (1982).",
              "Flags (|z| > 2 or r_panel < .50) are prompts for discussion, not grounds for automatic removal."),
            tbl_output("rater_tbl")
          ),
          tabPanel("Agreement",
            uiOutput("agreement_text")
          ),
          tabPanel("Rounds",
            p("Panelists usually converge after discussion and feedback: the spread of panelist cuts should shrink",
              "from round 1 to round 2 (Hurtz & Auerbach, 2003)."),
            plotOutput("round_plot", height = 300),
            tbl_output("round_tbl")
          ),
          tabPanel("Impact",
            p("Distribution of examinee raw scores with the Angoff cut and its ±2 SE band.",
              "Show this to panelists before the final round."),
            plotOutput("impact_plot", height = 330)
          )
        )
      )
    ),

    # ---- Bookmark ------------------------------------------------------------
    tabItem("bookmark",
      fluidRow(
        box(width = 4, title = "Settings", status = "primary", solidHeader = TRUE,
          sliderInput("rp", "Response probability (RP)", 0.5, 0.8, 0.67, 0.01),
          helpText("RP67 is the most common choice. Changing RP changes the booklet order and the cut."),
          checkboxInput("rp_huynh", "Adjust RP for guessing: (2 + c) / 3 per item (Huynh, 2006)", FALSE),
          textInput("bookmarks", "Panelists' bookmark pages (comma-separated)", "18, 19, 20, 17, 21, 19, 18, 20"),
          helpText("Enter the LAST page the borderline candidate masters (answers correctly with probability RP).",
                   "If panelists were told to bookmark the first page NOT mastered, subtract 1 from each page."),
          radioButtons("bm_rule", "Panelist cut location",
                       c("RP location of the last mastered page (standard)" = "page",
                         "Midpoint to the next page (alternative)" = "midpoint")),
          uiOutput("bm_text")
        ),
        box(width = 8, title = "Ordered item booklet", status = "primary", solidHeader = TRUE,
          plotOutput("bm_plot", height = 300),
          tbl_output("oib_tbl")
        )
      )
    ),

    # ---- Compromise ----------------------------------------------------------
    tabItem("compromise",
      fluidRow(
        box(width = 6, title = "Hofstee (1983)", status = "primary", solidHeader = TRUE,
          p("Panel means of each panelist's answers to four questions."),
          fluidRow(
            column(6, numericInput("h_kmin", "Lowest acceptable cut (% correct)", 55, 0, 100),
                      numericInput("h_fmin", "Lowest acceptable fail rate (%)", 10, 0, 100)),
            column(6, numericInput("h_kmax", "Highest acceptable cut (% correct)", 80, 0, 100),
                      numericInput("h_fmax", "Highest acceptable fail rate (%)", 50, 0, 100))
          ),
          plotOutput("hofstee_plot", height = 320),
          uiOutput("hofstee_text")
        ),
        box(width = 6, title = "Beuk (1984)", status = "primary", solidHeader = TRUE,
          p("Each panelist gives a cut (% correct) and the pass rate they expect. Comma-separated, same order."),
          textInput("beuk_cuts", "Panelist cuts (% correct)", "70, 65, 72, 68, 75, 66, 70, 73"),
          textInput("beuk_pass", "Expected pass rates (%)", "40, 50, 35, 45, 30, 55, 40, 35"),
          plotOutput("beuk_plot", height = 320),
          uiOutput("beuk_text")
        )
      )
    ),

    # ---- Examinee-centred ----------------------------------------------------
    tabItem("examinee",
      fluidRow(
        box(width = 6, title = "Contrasting groups", status = "primary", solidHeader = TRUE,
          p("Experts who know the examinees classify them as Master or Nonmaster without seeing scores.",
            "The cut minimises misclassification (Livingston & Zieky, 1982)."),
          sliderInput("fp_weight", "Cost of passing a nonmaster relative to failing a master", 0.25, 4, 1, 0.25),
          plotOutput("cg_plot", height = 300),
          uiOutput("cg_text")
        ),
        box(width = 6, title = "Borderline group", status = "primary", solidHeader = TRUE,
          p("The cut is the median score of examinees judged to be borderline (Livingston & Zieky, 1982)."),
          plotOutput("bg_plot", height = 300),
          uiOutput("bg_text")
        )
      )
    ),

    # ---- One or several cuts -------------------------------------------------
    tabItem("several", several_ui("several")),

    # ---- Summary -------------------------------------------------------------
    tabItem("summary",
      fluidRow(
        box(width = 12, title = "Cut scores from all methods", status = "primary", solidHeader = TRUE,
          p("Different methods rarely agree exactly; a spread across methods is evidence about the uncertainty",
            "of the standard (Hambleton & Pitoniak, 2006). Present the recommended cut with its SE and impact to the policy body."),
          tbl_output("summary_tbl"),
          br(),
          downloadButton("dl_summary", "Download summary (CSV)"),
          downloadButton("dl_report", "Download report (HTML)")
        )
      ),
      fluidRow(
        box(width = 12, title = "Cuts on the score distribution", plotOutput("summary_plot", height = 330))
      )
    ),

    # ---- References ----------------------------------------------------------
    tabItem("refs",
      box(width = 12, title = "References", status = "primary", solidHeader = TRUE, class = "ref",
        div(class = "ref",
          p("American Educational Research Association, American Psychological Association, & National Council on Measurement in Education. (2014). ", em("Standards for educational and psychological testing."), " AERA."),
          p("Angoff, W. H. (1971). Scales, norms, and equivalent scores. In R. L. Thorndike (Ed.), ", em("Educational measurement"), " (2nd ed., pp. 508–600). American Council on Education."),
          p("Beuk, C. H. (1984). A method for reaching a compromise between absolute and relative standards in examinations. ", em("Journal of Educational Measurement, 21"), "(2), 147–152."),
          p("Brennan, R. L., & Lockwood, R. E. (1980). A comparison of the Nedelsky and Angoff cutting score procedures using generalizability theory. ", em("Applied Psychological Measurement, 4"), "(2), 219–240."),
          p("Cizek, G. J. (Ed.). (2012). ", em("Setting performance standards: Foundations, methods, and innovations"), " (2nd ed.). Routledge."),
          p("Cizek, G. J., & Bunch, M. B. (2007). ", em("Standard setting: A guide to establishing and evaluating performance standards on tests."), " Sage."),
          p("Hambleton, R. K., & Pitoniak, M. J. (2006). Setting performance standards. In R. L. Brennan (Ed.), ", em("Educational measurement"), " (4th ed., pp. 433–470). American Council on Education/Praeger."),
          p("Hofstee, W. K. B. (1983). The case for compromise in educational selection and grading. In S. B. Anderson & J. S. Helmick (Eds.), ", em("On educational testing"), " (pp. 109–127). Jossey-Bass."),
          p("Hurtz, G. M., & Auerbach, M. A. (2003). A meta-analysis of the effects of modifications to the Angoff method on cutoff scores and judgment consensus. ", em("Educational and Psychological Measurement, 63"), "(4), 584–601."),
          p("Huynh, H. (2006). A clarification on the response probability criterion RP67 for standard settings based on bookmark and item mapping. ", em("Educational Measurement: Issues and Practice, 25"), "(2), 19–20."),
          p("Kane, M. (1994). Validating the performance standards associated with passing scores. ", em("Review of Educational Research, 64"), "(3), 425–461."),
          p("Lewis, D. M., Mitzel, H. C., & Green, D. R. (1996, June). ", em("Standard setting: A bookmark approach."), " Symposium presented at the CCSSO National Conference on Large-Scale Assessment, Phoenix, AZ."),
          p("Livingston, S. A., & Zieky, M. J. (1982). ", em("Passing scores: A manual for setting standards of performance on educational and occupational tests."), " Educational Testing Service."),
          p("Lord, F. M. (1980). ", em("Applications of item response theory to practical testing problems."), " Erlbaum."),
          p("Mitzel, H. C., Lewis, D. M., Patz, R. J., & Green, D. R. (2001). The Bookmark procedure: Psychological perspectives. In G. J. Cizek (Ed.), ", em("Setting performance standards: Concepts, methods, and perspectives"), " (pp. 249–281). Erlbaum."),
          p("Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in assessing rater reliability. ", em("Psychological Bulletin, 86"), "(2), 420–428."),
          p("van der Linden, W. J. (1982). A latent trait method for determining intrajudge inconsistency in the Angoff and Nedelsky techniques of standard setting. ", em("Journal of Educational Measurement, 19"), "(4), 295–308.")
        )
      )
    )
  )
)

ui <- dashboardPage(header, sidebar, body, skin = "blue", title = "Standard Setting")

# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {

  rv <- reactiveValues(r1 = NULL, r2 = NULL, items = NULL, scores = NULL, msg = "No data loaded.")

  load_demo <- function() {
    rv$r1 <- read_demo("angoff_round1.csv")
    rv$r2 <- read_demo("angoff_round2.csv")
    rv$items <- read_demo("item_parameters.csv")
    rv$scores <- read_demo("examinee_scores.csv")
    rv$msg <- "Demo data loaded (synthetic: 30 items, 8 panelists, 2 rounds, 2,000 examinees)."
  }
  load_demo()
  several_server("several")
  observeEvent(input$load_demo, load_demo())

  read_up <- function(f) {
    tryCatch(read.csv(f$datapath, stringsAsFactors = FALSE, check.names = FALSE),
             error = function(e) { showNotification(paste("Could not read file:", conditionMessage(e)), type = "error"); NULL })
  }
  check_ratings <- function(d) {
    if (is.null(d)) return(NULL)
    if (ncol(d) < 2 || !all(vapply(d[-1], is.numeric, logical(1)))) {
      showNotification("Ratings file needs an item column followed by numeric panelist columns.", type = "error")
      return(NULL)
    }
    d
  }
  observeEvent(input$up_r1, { d <- check_ratings(read_up(input$up_r1)); if (!is.null(d)) { rv$r1 <- d; rv$msg <- "Round 1 uploaded." } })
  observeEvent(input$up_r2, { d <- check_ratings(read_up(input$up_r2)); if (!is.null(d)) { rv$r2 <- d; rv$msg <- "Round 2 uploaded." } })
  observeEvent(input$up_items, {
    d <- read_up(input$up_items)
    if (is.null(d)) return()
    if (!all(c("a", "b") %in% names(d))) { showNotification("Item file needs columns a and b (c optional).", type = "error"); return() }
    if (!"c" %in% names(d)) d$c <- 0
    if (!"Item" %in% names(d)) d$Item <- paste0("item", seq_len(nrow(d)))
    rv$items <- d; rv$msg <- "Item parameters uploaded."
  })
  observeEvent(input$up_scores, {
    d <- read_up(input$up_scores)
    if (is.null(d)) return()
    if (!"Score" %in% names(d)) { showNotification("Scores file needs a Score column.", type = "error"); return() }
    rv$scores <- d; rv$msg <- "Examinee scores uploaded."
  })
  output$data_status <- renderText(rv$msg)

  # Templates
  output$tpl_angoff <- downloadHandler("angoff_template.csv", function(f)
    write.csv(data.frame(Item = paste0("item", 1:5), Panelist1 = NA, Panelist2 = NA), f, row.names = FALSE, na = ""))
  output$tpl_items <- downloadHandler("item_parameters_template.csv", function(f)
    write.csv(data.frame(Item = paste0("item", 1:5), a = 1, b = 0, c = 0), f, row.names = FALSE))
  output$tpl_scores <- downloadHandler("examinee_scores_template.csv", function(f)
    write.csv(data.frame(Examinee = paste0("E", 1:3), Score = c(12, 20, 25),
                         Group = c("Nonmaster", "Borderline", "Master")), f, row.names = FALSE))

  # Add a panelist (one input per item; fixes the hard-coded 3-input form)
  output$new_rater_inputs <- renderUI({
    d <- rv[[input$new_round]] %||% rv$r2
    if (is.null(d)) return(p("Load ratings first."))
    ids <- as.character(d[[1]])
    tagList(
      helpText("Enter percentages (0–100)."),
      div(style = "max-height: 320px; overflow-y: auto;",
        fluidRow(lapply(seq_along(ids), function(i)
          column(4, numericInput(paste0("nr_", i), ids[i], value = NA, min = 0, max = 100, step = 1)))))
    )
  })
  observeEvent(input$add_rater, {
    d <- rv[[input$new_round]]
    if (is.null(d)) { showNotification("That round has no data yet.", type = "error"); return() }
    name <- trimws(input$new_rater)
    if (!nzchar(name)) { showNotification("Enter a panelist name.", type = "error"); return() }
    if (name %in% names(d)) { showNotification("That name is already used.", type = "error"); return() }
    vals <- vapply(seq_len(nrow(d)), function(i) as.numeric(input[[paste0("nr_", i)]] %||% NA), numeric(1))
    if (all(is.na(vals))) { showNotification("Enter at least one rating.", type = "error"); return() }
    if (any(vals < 0 | vals > 100, na.rm = TRUE)) { showNotification("Ratings must be between 0 and 100.", type = "error"); return() }
    if (max(as.matrix(d[-1]), na.rm = TRUE) <= 1) vals <- vals / 100
    d[[name]] <- vals
    rv[[input$new_round]] <- d
    showNotification(paste("Added", name), type = "message")
  })

  raw_round <- reactive({
    d <- rv[[input$round]]
    validate(need(!is.null(d), "No ratings loaded for this round. Load the demo data or upload a CSV on the Data page."))
    d
  })

  output$include_ui <- renderUI({
    d <- raw_round()
    checkboxGroupInput("include", NULL, names(d)[-1], selected = names(d)[-1], inline = TRUE)
  })

  ratings <- reactive({
    d <- raw_round()
    keep <- input$include
    if (!is.null(keep)) {
      keep <- intersect(keep, names(d)[-1])
      validate(need(length(keep) >= 1, "Select at least one panelist."))
      d <- d[, c(names(d)[1], keep), drop = FALSE]
    }
    ratings_matrix(d)
  })

  output$ratings_tbl <- tbl_render(function() raw_round(), digits = 2)

  # Item parameters matched to the ratings by item ID (falls back to row
  # order only when the IDs do not overlap but the counts agree).
  items_aligned <- reactive({
    it <- rv$items
    m <- ratings()
    if (is.null(it)) return(NULL)
    idx <- match(rownames(m), as.character(it$Item))
    if (!anyNA(idx)) return(it[idx, , drop = FALSE])
    if (nrow(it) == nrow(m) && all(is.na(idx))) return(it)
    NULL
  })

  # Number of items on the test, used to convert raw scores to % correct.
  test_length <- reactive({
    if (!is.null(rv[[input$round]])) return(nrow(rv[[input$round]]))
    if (!is.null(rv$items)) return(nrow(rv$items))
    max(rv$scores$Score, na.rm = TRUE)
  })

  ang <- reactive(angoff_summary(ratings()))
  agr <- reactive(rater_agreement(ratings()))
  cut_applied <- reactive(apply_rounding(ang()$cut, input$rounding))

  # ---- Angoff outputs
  output$vb_cut <- renderValueBox(valueBox(
    sprintf("%s / %d", fmt(ang()$cut), ang()$n_items),
    sprintf("Angoff cut (%s%%); applied: %s", fmt(ang()$cut_pct, 1), fmt(cut_applied(), 0)),
    icon = icon("flag-checkered"), color = "blue"))
  output$vb_se <- renderValueBox(valueBox(
    fmt(ang()$se), sprintf("SE of cut (%d panelists)", ang()$n_raters),
    icon = icon("arrows-left-right"), color = "purple"))
  output$vb_icc <- renderValueBox({
    a <- agr()
    valueBox(if (is.null(a)) "–" else fmt(a$icc_average), "ICC(2,k) of mean item ratings",
             icon = icon("handshake"), color = "teal")
  })
  output$vb_impact <- renderValueBox({
    s <- rv$scores
    v <- if (is.null(s)) "–" else sprintf("%s%%", fmt(impact(s$Score, cut_applied())["pass_pct"], 1))
    valueBox(v, "Examinees passing at applied cut", icon = icon("chart-column"), color = "green")
  })

  output$angoff_rater_plot <- renderPlot({
    a <- ang()
    rc <- sort(a$rater_cuts)
    op <- par(mar = c(4, 7, 2, 1)); on.exit(par(op))
    plot(rc, seq_along(rc), yaxt = "n", pch = 19, col = "#3c8dbc", cex = 1.4,
         xlim = range(c(rc, a$ci), na.rm = TRUE) + c(-1, 1),
         xlab = "Raw cut score", ylab = "", main = "Panelist cut scores")
    axis(2, at = seq_along(rc), labels = names(rc), las = 1)
    if (!is.na(a$se)) rect(a$ci[1], 0, a$ci[2], length(rc) + 1,
                           col = adjustcolor("#605ca8", 0.15), border = NA)
    abline(v = a$cut, lwd = 2, col = "#605ca8")
    legend("bottomright", c("Panel cut", "95% interval"), lwd = c(2, 8),
           col = c("#605ca8", adjustcolor("#605ca8", 0.3)), bty = "n")
  })

  output$angoff_text <- renderUI({
    a <- ang(); it <- items_aligned()
    extra <- NULL
    if (!is.null(it)) {
      th <- theta_for_raw(a$cut, it)
      if (is.na(th)) {
        extra <- p("The cut is outside the range the test characteristic curve can reach, so it has no θ equivalent.")
      } else {
        cs <- csem_raw(th, it)
        extra <- tagList(
          p(strong("On the IRT scale:"), sprintf(" θ = %s (inverse test characteristic curve).", fmt(th))),
          p(strong("Measurement error at the cut:"), sprintf(" conditional SEM = %s raw points.", fmt(cs)),
            sprintf(" The SE of the cut is %s%% of the conditional SEM.", fmt(100 * a$se / cs, 0)),
            "Both sources of error should be reported to the policy body (Hambleton & Pitoniak, 2006).")
        )
      }
    }
    tagList(
      h4("Interpretation"),
      p(sprintf("The panel's recommended cut is %s of %d raw points (%s%%).",
                fmt(a$cut), a$n_items, fmt(a$cut_pct, 1))),
      p(sprintf("Panelist cuts range from %s to %s (SD %s). The standard error of the cut is SD / √J = %s,",
                fmt(min(a$rater_cuts)), fmt(max(a$rater_cuts)), fmt(a$sd_raters), fmt(a$se)),
        sprintf("so a 95%% interval (t with %d df) is %s to %s.", a$n_raters - 1, fmt(a$ci[1]), fmt(a$ci[2]))),
      if (isTRUE(a$n_imputed > 0)) p(style = "color:#dd4b39;", sprintf(
        "%d missing rating(s) were filled with that item's mean across the other panelists. Complete them before reporting.", a$n_imputed)),
      p(sprintf("With the selected rounding rule the applied cut is %s.", fmt(cut_applied(), 0))),
      extra
    )
  })

  item_tab <- reactive(item_summary(ratings(), input$sd_flag))
  output$item_tbl <- tbl_render(item_tab, digits = 3)
  output$angoff_item_plot <- renderPlot({
    it <- item_tab()
    op <- par(mar = c(4, 4, 2, 1)); on.exit(par(op))
    cols <- ifelse(it$Flag == "Discuss", "#dd4b39", "#3c8dbc")
    plot(seq_len(nrow(it)), it$Mean, ylim = c(0, 1), pch = 19, col = cols,
         xlab = "Item", ylab = "Rating (probability)", main = "Mean rating ± 1 SD by item", xaxt = "n")
    axis(1, at = seq_len(nrow(it)), labels = seq_len(nrow(it)))
    arrows(seq_len(nrow(it)), pmax(0, it$Mean - it$SD), seq_len(nrow(it)), pmin(1, it$Mean + it$SD),
           angle = 90, code = 3, length = 0.03, col = cols)
  })

  output$rater_tbl <- tbl_render(function() {
    it <- items_aligned()
    rater_diagnostics(ratings(), if (!is.null(it)) it$b else NULL)
  })

  output$agreement_text <- renderUI({
    a <- agr()
    if (is.null(a)) return(p("Need at least two panelists and two items."))
    tot <- a$var_rater + a$var_item + a$var_resid
    tagList(
      h4("Intraclass correlations (Shrout & Fleiss, 1979)"),
      p(sprintf("ICC(2,1), single panelist: %s. ICC(2,k), panel average: %s.", fmt(a$icc_single, 3), fmt(a$icc_average, 3))),
      p("Two-way random, absolute agreement: these reflect both whether panelists rank items alike for the borderline candidate",
        "and whether some panelists are systematically more lenient or stringent. ICC(2,k) is the reliability of the panel's mean item ratings, not of the cut itself."),
      h4("Generalizability analysis (Brennan & Lockwood, 1980)"),
      tags$table(class = "table table-condensed", style = "width: auto;",
        tags$tr(tags$th("Source"), tags$th("Variance"), tags$th("% of total")),
        tags$tr(tags$td("Items"), tags$td(fmt(a$var_item, 4)), tags$td(fmt(100 * a$var_item / tot, 1))),
        tags$tr(tags$td("Panelists"), tags$td(fmt(a$var_rater, 4)), tags$td(fmt(100 * a$var_rater / tot, 1))),
        tags$tr(tags$td("Panelist × item, residual"), tags$td(fmt(a$var_resid, 4)), tags$td(fmt(100 * a$var_resid / tot, 1)))
      ),
      p(sprintf("With the items fixed (this form), the components give the same SE as SD / √J: %s raw points.", fmt(ang()$se)),
        sprintf("Treating items as sampled from a domain (Brennan & Lockwood, 1980), the SE is %s raw points;", fmt(a$se_cut_items_random)),
        "use this if the cut must hold for other forms built to the same blueprint."),
      p("Panelist variance is the part that moves the cut score: a large share means panelists hold different",
        "views of the borderline candidate, which training and discussion should address.")
    )
  })

  rounds_tab <- reactive({
    rows <- list()
    for (r in c("r1", "r2")) {
      d <- rv[[r]]
      if (is.null(d)) next
      keep <- if (!is.null(input$include)) intersect(input$include, names(d)[-1]) else names(d)[-1]
      if (!length(keep)) keep <- names(d)[-1]
      m <- ratings_matrix(d[, c(names(d)[1], keep), drop = FALSE])
      a <- angoff_summary(m); g <- rater_agreement(m)
      rows[[r]] <- data.frame(Round = ifelse(r == "r1", "Round 1", "Round 2"), Cut = a$cut, Cut_pct = a$cut_pct,
                              SD_panelists = a$sd_raters, SE = a$se,
                              ICC_2k = if (is.null(g)) NA else g$icc_average)
    }
    do.call(rbind, rows)
  })
  output$round_tbl <- tbl_render(rounds_tab)
  output$round_plot <- renderPlot({
    validate(need(!is.null(rv$r1) && !is.null(rv$r2), "Load both rounds to compare."))
    pick <- function(d) {
      keep <- if (!is.null(input$include)) intersect(input$include, names(d)[-1]) else names(d)[-1]
      if (!length(keep)) keep <- names(d)[-1]
      colSums(impute_missing(ratings_matrix(d[, c(names(d)[1], keep), drop = FALSE])))
    }
    c1 <- pick(rv$r1); c2 <- pick(rv$r2)
    common <- intersect(names(c1), names(c2))
    op <- par(mar = c(4, 4, 2, 1)); on.exit(par(op))
    plot(NA, xlim = c(0.8, 2.2), ylim = range(c(c1, c2)), xaxt = "n",
         xlab = "", ylab = "Panelist raw cut", main = "Change in panelist cuts between rounds")
    axis(1, at = 1:2, labels = c("Round 1", "Round 2"))
    for (n in common) lines(1:2, c(c1[n], c2[n]), col = "grey60")
    points(rep(1, length(c1)), c1, pch = 19, col = "#f39c12")
    points(rep(2, length(c2)), c2, pch = 19, col = "#3c8dbc")
    points(1:2, c(mean(c1), mean(c2)), pch = 18, cex = 2.5)
  })

  score_hist <- function(cuts = NULL, band = NULL, main = "") {
    s <- rv$scores$Score
    n_items <- test_length()
    op <- par(mar = c(4, 4, 2, 1)); on.exit(par(op))
    hist(s, breaks = seq(-0.5, max(n_items, max(s, na.rm = TRUE)) + 0.5, 1),
         col = "#d2d6de", border = "white", main = main, xlab = "Raw score", ylab = "Examinees")
    if (!is.null(band)) rect(band[1], 0, band[2], par("usr")[4], col = adjustcolor("#605ca8", 0.15), border = NA)
    if (length(cuts)) {
      cols <- c("#3c8dbc", "#dd4b39", "#00a65a", "#f39c12", "#605ca8", "#d81b60", "#39cccc")
      abline(v = cuts, lwd = 2, col = cols[seq_along(cuts)])
      legend("topleft", names(cuts), lwd = 2, col = cols[seq_along(cuts)], bty = "n")
    }
  }

  output$impact_plot <- renderPlot({
    validate(need(!is.null(rv$scores), "Upload examinee scores to see impact."))
    a <- ang()
    score_hist(c("Applied Angoff cut" = pass_line(cut_applied())),
               band = a$ci,
               main = sprintf("Pass rate at applied cut: %s%%", fmt(impact(rv$scores$Score, cut_applied())["pass_pct"], 1)))
  })

  # ---- Bookmark
  bm_pages <- reactive({
    x <- suppressWarnings(as.numeric(strsplit(input$bookmarks, "[,; ]+")[[1]]))
    x[!is.na(x)]
  })
  rp_used <- reactive(if (isTRUE(input$rp_huynh)) huynh_rp(rv$items) else input$rp)
  bm <- reactive({
    validate(need(!is.null(rv$items), "Upload item parameters to use the Bookmark method."),
             need(length(bm_pages()) > 0, "Enter at least one bookmark page."),
             need(all(rp_used() > rv$items$c), "RP must be larger than every item's c-parameter."))
    bookmark_cut(rv$items, bm_pages(), rp_used(), input$bm_rule)
  })
  rp_label <- reactive(if (isTRUE(input$rp_huynh)) "RP (2+c)/3" else sprintf("RP%.0f", 100 * input$rp))
  output$oib_tbl <- tbl_render(function() bm()$oib, digits = 3, page = 10)
  output$bm_plot <- renderPlot({
    b <- bm()
    op <- par(mar = c(4, 4, 2, 1)); on.exit(par(op))
    plot(b$oib$Page, b$oib$RP_theta, type = "s", lwd = 2, col = "#3c8dbc",
         xlab = "OIB page", ylab = paste("θ at", rp_label()), main = "Ordered item booklet")
    abline(h = b$theta, col = "#dd4b39", lwd = 2)
    rug(pmin(pmax(round(bm_pages()), 1), nrow(b$oib)), col = "#dd4b39", lwd = 2)
  })
  output$bm_text <- renderUI({
    b <- bm()
    tagList(
      h4("Result"),
      p(sprintf("Panel cut: θ = %s (median of panelists), SE ≈ %s (1.253 × SD / √J).", fmt(b$theta), fmt(b$se_theta))),
      p(sprintf("Expected raw score at that θ: %s of %d (%s%%).", fmt(b$raw), nrow(rv$items), fmt(100 * b$raw / nrow(rv$items), 1))),
      if (!is.null(rv$scores)) p(sprintf("Pass rate at the applied cut of %s: %s%%.",
                                         fmt(apply_rounding(b$raw, input$rounding), 0),
                                         fmt(impact(rv$scores$Score, apply_rounding(b$raw, input$rounding))["pass_pct"], 1)))
    )
  })

  # ---- Compromise
  scores_pct <- reactive({
    validate(need(!is.null(rv$scores), "Upload examinee scores to use compromise methods."))
    s <- rv$scores$Score
    100 * s[!is.na(s)] / test_length()
  })
  hof <- reactive(hofstee_cut(scores_pct(), input$h_kmin, input$h_kmax, input$h_fmin, input$h_fmax))
  output$hofstee_plot <- renderPlot({
    sp <- scores_pct(); h <- hof()
    grid <- seq(0, 100, 0.5)
    fail <- sapply(grid, function(k) 100 * mean(sp < k))
    op <- par(mar = c(4, 4, 1, 1)); on.exit(par(op))
    plot(grid, fail, type = "l", lwd = 2, col = "#3c8dbc", xlab = "Cut (% correct)", ylab = "Fail rate (%)")
    rect(input$h_kmin, input$h_fmin, input$h_kmax, input$h_fmax, border = "grey50", lty = 2)
    segments(input$h_kmin, input$h_fmax, input$h_kmax, input$h_fmin, col = "#dd4b39", lwd = 2)
    if (!is.null(h) && !is.na(h$cut_pct)) points(h$cut_pct, h$fail_pct, pch = 19, cex = 1.6, col = "#dd4b39")
  })
  output$hofstee_text <- renderUI({
    h <- hof()
    if (is.null(h)) return(p("Fill in all four values, with each highest value larger than the lowest."))
    if (is.na(h$cut_pct)) return(p(h$note))
    p(sprintf("Hofstee cut: %s%% correct (%s raw points), fail rate %s%%.",
              fmt(h$cut_pct, 1), fmt(h$cut_pct * test_length() / 100), fmt(h$fail_pct, 1)))
  })

  num_list <- function(x) { v <- suppressWarnings(as.numeric(strsplit(x, "[,; ]+")[[1]])); v[!is.na(v)] }
  beuk <- reactive({
    k <- num_list(input$beuk_cuts); pr <- num_list(input$beuk_pass)
    validate(need(length(k) >= 2 && length(k) == length(pr), "Enter the same number (at least 2) of cuts and pass rates."))
    r <- beuk_cut(scores_pct(), k, pr)
    validate(need(!is.null(r), "All panelists gave the same cut and pass rate, so the Beuk line is undefined; their common answer is the standard."))
    r
  })
  output$beuk_plot <- renderPlot({
    sp <- scores_pct(); b <- beuk()
    grid <- seq(0, 100, 0.5)
    passc <- sapply(grid, function(k) 100 * mean(sp >= k))
    op <- par(mar = c(4, 4, 1, 1)); on.exit(par(op))
    plot(grid, passc, type = "l", lwd = 2, col = "#3c8dbc", xlab = "Cut (% correct)", ylab = "Pass rate (%)")
    if (is.finite(b$slope)) abline(a = b$mean_pass - b$slope * b$mean_cut, b = b$slope, col = "#dd4b39", lwd = 2)
    else abline(v = b$mean_cut, col = "#dd4b39", lwd = 2)
    points(num_list(input$beuk_cuts), num_list(input$beuk_pass), pch = 1)
    points(b$mean_cut, b$mean_pass, pch = 4, cex = 1.5, lwd = 2)
    points(b$cut_pct, b$pass_pct, pch = 19, cex = 1.6, col = "#dd4b39")
  })
  output$beuk_text <- renderUI({
    b <- beuk()
    p(sprintf("Beuk cut: %s%% correct (%s raw points), pass rate %s%%. Panel means: cut %s%%, pass rate %s%%.",
              fmt(b$cut_pct, 1), fmt(b$cut_pct * test_length() / 100), fmt(b$pass_pct, 1),
              fmt(b$mean_cut, 1), fmt(b$mean_pass, 1)))
  })

  # ---- Examinee-centred
  has_groups <- reactive(!is.null(rv$scores) && "Group" %in% names(rv$scores))
  cg <- reactive({
    validate(need(has_groups(), "Upload examinee scores with a Group column (Master / Nonmaster / Borderline)."))
    r <- contrasting_groups_cut(rv$scores$Score, rv$scores$Group, input$fp_weight)
    validate(need(!is.null(r), "Need examinees in both the Master and Nonmaster groups."))
    r
  })
  output$cg_plot <- renderPlot({
    c0 <- cg()
    s <- rv$scores[!is.na(rv$scores$Score) & rv$scores$Group %in% c("Master", "Nonmaster"), ]
    op <- par(mar = c(4, 4, 1, 1)); on.exit(par(op))
    dm <- density(s$Score[s$Group == "Master"], bw = 1)
    dn <- density(s$Score[s$Group == "Nonmaster"], bw = 1)
    plot(dn, col = "#dd4b39", lwd = 2, main = "", xlab = "Raw score",
         xlim = range(s$Score), ylim = c(0, max(dm$y, dn$y)))
    lines(dm, col = "#00a65a", lwd = 2)
    abline(v = pass_line(c0$cut), lwd = 2, lty = 2)
    legend("topleft", c("Nonmaster", "Master", "Cut"), col = c("#dd4b39", "#00a65a", "black"),
           lwd = 2, lty = c(1, 1, 2), bty = "n")
  })
  output$cg_text <- renderUI({
    c0 <- cg()
    tagList(
      p(sprintf("Cut minimising weighted misclassification: %s.", fmt(c0$cut, 0))),
      p(sprintf("Nonmasters passing: %s%%. Masters failing: %s%%.", fmt(100 * c0$false_pos, 1), fmt(100 * c0$false_neg, 1))),
      p(sprintf("Logistic regression (score where P(Master) = %s, matching the cost weight): %s.",
                fmt(input$fp_weight / (1 + input$fp_weight)), fmt(c0$logit_cut))),
      p(em("Counts are used, so this assumes the two groups are in their population proportions."))
    )
  })
  bgc <- reactive({
    validate(need(has_groups(), "Upload examinee scores with a Group column."))
    r <- borderline_cut(rv$scores$Score, rv$scores$Group)
    validate(need(!is.null(r), "No examinees are labelled Borderline."))
    r
  })
  output$bg_plot <- renderPlot({
    b <- bgc()
    s <- rv$scores$Score[rv$scores$Group %in% "Borderline" & !is.na(rv$scores$Score)]
    op <- par(mar = c(4, 4, 1, 1)); on.exit(par(op))
    hist(s, breaks = seq(min(s) - 0.5, max(s) + 0.5, 1), col = "#f39c12", border = "white",
         main = "", xlab = "Raw score of borderline examinees")
    abline(v = b$cut, lwd = 2)
  })
  output$bg_text <- renderUI({
    b <- bgc()
    p(sprintf("Borderline-group cut (median of %d examinees): %s, SE ≈ %s.", b$n, fmt(b$cut, 1), fmt(b$se)))
  })

  # ---- Summary
  summary_tab <- reactive({
    rows <- list()
    n_items <- test_length()
    add <- function(method, raw, se = NA, note = "") {
      if (is.null(raw) || is.na(raw)) return()
      applied <- apply_rounding(raw, input$rounding)
      pass <- if (!is.null(rv$scores)) impact(rv$scores$Score, applied)["pass_pct"] else NA
      rows[[length(rows) + 1]] <<- data.frame(Method = method, Raw_cut = raw, SE = se,
        Pct_correct = 100 * raw / n_items, Applied_cut = applied, Pass_pct = unname(pass),
        Note = note, stringsAsFactors = FALSE)
    }
    a <- ang()
    add(sprintf("Modified Angoff (%s)", ifelse(input$round == "r1", "round 1", "round 2")), a$cut, a$se,
        sprintf("%d panelists", a$n_raters))
    b <- tryCatch(bm(), error = function(e) NULL)
    if (!is.null(b)) add(sprintf("Bookmark (%s)", rp_label()), b$raw, NA, sprintf("θ = %.2f, SE(θ) = %.2f", b$theta, b$se_theta))
    if (!is.null(rv$scores)) {
      h <- tryCatch(hof(), error = function(e) NULL)
      if (!is.null(h) && !is.na(h$cut_pct)) add("Hofstee", h$cut_pct * n_items / 100)
      bk <- tryCatch(beuk(), error = function(e) NULL)
      if (!is.null(bk)) add("Beuk", bk$cut_pct * n_items / 100)
      if (has_groups()) {
        cgr <- tryCatch(cg(), error = function(e) NULL)
        if (!is.null(cgr)) add("Contrasting groups", cgr$cut, NA, sprintf("logistic: %.2f", cgr$logit_cut))
        bgr <- tryCatch(bgc(), error = function(e) NULL)
        if (!is.null(bgr)) add("Borderline group", bgr$cut, bgr$se, sprintf("n = %d", bgr$n))
      }
    }
    do.call(rbind, rows)
  })
  output$summary_tbl <- tbl_render(summary_tab)
  output$summary_plot <- renderPlot({
    validate(need(!is.null(rv$scores), "Upload examinee scores to plot cuts on the score distribution."))
    st <- summary_tab()
    score_hist(setNames(pass_line(st$Applied_cut), st$Method), main = "Applied cuts (pass at or above)")
  })
  output$dl_summary <- downloadHandler("standard_setting_summary.csv",
    function(f) write.csv(summary_tab(), f, row.names = FALSE))
  output$dl_report <- downloadHandler("standard_setting_report.html", function(f) {
    st <- summary_tab(); a <- ang(); g <- agr()
    st_fmt <- st
    num <- vapply(st_fmt, is.numeric, logical(1))
    st_fmt[num] <- lapply(st_fmt[num], function(x) fmt(x, 2))
    tbl <- paste0("<table border='1' cellpadding='4' style='border-collapse:collapse'><tr>",
                  paste0("<th>", names(st_fmt), "</th>", collapse = ""), "</tr>",
                  paste0(apply(st_fmt, 1, function(r) paste0("<tr>", paste0("<td>", r, "</td>", collapse = ""), "</tr>")), collapse = ""),
                  "</table>")
    html <- paste0(
      "<html><head><meta charset='utf-8'><title>Standard setting report</title></head>",
      "<body style='font-family:sans-serif;max-width:900px;margin:auto'>",
      "<h1>Standard setting report</h1><p>Generated ", format(Sys.time(), "%Y-%m-%d %H:%M"), "</p>",
      "<h2>Modified Angoff</h2>",
      sprintf("<p>Cut = %s of %d raw points (%s%%), SE = %s, 95%% interval %s to %s, %d panelists. Rounding rule: %s; applied cut = %s.</p>",
              fmt(a$cut), a$n_items, fmt(a$cut_pct, 1), fmt(a$se), fmt(a$ci[1]), fmt(a$ci[2]), a$n_raters,
              input$rounding, fmt(cut_applied(), 0)),
      if (!is.null(g)) sprintf("<p>ICC(2,1) = %s; ICC(2,k) = %s; SE of cut with items treated as random (Brennan &amp; Lockwood, 1980) = %s.</p>",
                               fmt(g$icc_single, 3), fmt(g$icc_average, 3), fmt(g$se_cut_items_random)) else "",
      "<h2>All methods</h2>", tbl,
      "<p>Methods and formulas follow Cizek &amp; Bunch (2007) and Hambleton &amp; Pitoniak (2006).</p>",
      "</body></html>")
    writeLines(html, f, useBytes = TRUE)
  })
}

`%||%` <- function(a, b) if (is.null(a)) b else a

shinyApp(ui, server)
