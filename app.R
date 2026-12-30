# Standard Setting
# A shinydashboard app for computing and evaluating one or several cut scores.
# The choice on Start here decides which pages the sidebar shows. All
# calculations come from the standardsetting package (see R/engine.R). The
# pages for several cuts are in R/multiple.R.

library(shiny)
library(shinydashboard)

if (!exists("multiple_server")) for (f in sort(list.files("R", "[.]R$", full.names = TRUE))) source(f, local = TRUE)

read_demo <- function(f) read.csv(file.path("data", f), stringsAsFactors = FALSE,
                                  check.names = FALSE)

# ---- UI ---------------------------------------------------------------------

# Menu items and settings with these classes show only in that mode.
only <- function(mode, items) lapply(items, tagAppendAttributes, class = paste0("mode-", mode, "-only"))

header <- dashboardHeader(title = "Standard Setting", titleWidth = 260)

sidebar <- dashboardSidebar(
  width = 260,
  do.call(sidebarMenu, c(
    list(id = "tabs", menuItem("Start here", tabName = "start", icon = icon("compass"), selected = TRUE)),
    only("single", list(
      menuItem("Data", tabName = "data", icon = icon("table")),
      menuItem("Angoff", tabName = "angoff", icon = icon("users")),
      menuItem("Bookmark", tabName = "bookmark", icon = icon("bookmark")),
      menuItem("Compromise (Hofstee/Beuk)", tabName = "compromise", icon = icon("scale-balanced")),
      menuItem("Examinee-centred", tabName = "examinee", icon = icon("user-check")),
      menuItem("Summary & report", tabName = "summary", icon = icon("file-lines")))),
    only("multiple", multiple_menu()),
    list(menuItem("References", tabName = "refs", icon = icon("book")),
         menuItem("About me", tabName = "about", icon = icon("user")))
  )),
  div(class = "mode-none-only", style = "padding: 15px; white-space: normal;",
      "Choose single or multiple cut scores on Start here to see the methods."),
  div(class = "mode-any-only", style = "padding: 0 15px; white-space: normal;",
      hr(),
      div(class = "mode-single-only", selectInput("round", "Angoff round to analyse", c("Round 2" = "r2", "Round 1" = "r1"))),
      div(class = "mode-multiple-only", multiple_sidebar("multiple")),
      selectInput("missing", "Missing Angoff ratings",
                  c("Fill, allowing for severity" = "additive", "Fill with the item mean" = "item_mean", "Do not allow" = "fail")),
      selectInput("rounding", "Rounding of raw cuts",
                  c("Round up (conservative)" = "up", "Nearest integer" = "nearest",
                    "Round down" = "down", "No rounding" = "none")),
      helpText("Examinees reach a level, or pass, when their raw score is at or above the rounded cut."))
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
    .mode-single-only, .mode-multiple-only, .mode-any-only { display: none; }
    .mode-single .mode-single-only, .mode-multiple .mode-multiple-only,
    .mode-single .mode-any-only, .mode-multiple .mode-any-only { display: block; }
    .mode-multiple li.mode-multiple-only { display: list-item; }
    .mode-single .mode-none-only, .mode-multiple .mode-none-only { display: none; }
    #mode .shiny-options-group { display: flex; flex-wrap: wrap; gap: 15px; }
    #mode .radio { flex: 1 1 320px; margin: 0; border: 2px solid #d2d6de; border-radius: 6px; }
    #mode .radio label { display: block; height: 100%; padding: 15px 15px 15px 40px; }
    #mode .radio:has(input:checked) { border-color: #3c8dbc; background: #eef6fb; }
    .btn-primary, .btn-primary:hover, .btn-primary:focus { color: #fff; }
    .byline { margin: 0 0 15px; font-size: 15px; }
    .about { display: flex; flex-wrap: wrap; gap: 25px; align-items: center; }
    .about img { width: 200px; height: 200px; border-radius: 50%; }
    .about div { flex: 1 1 300px; font-size: 15px; }
    .about h3 { margin-top: 0; }
    #mode h4 { margin-top: 0; font-weight: 600; }
  ")),
  tags$script(HTML("
    Shiny.addCustomMessageHandler('mode', function (m) {
      $('body').removeClass('mode-single mode-multiple').addClass('mode-' + m);
    });
  "))),
  do.call(tabItems, c(multiple_tabs("multiple"), list(
    # ---- Start ---------------------------------------------------------------
    tabItem("start",
      p(class = "byline", "Created by ", strong("Ruben Castaneda", .noWS = "outside"), ", psychometrician. ", actionLink("about_link", "About me")),
      fluidRow(
        box(width = 12, title = "How many cut scores do you need?", status = "primary", solidHeader = TRUE,
          p("Standard setting turns expert judgement into cut scores on a test. Your choice here decides the pages and settings in the sidebar.",
            "You can change it at any time. Each choice keeps its own data."),
          radioButtons("mode", NULL, selected = character(0), width = "100%",
            choiceValues = c("single", "multiple"),
            choiceNames = list(
              div(h4("Single cut score"),
                  p("One decision with two outcomes: pass or fail, certified or not, exempt or not."),
                  strong("Choose this when"),
                  tags$ul(tags$li("results lead to one yes/no decision, even if you also report scores;"),
                          tags$li("the panel can describe one borderline candidate;"),
                          tags$li("the test is short, or most of its items measure well near one point.")),
                  strong("Why not more?"), " Extra cuts add work for the panel and invite distinctions the test may not support."),
              div(h4("Multiple cut scores"),
                  p("Several ordered performance levels, such as Basic, Proficient and Advanced."),
                  strong("Choose this when"),
                  tags$ul(tags$li("each level leads to a different action or message, such as placement or support;"),
                          tags$li("the panel can describe a different borderline candidate for each cut;"),
                          tags$li("the test has enough items around every cut to tell neighbouring levels apart.")),
                  strong("Why together?"), " One panel's cuts are related. Analysing them together shows how precisely the levels are separated and which judgments are in the wrong order."))),
          conditionalPanel("input.mode == 'multiple'", style = "margin-top: 15px;",
            textInput("level_names", "Performance levels, lowest first", "Below, Basic, Proficient, Advanced", width = "100%"),
            helpText("Each level after the first has a cut, so four levels need three cuts. Your data files must use the same names.")),
          conditionalPanel("input.mode == 'single' || input.mode == 'multiple'", style = "margin-top: 15px;",
            textAreaInput("why", "Why is this the right choice for your test? (optional, printed in the report)", rows = 2, width = "100%"),
            actionButton("go", "Continue to Data", icon = icon("arrow-right"), class = "btn-primary"))
        )
      ),
      fluidRow(
        box(width = 8, title = "What the pages do", status = "primary", solidHeader = TRUE,
          tags$ol(
            tags$li(strong("Data:"), " load the demo data or upload your own CSVs (templates on the Data page)."),
            tags$li(strong("Angoff:"), " cuts, standard errors, panelist agreement, items and panelists to discuss, and change between rounds."),
            tags$li(strong("Order & distance (multiple only):"), " how precisely neighbouring cuts are separated, and judgments that reverse the levels."),
            tags$li(strong("Bookmark:"), " ordered item booklet from IRT parameters and the cuts implied by panelists' bookmarks."),
            tags$li(strong("Compromise:"), " Hofstee and Beuk cuts that balance an absolute standard against acceptable failure rates."),
            tags$li(strong("Examinee-centred:"), " contrasting-groups and borderline-group cuts from judged examinees."),
            tags$li(strong("Summary:"), " all cuts side by side with impact, and a downloadable report.")
          ),
          p(sprintf("All results are calculated by the standardsetting R package (version %s).", utils::packageVersion("standardsetting"))),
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
          downloadButton("dl_demo", "Download demo data (ZIP)"),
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
            "Report any exclusion and the reason for it. With none ticked, all are used."),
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
              "influence: how far the panel cut moves because of this panelist. rmsd: typical difference from the rest of the panel.",
              "consistency: 1 when ratings follow the item parameters exactly (after van der Linden, 1982).",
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
          textInput("bookmarks", "Panelists' bookmark pages (comma-separated)", commas(demo_single$bookmarks)),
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
            column(6, numericInput("h_kmin", "Lowest acceptable cut (% correct)", demo_single$hofstee[["min_cut"]], 0, 100),
                      numericInput("h_fmin", "Lowest acceptable fail rate (%)", demo_single$hofstee[["min_fail"]], 0, 100)),
            column(6, numericInput("h_kmax", "Highest acceptable cut (% correct)", demo_single$hofstee[["max_cut"]], 0, 100),
                      numericInput("h_fmax", "Highest acceptable fail rate (%)", demo_single$hofstee[["max_fail"]], 0, 100))
          ),
          plotOutput("hofstee_plot", height = 320),
          uiOutput("hofstee_text")
        ),
        box(width = 6, title = "Beuk (1984)", status = "primary", solidHeader = TRUE,
          p("Each panelist gives a cut (% correct) and the pass rate they expect. Comma-separated, same order."),
          textInput("beuk_cuts", "Panelist cuts (% correct)", commas(demo_single$beuk_cuts)),
          textInput("beuk_pass", "Expected pass rates (%)", commas(demo_single$beuk_pass)),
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
    ),

    # ---- About ---------------------------------------------------------------
    # Links open in a new tab: the published app runs inside a frame.
    tabItem("about",
      box(width = 12, title = "About me", status = "primary", solidHeader = TRUE,
        div(class = "about",
          img(src = "ruben-castaneda.jpg", alt = "Ruben Castaneda", width = 200, height = 200),
          div(
            h3("Ruben Castaneda"),
            p("I’m a psychometrician working on large-scale testing, focused on data pipelines, processes and automated test assembly. I also build open software for other psychometricians, including this app and the ",
              a("standardsetting", href = "https://github.com/rcastaneda2/standardsetting", target = "_blank", rel = "noopener"), " R package behind it."),
            p("I have a Ph.D. in Quantitative Psychology from the University of California, Merced."),
            a("Visit rubencastaneda.net", href = "https://rubencastaneda.net/", target = "_blank", rel = "noopener", class = "btn btn-primary")
          )
        )
      )
    )
  )))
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
  observeEvent(input$mode, session$sendCustomMessage("mode", input$mode))
  observeEvent(input$about_link, updateTabItems(session, "tabs", "about"))
  observeEvent(input$go, updateTabItems(session, "tabs", if (input$mode == "multiple") "m_data" else "data"))
  multiple_server("multiple", debounce(reactive(input$level_names), 600), reactive(input$rounding), reactive(input$missing), reactive(input$why))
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

  output$dl_demo <- demo_download("demo_data_single_cut.zip",
    c("angoff_round1.csv", "angoff_round2.csv", "item_parameters.csv", "examinee_scores.csv"),
    list(bookmarks = data.frame(panelist = names(read_demo("angoff_round2.csv"))[-1], page = demo_single$bookmarks),
         hofstee = as.data.frame(as.list(demo_single$hofstee)),
         beuk = data.frame(cut_percent_correct = demo_single$beuk_cuts, pass_rate = demo_single$beuk_pass)))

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
    if (!anyNA(idx)) it <- it[idx, , drop = FALSE]
    else if (nrow(it) != nrow(m) || !all(is.na(idx))) return(NULL)
    it$Item <- rownames(m)
    or_null(ss$irt_items(it, D = 1.7))
  })

  # Number of items on the test, used to convert raw scores to % correct.
  test_length <- reactive({
    if (!is.null(rv[[input$round]])) return(nrow(rv[[input$round]]))
    if (!is.null(rv$items)) return(nrow(rv$items))
    max(rv$scores$Score, na.rm = TRUE)
  })

  # One round's ratings as an engine result, and its pieces for display.
  angoff_fit <- function(m) try_calc(ss$angoff(m, missing = input$missing))
  ang_x <- reactive(angoff_fit(ratings()))
  ang <- reactive({
    x <- ang_x(); k <- x$cuts
    list(cut = k$estimate, se = k$se, ci = c(k$lower, k$upper), sd_raters = k$sd, n_raters = k$n,
         n_items = nrow(x$ratings[[1]]), cut_pct = 100 * k$estimate / x$max_score,
         rater_cuts = setNames(as.vector(x$panelist), rownames(x$panelist)), n_imputed = x$n_missing)
  })
  agr <- reactive(or_null(ss$agreement(ang_x())))
  applied <- function(x) ss$compare_cuts(x, rounding = input$rounding)$applied
  pass_pct <- function(cut) ss$impact(cut, rv$scores$Score)$at_or_above[2]
  cut_applied <- reactive(applied(ang_x()))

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
    v <- if (is.null(s)) "–" else sprintf("%s%%", fmt(pass_pct(cut_applied()), 1))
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
      th <- ss$theta_from_raw(a$cut, it)
      if (is.na(th)) {
        extra <- p("The cut is outside the range the test characteristic curve can reach, so it has no θ equivalent.")
      } else {
        cs <- ss$csem(th, it)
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
        "%d missing rating(s) were filled by the rule chosen in the sidebar. Complete them before reporting.", a$n_imputed)),
      p(sprintf("With the selected rounding rule the applied cut is %s.", fmt(cut_applied(), 0))),
      extra
    )
  })

  item_tab <- reactive({
    d <- ss$item_summary(ang_x(), input$sd_flag)
    data.frame(Item = d$item, Mean = d$mean, SD = d$sd, Min = d$min, Max = d$max, Flag = ifelse(d$flag, "Discuss", ""))
  })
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
    d <- ss$panelist_summary(ang_x(), items = items_aligned())
    d$flag <- ifelse((!is.na(d$z) & abs(d$z) > 2) | (!is.na(d$r_panel) & d$r_panel < 0.5), "Review", "")
    d$cut <- NULL
    names(d)[names(d) == "estimate"] <- "cut"
    d
  })

  output$agreement_text <- renderUI({
    a <- agr()
    if (is.null(a)) return(p("Need at least two panelists and two items."))
    tot <- a$var_panelist + a$var_item + a$var_residual
    tagList(
      h4("Intraclass correlations (Shrout & Fleiss, 1979)"),
      p(sprintf("ICC(2,1), single panelist: %s. ICC(2,k), panel average: %s.", fmt(a$icc_single, 3), fmt(a$icc_average, 3))),
      p("Two-way random, absolute agreement: these reflect both whether panelists rank items alike for the borderline candidate",
        "and whether some panelists are systematically more lenient or stringent. ICC(2,k) is the reliability of the panel's mean item ratings, not of the cut itself."),
      h4("Generalizability analysis (Brennan & Lockwood, 1980)"),
      tags$table(class = "table table-condensed", style = "width: auto;",
        tags$tr(tags$th("Source"), tags$th("Variance"), tags$th("% of total")),
        tags$tr(tags$td("Items"), tags$td(fmt(a$var_item, 4)), tags$td(fmt(100 * a$var_item / tot, 1))),
        tags$tr(tags$td("Panelists"), tags$td(fmt(a$var_panelist, 4)), tags$td(fmt(100 * a$var_panelist / tot, 1))),
        tags$tr(tags$td("Panelist × item, residual"), tags$td(fmt(a$var_residual, 4)), tags$td(fmt(100 * a$var_residual / tot, 1)))
      ),
      p(sprintf("With the items fixed (this form), the components give the same SE as SD / √J: %s raw points.", fmt(ang()$se)),
        sprintf("Treating items as sampled from a domain (Brennan & Lockwood, 1980), the SE is %s raw points;", fmt(a$se_items_random)),
        "use this if the cut must hold for other forms built to the same blueprint."),
      p("Panelist variance is the part that moves the cut score: a large share means panelists hold different",
        "views of the borderline candidate, which training and discussion should address.")
    )
  })

  round_fits <- reactive({
    d <- Filter(Negate(is.null), list("Round 1" = rv$r1, "Round 2" = rv$r2))
    lapply(d, function(d) {
      keep <- intersect(input$include, names(d)[-1])
      if (!length(keep)) keep <- names(d)[-1]
      angoff_fit(ratings_matrix(d[, c(names(d)[1], keep), drop = FALSE]))
    })
  })
  rounds_tab <- reactive({
    d <- try_calc(ss$round_change(round_fits()))
    icc <- vapply(round_fits(), function(x) or_null(ss$agreement(x)$icc_average) %||% NA_real_, 0)
    data.frame(Round = d$round, Cut = d$estimate, Change = d$change, SD_panelists = d$sd, Range = d$range, SE = d$se,
               ICC_2k = unname(icc), Panelists_moved = d$moved)
  })
  output$round_tbl <- tbl_render(rounds_tab)
  output$round_plot <- renderPlot({
    validate(need(!is.null(rv$r1) && !is.null(rv$r2), "Load both rounds to compare."))
    cuts <- lapply(round_fits(), function(x) setNames(as.vector(x$panelist), rownames(x$panelist)))
    c1 <- cuts[[1]]; c2 <- cuts[[2]]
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
               main = sprintf("Pass rate at applied cut: %s%%", fmt(pass_pct(cut_applied()), 1)))
  })

  # ---- Bookmark
  bm_pages <- reactive({
    x <- suppressWarnings(as.numeric(strsplit(input$bookmarks, "[,; ]+")[[1]]))
    x[!is.na(x)]
  })
  bm <- reactive({
    validate(need(!is.null(rv$items), "Upload item parameters to use the Bookmark method."),
             need(length(bm_pages()) > 0, "Enter at least one bookmark page."))
    try_calc({
      it <- ss$irt_items(rv$items, D = 1.7)
      ss$bookmark(bm_pages(), ss$ordered_booklet(it, if (isTRUE(input$rp_huynh)) "huynh" else input$rp), items = it, rule = input$bm_rule)
    })
  })
  rp_label <- reactive(if (isTRUE(input$rp_huynh)) "RP (2+c)/3" else sprintf("RP%.0f", 100 * input$rp))
  output$oib_tbl <- tbl_render(function() bm()$booklet, digits = 3, page = 10)
  output$bm_plot <- renderPlot({
    b <- bm()
    op <- par(mar = c(4, 4, 2, 1)); on.exit(par(op))
    plot(b$booklet$page, b$booklet$location, type = "s", lwd = 2, col = "#3c8dbc",
         xlab = "OIB page", ylab = paste("θ at", rp_label()), main = "Ordered item booklet")
    abline(h = b$cuts$estimate, col = "#dd4b39", lwd = 2)
    rug(bm_pages(), col = "#dd4b39", lwd = 2)
  })
  output$bm_text <- renderUI({
    b <- bm()
    tagList(
      h4("Result"),
      p(sprintf("Panel cut: θ = %s (median of panelists), SE ≈ %s (1.253 × SD / √J).", fmt(b$cuts$estimate), fmt(b$cuts$se))),
      p(sprintf("Expected raw score at that θ: %s of %d (%s%%).", fmt(b$raw$estimate), nrow(rv$items), fmt(100 * b$raw$estimate / nrow(rv$items), 1))),
      if (!is.null(rv$scores)) p(sprintf("Pass rate at the applied cut of %s: %s%%.",
                                         fmt(applied(b), 0),
                                         fmt(pass_pct(applied(b)), 1)))
    )
  })

  # ---- Compromise
  scores_pct <- reactive({
    validate(need(!is.null(rv$scores), "Upload examinee scores to use compromise methods."))
    s <- rv$scores$Score
    100 * s[!is.na(s)] / test_length()
  })
  # The engine works on raw scores; the page shows percent correct.
  hof_x <- reactive({
    scores_pct(); n <- test_length() / 100
    try_calc(suppressWarnings(ss$hofstee(rv$scores$Score, input$h_kmin * n, input$h_kmax * n, input$h_fmin, input$h_fmax)))
  })
  hof <- reactive(list(cut_pct = 100 * hof_x()$cuts$estimate / test_length(), fail_pct = hof_x()$details$fail))
  output$hofstee_plot <- renderPlot({
    sp <- scores_pct(); h <- or_null(hof())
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
    if (is.na(h$cut_pct)) return(p("The Hofstee line does not cross the failure curve inside the panel's ranges; widen the ranges or use another method."))
    p(sprintf("Hofstee cut: %s%% correct (%s raw points), fail rate %s%%.",
              fmt(h$cut_pct, 1), fmt(h$cut_pct * test_length() / 100), fmt(h$fail_pct, 1)))
  })

  num_list <- function(x) { v <- suppressWarnings(as.numeric(strsplit(x, "[,; ]+")[[1]])); v[!is.na(v)] }
  beuk_x <- reactive({
    k <- num_list(input$beuk_cuts); pr <- num_list(input$beuk_pass)
    validate(need(length(k) >= 2 && length(k) == length(pr), "Enter the same number (at least 2) of cuts and pass rates."))
    scores_pct()
    try_calc(ss$beuk(rv$scores$Score, k * test_length() / 100, pr))
  })
  beuk <- reactive({
    x <- beuk_x(); n <- test_length() / 100
    list(cut_pct = x$cuts$estimate / n, pass_pct = x$details$observed_pass, mean_cut = x$details$mean_cut / n,
         mean_pass = x$details$mean_pass, slope = x$details$slope * n, se = x$cuts$se)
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
    try_calc(ss$contrasting_groups(rv$scores$Score, rv$scores$Group, c("Nonmaster", "Master"), false_pass_cost = input$fp_weight))
  })
  cg_logit <- reactive({
    x <- or_null(ss$contrasting_groups(rv$scores$Score, rv$scores$Group, c("Nonmaster", "Master"), "logistic", input$fp_weight))
    if (is.null(x)) NA_real_ else x$cuts$estimate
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
    abline(v = pass_line(c0$cuts$estimate), lwd = 2, lty = 2)
    legend("topleft", c("Nonmaster", "Master", "Cut"), col = c("#dd4b39", "#00a65a", "black"),
           lwd = 2, lty = c(1, 1, 2), bty = "n")
  })
  output$cg_text <- renderUI({
    c0 <- cg()
    tagList(
      p(sprintf("Cut minimising weighted misclassification: %s.", fmt(c0$cuts$estimate, 0))),
      p(sprintf("Nonmasters passing: %s%%. Masters failing: %s%%.", fmt(100 * c0$details$false_pass, 1), fmt(100 * c0$details$false_fail, 1))),
      p(sprintf("Logistic regression (score where P(Master) = %s, matching the cost weight): %s.",
                fmt(input$fp_weight / (1 + input$fp_weight)), fmt(cg_logit()))),
      p(em("Counts are used, so this assumes the two groups are in their population proportions."))
    )
  })
  bgc <- reactive({
    validate(need(has_groups(), "Upload examinee scores with a Group column."))
    try_calc(ss$borderline_group(rv$scores$Score, rv$scores$Group, "Borderline"))
  })
  output$bg_plot <- renderPlot({
    b <- bgc()
    s <- rv$scores$Score[rv$scores$Group %in% "Borderline" & !is.na(rv$scores$Score)]
    op <- par(mar = c(4, 4, 1, 1)); on.exit(par(op))
    hist(s, breaks = seq(min(s) - 0.5, max(s) + 0.5, 1), col = "#f39c12", border = "white",
         main = "", xlab = "Raw score of borderline examinees")
    abline(v = b$cuts$estimate, lwd = 2)
  })
  output$bg_text <- renderUI({
    b <- bgc()
    p(sprintf("Borderline-group cut (median of %d examinees): %s, SE ≈ %s.", b$cuts$n, fmt(b$cuts$estimate, 1), fmt(b$cuts$se)))
  })

  # ---- Summary
  summary_tab <- reactive({
    x <- list(ang_x(), or_null(bm()), or_null(hof_x()), or_null(beuk_x()), or_null(cg()), or_null(bgc()))
    names(x) <- c(sprintf("Modified Angoff (%s)", ifelse(input$round == "r1", "round 1", "round 2")),
                  sprintf("Bookmark (%s)", rp_label()), "Hofstee", "Beuk", "Contrasting groups", "Borderline group")
    note <- c(sprintf("%d panelists", ang()$n_raters),
              if (is.null(x[[2]])) "" else sprintf("θ = %.2f, SE(θ) = %.2f", x[[2]]$cuts$estimate, x[[2]]$cuts$se), "", "",
              if (is.null(x[[5]])) "" else sprintf("logistic: %.2f", cg_logit()),
              if (is.null(x[[6]])) "" else sprintf("n = %d", x[[6]]$cuts$n))
    use <- vapply(x, function(z) !is.null(z) && !is.na(z$cuts$estimate), NA)
    d <- do.call(ss$compare_cuts, c(x[use], list(scores = rv$scores$Score, rounding = input$rounding)))
    data.frame(Method = d$method, Raw_cut = d$raw, SE = d$se, Pct_correct = 100 * d$raw / test_length(),
               Applied_cut = d$applied, Pass_pct = d$at_or_above %||% NA_real_, Note = note[use])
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
    a <- ang(); g <- agr()
    write_report(f, "Single cut score.", input$why, c(
      "<h2>Modified Angoff</h2>",
      sprintf("<p>Cut = %s of %d raw points (%s%%), SE = %s, 95%% interval %s to %s, %d panelists. Rounding rule: %s; applied cut = %s.</p>",
              fmt(a$cut), a$n_items, fmt(a$cut_pct, 1), fmt(a$se), fmt(a$ci[1]), fmt(a$ci[2]), a$n_raters,
              input$rounding, fmt(cut_applied(), 0)),
      if (!is.null(g)) sprintf("<p>ICC(2,1) = %s; ICC(2,k) = %s; SE of cut with items treated as random (Brennan &amp; Lockwood, 1980) = %s.</p>",
                               fmt(g$icc_single, 3), fmt(g$icc_average, 3), fmt(g$se_items_random)),
      "<h2>All methods</h2>", html_table(summary_tab())))
  })
}

shinyApp(ui, server)
