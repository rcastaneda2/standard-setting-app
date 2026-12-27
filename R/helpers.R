# Reading and displaying data, for both modes. No cut score is calculated here.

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

`%||%` <- function(a, b) if (is.null(a)) b else a
fmt <- function(x, d = 2) ifelse(is.na(x), "–", formatC(x, format = "f", digits = d))

# Pass boundary on an integer-score histogram: pass if score >= cut, so the
# line sits half a point below the lowest passing integer score.
pass_line <- function(cut) ceiling(cut - 1e-9) - 0.5

# Show the engine's own message in place of the output it blocks.
try_calc <- function(expr) tryCatch(expr, shiny.silent.error = function(e) stop(e),
                                    error = function(e) validate(need(FALSE, conditionMessage(e))))
or_null <- function(expr) tryCatch(expr, error = function(e) NULL)

need_columns <- function(d, cols) {
  miss <- setdiff(cols, names(d))
  if (length(miss)) stop("Missing column: ", paste(miss, collapse = ", "), call. = FALSE)
}

# Single cut: item IDs in the first column, then one column per panelist, to
# a matrix of proportions. Ratings may be 0-1 or 0-100, detected per panelist.
# Panelists without any rating are left out.
ratings_matrix <- function(df) {
  m <- as.matrix(df[, -1, drop = FALSE])
  storage.mode(m) <- "double"
  rownames(m) <- as.character(df[[1]])
  for (j in seq_len(ncol(m))) if (any(m[, j] > 1, na.rm = TRUE)) m[, j] <- m[, j] / 100
  m[, colSums(!is.na(m)) > 0, drop = FALSE]
}

# Several cuts: one matrix of items x panelists per cut, in a list per round.
# Wide files have columns cut, item and one per panelist. Long files have cut,
# item, panelist and rating. Both may have a round column.
ratings_by_round <- function(d) {
  keys <- c("round", "cut", "item", "panelist", "rating")
  k <- tolower(names(d)) %in% keys
  names(d)[k] <- tolower(names(d)[k])
  need_columns(d, c("cut", "item"))
  if (is.null(d$round)) d$round <- 1
  if (!all(c("panelist", "rating") %in% names(d))) {
    pans <- setdiff(names(d), keys)
    if (!length(pans)) stop("The ratings file needs one column per panelist.", call. = FALSE)
    d <- data.frame(d[rep(seq_len(nrow(d)), length(pans)), c("round", "cut", "item")],
                    panelist = rep(pans, each = nrow(d)), rating = unlist(d[pans], use.names = FALSE))
  }
  if (!is.numeric(d$rating)) stop("Ratings must be numbers.", call. = FALSE)
  d[c("round", "cut", "item", "panelist")] <- lapply(d[c("round", "cut", "item", "panelist")], function(x) trimws(as.character(x)))
  if (anyDuplicated(d[c("round", "cut", "item", "panelist")])) stop("Some panelists rated an item twice for the same cut.", call. = FALSE)
  lapply(split(d, factor(d$round, unique(d$round))), function(r) {
    r <- r[r$panelist %in% unique(r$panelist[!is.na(r$rating)]), ]
    items <- unique(r$item); pans <- unique(r$panelist)
    sapply(unique(r$cut), function(cut) {
      z <- r[r$cut == cut, ]
      m <- matrix(NA_real_, length(items), length(pans), dimnames = list(items, pans))
      m[cbind(match(z$item, items), match(z$panelist, pans))] <- z$rating
      m
    }, simplify = FALSE)
  })
}

# Level names typed on Start here, lowest first. The lowest level has no cut.
parse_levels <- function(text) {
  x <- trimws(strsplit(text %||% "", ",")[[1]]); x <- x[nzchar(x)]
  if (length(x) < 3) stop("Name at least three performance levels on Start here, separated by commas. Two levels need only a single cut.", call. = FALSE)
  if (anyDuplicated(tolower(x))) stop("Performance levels on Start here need different names.", call. = FALSE)
  x
}

# Where each cut is found in the data, ignoring case.
match_cuts <- function(found, cuts, what) {
  i <- match(tolower(cuts), tolower(found))
  if (anyNA(i) || length(found) != length(cuts)) {
    stop(what, " has the cuts ", paste(found, collapse = ", "), ". The levels named on Start here need ",
         paste(cuts, collapse = ", "), ". Change one of them so that they match.", call. = FALSE)
  }
  i
}

# A small table typed, or pasted from a CSV file or a spreadsheet.
parse_table <- function(text, cols = NULL) {
  if (is.null(text) || !nzchar(trimws(text))) stop("The table is empty.", call. = FALSE)
  d <- utils::read.table(text = text, sep = if (grepl("\t", text)) "\t" else ",", header = TRUE,
                         strip.white = TRUE, check.names = FALSE, stringsAsFactors = FALSE)
  if (!nrow(d)) stop("The table has no rows.", call. = FALSE)
  need_columns(d, cols)
  d
}

# ---- Report -----------------------------------------------------------------
esc <- function(x) as.character(htmltools::htmlEscape(x))
html_table <- function(d, digits = 2) {
  num <- vapply(d, is.numeric, logical(1))
  d[num] <- lapply(d[num], function(x) if (all(x == round(x), na.rm = TRUE)) fmt(x, 0) else fmt(x, digits))
  d[] <- lapply(d, esc)
  row <- function(x, tag) paste0("<tr>", paste0("<", tag, ">", x, "</", tag, ">", collapse = ""), "</tr>")
  paste0("<table border='1' cellpadding='4' style='border-collapse:collapse'>", row(esc(names(d)), "th"),
         paste(vapply(seq_len(nrow(d)), function(i) row(unlist(d[i, ]), "td"), ""), collapse = ""), "</table>")
}
write_report <- function(file, design, why, body) {
  why <- trimws(why %||% "")
  writeLines(enc2utf8(paste0(
    "<html><head><meta charset='utf-8'><title>Standard setting report</title></head>",
    "<body style='font-family:sans-serif;max-width:900px;margin:auto'>",
    "<h1>Standard setting report</h1><p>Generated ", format(Sys.time(), "%Y-%m-%d %H:%M"), "</p>",
    "<h2>Design</h2><p>", esc(design), "</p>",
    if (nzchar(why)) paste0("<p>Reason: ", esc(why), "</p>"),
    paste(body, collapse = ""),
    "<p>Calculated with the standardsetting R package, version ", as.character(utils::packageVersion("standardsetting")),
    ". Methods follow Cizek &amp; Bunch (2007) and Hambleton &amp; Pitoniak (2006).</p></body></html>")),
    file, useBytes = TRUE)
}
