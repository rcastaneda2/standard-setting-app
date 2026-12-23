# Generated from the standardsetting package 0.1.0 by tools/sync_engine.R.
# Do not edit here: change the package and run the script again.

# Median SE factor under normality, sqrt(pi / 2) = 1.2533.
center_factor <- function(center) if (center == "median") sqrt(pi / 2) else 1

# Covariance matrix of the panel centre. Panelists are independent, or
# clustered in discussion tables. With equal tables the clustered form equals
# the covariance of the table means over the number of tables.
panel_vcov <- function(panelist, center = "mean", table = NULL) {
  J <- nrow(panelist)
  units <- if (is.null(table)) seq_len(J) else as.character(table)
  G <- length(unique(units))
  if (G < 2) return(matrix(NA_real_, ncol(panelist), ncol(panelist),
                           dimnames = rep(list(colnames(panelist)), 2)))
  dev <- sweep(panelist, 2, colMeans(panelist))
  tot <- rowsum(dev, units)
  v <- crossprod(tot) * G / (G - 1) / J^2 * center_factor(center)^2
  dimnames(v) <- rep(list(colnames(panelist)), 2)
  v
}

new_cutscores <- function(method, scale, estimate, se = NA_real_, df = Inf, levels = NULL,
                          panelist = NULL, vcov = NULL, sd = NA_real_, n = NA_integer_,
                          conf = 0.95, raw = NULL, ..., details = list()) {
  K <- length(estimate)
  levels <- levels %||% names(estimate) %||% if (K == 1) "cut" else paste0("cut", seq_len(K))
  if (length(levels) != K || anyDuplicated(levels)) {
    stop("`levels` needs one distinct label per cut.", call. = FALSE)
  }
  estimate <- unname(estimate)
  t <- if (is.finite(df) && df < 1) NA_real_ else stats::qt(1 - (1 - conf) / 2, df)
  se <- rep_len(unname(se), K)
  cuts <- data.frame(cut = levels, estimate = estimate, se = se,
                     lower = estimate - t * se, upper = estimate + t * se,
                     sd = rep_len(unname(sd), K), n = rep_len(unname(n), K))
  structure(c(list(method = method, scale = scale, levels = levels, cuts = cuts,
                   panelist = panelist, vcov = vcov, df = df, conf = conf, raw = raw,
                   details = details), list(...)), class = "cutscores")
}

# Build the object from a panelists x cuts matrix.
from_panel <- function(method, scale, panelist, center, table, conf, ...) {
  if (!is.null(table)) {
    if (length(table) != nrow(panelist) || anyNA(table)) {
      stop("`table` needs one value per panelist.", call. = FALSE)
    }
  }
  est <- apply(panelist, 2, if (center == "median") stats::median else mean)
  v <- panel_vcov(panelist, center, table)
  G <- if (is.null(table)) nrow(panelist) else length(unique(table))
  new_cutscores(method, scale, est, sqrt(diag(v)), df = G - 1, levels = colnames(panelist),
                panelist = panelist, vcov = v, conf = conf, n = nrow(panelist),
                sd = if (nrow(panelist) > 1) apply(panelist, 2, stats::sd) else NA_real_,
                center = center, table = table, ...)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

check_cutscores <- function(x) {
  if (!inherits(x, "cutscores")) stop("Expected a `cutscores` object.", call. = FALSE)
  invisible(x)
}
need_panel <- function(x) {
  check_cutscores(x)
  if (is.null(x$panelist)) {
    stop("This needs panelist-level cuts, which the ", x$method, " method does not have.", call. = FALSE)
  }
  invisible(x)
}

coef.cutscores <- function(object, ...) stats::setNames(object$cuts$estimate, object$levels)

vcov.cutscores <- function(object, ...) object$vcov

confint.cutscores <- function(object, parm = object$levels, level = object$conf, ...) {
  a <- (1 - level) / 2
  t <- if (is.finite(object$df) && object$df < 1) NA_real_ else stats::qt(1 - a, object$df)
  e <- object$cuts
  m <- cbind(e$estimate - t * e$se, e$estimate + t * e$se)
  dimnames(m) <- list(e$cut, paste(format(100 * c(a, 1 - a), trim = TRUE, digits = 3), "%"))
  m[parm, , drop = FALSE]
}

as.data.frame.cutscores <- function(x, row.names = NULL, optional = FALSE, ...) {
  data.frame(method = x$method, scale = x$scale, x$cuts, row.names = row.names)
}

print.cutscores <- function(x, digits = 3, ...) {
  cat(x$method, " cut score", if (length(x$levels) > 1) "s", " on the ", x$scale, " scale\n", sep = "")
  if (!is.null(x$panelist)) {
    cat(nrow(x$panelist), " panelists", if (!is.null(x$table)) paste0(" in ", length(unique(x$table)), " tables"),
        ", panel ", x$center, "\n", sep = "")
  }
  if (isTRUE(x$n_missing > 0)) cat(x$n_missing, "missing ratings were filled\n")
  cat("\n")
  tab <- x$cuts
  if (!is.null(x$raw)) tab$raw <- x$raw$estimate
  num <- vapply(tab, is.numeric, NA)
  tab[num] <- lapply(tab[num], round, digits)
  print(tab[, !vapply(tab, function(v) all(is.na(v)), NA), drop = FALSE], row.names = FALSE)
  if (isTRUE(x$pooled)) cat("\nReversed cuts were pooled; SEs are those of the pooled average.\n")
  else if (is.unsorted(stats::na.omit(x$cuts$estimate))) cat("\nThe cuts are not in increasing order. See order_check().\n")
  invisible(x)
}
# One rating table -> numeric items x panelists matrix.
rating_matrix <- function(x) {
  if (is.data.frame(x)) {
    if (!is.numeric(x[[1]]) || tolower(names(x)[1]) == "item") {
      ids <- as.character(x[[1]]); x <- x[-1]
    } else ids <- NULL
    if (!length(x) || !all(vapply(x, function(v) is.numeric(v) || all(is.na(v)), NA))) {
      stop("Ratings must be numeric, with one column per panelist.", call. = FALSE)
    }
    x <- as.matrix(x); rownames(x) <- ids
  }
  if (!is.matrix(x)) stop("Ratings must be a matrix or data frame of items by panelists.", call. = FALSE)
  if (!nrow(x) || !ncol(x)) stop("Ratings need at least one item and one panelist.", call. = FALSE)
  storage.mode(x) <- "double"
  if (is.null(rownames(x))) rownames(x) <- paste0("item", seq_len(nrow(x)))
  if (is.null(colnames(x))) colnames(x) <- paste0("panelist", seq_len(ncol(x)))
  if (anyDuplicated(rownames(x))) stop("Item names must be unique.", call. = FALSE)
  if (anyDuplicated(colnames(x))) stop("Panelist names must be unique.", call. = FALSE)
  x
}

# Is every item and panelist linked to the rest through observed ratings?
is_connected <- function(obs) {
  p <- seq_len(ncol(obs)) == 1
  repeat {
    i <- rowSums(obs[, p, drop = FALSE]) > 0
    q <- colSums(obs[i, , drop = FALSE]) > 0 | p
    if (identical(q, p)) return(all(p) && all(i))
    p <- q
  }
}

fill_ratings <- function(m, how, max_points) {
  miss <- is.na(m)
  if (!any(miss)) return(m)
  if (how == "fail") stop(sum(miss), " ratings are missing.", call. = FALSE)
  if (any(rowSums(!miss) == 0)) stop("Some items have no ratings.", call. = FALSE)
  if (any(colSums(!miss) == 0)) stop("Some panelists have no ratings. Remove them first.", call. = FALSE)
  if (how == "item_mean") {
    fit <- rowMeans(m, na.rm = TRUE)[row(m)]
  } else {
    if (!is_connected(!miss)) {
      stop("The panelists and items are not connected by common ratings, so panelist severity ",
           "cannot be separated from item difficulty. Analyse the separate panels one at a time.", call. = FALSE)
    }
    item <- rowMeans(m, na.rm = TRUE); pan <- numeric(ncol(m))
    for (k in 1:5000) {   # least squares for the two-way additive model
      new <- colMeans(m - item, na.rm = TRUE); new <- new - mean(new)
      item <- rowMeans(sweep(m, 2, new), na.rm = TRUE)
      done <- max(abs(new - pan)) < 1e-10
      pan <- new
      if (done) break
    }
    fit <- outer(item, pan, `+`)
  }
  fit <- pmin(pmax(fit, 0), max_points[row(m)])
  m[miss] <- fit[miss]
  m
}

angoff <- function(ratings, max_points = 1, scale = c("points", "percent"),
                   variant = c("modified", "yesno"), center = c("mean", "median"),
                   missing = c("additive", "item_mean", "fail"), table = NULL, conf = 0.95) {
  scale <- match.arg(scale); variant <- match.arg(variant)
  center <- match.arg(center); missing <- match.arg(missing)
  if (is.matrix(ratings) || is.data.frame(ratings)) ratings <- list(cut = ratings)
  if (is.null(names(ratings))) names(ratings) <- paste0("cut", seq_along(ratings))
  r <- lapply(ratings, rating_matrix)
  same <- vapply(r, function(m) identical(dimnames(m), dimnames(r[[1]])), NA)
  if (!all(same)) stop("Every cut needs the same items and panelists, in the same order.", call. = FALSE)
  I <- nrow(r[[1]])
  if (!length(max_points) %in% c(1L, I)) stop("`max_points` needs one value, or one per item.", call. = FALSE)
  max_points <- rep_len(max_points, I)
  if (scale == "percent") r <- lapply(r, function(m) m / 100 * max_points)
  for (m in r) {
    if (any(m < 0, na.rm = TRUE)) stop("Ratings cannot be negative.", call. = FALSE)
    if (any(m > max_points, na.rm = TRUE)) {
      stop("Some ratings exceed the item maximum. Use scale = \"percent\" for ratings from 0 to 100.", call. = FALSE)
    }
    if (variant == "yesno" && !all(m %in% c(0, 1, NA))) stop("Yes/no ratings must be 0 or 1.", call. = FALSE)
  }
  n_missing <- sum(vapply(r, function(m) sum(is.na(m)), 0L))
  r <- lapply(r, fill_ratings, how = missing, max_points = max_points)
  panelist <- vapply(r, colSums, numeric(ncol(r[[1]])))
  panelist <- matrix(panelist, ncol = length(r), dimnames = list(colnames(r[[1]]), names(r)))
  name <- if (variant == "yesno") "Yes/no Angoff" else if (any(max_points > 1)) "Extended Angoff" else "Modified Angoff"
  from_panel(name, "raw", panelist, center, table, conf, ratings = r, n_missing = n_missing,
             max_points = max_points, max_score = sum(max_points))
}
irt_items <- function(x, D) {
  if (missing(D)) stop("State the scaling constant: D = 1 (logistic) or D = 1.7 (normal metric).", call. = FALSE)
  names(x)[tolower(names(x)) == "item"] <- "item"
  if (is.null(x$item)) x$item <- seq_len(nrow(x))
  if (anyDuplicated(x$item)) stop("Item names must be unique.", call. = FALSE)
  steps <- grep("^b[0-9]+$", names(x), value = TRUE)
  steps <- steps[order(as.integer(sub("b", "", steps)))]
  a <- x$a %||% rep(1, nrow(x)); c <- x$c %||% rep(0, nrow(x))
  c[is.na(c)] <- 0
  items <- lapply(seq_len(nrow(x)), function(i) {
    b <- if (length(steps)) unlist(x[i, steps], use.names = FALSE) else numeric()
    b <- b[!is.na(b)]
    if (!length(b)) b <- x$b[i]
    if (!length(b) || anyNA(b) || is.na(a[i])) stop("Item ", x$item[i], " has missing parameters.", call. = FALSE)
    if (a[i] <= 0) stop("Item ", x$item[i], " needs a positive `a`.", call. = FALSE)
    model <- if (is.null(x$model)) (if (length(b) == 1) "3PL" else NA) else toupper(x$model[i])
    if (is.na(model) || !model %in% c("3PL", "GRM", "GPCM")) {
      stop("Item ", x$item[i], " needs a `model`: 3PL, GRM or GPCM.", call. = FALSE)
    }
    if (model == "3PL" && length(b) > 1) stop("Item ", x$item[i], " has several steps but model 3PL.", call. = FALSE)
    if (model == "GRM" && is.unsorted(b)) stop("GRM steps must increase (item ", x$item[i], ").", call. = FALSE)
    if (c[i] < 0 || c[i] >= 1 || (model != "3PL" && c[i] > 0)) stop("Invalid `c` for item ", x$item[i], ".", call. = FALSE)
    list(item = as.character(x$item[i]), model = model, a = a[i] * D, b = b, c = c[i])
  })
  structure(list(items = items, names = as.character(x$item), D = D,
                 max_points = vapply(items, function(i) length(i$b), 1L)), class = "irt_items")
}

print.irt_items <- function(x, ...) {
  cat(length(x$items), "items worth", sum(x$max_points), "points, D =", x$D, "\n")
  invisible(x)
}

# P(score >= k) for k = 1..m, as a length(theta) x m matrix.
p_at_least <- function(theta, it) {
  m <- length(it$b)
  if (it$model == "GPCM" && m > 1) {
    z <- vapply(seq_len(m), function(k) it$a * (k * theta - sum(it$b[1:k])), numeric(length(theta)))
    z <- cbind(0, matrix(z, ncol = m))
    z <- exp(z - apply(z, 1, max))
    p <- z / rowSums(z)
    out <- vapply(seq_len(m), function(k) rowSums(p[, (k + 1):(m + 1), drop = FALSE]), numeric(length(theta)))
  } else {
    out <- vapply(it$b, function(b) it$c + (1 - it$c) * stats::plogis(it$a * (theta - b)), numeric(length(theta)))
  }
  matrix(out, ncol = m)
}

tcc <- function(theta, items) {
  Reduce(`+`, lapply(items$items, function(i) rowSums(p_at_least(theta, i))))
}

theta_from_raw <- function(raw, items) {
  vapply(raw, function(r) {
    if (is.na(r)) return(NA_real_)
    f <- function(t) tcc(t, items) - r
    if (f(-12) >= 0 || f(12) <= 0) return(NA_real_)
    stats::uniroot(f, c(-12, 12), tol = 1e-10)$root
  }, 0)
}

csem <- function(theta, items) {
  v <- lapply(items$items, function(i) {
    p <- p_at_least(theta, i); k <- 2 * seq_len(ncol(p)) - 1
    drop(p %*% k) - rowSums(p)^2      # E(X^2) - E(X)^2
  })
  sqrt(Reduce(`+`, v))
}

ordered_booklet <- function(items, rp = 2 / 3) {
  n <- length(items$items)
  if (identical(rp, "huynh")) rp <- vapply(items$items, function(i) (2 + i$c) / 3, 0)
  if (!is.numeric(rp) || !length(rp) %in% c(1L, n) || any(rp <= 0 | rp >= 1)) {
    stop("`rp` must lie between 0 and 1, with one value or one per item.", call. = FALSE)
  }
  rp <- rep_len(rp, n)
  rows <- Map(function(it, r) {
    if (r <= it$c) stop("`rp` must exceed the guessing parameter of item ", it$item, ".", call. = FALSE)
    m <- length(it$b)
    loc <- if (it$model == "GPCM" && m > 1) {
      vapply(seq_len(m), function(k) {
        lim <- range(it$b) + c(-20, 20) / min(it$a, 1)
        stats::uniroot(function(t) p_at_least(t, it)[1, k] - r, lim, tol = 1e-10)$root
      }, 0)
    } else it$b + stats::qlogis((r - it$c) / (1 - it$c)) / it$a
    data.frame(item = it$item, step = seq_len(m), location = loc, rp = r)
  }, items$items, rp)
  d <- do.call(rbind, rows)
  d <- d[order(d$location), ]
  data.frame(page = seq_len(nrow(d)), d, row.names = NULL)
}
bookmark <- function(pages, booklet, items = NULL,
                     convention = c("last_mastered", "first_not_mastered"),
                     rule = c("page", "midpoint"), center = c("median", "mean"),
                     table = NULL, conf = 0.95) {
  convention <- match.arg(convention); rule <- match.arg(rule); center <- match.arg(center)
  if (is.null(dim(pages))) pages <- cbind(cut = pages)
  ids <- if (is.data.frame(pages) && .row_names_info(pages) < 0) NULL else rownames(pages)
  pages <- as.matrix(pages)
  if (!is.numeric(pages) || anyNA(pages)) stop("`pages` must be numeric with no missing values.", call. = FALSE)
  if (is.null(colnames(pages)) || any(colnames(pages) == "")) colnames(pages) <- paste0("cut", seq_len(ncol(pages)))
  rownames(pages) <- ids %||% paste0("panelist", seq_len(nrow(pages)))
  booklet <- booklet[order(booklet$page), ]
  if (is.null(booklet$location) || is.unsorted(booklet$location)) {
    stop("`booklet` needs `page` and `location`, with locations that never decrease.", call. = FALSE)
  }
  at <- function(p) {
    i <- match(p, booklet$page)
    if (anyNA(i)) stop("Not in the booklet: page ", paste(unique(p[is.na(i)]), collapse = ", "), call. = FALSE)
    booklet$location[i]
  }
  last <- if (convention == "first_not_mastered") pages - 1 else pages
  loc <- pages; loc[] <- at(last)
  if (rule == "midpoint") {
    end <- last == max(booklet$page); nxt <- last; nxt[!end] <- last[!end] + 1
    loc[] <- (loc + at(nxt)) / 2
  }
  x <- from_panel("Bookmark", if (is.null(items)) "booklet" else "theta", loc, center, table, conf,
                  pages = pages, items = items, booklet = booklet)
  if (!is.null(items)) {
    e <- x$cuts$estimate
    slope <- (tcc(e + 1e-4, items) - tcc(e - 1e-4, items)) / 2e-4
    x$raw <- data.frame(cut = x$levels, estimate = tcc(e, items), se = slope * x$cuts$se)
    x$max_score <- sum(items$max_points)
  }
  x
}
# Where a falling line meets the rising curve of percent failing.
# fail(k) = 100 * P(score < k) is constant between observed scores, so the
# crossing is found exactly: either inside a flat stretch or at a jump.
cross_fail <- function(scores, line, inverse) {
  s <- sort(unique(scores))
  f <- 100 * c(0, cumsum(tabulate(match(scores, s))) / length(scores))
  ends <- c(s, Inf); starts <- c(-Inf, s)
  i <- which(f >= line(ends))[1]
  max(inverse(f[i]), starts[i])
}
clean_scores <- function(scores) {
  scores <- scores[!is.na(scores)]
  if (!is.numeric(scores) || !length(scores)) stop("`scores` must contain numbers.", call. = FALSE)
  scores
}
pct_below <- function(scores, k) vapply(unname(k), function(z) 100 * mean(scores < z), 0)

# Delete-one-panelist jackknife.
jackknife_vcov <- function(J, f) {
  v <- do.call(rbind, lapply(seq_len(J), f))
  (J - 1) / J * crossprod(sweep(v, 2, colMeans(v)))
}

hofstee <- function(scores, min_cut, max_cut, min_fail, max_fail, levels = NULL, conf = 0.95) {
  scores <- clean_scores(scores)
  lim <- list(min_cut, max_cut, min_fail, max_fail)
  panel <- all(vapply(lim, function(z) !is.null(dim(z)), NA))
  if (panel) {
    lim <- lapply(lim, as.matrix); J <- nrow(lim[[1]]); levels <- levels %||% colnames(lim[[1]])
    if (any(vapply(lim, function(z) !identical(dim(z), dim(lim[[1]])), NA))) stop("The four limits must have the same size.", call. = FALSE)
    m <- lapply(lim, colMeans)
  } else m <- lim
  if (length(unique(lengths(m))) != 1) stop("Give each limit one value per cut.", call. = FALSE)
  if (anyNA(unlist(m)) || any(m[[1]] >= m[[2]]) || any(m[[3]] >= m[[4]])) {
    stop("Each highest value must exceed the lowest.", call. = FALSE)
  }
  solve1 <- function(m) mapply(function(k0, k1, f0, f1) {
    b <- (f0 - f1) / (k1 - k0)
    k <- cross_fail(scores, function(k) f1 + b * (k - k0), function(f) k0 + (f - f1) / b)
    if (k < k0 || k > k1) NA_real_ else k
  }, m[[1]], m[[2]], m[[3]], m[[4]])
  est <- solve1(m)
  if (anyNA(est)) warning("The Hofstee line does not cross the score distribution inside the panel's limits.", call. = FALSE)
  v <- if (panel && J > 1) jackknife_vcov(J, function(j) solve1(lapply(lim, function(z) colMeans(z[-j, , drop = FALSE]))))
  new_cutscores("Hofstee", "score", est, if (is.null(v)) NA else sqrt(diag(v)),
                df = if (is.null(v)) Inf else J - 1, levels = levels, vcov = v, conf = conf,
                n = if (panel) J else NA,
                details = list(fail = unname(m[[4]] + (m[[3]] - m[[4]]) * (est - m[[1]]) / (m[[2]] - m[[1]])),
                               observed_fail = pct_below(scores, est), limits = m))
}

beuk <- function(scores, cuts, pass_rates, levels = NULL, conf = 0.95) {
  scores <- clean_scores(scores)
  cuts <- as.matrix(cuts); pass_rates <- as.matrix(pass_rates)
  if (!identical(dim(cuts), dim(pass_rates)) || nrow(cuts) < 2) {
    stop("`cuts` and `pass_rates` must match in size and cover at least two panelists.", call. = FALSE)
  }
  if (anyNA(cuts) || anyNA(pass_rates)) stop("Panelist answers cannot be missing.", call. = FALSE)
  levels <- levels %||% colnames(cuts)
  one <- function(k, p) {
    mk <- mean(k); mp <- mean(p); sk <- stats::sd(k); sp <- stats::sd(p)
    if (sk == 0 && sp == 0) return(NA_real_)
    if (sk == 0) return(mk)
    b <- sp / sk
    cross_fail(scores, function(k) if (b == 0) rep(100 - mp, length(k)) else 100 - (mp + b * (k - mk)),
               function(f) if (b == 0) -Inf else mk + (100 - f - mp) / b)
  }
  all_cuts <- function(keep) vapply(seq_len(ncol(cuts)), function(h) one(cuts[keep, h], pass_rates[keep, h]), 0)
  J <- nrow(cuts); est <- all_cuts(seq_len(J))
  if (anyNA(est)) stop("The panelists agree on both the cut and the pass rate, so the Beuk line is undefined. ",
                       "Their common answer is the standard.", call. = FALSE)
  v <- if (J > 2) jackknife_vcov(J, function(j) all_cuts(-j))
       else jackknife_vcov(J, function(j) cuts[-j, ])
  slope <- apply(pass_rates, 2, stats::sd) / apply(cuts, 2, stats::sd)
  new_cutscores("Beuk", "score", est, sqrt(diag(v)), df = J - 1, levels = levels, vcov = v, conf = conf, n = J,
                details = list(slope = unname(slope), mean_cut = unname(colMeans(cuts)), mean_pass = unname(colMeans(pass_rates)),
                               pass = unname(colMeans(pass_rates) + slope * (est - colMeans(cuts))),
                               observed_pass = 100 - pct_below(scores, est)))
}
contrasting_groups <- function(scores, group, levels, method = c("misclassification", "logistic"),
                               false_pass_cost = 1, compare = c("all", "adjacent"), conf = 0.95) {
  method <- match.arg(method); compare <- match.arg(compare)
  if (length(scores) != length(group)) stop("`scores` and `group` must have the same length.", call. = FALSE)
  ok <- !is.na(scores) & group %in% levels
  s <- scores[ok]; g <- match(group[ok], levels); K <- length(levels)
  if (K < 2 || length(unique(g)) < K) stop("Every level needs at least one examinee, with at least two levels.", call. = FALSE)
  res <- vapply(seq_len(K - 1), function(k) {
    use <- if (compare == "all") rep(TRUE, length(g)) else g %in% c(k, k + 1)
    x <- s[use]; up <- g[use] > k
    if (method == "logistic") {
      cf <- stats::coef(suppressWarnings(stats::glm(up ~ x, family = stats::binomial())))
      cut <- (log(false_pass_cost) - cf[[1]]) / cf[[2]]
      if (!is.finite(cut) || cf[[2]] <= 0) stop("Higher levels do not score higher at boundary ", k, ".", call. = FALSE)
    } else {
      cand <- sort(unique(c(x, max(x) + 1)))
      cost <- vapply(cand, function(z) false_pass_cost * sum(!up & x >= z) + sum(up & x < z), 0)
      best <- cand[cost == min(cost)]
      cut <- best[ceiling(length(best) / 2)]
    }
    c(cut, mean(x[!up] >= cut), mean(x[up] < cut), length(x))
  }, numeric(4))
  lab <- if (K == 2) "cut" else levels[-1]
  refit <- function(i) coef(contrasting_groups(scores[i], group[i], levels, method, false_pass_cost, compare))
  new_cutscores("Contrasting groups", "score", res[1, ], levels = lab, n = res[4, ], conf = conf,
                refit = refit, n_examinees = length(scores),
                details = list(false_pass = res[2, ], false_fail = res[3, ], method = method))
}

borderline_group <- function(scores, group, levels, conf = 0.95) {
  g <- lapply(levels, function(l) scores[group %in% l & !is.na(scores)])
  if (any(lengths(g) == 0)) stop("Every borderline label needs at least one examinee.", call. = FALSE)
  s <- vapply(g, stats::sd, 0)
  new_cutscores("Borderline group", "score", vapply(g, stats::median, 0), sqrt(pi / 2) * s / sqrt(lengths(g)),
                levels = levels, sd = s, n = lengths(g), conf = conf, n_examinees = length(scores),
                refit = function(i) coef(borderline_group(scores[i], group[i], levels)))
}

borderline_regression <- function(scores, rating, borderline, conf = 0.95) {
  d <- data.frame(s = scores, r = rating); d <- d[stats::complete.cases(d), ]
  fit <- stats::lm(s ~ r, d)
  p <- stats::predict(fit, data.frame(r = unname(borderline)), se.fit = TRUE)
  X <- cbind(1, unname(borderline))
  new_cutscores("Borderline regression", "score", unname(p$fit), unname(p$se.fit), df = p$df,
                levels = names(borderline), vcov = X %*% stats::vcov(fit) %*% t(X), n = nrow(d), conf = conf,
                n_examinees = length(scores), details = list(r_squared = summary(fit)$r.squared, fit = fit),
                refit = function(i) coef(borderline_regression(scores[i], rating[i], borderline)))
}
cut_gaps <- function(x) {
  check_cutscores(x)
  K <- length(x$levels)
  if (K < 2 || is.null(x$vcov)) stop("Gaps need at least two cuts and their covariance.", call. = FALSE)
  lo <- seq_len(K - 1); hi <- lo + 1
  v <- x$vcov; d <- diag(v); cv <- v[cbind(lo, hi)]
  gap <- x$cuts$estimate[hi] - x$cuts$estimate[lo]
  se <- sqrt(pmax(0, d[hi] + d[lo] - 2 * cv))
  t <- stats::qt(1 - (1 - x$conf) / 2, x$df)
  data.frame(lower_cut = x$levels[lo], upper_cut = x$levels[hi], gap = gap, se = unname(se),
             lower = unname(gap - t * se), upper = unname(gap + t * se), r = unname(cv / sqrt(d[lo] * d[hi])))
}

order_check <- function(x) {
  check_cutscores(x)
  K <- length(x$levels)
  find <- function(m, id) {   # m: units x cuts
    out <- lapply(seq_len(K - 1), function(k) {
      d <- m[, k + 1] - m[, k]; i <- which(d < -1e-10)
      data.frame(id[i, , drop = FALSE], lower = rep(x$levels[k], length(i)),
                 upper = rep(x$levels[k + 1], length(i)), difference = d[i], row.names = NULL)
    })
    do.call(rbind, out)
  }
  if (K < 2) stop("Order needs at least two cuts.", call. = FALSE)
  panel <- find(t(x$cuts$estimate), data.frame(level = "panel"))[-1]
  pans <- if (!is.null(x$panelist)) find(x$panelist, data.frame(panelist = rownames(x$panelist)))
  items <- if (!is.null(x$ratings)) {
    r <- x$ratings[[1]]
    find(vapply(x$ratings, as.vector, numeric(length(r))),
         data.frame(item = rownames(r)[row(r)], panelist = colnames(r)[col(r)]))
  }
  list(panel = panel, panelists = pans, items = items)
}

order_cuts <- function(x) {
  check_cutscores(x)
  e <- x$cuts$estimate
  if (anyNA(e)) stop("Some cuts are missing.", call. = FALSE)
  if (!is.unsorted(e)) return(x)
  fit <- stats::isoreg(e)$yf
  block <- cumsum(c(TRUE, diff(fit) > 1e-12))
  A <- outer(block, block, `==`) / tabulate(block)[block]
  x$cuts$estimate <- drop(A %*% e)
  if (!is.null(x$vcov)) {
    x$vcov <- structure(A %*% x$vcov %*% t(A), dimnames = dimnames(x$vcov))
    x$cuts$se <- sqrt(diag(x$vcov))
  } else x$cuts$se <- NA_real_
  ci <- confint(x); x$cuts$lower <- ci[, 1]; x$cuts$upper <- ci[, 2]
  if (!is.null(x$items)) x$raw <- data.frame(cut = x$levels, estimate = tcc(x$cuts$estimate, x$items), se = NA_real_)
  x$pooled <- TRUE
  x
}

round_cut <- function(k, rule = c("none", "nearest", "up", "down")) {
  switch(match.arg(rule), none = k, nearest = floor(k + 0.5), up = ceiling(k - 1e-9), down = floor(k + 1e-9))
}

# Cuts on the examinee score scale: raw equivalents when cuts are thetas.
score_cuts <- function(x) {
  if (!inherits(x, "cutscores")) return(x)
  if (!is.null(x$raw)) return(stats::setNames(x$raw$estimate, x$levels))
  if (x$scale == "booklet") stop("These cuts are on the booklet scale. Give `items` to bookmark() for raw scores.", call. = FALSE)
  coef(x)
}

impact <- function(x, scores, levels = NULL, rounding = c("none", "nearest", "up", "down")) {
  k <- round_cut(score_cuts(x), match.arg(rounding))
  scores <- clean_scores(scores)
  if (anyNA(k)) stop("Some cuts are missing.", call. = FALSE)
  if (is.unsorted(k)) stop("Cuts must be in increasing order. See order_check().", call. = FALSE)
  levels <- levels %||% c("below", names(k) %||% paste0("level", seq_along(k)))
  if (length(levels) != length(k) + 1) stop("`levels` needs one more label than there are cuts.", call. = FALSE)
  above <- c(100, 100 - pct_below(scores, k))
  pct <- above - c(above[-1], 0)
  data.frame(level = levels, cut = c(NA, unname(k)), n = as.integer(round(pct * length(scores) / 100)),
             percent = pct, at_or_above = above)
}

compare_cuts <- function(..., scores = NULL, rounding = c("none", "nearest", "up", "down")) {
  xs <- list(...); rounding <- match.arg(rounding)
  lapply(xs, check_cutscores)
  if (is.null(names(xs)) || any(names(xs) == "")) names(xs) <- vapply(xs, `[[`, "", "method")
  rows <- Map(function(x, nm) {
    k <- score_cuts(x)
    d <- data.frame(method = nm, cut = x$levels, raw = unname(k),
                    se = if (is.null(x$raw)) x$cuts$se else x$raw$se, applied = unname(round_cut(k, rounding)))
    if (!is.null(scores)) d$at_or_above <- 100 - pct_below(clean_scores(scores), d$applied)
    d
  }, xs, names(xs))
  d <- do.call(rbind, rows); rownames(d) <- NULL
  d
}
agreement <- function(x) {
  need_ratings(x)
  rows <- lapply(x$ratings, function(m) {
    n <- nrow(m); k <- ncol(m)
    if (n < 2 || k < 2) stop("Agreement needs at least two items and two panelists.", call. = FALSE)
    g <- mean(m)
    ssi <- k * sum((rowMeans(m) - g)^2); ssp <- n * sum((colMeans(m) - g)^2)
    msi <- ssi / (n - 1); msp <- ssp / (k - 1)
    mse <- (sum((m - g)^2) - ssi - ssp) / ((n - 1) * (k - 1))
    vi <- max(0, (msi - mse) / k); vp <- max(0, (msp - mse) / n)
    data.frame(icc_single = (msi - mse) / (msi + (k - 1) * mse + k * (msp - mse) / n),
               icc_average = (msi - mse) / (msi + (msp - mse) / n),
               var_item = vi, var_panelist = vp, var_residual = mse,
               se_items_fixed = sqrt(n * msp / k),
               se_items_random = n * sqrt(vi / n + vp / k + mse / (n * k)))
  })
  data.frame(cut = x$levels, do.call(rbind, rows), row.names = NULL)
}
need_ratings <- function(x) {
  check_cutscores(x)
  if (is.null(x$ratings)) stop("This needs item ratings from angoff().", call. = FALSE)
  invisible(x)
}

safe_cor <- function(a, b) {
  if (length(a) < 3 || stats::sd(a) == 0 || stats::sd(b) == 0) NA_real_ else stats::cor(a, b)
}

panelist_summary <- function(x, items = NULL) {
  need_panel(x)
  ctr <- if (identical(x$center, "median")) stats::median else mean
  J <- nrow(x$panelist)
  if (!is.null(items)) {
    need_ratings(x)
    idx <- match(rownames(x$ratings[[1]]), items$names)
    if (anyNA(idx)) stop("`items` must cover every rated item, matched by name.", call. = FALSE)
    items$items <- items$items[idx]; items$max_points <- items$max_points[idx]
  }
  rows <- lapply(seq_along(x$levels), function(k) {
    v <- x$panelist[, k]
    d <- data.frame(cut = x$levels[k], panelist = rownames(x$panelist), estimate = unname(v),
                    z = unname(if (J > 1 && stats::sd(v) > 0) (v - mean(v)) / stats::sd(v) else NA_real_),
                    influence = if (J > 1) vapply(seq_len(J), function(j) ctr(v) - ctr(v[-j]), 0) else NA_real_)
    if (!is.null(x$ratings)) {
      m <- x$ratings[[k]]
      rest <- function(j) rowMeans(m[, -j, drop = FALSE])
      d$r_panel <- if (J > 1) vapply(seq_len(J), function(j) safe_cor(m[, j], rest(j)), 0) else NA_real_
      d$rmsd <- if (J > 1) vapply(seq_len(J), function(j) sqrt(mean((m[, j] - rest(j))^2)), 0) else NA_real_
      if (!is.null(items)) {
        d$consistency <- vapply(seq_len(J), function(j) {
          th <- theta_from_raw(v[j], items)
          if (is.na(th)) return(NA_real_)
          p <- vapply(items$items, function(i) sum(p_at_least(th, i)), 0)
          M <- mean(pmax(p, items$max_points - p))
          (M - mean(abs(m[, j] - p))) / M
        }, 0)
      }
    }
    d
  })
  do.call(rbind, rows)
}

item_summary <- function(x, sd_flag = 0.15) {
  need_ratings(x)
  rows <- lapply(seq_along(x$levels), function(k) {
    m <- x$ratings[[k]]
    s <- if (ncol(m) > 1) apply(m, 1, stats::sd) else rep(NA_real_, nrow(m))
    data.frame(cut = x$levels[k], item = rownames(m), mean = unname(rowMeans(m)), sd = unname(s),
               min = unname(apply(m, 1, min)), max = unname(apply(m, 1, max)),
               flag = unname(!is.na(s) & s > sd_flag * x$max_points))
  })
  do.call(rbind, rows)
}

round_change <- function(rounds) {
  lapply(rounds, need_panel)
  lev <- rounds[[1]]$levels
  if (!all(vapply(rounds, function(x) identical(x$levels, lev), NA))) stop("Every round needs the same cuts.", call. = FALSE)
  labels <- names(rounds) %||% as.character(seq_along(rounds))
  rows <- lapply(lev, function(k) {
    est <- vapply(rounds, function(x) coef(x)[[k]], 0)
    moved <- vapply(seq_along(rounds), function(r) {
      if (r == 1) return(NA_integer_)
      a <- rounds[[r - 1]]$panelist[, k]; b <- rounds[[r]]$panelist[, k]
      both <- intersect(names(a), names(b))
      sum(abs(a[both] - b[both]) > 1e-10)
    }, 0L)
    data.frame(cut = k, round = labels, estimate = unname(est), change = c(NA, unname(diff(est))),
               sd = unname(vapply(rounds, function(x) stats::sd(x$panelist[, k]), 0)),
               range = unname(vapply(rounds, function(x) diff(range(x$panelist[, k])), 0)),
               se = unname(vapply(rounds, function(x) x$cuts$se[x$levels == k], 0)), moved = moved)
  })
  do.call(rbind, rows)
}

boot_cuts <- function(x, R = 1000, unit = c("auto", "panelist", "table", "item", "both", "examinee"), conf = 0.95) {
  check_cutscores(x); unit <- match.arg(unit)
  if (unit == "auto") {
    unit <- if (!is.null(x$table)) "table" else if (!is.null(x$panelist)) "panelist" else "examinee"
  }
  ctr <- if (identical(x$center, "median")) stats::median else mean
  draw <- function(n) sample.int(n, n, replace = TRUE)
  one <- switch(unit,
    panelist = { need_panel(x); function() apply(x$panelist[draw(nrow(x$panelist)), , drop = FALSE], 2, ctr) },
    table = {
      if (is.null(x$table)) stop("`x` has no tables.", call. = FALSE)
      idx <- split(seq_len(nrow(x$panelist)), x$table)
      function() apply(x$panelist[unlist(idx[draw(length(idx))]), , drop = FALSE], 2, ctr)
    },
    item = , both = {
      need_ratings(x)
      function() {
        i <- draw(nrow(x$ratings[[1]])); J <- ncol(x$ratings[[1]])
        j <- if (unit == "both") draw(J) else seq_len(J)
        vapply(x$ratings, function(m) ctr(colSums(m[i, j, drop = FALSE])), 0)
      }
    },
    examinee = {
      if (is.null(x$refit)) stop("The ", x$method, " method has no examinee sample to resample.", call. = FALSE)
      function() tryCatch(x$refit(draw(x$n_examinees)), error = function(e) rep(NA_real_, length(x$levels)))
    })
  reps <- matrix(replicate(R, unname(one())), ncol = R)
  reps <- t(reps); colnames(reps) <- x$levels
  bad <- sum(!stats::complete.cases(reps))
  if (bad) warning(bad, " resamples could not be analysed and were dropped.", call. = FALSE)
  reps <- reps[stats::complete.cases(reps), , drop = FALSE]
  a <- (1 - conf) / 2
  q <- apply(reps, 2, stats::quantile, probs = c(a, 1 - a))
  K <- ncol(reps)
  out <- data.frame(cut = x$levels, estimate = x$cuts$estimate, se = unname(apply(reps, 2, stats::sd)),
                    lower = unname(q[1, ]), upper = unname(q[2, ]),
                    reversed = c(NA, if (K > 1) unname(colMeans(reps[, -1, drop = FALSE] < reps[, -K, drop = FALSE]))))
  attr(out, "replicates") <- reps
  out
}
cut_colours <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#56B4E9", "#E69F00")

plot.cutscores <- function(x, type = c("panelists", "scores"), scores = NULL, ...) {
  type <- match.arg(type)
  K <- length(x$levels); col <- rep_len(cut_colours, K)
  if (type == "panelists") {
    need_panel(x)
    J <- nrow(x$panelist); o <- order(rowMeans(x$panelist))
    old <- graphics::par(mar = c(4.2, 7, 2.6, 1)); on.exit(graphics::par(old))
    args <- utils_modify(list(xlab = paste("Cut score,", x$scale, "scale"), ylab = "", main = ""), list(...))
    rng <- range(x$panelist, x$cuts$lower, x$cuts$upper, na.rm = TRUE)
    do.call(graphics::plot, c(list(x = NA, xlim = rng, ylim = c(0.5, J + 0.5), yaxt = "n"), args))
    graphics::axis(2, seq_len(J), rownames(x$panelist)[o], las = 1, cex.axis = 0.8)
    for (k in seq_len(K)) {
      e <- x$cuts[k, ]
      if (!is.na(e$se)) graphics::rect(e$lower, 0, e$upper, J + 1, col = grDevices::adjustcolor(col[k], 0.15), border = NA)
      graphics::abline(v = e$estimate, col = col[k], lwd = 2)
      graphics::points(x$panelist[o, k], seq_len(J), pch = c(16, 17, 15, 18, 8, 4)[(k - 1) %% 6 + 1], col = col[k])
      graphics::mtext(x$levels[k], 3, 0.4 + (k + 1) %% 2, at = e$estimate, col = col[k], cex = 0.85)
    }
  } else {
    if (is.null(scores)) stop("Give the examinee `scores`.", call. = FALSE)
    scores <- clean_scores(scores); k <- score_cuts(x)
    whole <- all(scores == round(scores))
    args <- utils_modify(list(main = "", xlab = "Score", ylab = "Examinees", col = "grey85", border = "white",
                              breaks = if (whole) seq(min(scores) - 0.5, max(scores) + 0.5) else "Sturges"), list(...))
    do.call(graphics::hist, c(list(x = scores), args))
    # With whole scores the boundary sits just below the lowest passing score.
    at <- if (whole) ceiling(k - 1e-9) - 0.5 else k
    graphics::abline(v = at, col = col, lwd = 2)
    graphics::mtext(x$levels, 3, 0.4 + seq_len(K) %% 2, at = at, col = col, cex = 0.85)
  }
  invisible(x)
}
utils_modify <- function(a, b) { a[names(b)] <- b; a }
