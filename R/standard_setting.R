# Standard-setting computations. Pure base R so the app also runs in the
# browser (shinylive / webR). Every function here is called by app.R and
# checked in tests/test_standard_setting.R.

# ---- Helpers ----------------------------------------------------------------

# Ratings matrix (items x raters) as proportions 0-1. Accepts 0-1 or 0-100,
# detected per panelist so one panelist's scale cannot rescale the others.
ratings_matrix <- function(df) {
  m <- as.matrix(df[, -1, drop = FALSE])
  storage.mode(m) <- "double"
  rownames(m) <- as.character(df[[1]])
  for (j in seq_len(ncol(m))) {
    if (any(m[, j] > 1, na.rm = TRUE)) m[, j] <- m[, j] / 100
  }
  m
}

# Fill missing ratings with the item's mean across the other panelists, so a
# blank rating is not counted as zero. Returns the number filled as an
# attribute so the app can warn about it.
impute_missing <- function(m) {
  miss <- is.na(m)
  if (any(miss)) {
    item_means <- rowMeans(m, na.rm = TRUE)
    m[miss] <- item_means[row(m)[miss]]
  }
  attr(m, "n_imputed") <- sum(miss & !is.na(m))
  m
}

# Apply a rounding rule to a raw cut score.
apply_rounding <- function(cut, rule = c("none", "nearest", "up", "down")) {
  rule <- match.arg(rule)
  switch(rule, none = cut, nearest = floor(cut + 0.5), up = ceiling(cut - 1e-9),
         down = floor(cut + 1e-9))
}

# ---- Angoff (modified) ------------------------------------------------------
# Each panelist's cut = sum of their item probabilities (Angoff, 1971).
# Panel cut = mean of panelist cuts. SE of the cut = SD(panelist cuts)/sqrt(J)
# (Hambleton & Pitoniak, 2006; Cizek & Bunch, 2007).
# The interval uses a t multiplier with J - 1 df because panels are small.
# Missing ratings are filled with the item mean (see impute_missing).
angoff_summary <- function(m) {
  m <- m[, colSums(!is.na(m)) > 0, drop = FALSE]
  m <- impute_missing(m)
  rater_cuts <- colSums(m)
  J <- length(rater_cuts)
  n_items <- nrow(m)
  cut <- mean(rater_cuts)
  se <- if (J > 1) stats::sd(rater_cuts) / sqrt(J) else NA_real_
  list(
    cut = cut, se = se, n_raters = J, n_items = n_items,
    cut_pct = 100 * cut / n_items,
    sd_raters = if (J > 1) stats::sd(rater_cuts) else NA_real_,
    ci = if (J > 1) cut + c(-1, 1) * stats::qt(0.975, J - 1) * se else c(NA_real_, NA_real_),
    rater_cuts = rater_cuts,
    n_imputed = attr(m, "n_imputed")
  )
}

# Item-level summary of panelist ratings, flagging the widest disagreements
# for discussion in the next round (Cizek & Bunch, 2007, ch. 6).
item_summary <- function(m, sd_flag = 0.15) {
  data.frame(
    Item = rownames(m),
    Mean = rowMeans(m, na.rm = TRUE),
    SD = apply(m, 1, stats::sd, na.rm = TRUE),
    Min = apply(m, 1, min, na.rm = TRUE),
    Max = apply(m, 1, max, na.rm = TRUE),
    Flag = ifelse(apply(m, 1, stats::sd, na.rm = TRUE) > sd_flag,
                  "Discuss", ""),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# Two-way ANOVA (items x raters, one rating per cell) mean squares.
two_way_ms <- function(m) {
  m <- m[stats::complete.cases(m), , drop = FALSE]
  n <- nrow(m); k <- ncol(m)
  gm <- mean(m)
  ss_r <- k * sum((rowMeans(m) - gm)^2)
  ss_c <- n * sum((colMeans(m) - gm)^2)
  ss_t <- sum((m - gm)^2)
  ss_e <- ss_t - ss_r - ss_c
  list(n = n, k = k,
       msr = ss_r / (n - 1), msc = ss_c / (k - 1),
       mse = ss_e / ((n - 1) * (k - 1)))
}

# Inter-rater agreement: ICC(2,1) and ICC(2,k), two-way random, absolute
# agreement (Shrout & Fleiss, 1979), and G-theory variance components for a
# rater x item design (Brennan & Lockwood, 1980). Incomplete items are dropped.
rater_agreement <- function(m) {
  a <- two_way_ms(m)
  if (a$n < 2 || a$k < 2) return(NULL)
  icc1 <- (a$msr - a$mse) /
    (a$msr + (a$k - 1) * a$mse + a$k * (a$msc - a$mse) / a$n)
  icck <- (a$msr - a$mse) / (a$msr + (a$msc - a$mse) / a$n)
  var_r  <- max(0, (a$msc - a$mse) / a$n)
  var_i  <- max(0, (a$msr - a$mse) / a$k)
  var_ri <- a$mse
  # With the items fixed (this test form), the error variance of the cut is
  # var_r/k + var_ri/(n k), which reproduces SD(panelist cuts)/sqrt(J). Treating
  # items as sampled from a domain, as Brennan & Lockwood (1980) do, adds
  # var_i/n: this is the SE to use if the cut must generalise to other forms.
  se_random <- sqrt(var_r / a$k + var_i / a$n + var_ri / (a$n * a$k))
  list(icc_single = icc1, icc_average = icck,
       var_rater = var_r, var_item = var_i, var_resid = var_ri,
       se_cut_items_random = a$n * se_random)
}

# Panelist-level diagnostics: deviation of each panelist's cut from the panel,
# correlation with the rest of the panel (leave-one-out), and, when IRT
# b-parameters are available, correlation with item easiness. The last is a
# simple proxy inspired by van der Linden's (1982) intrajudge-consistency
# idea, not his latent-trait index.
safe_cor <- function(x, y) {
  ok <- stats::complete.cases(x, y)
  if (sum(ok) < 3 || stats::sd(x[ok]) == 0 || stats::sd(y[ok]) == 0) return(NA_real_)
  stats::cor(x[ok], y[ok])
}
rater_diagnostics <- function(m, difficulty = NULL) {
  m <- impute_missing(m)
  cuts <- colSums(m)
  z <- if (length(cuts) > 1) (cuts - mean(cuts)) / stats::sd(cuts) else NA_real_
  loo <- sapply(seq_len(ncol(m)), function(j) {
    if (ncol(m) < 2) return(NA_real_)
    safe_cor(m[, j], rowMeans(m[, -j, drop = FALSE]))
  })
  out <- data.frame(Panelist = colnames(m), Cut = cuts, z = z,
                    r_panel = loo, stringsAsFactors = FALSE, row.names = NULL)
  if (!is.null(difficulty) && length(difficulty) == nrow(m)) {
    out$r_easiness <- apply(m, 2, function(x) safe_cor(x, -difficulty))
  }
  out$Flag <- ifelse((!is.na(out$z) & abs(out$z) > 2) |
                       (!is.na(out$r_panel) & out$r_panel < 0.5), "Review", "")
  out
}

# ---- IRT helpers (3PL with D = 1.7) -----------------------------------------
irt_p <- function(theta, a, b, c) c + (1 - c) / (1 + exp(-1.7 * a * (theta - b)))

tcc <- function(theta, items) sum(irt_p(theta, items$a, items$b, items$c))

# Theta whose expected raw score equals `raw` (inverse test characteristic
# curve). Returns NA if `raw` is outside what the TCC can reach.
theta_for_raw <- function(raw, items, lower = -6, upper = 6) {
  f <- function(t) tcc(t, items) - raw
  if (f(lower) > 0 || f(upper) < 0) return(NA_real_)
  stats::uniroot(f, c(lower, upper), tol = 1e-8)$root
}

# Conditional SEM of the raw score at theta (Lord, 1980).
csem_raw <- function(theta, items) {
  p <- irt_p(theta, items$a, items$b, items$c)
  sqrt(sum(p * (1 - p)))
}

# ---- Bookmark ---------------------------------------------------------------
# Ordered item booklet: items sorted by the theta at which P(correct) = RP
# (Lewis, Mitzel & Green, 1996; Mitzel, Lewis, Patz & Green, 2001). `rp` may
# be one value or one per item: Huynh's (2006) criterion is RP = 2/3 when
# c = 0 and (2 + c)/3 under the 3PL (huynh_rp()).
huynh_rp <- function(items) (2 + items$c) / 3

rp_location <- function(items, rp = 2 / 3) {
  stopifnot(all(rp > items$c))
  items$b + log((rp - items$c) / (1 - rp)) / (1.7 * items$a)
}

ordered_item_booklet <- function(items, rp = 2 / 3) {
  loc <- rp_location(items, rp)
  o <- order(loc)
  data.frame(Page = seq_along(o), Item = items$Item[o],
             b = items$b[o], RP_theta = loc[o], stringsAsFactors = FALSE)
}

# `pages` are the LAST page each panelist judges the borderline candidate to
# master (one less than the common "first page not mastered" instruction).
# A panelist's cut theta is the RP location of that page (the usual rule) or,
# as an alternative, the midpoint between it and the next page. The panel cut
# is the median panelist theta; its SE uses the normal-theory factor for a
# median, 1.253 * SD / sqrt(J).
bookmark_cut <- function(items, pages, rp = 2 / 3,
                         rule = c("page", "midpoint")) {
  rule <- match.arg(rule)
  oib <- ordered_item_booklet(items, rp)
  if (length(rp) > 1) oib$RP <- rp[match(oib$Item, items$Item)]
  pages <- pages[!is.na(pages)]
  pages <- pmin(pmax(round(pages), 1), nrow(oib))
  thetas <- sapply(pages, function(p) {
    if (rule == "midpoint" && p < nrow(oib))
      mean(oib$RP_theta[c(p, p + 1)]) else oib$RP_theta[p]
  })
  th <- stats::median(thetas)
  list(theta = th, rater_thetas = thetas,
       raw = tcc(th, items),
       se_theta = if (length(thetas) > 1) 1.253 * stats::sd(thetas) / sqrt(length(thetas)) else NA_real_,
       oib = oib)
}

# ---- Impact data ------------------------------------------------------------
# Percentage of examinees below / at-or-above a raw cut.
impact <- function(scores, cut) {
  scores <- scores[!is.na(scores)]
  pass <- mean(scores >= cut)
  c(fail_pct = 100 * (1 - pass), pass_pct = 100 * pass)
}

# ---- Compromise methods -----------------------------------------------------
# Hofstee (1983). k_min/k_max: lowest/highest acceptable cut (% correct);
# f_min/f_max: lowest/highest acceptable failure rate (%). The cut is where the
# line from (k_min, f_max) to (k_max, f_min) meets the observed failure curve.
hofstee_cut <- function(scores_pct, k_min, k_max, f_min, f_max) {
  if (anyNA(c(k_min, k_max, f_min, f_max)) || !(k_max > k_min) || !(f_max > f_min)) return(NULL)
  grid <- seq(k_min, k_max, length.out = 2001)
  fail <- sapply(grid, function(k) 100 * mean(scores_pct < k))
  line <- f_max + (f_min - f_max) * (grid - k_min) / (k_max - k_min)
  d <- fail - line  # rises from negative to positive at the crossing
  i <- which(d >= 0)[1]
  if (is.na(i) || (i == 1 && d[1] > 0)) {
    return(list(cut_pct = NA_real_, fail_pct = NA_real_,
                note = "The Hofstee line does not cross the failure curve inside the panel's ranges; widen the ranges or use another method."))
  }
  if (i > 1 && d[i] > 0) {  # interpolate between the two grid points
    w <- -d[i - 1] / (d[i] - d[i - 1])
    k <- grid[i - 1] + w * (grid[i] - grid[i - 1])
  } else k <- grid[i]
  f <- f_max + (f_min - f_max) * (k - k_min) / (k_max - k_min)
  list(cut_pct = k, fail_pct = f, note = "")
}

# Beuk (1984). Panelists give a cut (% correct) and an expected pass rate (%).
# A line through the panel means with slope sd(pass)/sd(cut) is intersected
# with the observed pass-rate curve: the compromise moves cut and pass rate
# together, in proportion to how much panelists disagreed about each.
beuk_cut <- function(scores_pct, cuts, pass_rates) {
  mk <- mean(cuts); mp <- mean(pass_rates)
  sk <- stats::sd(cuts); sp <- stats::sd(pass_rates)
  if (is.na(sk) || is.na(sp) || (sk == 0 && sp == 0)) return(NULL)
  grid <- seq(0, 100, length.out = 4001)
  passc <- sapply(grid, function(k) 100 * mean(scores_pct >= k))
  if (sk == 0) {  # panelists agree on the cut: the line is vertical
    i <- which.min(abs(grid - mk)); slope <- Inf
  } else {
    slope <- sp / sk
    line <- mp + slope * (grid - mk)
    i <- which.min(abs(passc - line))
  }
  list(cut_pct = grid[i], pass_pct = passc[i], mean_cut = mk,
       mean_pass = mp, slope = slope)
}

# ---- Examinee-centred methods -----------------------------------------------
# Contrasting groups (Livingston & Zieky, 1982): the cut that minimises
# weighted misclassification of judged masters / non-masters. `fp_weight` > 1
# treats passing a non-master as worse than failing a master. Counts are used,
# so the result assumes the group sizes reflect the population. Ties are
# broken by the middle of the equally good cuts. The logistic cut is the score
# where P(Master) = w / (1 + w), which is .50 when the weight is 1.
contrasting_groups_cut <- function(scores, group, fp_weight = 1) {
  ok <- group %in% c("Master", "Nonmaster") & !is.na(scores)
  s <- scores[ok]; g <- group[ok]
  if (length(unique(g)) < 2) return(NULL)
  cands <- sort(unique(c(s, max(s) + 1)))
  loss <- sapply(cands, function(k)
    fp_weight * sum(g == "Nonmaster" & s >= k) + sum(g == "Master" & s < k))
  best <- cands[loss == min(loss)]
  cut <- best[ceiling(length(best) / 2)]
  fit <- suppressWarnings(stats::glm(I(g == "Master") ~ s, family = stats::binomial()))
  cf <- stats::coef(fit)
  logit_cut <- if (all(is.finite(cf)) && cf[2] != 0) unname((log(fp_weight) - cf[1]) / cf[2]) else NA_real_
  list(cut = cut, logit_cut = logit_cut,
       false_pos = mean(s[g == "Nonmaster"] >= cut),
       false_neg = mean(s[g == "Master"] < cut))
}

# Borderline group (Livingston & Zieky, 1982): median score of examinees
# judged borderline.
borderline_cut <- function(scores, group) {
  s <- scores[group %in% "Borderline" & !is.na(scores)]
  if (!length(s)) return(NULL)
  list(cut = stats::median(s), n = length(s),
       se = 1.253 * stats::sd(s) / sqrt(length(s)))
}
