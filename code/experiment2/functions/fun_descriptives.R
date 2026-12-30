## ======================================================================================================================= ##
## Script:       DESCRIPTIVES HELPER FUNCTIONS
## ======================================================================================================================= ##
## Authors:      Lukas J. Gunschera
## Contact:      l.gunschera@outlook.com
## Date created: 2026-11-28
## ======================================================================================================================= ##

## FORMATTING ===============================================================================================================

# en dash for negative numbers, as in the manuscript ("-0.125" becomes "–0.125")
dash <- function(s) gsub("(?<![0-9A-Za-z])-(?=[0-9.])", "–", s, perl = TRUE)

# number with three decimals and a thousands separator (e.g. 25,500.000)
fmt_num <- function(x) formatC(x, format = "f", digits = 3, big.mark = ",")

# n (%) of TRUE values, e.g. "21 (22.105%)"
fmt_n_pct <- function(x) sprintf("%d (%.3f%%)", sum(x, na.rm = TRUE), 100 * mean(x, na.rm = TRUE))

# mean (SD)
fmt_mean_sd <- function(x) {
  dash(sprintf("%s (%s)", fmt_num(mean(x, na.rm = TRUE)), fmt_num(stats::sd(x, na.rm = TRUE))))
}

# median [interquartile range]
fmt_median_iqr <- function(x) {
  q <- stats::quantile(x, c(0.5, 0.25, 0.75), na.rm = TRUE, names = FALSE)
  dash(sprintf("%s [%s, %s]", fmt_num(q[1]), fmt_num(q[2]), fmt_num(q[3])))
}

# observed minimum to maximum (whole numbers stay whole, e.g. "6 to 26")
fmt_range <- function(x) {
  r <- range(x, na.rm = TRUE)
  dash(if (all(r == round(r))) sprintf("%.0f to %.0f", r[1], r[2]) else sprintf("%s to %s", fmt_num(r[1]), fmt_num(r[2])))
}

## SCORING CHECK ============================================================================================================

# Stops with a message unless the scale has the expected number of items, no missing answers, only allowed values,
# and a stored total that equals the sum of its items.
check_scale <- function(data, pattern, n_items, allowed, total) {
  items <- dplyr::select(data, dplyr::matches(pattern))
  ok <- ncol(items) == n_items && !anyNA(items) && all(unlist(items) %in% allowed) &&
    isTRUE(all.equal(unname(rowSums(items)), unname(as.numeric(data[[total]]))))
  if (!ok) stop("Scoring check failed for ", total, call. = FALSE)
  invisible(TRUE)
}

## LIFETIME CONDITIONS ======================================================================================================

classify_conditions <- function(reported, ticked, text) {
  text <- tolower(dplyr::coalesce(as.character(text), ""))
  has <- function(pattern) grepl(pattern, text)
  tick <- function(k) if (is.null(ticked[[k]])) rep(FALSE, length(text)) else ticked[[k]] %in% TRUE # absent box = FALSE
  out <- tibble::tibble(
    Depression         = tick("depression") | has("depress"),
    `Anxiety disorder` = tick("anxiety") | has("anxi"),
    `Bipolar disorder` = tick("bipolar") | has("bipolar"),
    OCD                = tick("ocd") | has("\\bocd\\b|obsessive"),
    Autism             = tick("autism") | has("autis|\\basd\\b|asperger"),
    ADHD               = has("\\badhd\\b|\\badd\\b|attention.deficit")
  )
  listed <- "depress|anxi|bipolar|\\bocd\\b|obsessive|autis|\\basd\\b|asperger|\\badhd\\b|\\badd\\b|attention.deficit"
  not_listed <- "ptsd|post.?traumatic|personality|\\bbpd\\b|\\beupd\\b|borderline|anorexi|bulimi|eating"
  out$Other <- (text != "" & (has(not_listed) | !has(listed))) | (tick("other") & text == "")
  out[] <- lapply(out, function(x) x & reported %in% TRUE) # count only participants who reported a condition
  out
}

## TABLE ROWS ===============================================================================================================

# one summary per table column; cols is a named list of logical row selectors (e.g. whole sample, each group)
by_cols <- function(x, cols, f) vapply(cols, function(i) f(x[i]), character(1))

# one table row: variable, level, one value per column and, if given, a group comparison
tab_row <- function(variable, level, values, comparison = NULL) {
  row <- dplyr::bind_cols(tibble::tibble(variable = variable, level = level), tibble::as_tibble(as.list(values)))
  if (!is.null(comparison)) row$`Group comparison` <- comparison
  row
}

# categorical variable: n (%) per category (missing values shown as "Not available"); comparison on the first row
cat_rows <- function(x, variable, cols, levels = NULL, comparison = NULL) {
  x <- ifelse(is.na(x), "Not available", as.character(x))
  levels <- c(intersect(levels, x), setdiff(sort(unique(x)), levels)) # given order first, then any others
  rows <- dplyr::bind_rows(lapply(levels, function(l) tab_row(variable, l, by_cols(x == l, cols, fmt_n_pct))))
  if (!is.null(comparison)) rows$`Group comparison` <- c(comparison, rep("", nrow(rows) - 1))
  rows
}

# continuous variable: chosen statistics (rows), optional cut-offs as n (%), comparison on the first row
#   cutoffs: named list of logical vectors, e.g. list(`≥ 10` = x >= 10)
num_rows <- function(x, variable, cols, stats = c("Mean (SD)", "Median [IQR]", "Range"), cutoffs = list(),
                     comparison = NULL) {
  f <- list(`Mean (SD)` = fmt_mean_sd, `Median [IQR]` = fmt_median_iqr, Range = fmt_range)[stats]
  rows <- dplyr::bind_rows(
    lapply(names(f), function(s) tab_row(variable, s, by_cols(x, cols, f[[s]]))),
    lapply(names(cutoffs), function(k) tab_row(variable, k, by_cols(cutoffs[[k]], cols, fmt_n_pct)))
  )
  if (!is.null(comparison)) rows$`Group comparison` <- c(comparison, rep("", nrow(rows) - 1))
  rows
}

# print a table built from the rows above, showing each variable name once
show_table <- function(tab, caption) {
  tab <- dplyr::mutate(tab, dplyr::across(dplyr::everything(), ~ dplyr::coalesce(as.character(.x), "")))
  tab$variable[duplicated(tab$variable)] <- ""
  knitr::kable(tab, caption = caption, col.names = c("", "", names(tab)[-(1:2)]))
}

## CORRELATION HEATMAP ======================================================================================================

# Lower triangle of a correlation matrix, each coefficient printed to three decimals.
plot_cor_lower <- function(cor_mat, legend_title = "Spearman's ρ") {
  vars <- colnames(cor_mat)
  d <- expand.grid(row = vars, col = vars, stringsAsFactors = FALSE)
  d$r <- cor_mat[cbind(match(d$row, vars), match(d$col, vars))]
  d <- d[match(d$row, vars) > match(d$col, vars), ] # each pair once
  pal <- c(viridis::viridis(1, option = "C"), "#efefef", viridis::viridis(1, option = "C", begin = 0.4))
  # white text on dark cells, black text elsewhere (whichever contrasts more with the cell colour)
  fill <- scales::div_gradient_pal(pal[1], pal[2], pal[3], "Lab")(scales::rescale_mid(d$r, c(0, 1), c(-1, 1), 0))
  lum <- colSums(c(0.2126, 0.7152, 0.0722) * (grDevices::col2rgb(fill) / 255)^2.2)
  d$text_col <- ifelse(lum > 0.18, "black", "white")
  d$label <- dash(sprintf("%.3f", d$r))
  ggplot2::ggplot(d, ggplot2::aes(x = factor(col, levels = vars), y = factor(row, levels = rev(vars)), fill = r)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.5) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = text_col), size = 2.8) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient2(
      low = pal[1], mid = pal[2], high = pal[3], midpoint = 0, limits = c(-1, 1),
      breaks = seq(-1, 1, 0.5), labels = function(x) dash(sprintf("%.1f", x)),
      name = legend_title
    ) +
    ggplot2::coord_fixed() +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_custom() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(), panel.border = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, colour = "black"),
      axis.text.y = ggplot2::element_text(colour = "black")
    )
}
