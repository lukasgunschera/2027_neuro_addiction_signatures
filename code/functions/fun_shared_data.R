## ======================================================================================================================= ##
## Script:       DATA SHARING: WRITE AND READ THE SHARED DATA
## ======================================================================================================================= ##
## Authors:      Lukas J. Gunschera
## Contact:      l.gunschera@outlook.com
## Date created: 2026-12-12
## ======================================================================================================================= ##
## The shared data are plain CSV files (one per table) plus two files per experiment:
##   dictionary.csv  one row per column: R class, factor levels, units, time zone, label, missing-value convention
##   tables.csv      one row per table: file name, R class of the table, number of rows and columns
## read_shared() uses these to rebuild the R objects exactly as they were written (checked by the export script).
##
## CSV conventions
##   - missing values are empty fields; text is always quoted, so the text "NA" stays text
##   - numbers are written with the fewest digits (15, 16 or 17) that read back as the identical double
##   - numbers are read with the C library's strtod (through jsonlite), which rounds correctly on every platform
##     (as.numeric() can be one unit in the last place off where long double has no extra precision)
##   - date-times are ISO 8601 in UTC with milliseconds (e.g. 2000-01-01T00:00:00.000Z)
##   - logical values are TRUE/FALSE; NaN, Inf and -Inf are written as such
##   - line breaks in text are written as \n (read.csv turns \r\n and \r into \n, so they are standardised beforehand)
## ======================================================================================================================= ##

## NUMBERS ==================================================================================================================

# text -> double, correctly rounded on every platform
parse_double <- function(s) {
  out <- rep(NA_real_, length(s))
  special <- !is.na(s) & s %in% c("NaN", "Inf", "-Inf")
  out[special] <- c("NaN" = NaN, "Inf" = Inf, "-Inf" = -Inf)[s[special]]
  num <- !is.na(s) & !special
  if (any(num)) {
    parsed <- jsonlite::parse_json(paste0("[", paste(s[num], collapse = ","), "]"), simplifyVector = TRUE)
    if (length(parsed) != sum(num)) stop("parse_double: could not parse all numbers")
    out[num] <- as.numeric(parsed)
  }
  out
}

# double -> shortest text (15, 16 or 17 significant digits) that parse_double() reads back as the identical double
format_double <- function(x) {
  x <- as.vector(unclass(x)) # drops attributes (units, label, names); values unchanged
  s <- as.character(x) # 15 significant digits; NA stays NA, NaN/Inf/-Inf become text
  finite <- is.finite(x)
  for (fmt in c("%.16g", "%.17g")) {
    redo <- finite & parse_double(s) != x
    if (!any(redo)) break
    s[redo] <- sprintf(fmt, x[redo])
  }
  if (any(finite & parse_double(s) != x)) stop("format_double: some numbers cannot be written exactly on this machine")
  s
}

## DATE-TIMES ===============================================================================================================

# milliseconds since 1970-01-01 UTC -> ISO 8601 text with exactly three decimals
ms_to_iso <- function(ms) {
  out <- rep(NA_character_, length(ms))
  ok <- !is.na(ms)
  whole <- as.POSIXct(ms[ok] %/% 1000, origin = "1970-01-01", tz = "UTC")
  out[ok] <- paste0(
    format(whole, "%Y-%m-%dT%H:%M:%S", tz = "UTC"), ".",
    sprintf("%03d", as.integer(ms[ok] %% 1000)), "Z"
  )
  out
}

iso_to_posixct <- function(s) as.POSIXct(s, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")

## HELPERS ==================================================================================================================

to_json <- function(x) as.character(jsonlite::toJSON(as.character(x)))
from_json <- function(x) {
  if (is.na(x) || !nzchar(x)) return(character(0))
  as.character(unlist(jsonlite::fromJSON(x)))
}

column_kind <- function(x) {
  if (is.factor(x)) return("factor")
  if (inherits(x, "POSIXct")) return("POSIXct")
  if (inherits(x, "difftime")) return("difftime")
  if (is.object(x)) return(NA_character_) # any other class is not supported
  if (is.character(x)) return("character")
  if (is.logical(x)) return("logical")
  if (is.integer(x)) return("integer")
  if (is.double(x)) return("numeric")
  NA_character_
}

# the attributes each kind of column keeps (stored in the dictionary); everything else (e.g. names) cannot be stored
# label  = variable label (e.g. from labelled::set_variable_labels)
# labels = value labels, i.e. the response scale (e.g. from sjlabelled::set_labels)
kept_attributes <- list(
  character = c("label", "labels"), logical = c("label", "labels"), integer = c("label", "labels"),
  numeric = c("label", "labels"),
  factor = c("levels", "class", "label"), POSIXct = c("class", "tzone", "label"), difftime = c("class", "units", "label")
)

# value labels <-> JSON text, exactly (type, names and values)
encode_value_labels <- function(l) {
  values <- if (is.double(l)) format_double(l) else as.character(unname(l))
  as.character(jsonlite::toJSON(list(type = typeof(l), names = names(l), values = values), na = "null"))
}
decode_value_labels <- function(s) {
  j <- jsonlite::fromJSON(s, simplifyVector = TRUE)
  values <- as.character(unlist(j$values))
  v <- switch(j$type,
              double = parse_double(values),
              integer = as.integer(values),
              character = values,
              logical = as.logical(values),
              stop("Unsupported value-label type in dictionary: ", j$type)
  )
  names(v) <- as.character(unlist(j$names))
  v
}

# value labels are stored only if they are a plain named vector of a basic type
valid_value_labels <- function(l) {
  is.atomic(l) && !is.object(l) && typeof(l) %in% c("double", "integer", "character", "logical") &&
    identical(names(attributes(l)), "names") && !anyNA(names(l))
}

## NORMALISE ================================================================================================================

# Makes a table storable as CSV without changing any value. Returns the table and a note for every change:
#   - grouping (grouped_df / rowwise_df) removed; other table attributes removed
#   - column attributes that a CSV cannot hold (e.g. names) removed; labels made plain strings
#   - date-times displayed in UTC (the instant is unchanged)
#   - \r\n and \r in text replaced by \n
# Stops for column or table classes the shared format does not support.
normalise_table <- function(tab, where) {
  notes <- character(0)
  if (inherits(tab, c("grouped_df", "rowwise_df"))) {
    attr(tab, "groups") <- NULL
    class(tab) <- c("tbl_df", "tbl", "data.frame")
    notes <- c(notes, paste0(where, ": grouping removed"))
  }
  if (!(identical(class(tab), "data.frame") || identical(class(tab), c("tbl_df", "tbl", "data.frame")))) {
    stop(where, ": unsupported table class ", paste(class(tab), collapse = "/"))
  }
  extra <- setdiff(names(attributes(tab)), c("names", "row.names", "class"))
  if (length(extra) > 0) {
    for (a in extra) attr(tab, a) <- NULL
    notes <- c(notes, paste0(where, ": table attributes removed: ", paste(extra, collapse = ", ")))
  }
  for (col in names(tab)) {
    x <- tab[[col]]
    kind <- column_kind(x)
    if (is.na(kind)) stop(where, "$", col, ": unsupported column class ", paste(class(x), collapse = "/"))
    drop <- setdiff(names(attributes(x)), kept_attributes[[kind]])
    if (length(drop) > 0) {
      for (a in drop) attr(x, a) <- NULL
      notes <- c(notes, paste0(where, "$", col, ": attributes removed: ", paste(drop, collapse = ", ")))
    }
    value_labels <- attr(x, "labels", exact = TRUE)
    if (!is.null(value_labels) && !valid_value_labels(value_labels)) {
      attr(x, "labels") <- NULL
      notes <- c(notes, paste0(where, "$", col, ": value labels removed (not a plain named vector)"))
    }
    label <- attr(x, "label", exact = TRUE)
    if (!is.null(label)) {
      if (!is.character(label) || length(label) != 1) stop(where, "$", col, ": label is not a single string")
      if (!is.null(names(label))) {
        attr(x, "label") <- unname(label)
        notes <- c(notes, paste0(where, "$", col, ": label made a plain string"))
      }
    }
    if (kind == "POSIXct" && !identical(attr(x, "tzone"), "UTC")) {
      attr(x, "tzone") <- "UTC"
      notes <- c(notes, paste0(where, "$", col, ": time zone set to UTC (instants unchanged)"))
    }
    if (kind %in% c("character", "factor")) {
      text <- if (kind == "factor") levels(x) else x
      bad <- !is.na(text) & !validUTF8(enc2utf8(text))
      if (any(bad)) stop(where, "$", col, ": ", sum(bad), " values are not valid UTF-8 text")
    }
    if (kind == "character") {
      cr <- !is.na(x) & grepl("\r", x, fixed = TRUE)
      if (any(cr)) {
        x[cr] <- gsub("\r\n?", "\n", x[cr])
        notes <- c(notes, sprintf("%s$%s: line breaks standardised to \\n in %d values", where, col, sum(cr)))
      }
    }
    tab[[col]] <- x
  }
  list(table = tab, notes = notes)
}

## FORMAT AND DESCRIBE ======================================================================================================

# turn one (normalised) column into text for the CSV
format_column <- function(x) {
  kind <- column_kind(x)
  switch(kind,
         factor = as.character(x),
         POSIXct = ms_to_iso(round(as.numeric(x) * 1000)),
         difftime = format_double(x),
         numeric = format_double(x),
         character = as.character(x),
         logical = as.character(x),
         integer = as.character(x),
         stop("Unsupported column class: ", paste(class(x), collapse = "/"))
  )
}

is_text_column <- function(x) column_kind(x) %in% c("character", "factor", "POSIXct")

# dictionary rows for one table
describe_table <- function(tab, table_name) {
  do.call(rbind, lapply(seq_along(tab), function(i) {
    x <- tab[[i]]
    n_empty <- if (is.character(x)) sum(!is.na(x) & x == "") else 0L
    data.frame(
      table = table_name,
      column = names(tab)[i],
      position = i,
      class = to_json(class(x)),
      levels = if (is.factor(x)) to_json(levels(x)) else "",
      units = if (inherits(x, "difftime")) attr(x, "units") else "",
      tzone = if (inherits(x, "POSIXct")) "UTC" else "",
      label = if (!is.null(attr(x, "label", exact = TRUE))) attr(x, "label", exact = TRUE) else "",
      value_labels = if (!is.null(attr(x, "labels", exact = TRUE))) encode_value_labels(attr(x, "labels", exact = TRUE)) else "",
      empty_string_for_missing = is.character(x) && n_empty > 0,
      n_rows = length(x),
      n_missing = sum(is.na(x)) + n_empty,
      stringsAsFactors = FALSE
    )
  }))
}

# restore one column from its CSV text and dictionary row
restore_column <- function(s, d) {
  cls <- from_json(d$class)
  x <- if ("factor" %in% cls) {
    factor(s, levels = from_json(d$levels), ordered = "ordered" %in% cls)
  } else if ("POSIXct" %in% cls) {
    iso_to_posixct(s)
  } else if ("difftime" %in% cls) {
    as.difftime(parse_double(s), units = d$units)
  } else if (cls[1] == "character") {
    s
  } else if (cls[1] == "logical") {
    as.logical(s)
  } else if (cls[1] == "integer") {
    as.integer(s)
  } else if (cls[1] == "numeric") {
    parse_double(s)
  } else {
    stop("Unsupported class in dictionary: ", d$class)
  }
  if (identical(d$empty_string_for_missing, "TRUE")) x[is.na(x)] <- ""
  if (nzchar(d$label)) attr(x, "label") <- d$label
  if (!is.null(d$value_labels) && nzchar(d$value_labels)) attr(x, "labels") <- decode_value_labels(d$value_labels)
  x
}

read_text_csv <- function(file) {
  utils::read.csv(file, colClasses = "character", na.strings = "", check.names = FALSE,
                  fileEncoding = "UTF-8", strip.white = FALSE)
}

## WRITE ====================================================================================================================

# tables: named list of normalised data frames; folder: e.g. data/shared/experiment1
write_shared <- function(tables, folder) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  dictionary <- list()
  index <- list()
  for (tn in names(tables)) {
    tab <- tables[[tn]]
    mixed <- vapply(tab, function(x) is.character(x) && any(is.na(x)) && any(!is.na(x) & x == ""), logical(1))
    if (any(mixed)) {
      stop("Table '", tn, "': these text columns contain both empty strings and missing values, which a CSV ",
           "cannot keep apart: ", paste(names(tab)[mixed], collapse = ", "))
    }
    out <- as.data.frame(lapply(tab, format_column), stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE)
    text_cols <- which(vapply(tab, is_text_column, logical(1)))
    utils::write.csv(out, file.path(folder, paste0(tn, ".csv")), row.names = FALSE, na = "",
                     quote = if (length(text_cols) > 0) text_cols else FALSE, fileEncoding = "UTF-8")
    dictionary[[tn]] <- describe_table(tab, tn)
    index[[tn]] <- data.frame(table = tn, file = paste0(tn, ".csv"), class = to_json(class(tab)),
                              n_rows = nrow(tab), n_columns = ncol(tab), stringsAsFactors = FALSE)
  }
  utils::write.csv(do.call(rbind, dictionary), file.path(folder, "dictionary.csv"), row.names = FALSE, na = "",
                   fileEncoding = "UTF-8")
  utils::write.csv(do.call(rbind, index), file.path(folder, "tables.csv"), row.names = FALSE, na = "",
                   fileEncoding = "UTF-8")
  invisible(folder)
}

## READ =====================================================================================================================

# folder: e.g. here::here("data", "shared", "experiment1"); returns a named list of tables
read_shared <- function(folder) {
  dictionary <- read_text_csv(file.path(folder, "dictionary.csv"))
  dictionary[is.na(dictionary)] <- ""
  index <- read_text_csv(file.path(folder, "tables.csv"))
  tables <- list()
  for (i in seq_len(nrow(index))) {
    tn <- index$table[i]
    d <- dictionary[dictionary$table == tn, , drop = FALSE]
    d <- d[order(as.integer(d$position)), , drop = FALSE]
    raw <- read_text_csv(file.path(folder, index$file[i]))
    if (!identical(names(raw), d$column)) stop("Columns of ", index$file[i], " do not match the dictionary")
    if (nrow(raw) != as.integer(index$n_rows[i])) stop("Row count of ", index$file[i], " does not match tables.csv")
    cols <- lapply(seq_len(nrow(d)), function(j) restore_column(raw[[j]], d[j, ]))
    names(cols) <- d$column
    tab <- structure(cols, class = "data.frame", row.names = c(NA_integer_, -nrow(raw)))
    class(tab) <- from_json(index$class[i])
    tables[[tn]] <- tab
  }
  tables
}

## COMPARE ==================================================================================================================

# returns a character vector of differences between two tables (empty if identical in names, rows, class and every
# column's values and attributes); for a differing column it says whether values, attributes or both differ
compare_tables <- function(a, b) {
  issues <- character(0)
  if (!identical(names(a), names(b))) issues <- c(issues, "column names or order differ")
  if (nrow(a) != nrow(b)) issues <- c(issues, sprintf("rows differ: %d vs %d", nrow(a), nrow(b)))
  if (!identical(class(a), class(b))) issues <- c(issues, "table class differs")
  if (nrow(a) == nrow(b)) {
    for (col in intersect(names(a), names(b))) {
      x <- a[[col]]
      y <- b[[col]]
      if (identical(x, y)) next
      same_values <- identical(as.vector(unclass(x)), as.vector(unclass(y)))
      sorted_attributes <- function(v) {
        a <- attributes(v)
        if (is.null(a)) list() else a[order(names(a))]
      }
      same_attributes <- identical(sorted_attributes(x), sorted_attributes(y))
      what <- if (!same_values && !same_attributes) "values and attributes" else if (!same_values) "values" else "attributes"
      detail <- ""
      if (!same_values && is.numeric(unclass(x)) && is.numeric(unclass(y))) {
        dx <- abs(as.numeric(unclass(x)) - as.numeric(unclass(y)))
        detail <- sprintf(" (%d values differ, largest difference %.3g)", sum(dx > 0 | xor(is.na(x), is.na(y)), na.rm = TRUE),
                          suppressWarnings(max(dx, na.rm = TRUE)))
      } else if (!same_values) {
        detail <- sprintf(" (%d values differ)", sum(!mapply(identical, as.vector(unclass(x)), as.vector(unclass(y)))))
      }
      issues <- c(issues, paste0("column '", col, "' differs in ", what, detail))
    }
  }
  issues
}

## SELF-TEST ================================================================================================================

# Checks on this machine that numbers, special values, text and date-times survive the CSV round trip exactly.
# Uses a temporary folder; stops with a message if anything does not come back identical.
self_test_shared <- function(n = 20000) {
  # leave the session's random-number state as it was
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had_seed) assign(".Random.seed", old_seed, envir = globalenv()) else rm(".Random.seed", envir = globalenv())
  })
  set.seed(20261212)
  x <- c(
    runif(n), rnorm(n) * 1000, runif(n, 300, 1500) + runif(n) / 1000, # durations in seconds with ms noise
    (1:n) / 3, (1:n) / 7, exp(rnorm(n, 0, 20)), -rexp(n),
    as.numeric(as.POSIXct("2025-06-01", tz = "UTC")) + runif(n, 0, 1e7),
    0.1 + 0.2, 1 / 3, 2 / 3, .Machine$double.eps, -0, 0, 1e-12, 123456789012345678
  )
  tab <- data.frame(
    num = x,
    stringsAsFactors = FALSE
  )
  special <- data.frame(
    num = c(NA, NaN, Inf, -Inf, 1.5),
    int = c(NA, -2147483647L, 2147483647L, 0L, 1L),
    lgl = c(NA, TRUE, FALSE, TRUE, FALSE),
    chr = c(NA, "NA", "a, \"quoted\"\nline", "\u00fcmlaut \u00df \U0001F600", "  padded  "),
    fct = factor(c("b", NA, "a", "NA", "b"), levels = c("b", "a", "NA")),
    tim = iso_to_posixct(c(NA, "2000-01-01T00:00:00.000Z", "2000-01-08T04:47:09.843Z", "2000-01-01T00:16:36.761Z", "2000-02-29T23:59:59.999Z")),
    dur = as.difftime(c(NA, 996.760999917984, 1 / 3, 0, 1e5), units = "secs"),
    stringsAsFactors = FALSE
  )
  attr(special$dur, "label") <- "Duration in seconds"
  # value labels as sjlabelled::set_labels() stores them, plus integer, text and missing-value cases
  special$scale <- c(1, 4, NA, 7, 2)
  attr(special$scale, "labels") <- c("extremely unpleasant" = 1, "neutral" = 4, "extremely pleasant" = 7)
  attr(special$scale, "label") <- "Liking rating"
  attr(special$int, "labels") <- c("lowest" = -2147483647L, "zero" = 0L)
  attr(special$lgl, "labels") <- c("no" = FALSE, "yes" = TRUE, "not asked" = NA)
  attr(special$chr, "labels") <- c("missing as text" = "NA", "quoted, \"comma\"" = "a, \"quoted\"\nline")
  folder <- file.path(tempdir(), "shared_self_test")
  unlink(folder, recursive = TRUE)
  write_shared(list(numbers = tab, special = special), folder)
  back <- read_shared(folder)
  unlink(folder, recursive = TRUE)
  issues <- c(compare_tables(tab, back$numbers), compare_tables(special, back$special))
  if (length(issues) > 0) stop("Self-test of the shared-data format failed on this machine:\n  ", paste(issues, collapse = "\n  "))
  invisible(TRUE)
}