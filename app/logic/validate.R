box::use(
  assertthat,
  beezdemand[pivot_demand_data],
  beezdiscounting,
  dplyr,
  tidyr,
  stats,
  utils
)

box::use(
  app / logic / demand / id_keys[ids_spanning_groups],
)

#' A rejection message with a stable machine-readable code
#'
#' Messages quote the user's headers and are scrubbed before telemetry records them; the
#' code survives the scrub, so analytics can group failures by cause. The code rides along
#' as an attribute: callers that only test `is.character()` and print the message are unchanged.
#' @param code A snake_case identifier for the failing check.
#' @param ... Pieces of the message, pasted with `paste0()`.
#' @return A character scalar with attribute `code`.
#' @export
coded <- function(code, ...) {
  structure(paste0(...), code = code)
}

#' The code behind a rejection message
#' @param msg Whatever `check_data()` and friends returned.
#' @return `NULL` when `msg` is not a message (the check passed), the code when it carries one,
#'   otherwise `"unspecified"`.
#' @export
reason_code <- function(msg) {
  if (!is.character(msg)) {
    return(NULL)
  }
  code <- attr(msg, "code", exact = TRUE)
  if (is.null(code)) "unspecified" else code
}

#' Validate a single assertion, returning error message or TRUE
#' @param condition Logical condition
#' @param msg Error message if condition fails
#' @param code Reason code attached to the message (see `coded()`)
#' @return TRUE if valid, or character error message
validate_condition <- function(condition, msg, code = "unspecified") {
  result <- assertthat$validate_that(condition, msg = msg)
  if (is.character(result)) return(coded(code, result))
  TRUE
}

#' Parse a wide-format price/delay header
#'
#' A header is a number only when the WHOLE header is one: optional currency
#' symbol, digits, optional decimals, surrounding whitespace. `readr::parse_number()`
#' accepts embedded digits, so `APT_1`/`APT_2` parsed to 1/2 and a Qualtrics item
#' export fitted curves at invented prices (found 2026-09-06).
#'
#' The symbol may carry a known dollar prefix (`R$`, `US$`, `A$`, `C$`, `NZ$`, `HK$`,
#' `MX$`) or follow the number (`0.50€`). The prefixes are listed, not any letters,
#' so an item id like `Q$1` is still not a price.
#'
#' @param headers Character vector
#' @return Numeric vector, NA where a header is not a whole-header number
#' @export
parse_header_number <- function(headers) {
  symbol <- "(?:(?:r|us|a|c|nz|hk|mx)?\\$|[€£¥₹₩₽])"
  number <- "[0-9]+(\\.[0-9]+)?"
  # One currency marker, before or after the number, never both ("R$1€" is not a price).
  pattern <- paste0(
    "(?i)^\\s*(?:", symbol, "\\s*", number, "|", number, "\\s*", symbol, "?)\\s*$"
  )
  out <- rep(NA_real_, length(headers))
  ok <- !is.na(headers) & grepl(pattern, headers, perl = TRUE)
  out[ok] <- as.numeric(gsub("[^0-9.]", "", headers[ok]))
  out
}

#' Classify a demand frame as wide or long
#'
#' The format is a property of the column NAMES, never of the rows. Deciding it
#' from id-uniqueness (the old heuristic) is unsafe: `check_data()` runs before
#' `remove_na_rows()` while `rename_cols()`/`reshape_data()` run on the stored,
#' post-removal frame (file_input.R:95/:111/:135). Dropping rows can make
#' duplicated ids unique, flipping an already-validated long file into the wide
#' branch, where `parse_number()` turns the literal headers `x`/`y` into `NA` and
#' the frame ends up with columns named "NA".
#'
#' @param dat Data frame
#' @return "long" or "wide"
#' @export
demand_format <- function(dat) {
  nms <- colnames(dat)
  if (identical(nms, c("id", "x", "y")) ||
        identical(nms, c("id", "group", "x", "y"))) {
    return("long")
  }
  "wide"
}

#' Positions of the price columns in a wide demand frame
#' @param dat Data frame
#' @return Integer vector, empty if there are no price columns
price_col_index <- function(dat) {
  start <- if ("group" %in% colnames(dat)) 3L else 2L
  n <- length(colnames(dat))
  if (n < start) return(integer(0))
  seq.int(start, n)
}

#' Validate the price headers of a wide demand frame
#'
#' Single source of truth for header validation, so the exported `rename_cols()`
#' and `reshape_data()` cannot be called directly to bypass the guard.
#'
#' @param dat Data frame in wide format
#' @return TRUE or character error message naming the offending headers
#' @export
check_price_headers <- function(dat) {
  idx <- price_col_index(dat)
  if (length(idx) == 0) {
    return(coded("no_price_columns", "There are no price columns in the data."))
  }

  headers <- colnames(dat)[idx]
  # Whole-header numbers only: "APT_1" must not become price 1.
  parsed <- parse_header_number(headers)

  bad <- headers[is.na(parsed)]
  if (length(bad) > 0) {
    return(coded(
      "unparsable_price_headers",
      "The column names are not numeric. Could not parse these price headers: ",
      paste(quote_value(bad), collapse = ", "), "."
    ))
  }

  dupes <- unique(parsed[duplicated(parsed)])
  if (length(dupes) > 0) {
    return(coded(
      "duplicate_price_headers",
      "Duplicate price columns. These headers all resolve to the same price: ",
      paste(quote_value(headers[parsed %in% dupes]), collapse = ", "),
      ". Please give each price a single column."
    ))
  }

  TRUE
}

#' Validate demand data (wide or long format)
#' @param dat Data frame
#' @return TRUE or character error message
check_demand_data <- function(dat) {
  if (demand_format(dat) == "wide") {
    if ("group" %in% colnames(dat)) {
      chk <- validate_condition(
        all(colnames(dat)[1:2] == c("id", "group")),
        "The first two columns do not match `id`, `group`",
        code = "first_columns_not_id_group"
      )
      if (is.character(chk)) return(chk)
      dat <- dplyr$relocate(dat, group, .after = id)
    } else {
      chk <- validate_condition(
        colnames(dat)[1] == "id",
        "The first column is not `id`",
        code = "first_column_not_id"
      )
      if (is.character(chk)) return(chk)
    }
    chk <- check_price_headers(dat)
    if (is.character(chk)) return(chk)
    chk <- check_wide_demand_cells(dat)
    if (is.character(chk)) return(chk)
  } else {
    chk <- check_long_cells(dat, "long_demand_nonnumeric_cells", "Long demand data")
    if (is.character(chk)) return(chk)
  }
  TRUE
}

#' Check every id retains enough price points to fit a demand curve
#'
#' Must run on the STORED, post-`remove_na_rows()` frame. A single observation per
#' participant cannot support an individual curve - the systematicity code divides
#' by `nrow(adf) - 1` and by a zero price range - so accepting it only defers the
#' failure into beezdemand.
#'
#' @param dat Long-format demand data frame
#' @return TRUE or character error message naming the offending ids
#' @export
check_demand_sufficiency <- function(dat) {
  if (demand_format(dat) == "wide") {
    # One price column gives every participant a single point once reshaped.
    if (length(price_col_index(dat)) < 2) {
      return(coded(
        "too_few_price_columns",
        "The data have fewer than two price columns. Each participant needs at ",
        "least two price points to fit a demand curve."
      ))
    }
    return(TRUE)
  }

  # Count distinct PARSED prices, mirroring retype_data(): "$1" and "1.00" are
  # two raw strings but one price, and would otherwise be counted as two.
  prices <- dat$x
  if (!is.numeric(prices)) {
    prices <- parse_single_number(prices)
  }
  # An id in several groups is analysed as one curve per group (id_keys.R), so each of its
  # groups is counted on its own; every other id is counted as a whole.
  id <- factor(dat$id)
  spans <- as.character(id) %in% ids_spanning_groups(dat)
  group <- if (any(spans)) factor(dat$group) else factor(rep("", nrow(dat)))
  curve <- as.integer(id) * (nlevels(group) + 1) + ifelse(spans, as.integer(group), 0)
  distinct_prices <- tapply(prices, curve, function(v) length(unique(v[!is.na(v)])))
  short <- match(names(distinct_prices)[distinct_prices < 2], as.character(curve))
  if (length(short) > 0) {
    named <- paste0(
      quote_value(id[short]),
      ifelse(spans[short], paste(" in group", quote_value(group[short])), "")
    )
    return(coded(
      "insufficient_price_points",
      "After removing missing values these ids have fewer than two distinct ",
      "price points: ", paste(named, collapse = ", "),
      ". Each participant needs at least two price points to fit a demand curve",
      if (any(spans[short])) " in each of their groups", "."
    ))
  }
  TRUE
}

#' Check no id sees the same price twice
#'
#' Long format only: wide headers are already unique after `check_price_headers()`.
#' Runs on the STORED frame like `check_demand_sufficiency()`, so prices are parsed the
#' way `retype_data()` parses them: "$1" and "1" are one price. The key includes `group`
#' when the frame has one, because the grouped empirical measures split by group before
#' calling beezdemand. Without the guard the file passes every upload check and
#' `beezdemand::get_empirical_measures()` aborts on the Empirical Measures tab with
#' "Duplicates found where id = ..." (2026-11-03).
#'
#' @param dat Demand data frame as stored (post `remove_na_rows()`)
#' @return TRUE or character error message naming the ids and repeated prices
#' @export
check_demand_duplicate_prices <- function(dat) {
  if (demand_format(dat) == "wide") {
    return(TRUE)
  }
  prices <- dat$x
  if (!is.numeric(prices)) {
    prices <- parse_single_number(prices)
  }
  keep <- !is.na(prices)
  id <- as.character(dat$id)[keep]
  prices <- prices[keep]
  # id and group as two columns, never pasted: a pasted key is ambiguous when a label
  # contains the separator.
  key <- data.frame(id = id, price = prices, stringsAsFactors = FALSE)
  if ("group" %in% colnames(dat)) {
    key$group <- as.character(dat$group)[keep]
  }
  dup <- duplicated(key)
  if (!any(dup)) {
    return(TRUE)
  }
  offenders <- unique(data.frame(id = id[dup], price = prices[dup], stringsAsFactors = FALSE))
  shown <- utils$head(offenders, 10L)
  listed <- paste0(quote_value(shown$id), " at price ", shown$price, collapse = ", ")
  more <- if (nrow(offenders) > nrow(shown)) {
    paste0(" (and ", nrow(offenders) - nrow(shown), " more)")
  } else {
    ""
  }
  coded(
    "duplicate_price_rows",
    "These ids have more than one row at the same price: ", listed, more,
    ". Each participant can have only one consumption value per price; ",
    "combine or remove the repeated rows and upload again."
  )
}

#' Validate mixed effects demand data
#' @param dat Data frame
#' @return TRUE or character error message
check_mixed_effects_data <- function(dat) {
  chk <- validate_condition(
    any(c("monkey", "id") %in% colnames(dat)),
    "ID column ('monkey' or 'id') not found.",
    code = "me_missing_id"
  )
  if (is.character(chk)) return(chk)

  chk <- validate_condition(
    "x" %in% colnames(dat),
    "Price/X column ('x') not found.",
    code = "me_missing_x"
  )
  if (is.character(chk)) return(chk)

  chk <- validate_condition(
    any(c("y", "y_ll4") %in% colnames(dat)),
    "Consumption column ('y' or 'y_ll4') not found.",
    code = "me_missing_y"
  )
  if (is.character(chk)) return(chk)

  # Plain numbers only, unlike the long demand file: the mixed-effects tab does not retype
  # its upload, and the model reads these columns with as.numeric(), which makes "$0.50"
  # or "6 drinks" missing. Other columns may hold labels and are left to the sidebar.
  check_wide_cells(
    dat, which(colnames(dat) %in% c("x", "y", "y_ll4")),
    "me_nonnumeric_cells", "Mixed-effects demand data"
  )
}

# A value column as text, per cell: factor labels (never codes), logical TRUE/FALSE as the
# words they are, dates as their text. NA and the empty or "NA" strings are missing.
cell_text <- function(v) {
  s <- trimws(as.character(v))
  s[!is.na(s) & s %in% c("", "NA")] <- NA_character_
  s
}

#' Cells of a value column that cannot be read as a number
#'
#' The parser is `as.numeric()`, the one `retype_data()` applies to the long frame, so a cell
#' accepted here is the number the analysis will use: "1e-1", "-0.5" and " 3 " pass; "7,5"
#' (`readr::parse_number()` would read 75), "n/a", "TRUE" and a date do not. An all-missing
#' column of any class passes (an empty column reads as logical).
#' @param v A column
#' @return Character vector of the distinct offending cells, empty when every cell is a number
nonnumeric_cells <- function(v) {
  if (is.numeric(v)) return(character(0))
  s <- cell_text(v)
  s <- s[!is.na(s)]
  unique(s[is.na(suppressWarnings(as.numeric(s)))])
}

# The same column as doubles, for use once nonnumeric_cells() has found nothing.
numeric_cells <- function(v) {
  if (is.numeric(v)) return(as.numeric(v))
  suppressWarnings(as.numeric(cell_text(v)))
}

# A number whose commas can only be grouping marks: 1,234.50 or 1,234,567. 1,234 alone could
# be a decimal comma and does not match.
grouped_number <- paste0(
  "(?<![0-9.,])[1-9][0-9]{0,2}(?:(?:,[0-9]{3})+\\.[0-9]*|(?:,[0-9]{3}){2,})(?![0-9.,])"
)

#' Whether each text holds a number whose commas can only be grouping marks
#' @export
has_grouped_number <- function(s) {
  s <- as.character(s)
  !is.na(s) & grepl(grouped_number, s, perl = TRUE)
}

#' Drop the grouping commas of such numbers and leave all other text as it is
#' @export
ungroup_numbers <- function(s) {
  s <- as.character(s)
  hit <- has_grouped_number(s)
  found <- gregexpr(grouped_number, s[hit], perl = TRUE)
  regmatches(s[hit], found) <- lapply(
    regmatches(s[hit], found), function(token) gsub(",", "", token, fixed = TRUE)
  )
  s
}

# Minus signs a word processor types: minus sign, small and full-width hyphen-minus, en dash.
typographic_minus <- "[\u2212\ufe63\uff0d\u2013]"
# A currency beside a number, as a case-insensitive pattern: $, US$, USD, any other symbol
currency_sign <- paste0(
  "(?:[a-z]{0,3}\\$|[^0-9a-z\\s()]+|",
  "\\b(?:usd|eur|gbp|cad|aud|nzd|jpy|cny|chf|sek|nok|dkk|inr|brl|mxn|idr|zar|rs|rp|kr)\\b\\.?)"
)
# The text before a negative number: "-", "-$", "- R$".
opens_negative <- paste0("(?i)-(?:[^0-9A-Za-z]*|\\s*", currency_sign, "\\s*)$")
# "(3)", "($3.00)" and "$(3)" are negative in accounting; "day (7)" is not.
opens_accounting <- paste0(
  "(?i)^\\s*(?:", currency_sign, "\\s*)?\\(\\s*(?:", currency_sign, "\\s*)?$"
)
closes_accounting <- paste0("(?i)^\\s*(?:", currency_sign, "\\s*)?\\)")

#' Read each cell as a number when it holds exactly one
#'
#' For cells that may carry a unit or a currency: "6 drinks" is 6, "$0.50" is 0.5, "1e-1"
#' is 0.1. A cell with two numbers in it is not guessed at: "7,5" (7.5 or 75?), "1,234",
#' "1-2", a date. Nor is a comparison ("<1" is not 1), or a sign written after or around the
#' number ("3-", "(3)"). `readr::parse_number()` read all of those as their leading number.
#' A typographic minus is a minus, and "1,234.50" can only be 1234.5.
#' @param v A column
#' @return Numeric vector, NA where a cell is missing or is not exactly one number
#' @export
parse_single_number <- function(v) {
  if (is.numeric(v)) return(as.numeric(v))
  s <- ungroup_numbers(gsub(typographic_minus, "-", cell_text(v), perl = TRUE))
  # A cell R takes whole as a number is that number: "0xFF" is 255, where picking out
  # "the one number" would read 0.
  out <- suppressWarnings(as.numeric(s))
  number <- "(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?"
  found <- gregexpr(number, s, perl = TRUE)
  one <- !is.na(s) & is.na(out) &
    vapply(found, function(m) sum(m > 0), integer(1)) == 1L &
    !grepl("[<>\u2264\u2265~\u00b1]", s)
  if (!any(one)) return(out)
  tokens <- vapply(regmatches(s[one], found[one]), `[`, character(1), 1L)
  start <- vapply(found[one], `[`, integer(1), 1L)
  before <- substr(s[one], 1L, start - 1L)
  after <- substring(s[one], start + nchar(tokens))
  # a minus counts when only symbols or a currency sit between it and the number
  negative <- grepl(opens_negative, before, perl = TRUE)
  # ",5" is a decimal comma without its zero, not 5; "-Rp 3" may be negative
  unclear <- (grepl("^\\s*-", before) & !negative) |
    grepl(",\\s*$", before) | grepl("^\\s*-\\s*$", after) |
    (grepl(opens_accounting, before, perl = TRUE) & grepl(closes_accounting, after, perl = TRUE))
  out[one] <- ifelse(unclear, NA_real_, ifelse(negative, -1, 1) * as.numeric(tokens))
  out
}

#' Cells of a price or delay column that cannot be read as one number
#' @param v A column
#' @return Character vector of the distinct offending cells
unreadable_cells <- function(v) {
  if (is.numeric(v)) return(character(0))
  s <- cell_text(v)
  unique(s[!is.na(s) & is.na(parse_single_number(v))])
}

#' Validate the value cells of a wide indifference-point frame
#'
#' 2026-10-27 (signatures 9fcff37e / a920a0a0 / 94eb3497): a single text cell made the upload
#' reader type a whole delay column as character, and `reshape_data()` pivoted it against the
#' numeric delay columns before `retype_data()` could coerce, so vctrs aborted with "Can't
#' combine `1` <double> and `5` <character>" inside the eager observer and the session ended.
#' @param dat Data frame with lowercased column names, `id` first
#' @param cols Positions of the value columns
#' @param code Reason code for the rejection
#' @param label What the message calls this kind of file
#' @param find_bad Function returning a column's offending cells
#' @return TRUE or character error message naming each column and up to three of its cells
check_wide_cells <- function(dat,
                             cols = seq_along(dat)[-1],
                             code = "wide_ip_nonnumeric_cells",
                             label = "Wide indifference point data",
                             find_bad = nonnumeric_cells) {
  bad <- lapply(dat[cols], find_bad)
  bad <- bad[lengths(bad) > 0]
  if (length(bad) == 0) return(TRUE)
  detail <- paste0(
    "Column ", vapply(names(bad), quote_some, character(1)),
    " has values that are not numbers: ",
    vapply(bad, quote_some, character(1), n = 3L), ".",
    collapse = " "
  )
  coded(
    code,
    label, " must hold one number per cell. ", detail,
    " Use a decimal point and leave missing values empty."
  )
}

#' Validate the x and y cells of a long id, x, y frame
#'
#' The wide files stop at upload on a cell that is not a number. A long file with the same
#' cell used to pass: `retype_data()` then turned it into NA after the upload's missing-row
#' check had run, so the response vanished without a word. Either column may carry a
#' currency or unit ("$0.50", "6 drinks") but each cell must hold exactly one number, the
#' rule the wide-to-long form applies to its response cells.
#' @param dat Long frame with lowercased `x` and `y` columns
#' @param code Reason code for the rejection
#' @param label What the message calls this kind of file
#' @return TRUE or character error message naming each column and up to three of its cells
check_long_cells <- function(dat, code, label) {
  check_wide_cells(
    dat, match(c("x", "y"), colnames(dat)), code, label, find_bad = unreadable_cells
  )
}

#' The x and y cells of a long frame that are text around a number
#'
#' "$0.50" and "6 drinks" are read as 0.5 and 6; the upload says so rather than changing a
#' cell without a word.
#' @param dat Long frame with `x` and `y` columns, as uploaded
#' @return Character vector of those cells as typed, one per cell, x first
#' @export
text_number_cells <- function(dat) {
  unlist(lapply(dat[intersect(c("x", "y"), colnames(dat))], function(v) {
    if (is.numeric(v)) return(character(0))
    s <- cell_text(v)
    plain <- !is.na(suppressWarnings(as.numeric(s)))
    s[!is.na(s) & !plain & !is.na(parse_single_number(v))]
  }), use.names = FALSE) %||% character(0)
}

#' The notice for an upload whose cells were read from text around a number
#' @param cells Result of `text_number_cells()`
#' @return Character message, or NULL when there is nothing to report
#' @export
text_number_notice <- function(cells) {
  if (length(cells) == 0) return(NULL)
  sprintf(
    "%d value%s read from text around a number (for example \"%s\" as %s).",
    length(cells), if (length(cells) == 1) " was" else "s were",
    cells[1], format(parse_single_number(cells[1]))
  )
}

#' Validate the price cells of a wide demand frame
#'
#' A text cell makes the upload reader type its whole price column as character, and
#' `pivot_demand_data()` cannot combine that with numeric columns. If every price column is
#' character the pivot succeeds and `retype_data()` turns each unreadable cell into NA.
#' @param dat Wide demand frame with `id` first and any `group` second
#' @return TRUE or character error message naming each column and up to three of its cells
check_wide_demand_cells <- function(dat) {
  check_wide_cells(dat, price_col_index(dat), "wide_demand_nonnumeric_cells", "Wide demand data")
}

#' Validate a wide indifference-point frame: `id` first, one numeric delay per header
#' @param dat Data frame with lowercased column names, `id` first
#' @return TRUE or character error message
check_wide_discounting <- function(dat) {
  delay_headers <- colnames(dat)[-1]
  if (length(delay_headers) < 2) {
    return(coded(
      "wide_ip_needs_delays",
      "Wide indifference point data need `id` plus at least two delay columns."
    ))
  }
  parsed <- parse_header_number(delay_headers)
  bad <- delay_headers[is.na(parsed)]
  if (length(bad) > 0) {
    return(coded(
      "unparsable_delay_headers",
      "Wide indifference point data must have one numeric delay per column header. ",
      "Could not parse: ", paste(quote_value(bad), collapse = ", "), "."
    ))
  }
  dupes <- unique(parsed[duplicated(parsed)])
  if (length(dupes) > 0) {
    return(coded(
      "duplicate_delay_headers",
      "Duplicate delay columns. These headers all resolve to the same delay: ",
      paste(quote_value(delay_headers[parsed %in% dupes]), collapse = ", "),
      ". Please give each delay a single column."
    ))
  }
  if (any(parsed <= 0)) {
    return(coded(
      "nonpositive_delays",
      "Wide indifference point data must have delays greater than zero in every column header."
    ))
  }
  if (anyDuplicated(dat$id) > 0) {
    return(coded("wide_ip_one_row_per_id", "Wide indifference point data must have one row per id."))
  }
  check_wide_cells(dat)
}

#' Quote each value for a message
#'
#' A double quote inside a value is shown as a closing curly one, so that every quoted token
#' is a clean `"..."` pair: `telemetry_schema$scrub_user_strings()` replaces each pair with an
#' ellipsis before a message is recorded, and a stray quote would leave a fragment of the
#' user's value behind.
#' @param x Values to show
#' @return Character vector, one quoted value each
#' @export
quote_value <- function(x) {
  paste0("\"", gsub("\"", "\u201d", as.character(x), fixed = TRUE), "\"")
}

#' Quote a few values for a message (see `quote_value()`)
#' @param x Values to show
#' @param n How many to show before counting the rest
#' @return A single string such as `"a", "b" (and 3 more)`
quote_some <- function(x, n = 10L) {
  shown <- paste(quote_value(utils$head(x, n)), collapse = ", ")
  if (length(x) > n) shown <- paste0(shown, " (and ", length(x) - n, " more)")
  shown
}

#' Validate the subject column of a wide 27-Item MCQ frame: one row per subject
#'
#' `beezdiscounting::wide_to_long_mcq()` (0.3.2 and 0.4.0) builds `questionid` as
#' `rep(1:27, times = length(unique(subjectid)))` against a pivot that yields 27 rows per wide
#' ROW, so a repeated (or doubly missing) subjectid aborts with "`questionid` must be size N or
#' 1" (signatures a24ff1e1 / d1413265, 2026-10-28). The abort came from the eager reshape
#' observer and ended the session. Blank ids are rejected here for the reason
#' `check_mcq_item_counts()` rejects them at scoring time: they cannot be scored.
#' @param dat Data frame with lowercased column names, `subjectid` first
#' @return TRUE or character error message
check_mcq_wide_ids <- function(dat) {
  ids <- dat$subjectid
  blank <- is.na(ids) | !nzchar(trimws(as.character(ids)))
  if (any(blank)) {
    return(coded(
      "mcq_wide_blank_subjectid",
      sum(blank), " row(s) of the wide 27-Item MCQ data have a missing or blank subjectid. ",
      "Every row must name its subject."
    ))
  }
  dupes <- unique(ids[duplicated(ids)])
  if (length(dupes) > 0) {
    return(coded(
      "mcq_wide_duplicate_subjectid",
      "Wide 27-Item MCQ data must have one row per subjectid. These ids appear on more than ",
      "one row: ", quote_some(dupes), ". This usually comes from a survey export that kept ",
      "repeated or restarted responses, or from appended files; keep one complete row per subject."
    ))
  }
  TRUE
}

# Cells of an MCQ response column that are not 0, 1 or missing.
not_binary_cells <- function(v) {
  # compared as numbers: 1 + 1e-15 prints as "1"
  if (is.numeric(v)) return(as.character(unique(v[!is.na(v) & !v %in% c(0, 1)])))
  s <- cell_text(v)
  s <- s[!is.na(s)]
  unique(s[!suppressWarnings(as.numeric(s)) %in% c(0, 1)])
}

#' Validate the responses of a 27-Item MCQ frame: each is 0, 1 or missing
#'
#' The scorer sums responses, so a 2, a 0.5 or a -1 came back as a consistency above 1 or
#' a different k with nothing said, and a text cell aborted later with a raw type error.
#' @param dat Data frame with lowercased column names
#' @param cols Positions of the response columns
#' @return TRUE or character error message naming each column and up to three of its cells
check_mcq_responses <- function(dat, cols) {
  bad <- lapply(dat[cols], not_binary_cells)
  bad <- bad[lengths(bad) > 0]
  if (length(bad) == 0) return(TRUE)
  coded(
    "mcq_response_not_0_or_1",
    "27-Item MCQ responses must be 0 (smaller-sooner), 1 (larger-later) or empty. ",
    paste0(
      "Column ", vapply(names(bad), quote_some, character(1)),
      " has other values: ", vapply(bad, quote_some, character(1), n = 3L), ".",
      collapse = " "
    )
  )
}

#' Validate the question numbers of a long 27-Item MCQ frame
#'
#' Used at upload and again before scoring: 27 rows is not 27 questions. A repeated question
#' (and so a missing one) passed the row count, and the scorer returned NA or a k computed
#' from the wrong items. "01" and 1 are the same question.
#' @param dat Data frame with `subjectid` and `questionid`
#' @return TRUE or character error message
#' @export
check_mcq_questions <- function(dat) {
  question <- mcq_question_number(dat$questionid)
  outside <- !question %in% 1:27
  if (any(outside)) {
    return(coded(
      "mcq_question_number",
      "MCQ question numbers must be the whole numbers 1 to 27; found: ",
      quote_some(unique(as.character(dat$questionid[outside])), n = 5L), "."
    ))
  }
  subject <- as.character(dat$subjectid)
  repeated <- !is.na(subject) & duplicated(data.frame(subject, question))
  if (any(repeated)) {
    offenders <- unique(data.frame(subject, question)[repeated, ])
    shown <- utils$head(offenders, 5L)
    return(coded(
      "mcq_repeated_question",
      "These subjects answer a question more than once: ",
      paste0(quote_value(shown$subject), " (question ", shown$question, ")", collapse = ", "),
      if (nrow(offenders) > nrow(shown)) {
        paste0(" (and ", nrow(offenders) - nrow(shown), " more)")
      },
      ". Each subject must answer each of the 27 questions exactly once."
    ))
  }
  TRUE
}

#' MCQ question ids as numbers: "01", "1" and 1 are question 1
#' @param questionid A column
#' @return Numeric vector, NA where an id is not a number
#' @export
mcq_question_number <- function(questionid) {
  suppressWarnings(as.numeric(as.character(questionid)))
}

#' Validate discounting data
#' @param dat Data frame
#' @return TRUE or character error message
check_discounting_data <- function(dat) {
  # Require ONE complete, recognised schema. The old guard passed a frame if any
  # of subjectid/responseid/id/x/y was present and only tightened within the
  # matched branch, so an "x,y"-only frame (no id) and a three-column
  # "subjectid,foo,bar" frame both slipped through and deferred their failure to
  # the scoring/model code (Codex Finding 1).
  cols <- colnames(dat)

  if ("subjectid" %in% cols) {
    # 27-Item MCQ. Match the downstream contracts exactly, so nothing that
    # passes here is later misclassified or misreshaped:
    #   * wide: subjectid FIRST + 27 items (28 cols). wide_to_long_mcq() pivots
    #     columns 2 onward and treats column 1 as the subject id.
    #   * long: subjectid, questionid, response IN ORDER. file_input.R classifies
    #     MCQ-long with an ordered identical() check; a reordered frame would pass
    #     a looser test here and then fall into the standard-data branch, whose
    #     NA-row dropping defeats MCQ imputation.
    if (ncol(dat) == 28 && identical(cols[1], "subjectid")) {
      chk <- check_mcq_wide_ids(dat)
      if (is.character(chk)) return(chk)
      return(check_mcq_responses(dat, 2:28))
    }
    if (identical(cols, c("subjectid", "questionid", "response"))) {
      chk <- check_mcq_questions(dat)
      if (is.character(chk)) return(chk)
      return(check_mcq_responses(dat, 3L))
    }
    return(coded(
      "mcq_shape",
      "27-Item MCQ data must be either 28 columns wide with subjectid first ",
      "(subjectid + 27 items) or exactly subjectid, questionid, response ",
      "(long, in that order)."
    ))
  }

  if ("responseid" %in% cols) {
    i_cols <- grep("^i[0-9]+$", cols, value = TRUE)
    return(validate_condition(
      length(i_cols) >= 1,
      "Check to make sure you are using the correct Qualtrics template.",
      code = "qualtrics_template"
    ))
  }

  if ("id" %in% cols) {
    if (identical(cols, c("id", "x", "y"))) {
      return(check_long_cells(dat, "long_ip_nonnumeric_cells", "Long indifference point data"))
    }
    # id first and no x/y: the wide template shape (id + one column per delay).
    # prepare_discounting_data() already reshapes it; until 2026-09-06 this
    # branch rejected the app's own template_discounting_wide.csv.
    if (identical(cols[1], "id") && !any(c("x", "y") %in% cols)) {
      return(check_wide_discounting(dat))
    }
    return(coded("ip_three_columns", "Indifference point data must have exactly three columns: id, x, y"))
  }

  coded(
    "unrecognised_discounting_format",
    "Unrecognised discounting data format. Expected 27-Item MCQ data ",
    "(subjectid), 5.5-Trial data (ResponseId), or Indifference Point ",
    "data (id, x, y)."
  )
}

#' @export
check_data <- function(dat, type = "demand") {
  # Normalize column names: trim whitespace and lowercase
  # tryCatch protects against non-UTF8 column names from corrupted files
  normalized <- tryCatch(
    trimws(tolower(colnames(dat))),
    error = function(e) NULL
  )
  if (is.null(normalized)) {
    return(coded(
      "invalid_column_names",
      "Column names contain invalid characters. Is this a valid data file?"
    ))
  }
  colnames(dat) <- normalized

  if (type == "demand") {
    check_demand_data(dat)
  } else if (type == "mixed_effects_demand") {
    check_mixed_effects_data(dat)
  } else {
    check_discounting_data(dat)
  }
}

#' Does this discounting format use all-NA columns structurally?
#'
#' Qualtrics 5.5-Trial: an unanswered branch of the adaptive tree is an entirely
#' empty item column, but beezdiscounting still selects all of I1-I31 by name.
#' MCQ: an all-NA question would break the `ncol(dat) == 28` format detection.
#' For both, dropping empty columns destroys structure rather than noise.
#'
#' @param dat Data frame with lowercased column names
#' @return TRUE if empty columns must be preserved
#' @export
preserves_empty_cols <- function(dat) {
  any(c("responseid", "subjectid") %in% colnames(dat))
}

#' @export
obliterate_empty_cols <- function(dat) {
  # figure out which columns are empty
  empty_cols <- colnames(dat)[colSums(is.na(dat)) == nrow(dat)]
  # remove empty columns
  dat <- dat[, !colnames(dat) %in% empty_cols]
  return(dat)
}

#' @export
rename_cols <- function(dat) {
  if (demand_format(dat) == "long") return(dat)

  chk <- check_price_headers(dat)
  if (is.character(chk)) stop(chk, call. = FALSE)

  if ("group" %in% colnames(dat)) {
    dat <- dplyr$relocate(dat, group, .after = id)
  }
  idx <- price_col_index(dat)
  colnames(dat)[idx] <- parse_header_number(colnames(dat)[idx])
  dat
}

#' @export
reshape_data <- function(dat, type = "demand") {
  if (type == "demand") {
    if (demand_format(dat) == "long") {
      return(dat)
    }
    # Guard here too: reshape_data() is exported and can be called without ever
    # going through check_data(), which would hand an "NA" column to beezdemand.
    chk <- check_price_headers(dat)
    if (is.character(chk)) stop(chk, call. = FALSE)
    # As in the discounting branch: a character column whose cells all parse ("2.5", "")
    # passes validation and still cannot combine with doubles.
    chk <- check_wide_demand_cells(dat)
    if (is.character(chk)) stop(chk, call. = FALSE)
    idx <- price_col_index(dat)
    dat[idx] <- lapply(dat[idx], numeric_cells)
    pivot_demand_data(dat, format = "long", drop_na = FALSE)
  } else if (type == "discounting") {
    if (ncol(dat) == 28 && "subjectid" %in% colnames(dat)) {
      # Guard here too: this function is exported, and a repeated subjectid aborts inside
      # wide_to_long_mcq() with a size error rather than a message a user can act on.
      chk <- check_mcq_wide_ids(dat)
      if (is.character(chk)) stop(chk, call. = FALSE)
      dat |>
        beezdiscounting$wide_to_long_mcq(dat = _)
    } else if (length(unique(dat$id)) == length(dat$id)) {
      # Guard and convert here too: this function is exported, and a character delay column
      # cannot be pivoted against numeric ones. Validation alone is not enough, because a
      # character column whose cells all parse ("2.5", "") still cannot combine with doubles.
      chk <- check_wide_cells(dat)
      if (is.character(chk)) stop(chk, call. = FALSE)
      idx <- seq.int(2L, ncol(dat))
      dat[idx] <- lapply(dat[idx], numeric_cells)
      dat |>
        tidyr$pivot_longer(
          cols = 2:ncol(dat),
          names_to = "x",
          values_to = "y"
        )
    } else {
      dat
    }
  }
}

#' Shape a discounting upload into the frame the analysis functions expect
#'
#' Mirrors the branches the discounting navpanel used to inline, with one correction: a
#' long `id`/`x`/`y` upload is now numeric-coerced like every other shape. Previously it fell
#' into a bare `else` that stored the frame verbatim, so a character `y` (quoted numbers, a
#' blank, a stray text cell) reached `beezdiscounting::check_unsystematic`, which does
#' arithmetic on it — production errors 2a0fc474 / 46abab75 / 11dc772e.
#'
#' The coercion is shape-gated on purpose. The final branch is a catch-all that also receives
#' Qualtrics 5.5-Trial uploads (ResponseId / I1-I31, no id/x/y at all); those must pass
#' through untouched.
#'
#' @param dat Data frame as uploaded.
#' @return Data frame ready for the discounting analyses.
#' @export
prepare_discounting_data <- function(dat) {
  cols <- colnames(dat)

  # 28 columns is the MCQ shape, but only when subjectid is actually present:
  # a wide indifference-point file with 27 delay columns is also 28 columns wide.
  if (ncol(dat) == 28 && "subjectid" %in% cols) {
    return(reshape_data(dat, type = "discounting"))
  }

  # id-first and wide: reshape to long, then coerce.
  if (identical(cols[1], "id") && ncol(dat) >= 3 && !all(c("x", "y") %in% cols)) {
    return(retype_data(reshape_data(dat, type = "discounting")))
  }

  # Already long. This is the branch that used to skip coercion entirely.
  if (all(c("id", "x", "y") %in% cols)) {
    return(retype_data(dat))
  }

  dat
}

#' @export
retype_data <- function(dat) {
  if (!is.numeric(dat$x)) {
    dat$x <- parse_single_number(dat$x)
  }
  if (!is.numeric(dat$y)) {
    dat$y <- parse_single_number(dat$y)
  }
  if ("group" %in% colnames(dat)) {
    dat |>
      dplyr$mutate(
        id = as.factor(id),
        group = as.factor(group),
        x = as.numeric(x),
        y = as.numeric(y)
      )
  } else {
    dat |>
      dplyr$mutate(
        id = as.factor(id),
        x = as.numeric(x),
        y = as.numeric(y)
      )
  }
}

#' @export
remove_na_rows <- function(dat) {
  n_before <- nrow(dat)
  dat_clean <- dat[stats::complete.cases(dat), ]
  n_after <- nrow(dat_clean)
  n_dropped <- n_before - n_after
  list(data = dat_clean, n_dropped = n_dropped)
}

#' @export
k_values <- c(1.5, 2, 2.5, 3, 3.5, 4)
