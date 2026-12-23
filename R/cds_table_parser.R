# Splits lines into label text and positioned values.
#
# Labels keep their original width, with values blanked out. Placeholders (like "N/A" or "-")
# are kept as missing values because they still mark which column they are in.
cds_tokenize <- function(lines) {
  # fixed-width replacements, so positions stay aligned with the header
  blank <- function(pattern, x) {
    m <- gregexpr(pattern, x, perl = TRUE, ignore.case = TRUE)
    regmatches(x, m) <- lapply(regmatches(x, m), function(s) strrep(" ", nchar(s)))
    x
  }
  lines <- blank("^\\s*(?:CDS[ -]*)?[A-Z]\\d{1,3}[A-Z]?[.:]?(?=\\s|$)", lines)
  lines <- blank("^\\s*\\d{1,2}\\.(?=\\s+[A-Z])", lines)
  lines <- blank("\\((?:row|line|sum|n ?=|ipeds|cds item)[^)]*\\)?", lines)
  # line number columns may have wrapped
  line_words <- gregexpr("\\blines?(?=\\s\\s|\\s*$)", lines, perl = TRUE)
  for (i in which(vapply(line_words, "[[", 0L, 1L) != -1L)) {
    for (below in intersect(i + 1:2, seq_along(lines))) {
      for (start in pmax(1L, line_words[[i]] - 2L)) {
        area <- substr(lines[[below]], start, start + 7L)
        if (grepl("^\\s*\\d{1,2}(?:-\\d{1,2})?\\s*$", area)) substr(lines[[below]], start, start + 7L) <- strrep(" ", nchar(area))
      }
    }
  }
  lines <- blank("\\blines? ?(?:\\d{1,2}(?:-\\d{1,2})?(?= |$)|(?=\\s\\s)|\\s*$)", lines)
  lines <- blank("\\b\\d{1,2}/\\d{1,2}/\\d{2,4}\\b", lines)
  lines <- blank("\\b(?:january|february|march|april|may|june|july|august|september|october|november|december)\\s(?:\\d{1,2},\\s)?\\d{4}\\b", lines)
  lines <- blank("\\b(?:19|20)\\d\\d\\s?-\\s?(?:19|20)?\\d\\d\\b", lines)
  lines <- blank("\\b(?:fall|spring|summer|winter)\\s(?:of\\s)?(?:19|20)\\d\\d\\b", lines)
  lines <- lines[grepl("[^ ]", lines)]
  lines <- gsub("-[$]?0-", " 0 ", lines)
  lines <- gsub("([$]\\s?[0-9]{1,3}), ([0-9]{3})(?![0-9])", " \\1,\\2", lines, perl = TRUE)
  lines <- gsub("[*](?=\\s{0,2}[A-Za-z])", ";", lines, perl = TRUE)
  # spaces are sometimes used in place of commas
  spaced <- "(?<=\\s{2})([0-9]{1,3}) ([0-9]{3})(?=\\s{2}|\\s*$)"
  if (sum(lengths(regmatches(lines, gregexpr(spaced, lines, perl = TRUE)))) > 5L) {
    lines <- gsub(spaced, "\\1,\\2", lines, perl = TRUE)
  }
  # ranges cannot be a single value, but still take up a column
  ranges <- gregexpr("(?<![A-Za-z0-9,._-])[$]?\\s?[0-9][0-9,]*(?:\\.[0-9]{2})?\\s?(?:-|to(?=[ $]))\\s?[$]?\\s?[0-9][0-9,]{2,}(?:\\.[0-9]{2})?(?![0-9-])", lines, perl = TRUE)
  regmatches(lines, ranges) <- lapply(regmatches(lines, ranges), function(s) sprintf("%-*s", nchar(s), "  varies"))
  # numbers with missing digits
  broken <- gregexpr("(?<=\\s{3})(?:[0-9]{1,2} [0-9]|0[0-9]+)(?=\\s{3}|$)", lines, perl = TRUE)
  regmatches(lines, broken) <- lapply(regmatches(lines, broken), function(s) sprintf("%-*s", nchar(s), "-"))
  # only the first of alternative values is used
  lines <- blank("(?<=[0-9])(?: or |\\s?/\\s?)[$]?\\s?[0-9][0-9,]{2,}(?![0-9/])", lines)
  lines <- blank("(?<=[0-9]{2}) (?:ug|\\((?:average|estimated)\\))(?=\\s|$)", lines)
  is_amount <- gregexpr("(?<=\\s\\s)[$]\\s?[0-9]", lines, perl = TRUE)
  lines <- gsub("[$_*|]", " ", lines)
  lines <- gsub("\\(\\s?([0-9][0-9,.]*)\\s?\\)", " \\1 ", lines)
  value_pattern <- paste0(
    "(?<![A-Za-z0-9.,/#-])[0-9][0-9,]*(?:\\.[0-9]+)*(?![A-Za-z0-9%/]|[-,.][0-9])|",
    "(?<=\\s\\s)(?:n/?a|varies|not (?:available|applicable)|-+|\\.)(?=\\s|$)"
  )
  found <- gregexpr(value_pattern, lines, perl = TRUE, ignore.case = TRUE)
  last_letter <- regexpr("[A-Za-z][^A-Za-z]*$", blank("\\b(?:n/?a|varies|not (?:available|applicable))\\b", lines))
  values <- do.call(rbind, lapply(which(vapply(found, "[[", 0L, 1L) != -1L), function(i) {
    start <- as.integer(found[[i]])
    end <- start + attr(found[[i]], "match.length") - 1L
    # numbers within label text are not values, unless they are set apart
    apart <- substring(lines[[i]], start - 2L, start - 1L) == "  " &
      substring(lines[[i]], end + 1L, end + 2L) == "  " |
      (start > 2L & (start - 1L) %in% is_amount[[i]] | (start - 2L) %in% is_amount[[i]] & start > 3L)
    keep <- start > last_letter[[i]] | apart
    if (any(keep)) {
      data.frame(
        line = i, start = start[keep], end = end[keep],
        text = substring(lines[[i]], start[keep], end[keep])
      )
    }
  }))
  if (is.null(values)) {
    values <- data.frame(line = integer(), start = integer(), end = integer(), text = character())
  }
  for (i in seq_len(nrow(values))) {
    substring(lines[[values$line[[i]]]], values$start[[i]], values$end[[i]]) <-
      strrep(" ", nchar(values$text[[i]]))
  }
  # periods are sometimes used in place of commas
  numbers <- gsub("[.](?=[0-9]{3}(?:[.,]|$))", "", values$text, perl = TRUE)
  values$value <- suppressWarnings(as.numeric(gsub(",", "", numbers, fixed = TRUE)))
  list(labels = lines, values = values)
}

# Finds the lines each row's label covers; labels may wrap, and be split anywhere.
#
# `rows` is a list of c(start, end) patterns; if `ordered`, each row is searched for only after
# the previous one, otherwise all occurrences are returned.
cds_find_rows <- function(labels, rows, ordered = TRUE) {
  clean <- gsub("(?:^|(?<=\\s))[()](?=\\s|$)", " ", labels, perl = TRUE)
  clean <- tolower(gsub("^\\s+|\\s+$", "", gsub("\\s+", " ", clean)))
  has_text <- clean != ""
  line_ends <- cumsum(has_text * (nchar(clean) + 1L))
  text <- paste(clean[has_text], collapse = " ")
  position <- 1L
  spans <- list()
  for (key in names(rows)) {
    pattern <- rows[[key]]
    remaining <- substring(text, position)
    starts <- if (ordered) {
      regexpr(pattern[[1L]], remaining, perl = TRUE)
    } else {
      gregexpr(pattern[[1L]], remaining, perl = TRUE)[[1L]]
    }
    if (starts[[1L]] == -1L) next
    if (ordered) {
      # avoid skipping over rows when a label is missing
      following <- vapply(
        rows[seq_along(rows) > match(key, names(rows))][1:2], function(p) {
          if (is.null(p)) -1L else as.integer(regexpr(p[[1L]], remaining, perl = TRUE))
        }, 0L
      )
      if (any(following != -1L & following < starts[[1L]])) next
    }
    ends <- starts + attr(starts, "match.length") - 1L
    if (ordered) position <- position + ends
    starts <- starts + if (ordered) position - ends - 1L else 0L
    ends <- ends + if (ordered) position - ends - 1L else 0L
    spans[[key]] <- data.frame(key = key, start = as.integer(starts), end = as.integer(ends))
  }
  if (!length(spans)) {
    return(NULL)
  }
  spans <- do.call(rbind, unname(spans))
  spans <- spans[order(spans$start, -spans$end), ]
  spans <- spans[!duplicated(spans$start) & spans$start > c(0L, cummax(spans$end)[-nrow(spans)]), ]
  # extend to the end of wrapped labels, but not into the next row
  limits <- c(spans$start[-1L] - 1L, nchar(text))
  for (i in seq_len(nrow(spans))) {
    pattern <- rows[[spans$key[[i]]]]
    if (length(pattern) == 2L) {
      tail <- substr(text, spans$end[[i]] + 1L, min(limits[[i]], spans$end[[i]] + 350L))
      end <- regexpr(pattern[[2L]], tail, perl = TRUE)
      if (end != -1L) spans$end[[i]] <- spans$end[[i]] + end + attr(end, "match.length") - 1L
    }
  }
  spans$text <- substring(text, spans$start, spans$end)
  spans$first <- findInterval(spans$start - 1L, line_ends) + 1L
  spans$last <- findInterval(spans$end - 1L, line_ends) + 1L
  spans
}

# Assigns lines with values to rows, keeping both in order while minimizing the overall
# distance between values and labels. Values centered between two labels go to the upper row, unless
# the lower is in `prefer_lower`. Returns the row index of each value.
cds_assign_rows <- function(values, spans, prefer_lower = NULL) {
  value_lines <- unique(values$line)
  n_lines <- length(value_lines)
  n_rows <- nrow(spans)
  ranges <- lapply(value_lines, function(l) {
    v <- values[values$line == l, ]
    v$end
  })
  skip_cost <- ifelse(value_lines %in% values$line[!is.na(values$value) | grepl("varies", values$text, ignore.case = TRUE)], 2.6, .6)
  # columns are the last assigned row, with the first being none
  cost <- c(0, rep(Inf, n_rows))
  path <- matrix(0L, n_lines, n_rows + 1L)
  for (i in seq_len(n_lines)) {
    line <- value_lines[[i]]
    distance <- pmax((spans$first - line) * ifelse(spans$key %in% prefer_lower, .9, 1), line - spans$last, 0)
    distance <- distance + 1.5 * (distance > 0 & spans$key == "heading")
    next_cost <- cost + skip_cost[[i]]
    from <- -seq_len(n_rows + 1L)
    best <- cummin(cost)
    for (r in seq_len(n_rows)) {
      if (distance[[r]] > 3) next
      option <- best[[r]] + distance[[r]]
      # a row split over adjacent lines is only possible if the values do not overlap
      same <- if (
        i > 1L && line - value_lines[[i - 1L]] < 3L &&
          min(abs(outer(ranges[[i]], c(ranges[[i - 1L]], if (path[i - 1L, r + 1L] == r + 1L) ranges[[i - 2L]]), "-"))) > 6 &&
          distance[[r]] < 2
      ) {
        cost[[r + 1L]] + distance[[r]] + .5
      } else {
        Inf
      }
      if (min(option, same) < next_cost[[r + 1L]]) {
        next_cost[[r + 1L]] <- min(option, same)
        from[[r + 1L]] <- if (same < option) r + 1L else which.min(cost[seq_len(r)])
      }
    }
    path[i, ] <- as.integer(from)
    cost <- next_cost
  }
  assigned <- integer(n_lines)
  state <- which.min(cost)
  for (i in rev(seq_len(n_lines))) {
    from <- path[i, state]
    if (from > 0L) {
      assigned[[i]] <- state - 1L
      state <- from
    }
  }
  assigned <- assigned[match(values$line, value_lines)]
  ifelse(is.na(assigned), 0L, assigned)
}

# Assigns values to columns, keeping both in order.
#
# `columns` has a `name`, and header `start` and `end` for each column. Header text is often not
# aligned with values, so the fullest rows are used to position columns where possible.
# Returns the column index of each value, or 0 for values which are not in a named column.
cds_assign_columns <- function(values, columns, first = FALSE) {
  assigned <- integer(nrow(values))
  if (!nrow(values)) {
    return(assigned)
  }
  n_columns <- nrow(columns)
  best_match <- function(from, to, to_header = FALSE) {
    # chooses which `to` columns the (fewer or equal) `from` positions are nearest to
    sets <- utils::combn(nrow(to), nrow(from))
    from_center <- (from$start + from$end) / 2
    to_center <- (to$start + to$end) / 2
    distance <- if (to_header) {
      # values tend to end after the start of their header, but before the start of the next
      pmax(outer(from$end, to$start, function(v, h) h - v), 0) +
        pmax(outer(from$end, c(to$start[-1L], Inf), function(v, h) v - h + 1), 0)
    } else {
      {
        pmin(
          abs(outer(from$start, to$start, "-")),
          abs(outer(from$end, to$end, "-")),
          abs(outer(from_center, to_center, "-"))
        )
      } + abs(outer(from_center, to_center, "-")) / if (to_header) 100 else 10
    }
    costs <- colSums(matrix(distance[cbind(rep(seq_len(nrow(from)), ncol(sets)), c(sets))], nrow(from)))
    sets[, which.min(costs)]
  }
  rows <- split(seq_along(assigned), values$row)
  counts <- lengths(rows)
  fullest <- if (any(counts >= n_columns)) {
    as.integer(names(which.max(table(counts[counts >= n_columns]))))
  } else {
    max(counts)
  }
  full <- rows[counts == fullest]
  positions <- data.frame(
    start = apply(matrix(values$start[unlist(full)], fullest), 1L, stats::median),
    end = apply(matrix(values$end[unlist(full)], fullest), 1L, stats::median)
  )
  names <- seq_len(n_columns)
  use_header <- FALSE
  if (fullest > n_columns) {
    names <- integer(fullest)
    matched <- if (first || anyNA(columns$start)) seq_len(n_columns) else best_match(columns, positions)
    names[matched] <- seq_len(n_columns)
  } else if (fullest < n_columns) {
    if (is.na(columns$start[[1L]])) {
      names <- seq_len(fullest)
    } else {
      positions <- columns
      use_header <- TRUE
    }
  }
  for (row in rows) {
    if (length(row) > nrow(positions)) row <- row[best_match(positions, values[row, ])]
    assigned[row] <- names[best_match(values[row, ], positions, use_header)]
  }
  assigned
}

# Extracts values from a table with a single set of columns.
#
# `columns` is a named vector of header patterns, in their usual order. If `notes`, values in the
# same row are expected to be similar, so any with an extra digit are corrected.
cds_table_parser <- function(lines, rows, columns, header_lines = 12L, prefer_lower = NULL, notes = FALSE) {
  tokens <- cds_tokenize(lines)
  spans <- cds_find_rows(tokens$labels, rows)
  values <- tokens$values
  if (is.null(spans) || !nrow(values)) {
    return(list())
  }
  header <- seq(max(1L, spans$first[[1L]] - header_lines), spans$first[[1L]])
  header_line <- integer()
  positions <- do.call(rbind, lapply(names(columns), function(name) {
    found <- regexpr(columns[[name]], tokens$labels[header], perl = TRUE, ignore.case = TRUE)
    line <- which(found != -1L)
    if (!length(line)) {
      return(data.frame(name = name, start = NA_integer_, end = NA_integer_))
    }
    line <- line[[length(line)]]
    header_line <<- c(header_line, header[[line]])
    data.frame(
      name = name, start = found[[line]],
      end = found[[line]] + attr(found, "match.length")[[line]] - 1L
    )
  }))
  if (anyNA(positions$start) || is.unsorted(positions$start, strictly = TRUE)) {
    positions$start <- positions$end <- NA_integer_
  }
  values <- values[
    values$line >= spans$first[[1L]] - 1L & values$line <= max(spans$last) + 2L &
      !(values$line %in% (header_line[header_line < spans$first[[1L]]])),
  ]
  if (!nrow(values)) {
    return(list())
  }
  values$row <- cds_assign_rows(values, spans, prefer_lower)
  values <- values[values$row != 0L, ]
  values <- values[order(values$row, values$end), ]
  if (notes) {
    # superscript notes are sometimes read as an additional digit
    for (row in split(seq_len(nrow(values)), values$row)) {
      number <- values$value[row]
      extended <- number > 99 & (number %/% 10) %in% number
      values$value[row] <- ifelse(extended, number %/% 10, number)
    }
  }
  column <- cds_assign_columns(values, positions, notes)
  keep <- column != 0L & !is.na(values$value)
  as.list(structure(
    values$value[keep],
    names = paste(
      positions$name[column[keep]], sub("\\.\\d$", "", spans$key[values$row[keep]]),
      sep = "_"
    )
  ))
}

# Parses tables that are split into a section for each column, each starting with a header line.
cds_stacked_parser <- function(lines, rows, sections) {
  starts <- do.call(rbind, lapply(names(sections), function(name) {
    line <- grep(sections[[name]], lines, perl = TRUE, ignore.case = TRUE)
    if (length(line)) data.frame(name = name, line = line)
  }))
  starts <- starts[order(starts$line), ]
  unlist(unname(Map(function(name, start, end) {
    cds_table_parser(lines[seq(start, end)], rows, structure("^$", names = name))
  }, starts$name, starts$line, c(starts$line[-1L] - 1L, length(lines)))), FALSE)
}
