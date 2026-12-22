# Each parser takes the lines of an item, and returns a value for each of its slots.
# Row patterns are matched to lowercase label text, with wrapped lines joined by spaces.

cds_slots <- list(
  B1 = c(paste(
    rep(c("men", "women", "other"), each = 30L),
    c(
      paste(
        rep(c("full", "part"), each = 6L),
        c("new", "first", "other", "degree", "credit", "total"), "undergrad",
        sep = "_"
      ),
      paste(rep(c("full", "part"), each = 3L), c("new", "other", "total"), "professional", sep = "_"),
      paste(
        rep(c("full", "part"), each = 5L),
        c("new", "other", "degree", "credit", "total"), "grad",
        sep = "_"
      ),
      "full_total", "part_total"
    ),
    sep = "_"
  ), "undergrad", "grad", "total"),
  G1 = c(paste(
    rep(c("first_year", "undergrad"), each = 10L),
    c(
      "private", "public_district", "public_state", "public_out_state",
      "non_resident", "fees", "food_room", "room", "food", "total"
    ),
    sep = "_"
  ), "total"),
  G5 = paste(
    rep(c("resident", "commuter_home", "commuter_not_home"), each = 6L),
    c("book_supplies", "room", "food", "room_food", "transport", "other"),
    sep = "_"
  ),
  H1 = paste(
    rep(c("need", "non_need"), each = 12L),
    c(
      "scholarship_federal", "scholarship_state", "scholarship_institutional",
      "scholarship_external", "scholarship_total", "self_loan", "self_federal", "self_other",
      "self_total", "parent_loan", "waiver", "athletic"
    ),
    sep = "_"
  )
)

cds_item_parsers <- list(
  B1 = function(part) {
    slots <- list()
    tokens <- cds_tokenize(part)
    labels <- tolower(tokens$labels)
    values <- tokens$values
    # headers are lines with nothing but column names
    is_header <- grepl("\\b(?:(?:wo)?men|(?:fe)?males?|anot(?:her)?|gender|reported|specified)\\b|(?:full|part)[- ]*ti?me", labels, perl = TRUE) &
      !(seq_along(labels) %in% values$line[!is.na(values$value) & !(values$value %in% 1990:2030)]) &
      !grepl("[a-z]", gsub(paste0(
        "\\b(?:(?:wo)?men|(?:fe)?males?|another|other|anot|unknown|not|reported|specified|gender|sex|totals?|",
        "(?:full|part)[- ]*ti?me|enrollment|number of|category(?: of student)?|students?|ipeds?|ipe|s|col|",
        "lines?|all|undergraduates?|graduates?)\\b"
      ), "", labels, perl = TRUE))
    spans <- cds_find_rows(ifelse(is_header, "", tokens$labels), list(
      heading = "(?<!total )(?<!other )(?<!all )(?:under)?graduate(?:s|(?: and prof[a-z]*)? students|)(?=:? (?:(?:under)?graduate|degree[- ]+seeking,? firs|first[- ]+prof|total graduate))",
      new = c("(?<!total )(?<!other )degree[- ]+seeking,? *firs|first[- ]+time,? *first[- ]+prof", "time(?:,? *first[- ]+year)?(?: \\(?freshm[ae]n\\)?)?(?: students?)?|freshm[ae]n|students?"),
      first = c("other first[- ]+(?:year|time)", "seeking(?: students)?"),
      other = c("all other (?:under)?(?:graduate )?degree|all other first[- ]+prof|all degree[- ]+seeking", "seeking(?: (?:under)?graduate)?(?: students)?|professionals?"),
      degree = c("total[ -]+(?:under)?(?:graduate )?degree[- ]+see", "ing(?: (?:under)?graduate)?(?: students)?"),
      credit = c("all other(?= (?:(?:under)?grad|ugs?\\b|enrolled|students|total))", "courses?"),
      undergrad_total = "total undergrad[a-z]*(?: students)?",
      professional_total = "total first[- ]+prof[a-z]*|(?<=professional )medical|(?<=professional students )medical",
      grad_total = "total (?!all)(?:[a-z]{1,3} )?graduate(?!.{0,5}(?:and|&|/) prof)[a-z]*(?:[+] prof[a-z]*)?(?: students)?",
      undergrad = "total (?:of )?all[ -]+undergrad[a-z]*(?! deg)(?: students(?: enrolled)?)?",
      grad = "total (?:of )?all[ -]+grad[a-z]*(?! deg)(?:,? (?:and|&) professionals?)?(?: students(?: enrolled)?)?",
      total = "grand[ -]+total(?: all students)?|total[ -]+all[ -]+students(?!:? *(?:full|part))",
      full_total = "total[ -]+all[ -]+students:? *full[- ]*time",
      part_total = "total[ -]+all[ -]+students:? *part[- ]*time",
      ignore = paste0(
        "total (?:of all |all |)(?:(?:full|part)-time )?(?:under)?graduate degree|",
        "total (?:full|part)-time|total graduate (?:and|&) prof|fte calc|total all first[- ]+prof"
      )
    ), FALSE)
    if (is.null(spans) || !nrow(values)) {
      return(slots)
    }
    # headers followed by a level can look like total rows
    is_early <- seq_len(nrow(spans)) < match("new", spans$key, 1L)
    spans <- spans[!(is_early & grepl("_total", spans$key, fixed = TRUE)), ]
    values <- values[!is_header[values$line] & values$line >= spans$first[[1L]] - 1L, ]
    values$row <- cds_assign_rows(values, spans)
    values <- values[values$row != 0L, ]
    values <- values[order(values$row, values$start), ]
    # levels are sometimes in table headers, but otherwise follow from the order of rows, which
    # repeat by level, and sometimes again in separate full and part time tables
    header_lines <- which(is_header)
    level_lines <- header_lines[grepl(
      "(?:under)?graduate students?:? *(?:full|part|all\\b)", labels[header_lines],
      perl = TRUE
    )]
    level <- "undergrad"
    seen <- ""
    for (i in seq_len(nrow(spans))) {
      key <- spans$key[[i]]
      above <- level_lines[level_lines < spans$first[[i]]]
      if (length(above)) {
        level <- if (grepl("under", labels[[max(above)]], fixed = TRUE)) "undergrad" else "grad"
      } else if (key == "new") {
        if (grepl("prof", spans$text[[i]], fixed = TRUE)) {
          level <- "professional"
        } else if (level == "professional" || level == "undergrad" && seen != "") {
          level <- "grad"
        } else if (level == "grad") {
          level <- "undergrad"
        }
      }
      if (key %in% c("new", "first", "other", "degree", "credit")) {
        spans$key[[i]] <- paste(key, level, sep = "_")
        seen <- key
      } else if (key == "heading" && seen == "credit") {
        # total rows are sometimes only labeled with their level
        spans$key[[i]] <- paste("total", level, sep = "_")
        seen <- "total"
      } else if (key %in% c("undergrad_total", "professional_total", "grad_total")) {
        level <- sub("_total", "", key, fixed = TRUE)
        spans$key[[i]] <- paste("total", level, sep = "_")
        seen <- "total"
      }
    }
    # single grand totals
    is_total <- spans$key[values$row] %in% c("undergrad", "grad", "total")
    is_single <- is_total & table(factor(values$row, seq_len(nrow(spans))))[values$row] < 3L
    singles <- values[is_single & !is.na(values$value), ]
    # following notes may include numbers, as may wrapped labels before the total
    singles <- singles[singles$line == stats::ave(singles$line, singles$row, FUN = min), ]
    slots[spans$key[singles$row]] <- singles$value
    # the first total's label is sometimes missing
    if (is.null(slots$undergrad) && length(slots) == 2L && (slots$total - slots$grad) %in% tokens$values$value) {
      slots$undergrad <- slots$total - slots$grad
    }
    values <- values[!is_single, ]
    # columns by header
    groups <- split(header_lines, findInterval(header_lines, spans$first))
    find_words <- function(lines, words) {
      found <- do.call(rbind, lapply(lines, function(l) {
        do.call(rbind, lapply(names(words), function(w) {
          m <- gregexpr(words[[w]], labels[[l]], perl = TRUE)[[1L]]
          if (m[[1L]] != -1L) {
            data.frame(name = w, line = l, start = as.integer(m), end = m + attr(m, "match.length") - 1L)
          }
        }))
      }))
      if (is.null(found)) found <- data.frame(name = character(), line = 0L[0L], start = 0L[0L], end = 0L[0L])
      found[order(found$start + found$end), ]
    }
    genders <- NULL
    previous_time <- ""
    for (g in seq_along(groups)) {
      lines <- groups[[g]]
      rows_in <- values$line > max(lines) & if (g < length(groups)) values$line < min(groups[[g + 1L]]) else TRUE
      if (!any(rows_in)) next
      if (sum(lines %in% level_lines) > 1L) lines <- lines[lines >= max(level_lines[level_lines %in% lines]) - 1L]
      times <- find_words(lines, c(full = "\\bfull", part = "\\bpart"))
      found <- find_words(lines, c(
        men = "\\b(?:men|males?)\\b", women = "\\b(?:women|females?)\\b",
        other = "\\b(?:another|other|anot|not)\\b"
      ))
      if ("men" %in% found$name) {
        genders <- found
        extra <- find_words(lines, c(total = "\\btotals?\\b", line = "\\bipeds\\b"))
        genders <- rbind(genders, extra[extra$line %in% found$line[found$name == "women"] & extra$start > min(found$start), ])
        genders <- genders[order(genders$start + genders$end), ]
        # line number columns only matter if they were not already removed
        counts <- table(table(values$row[rows_in]))
        if (as.integer(names(counts)[[which.max(counts)]]) == sum(genders$name != "line")) {
          genders <- genders[genders$name != "line", ]
        }
      }
      n_men <- sum(genders$name == "men")
      if (!n_men) next
      if (nrow(times) > nrow(genders)) {
        columns <- times
        columns$time <- times$name
        columns$gender <- genders$name[pmin(nrow(genders), pmax(1L, cumsum(times$name == "full")))]
      } else {
        columns <- genders
        columns$gender <- columns$name
        times <- unique(times$name)
        if (n_men > 1L) {
          times <- c("full", "part")
        } else if (any(grepl("students?:? *(?:all|total)\\b", labels[lines], perl = TRUE))) {
          times <- "total"
        } else if (length(times) != 1L) {
          # separate tables, only identified by surrounding text
          above <- labels[seq(max(1L, min(lines) - 15L), max(lines))]
          mentioned <- unlist(regmatches(above, gregexpr("(?:full|part)[- ]*time", above)))
          times <- if (length(mentioned)) {
            substr(mentioned[[length(mentioned)]], 1L, 4L)
          } else if (previous_time == "full") {
            "part"
          } else {
            "full"
          }
        }
        columns$time <- c(times, rep("total", n_men))[pmax(1L, cumsum(columns$gender == "men"))]
        # additional genders are sometimes all at the end
        others <- which(columns$gender == "other")
        if (n_men > 1L && length(others) == n_men && all(diff(others) == 1L)) columns$time[others] <- times
      }
      previous_time <- columns$time[[1L]]
      group_values <- values[rows_in, ]
      # or have a single header over both times
      last <- nrow(columns)
      if (n_men > 1L && sum(columns$gender == "other") == 1L && columns$gender[[last]] == "other" &&
        max(table(group_values$row)) > last) {
        columns <- columns[c(seq_len(last), last), ]
        columns$time[last + 0:1] <- times
      }
      # columns for additional genders are often blank
      is_other <- columns$gender == "other"
      if (any(is_other) && max(table(group_values$row)) == sum(!is_other)) columns <- columns[!is_other, ]
      column <- cds_assign_columns(group_values, columns)
      keep <- which(column != 0L & !is.na(group_values$value))
      key <- spans$key[group_values$row[keep]]
      time <- columns$time[column[keep]]
      slots[paste(
        columns$gender[column[keep]],
        ifelse(key %in% c("full_total", "part_total"), key, paste(time, key, sep = "_")),
        sep = "_"
      )] <- group_values$value[keep]
    }
    # totals under any of their parts are missing digits
    for (key in grep("degree_undergrad", names(slots), fixed = TRUE, value = TRUE)) {
      parts <- unlist(slots[vapply(c("new", "first", "other"), sub, "", pattern = "degree", x = key)])
      if (any(parts > slots[[key]])) slots[[key]] <- NULL
    }
    # columns for unspecified genders are sometimes totals
    for (time in c("full", "part")) {
      others <- grep(paste0("^other_", time), names(slots), value = TRUE)
      sums <- vapply(others, function(key) {
        sum(unlist(slots[paste0(c("men", "women"), substring(key, 6L))]))
      }, 0)
      if (length(others) > 2L && any(sums > 0) && all(sums == unlist(slots[others]))) slots[others] <- NULL
    }
    slots
  },
  G1 = function(part) {
    slots <- cds_table_parser(part, list(
      private = c("private,? inst[a-z]*|tuition(?= required fees room)", "tuition:?"),
      public = c("public,? inst[a-z]*", "tuition:?"),
      public_district = "in[- ]+district",
      public_state = c("in[- ]+state", "district\\):?"),
      public_regional = "regional out",
      public_out_state = "out[- ]+of[- ]+state",
      non_resident = c("non[- ]*resident|international", "tuition:?"),
      fees = "required fees",
      food_room = c("(?:room|food|housing) (?:and|&) (?:board|housing)", "campus\\):?"),
      room = c("(?:room|housing) only", "campus\\):?"),
      food = c("(?:board|food) only", "plan\\):?"),
      total = c("comprehensive", "fees?\\):?|amounts?\\)|amount:"),
      ignore = "other:|other tuition"
    ), c(first_year = "first[- ]*year|freshm[ae]n", undergrad = "undergraduates?"), prefer_lower = c("public_district", "public_state", "public_out_state"), notes = TRUE)
    names(slots) <- sub("_public$", "_public_district", names(slots))
    slots
  },
  G5 = function(part) {
    rows <- list(
      book_supplies = "books",
      room = "(?:room|housing) only",
      food = "(?:board|food) only",
      room_food = c("(?:room|food|housing) (?:and|&) (?:board|housing)", " ?total\\*?:?(?: \\(?(?:if|of).{0,130}?at home\\)?:?)?"),
      transport = "transportation",
      other = "other expenses"
    )
    # groups are sometimes stacked in a single column
    groups <- grep("^\\W*(?:residents|commuters)\\b", part, perl = TRUE, ignore.case = TRUE)
    books <- grep("books", part, ignore.case = TRUE)
    if (length(groups) == 3L && length(books) && books[[1L]] < groups[[1L]]) {
      return(unlist(unname(Map(function(name, start, end) {
        cds_table_parser(part[c(seq(books[[1L]], groups[[1L]] - 1L), seq(start + 1L, end))], rows, structure("^$", names = name))
      }, c("resident", "commuter_home", "commuter_not_home"), groups, c(groups[-1L] - 1L, length(part)))), FALSE))
    }
    cds_table_parser(part, rows, c(
      resident = "\\bresidents?", commuter_home = "\\((?:living)", commuter_not_home = "\\((?:not)"
    ), notes = TRUE)
  },
  H1 = function(part) {
    # numbers of recipients
    part <- sub("^(\\W*self[- ]?help)\\s+[0-9].*", "\\1", part, ignore.case = TRUE)
    if (any(grepl("correct number for cell", part, ignore.case = TRUE))) {
      part <- sub("[$][0-9.]+ (?=[$][0-9.]+\\s*$)", "", part, perl = TRUE)
    }
    # parts of federal scholarships
    part <- gsub("\\b(?:pell|seog)\\s+[$]?[0-9][0-9,]*", " ", part, perl = TRUE, ignore.case = TRUE)
    # some reports have hidden text over their value columns
    hidden <- gregexpr("State \\(i\\.e\\., all states, not only(?! the)", part, perl = TRUE)
    if (sum(unlist(hidden) != -1L) > 3L) {
      regmatches(part, hidden) <- lapply(regmatches(part, hidden), function(x) strrep(" ", nchar(x)))
    }
    slots <- cds_table_parser(part, list(
      scholarship_federal = "federal(?=(?: scholarships ?/? ?grants)?(?: applicable)? state\\b)",
      scholarship_state = c("state (?=\\(|-|all|scholar|other ext|(?:school )?instit)", "located\\)?"),
      scholarship_external.2 = c("other external", "by (?:the )?college"),
      scholarship_institutional = c("instit[a-z]*al", "below\\)?|waivers\\)?"),
      scholarship_external = c("scholarships ?/? ?grants from ext", "(?:by|by the) college"),
      scholarship_total = "total scholarships(?: ?/ ?grants)?",
      self_loan = c("student loans?", "parent loans\\)"),
      self_federal = "federal work[- ]*study",
      self_other = c("state and other", "above\\.?\\)?|employment"),
      self_total = "total self[- ]*help",
      parent_loan = "parent loans?",
      waiver = c("tuition waivers?", "elsewhere\\.?\\)?"),
      athletic = "athletic awards?",
      ignore = "^ ?(?:grand )?total\\b"
    ), c(need = "\\(include|(?<!non-)(?<!non )need[- ]+based", non_need = "\\(exclude|(?<!\\(include )non[- ]+need[- ]+based"), 14L)
    slots
  }
)
