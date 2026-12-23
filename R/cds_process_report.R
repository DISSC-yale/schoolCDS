#' Process a CDS Report
#'
#' Extract data from a CDS PDF report.
#'
#' @param school Name of the school, to be checked for in the document.
#' @param file Path to the report file (PDF, text, or JSON).
#' @param ocr Logical; if \code{TRUE}, will use Optical Character Recognition to extract
#' text from the file.
#' @param alternate Path to another version of the same report (such as Optical Character
#' Recognition results), to be used for items that are missing from \code{file}, or that have totals
#' which only match their parts in the \code{alternate} version.
#' @examples
#' file <- "../../reports/text/Yale University/cds2008_2009_1.txt"
#' if (file.exists(file)) {
#'   values <- cds_process_report("Yale University", file)$values
#'   values[1:10]
#' }
#' @return A \code{list} containing the \code{locations} of items identified in the report
#' (including the \code{file} they were found in, if that is \code{alternate}, and any
#' \code{mismatched} totals, which do not equal the sum of their parts), and the
#' \code{values} extracted from the report. Values are \code{NA} if they are blank or are not single
#' numbers (such as ranges) in the report. \code{year} is the starting year of the report.
#' @export

cds_process_report <- function(school, file, ocr = FALSE, alternate = NULL) {
  if (!file.exists(file)) stop("file does not exist", call. = FALSE)
  specs <- jsonlite::read_json(system.file("spec.json", package = "schoolCDS"))
  text <- cds_read_text(file, ocr)
  if (!any(grepl("address information|common data set|institutional enrollment|aid awarded to|expenses for a typical|required fees", text, ignore.case = TRUE))) {
    stop("file does not appear to be a Common Data Set report: ", file, call. = FALSE)
  }
  text_lower <- tolower(text)
  if (!any(grepl(tolower(school), text_lower, fixed = TRUE))) {
    message("School name (", school, ") not found in ", file)
  }
  alternate_text <- NULL
  locations <- list()
  values <- list(year = cds_find_year(text_lower, file))
  for (section in names(specs)) {
    for (item in names(specs[[section]]$items)) {
      result <- cds_extract_item(school, text, item, text_lower)
      checks <- cds_check_sums(item, result$values)
      if (!is.null(alternate) && file.exists(alternate) && (!length(result$values) || !all(checks))) {
        if (is.null(alternate_text)) alternate_text <- cds_read_text(alternate, ocr)
        other <- cds_extract_item(school, alternate_text, item)
        other_checks <- cds_check_sums(item, other$values)
        if (
          !length(result$values) && length(other$values) ||
            sum(other_checks) > sum(checks) && sum(!other_checks) <= sum(!checks)
        ) {
          result <- c(other, file = alternate)
        }
      }
      if (is.null(result)) {
        message("failed to locate ", item, " in ", file)
      } else {
        locations[[section]]$items[[item]] <- c(
          result[names(result) != "values"],
          list(mismatched = names(which(!cds_check_sums(item, result$values))))
        )
      }
      slots <- structure(as.list(rep(NA_real_, length(cds_slots[[item]]))), names = cds_slots[[item]])
      slots[names(result$values)] <- result$values
      names(slots) <- paste(item, names(slots), sep = "_")
      values <- c(values, slots)
    }
  }
  if (!length(locations)) stop("failed to locate any items in ", file, call. = FALSE)
  list(locations = locations, values = values)
}

# Locates an item, and parses its lines after removing page headers and footers.
cds_extract_item <- function(school, text, item, text_lower = tolower(text)) {
  location <- cds_locate_item(text_lower, item)
  if (is.null(location)) {
    return(NULL)
  }
  lines <- seq(location$start, location$end)
  is_noise <- grepl(paste(c(
    "^[^\\w$]*(?:cds[^ ]*)?\\s*(?:p\\s*a\\s*g\\s*e\\s*\\|?\\s*)?(?!0\\b)\\d{1,3}(?: of \\d+)?\\W*$",
    "\\bpage\\s+[a-z]?-?\\d+(?:\\s+of\\s+\\d+)?\\s*$",
    "^\\W*cds\\W+[a-j]\\W+\\d{1,3}\\s*$",
    "^\\s*\\d{1,3}\\s+\\d{1,2}-[a-z]{3}-\\d{2,4}\\s*$",
    "common data set(?! question| item)",
    paste0("^\\W*", tolower(school)),
    "https?://|www\\.",
    "\\bpage\\s+\\d+\\s+of\\s+\\d+\\s",
    "^\\s*\\d{1,2}/\\d{1,2}/\\d{2,4}\\s.*\\bcds\\b",
    "^\\s*(?:\\d{1,3}\\s+)?[a-z]*/?\\d{1,2}/\\d{1,2}/\\d{2,4}\\s*\\d*\\s*$",
    "^\\W*(?:last )?(?:updated?|revised)\\b",
    "(?:jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[a-z]* (?:\\d{1,2}, )?\\d{4}\\s*\\d*$"
  ), collapse = "|"), text_lower[lines], perl = TRUE)
  values <- cds_item_parsers[[item]](text[lines[!is_noise]])
  c(location, list(values = values[names(values) %in% cds_slots[[item]]]))
}

# Checks each reported total against its parts, where both are present.
cds_check_sums <- function(item, values) {
  groups <- paste(rep(c("men", "women", "other", "unknown"), each = 2L), c("full", "part"), sep = "_")
  parts <- if (item == "B1") {
    c(
      unlist(lapply(groups, function(g) {
        structure(list(
          paste(g, c("new", "first", "other"), "undergrad", sep = "_"),
          paste(g, c("degree", "credit"), "undergrad", sep = "_"),
          paste(g, c("new", "other"), "professional", sep = "_"),
          paste(g, c("new", "other", "credit"), "grad", sep = "_"),
          paste(g, "total", c("undergrad", "professional", "grad"), sep = "_")
        ), names = paste(g, c("degree_undergrad", "total_undergrad", "total_professional", "total_grad", "total"), sep = "_"))
      }), FALSE),
      list(
        undergrad = paste0(groups, "_total_undergrad"),
        grad = paste0(groups, "_total_", rep(c("professional", "grad"), each = length(groups))),
        total = c("undergrad", "grad")
      )
    )
  } else if (item == "H1") {
    unlist(lapply(c("need", "non_need"), function(type) {
      structure(list(
        paste0(type, "_scholarship_", c("federal", "state", "institutional", "external")),
        paste0(type, "_self_", c("loan", "federal", "other"))
      ), names = paste0(type, c("_scholarship_total", "_self_total")))
    }), FALSE)
  }
  parts <- parts[names(parts) %in% names(values)]
  parts <- parts[vapply(parts, function(p) any(p %in% names(values)), TRUE)]
  vapply(names(parts), function(total) {
    found <- unlist(values[names(values) %in% parts[[total]]])
    # professional programs are not always included with graduate
    sums <- c(sum(found), if (total == "grad") sum(found[!grepl("professional", names(found), fixed = TRUE)]))
    any(abs(sums - values[[total]]) < 4)
  }, TRUE)
}

# Reads in lines of text, standardized to single-width characters.
cds_read_text <- function(file, ocr = FALSE) {
  text <- if (grepl("json$", file, ignore.case = TRUE)) {
    cds_read_markdown(file)
  } else if (grepl("pdf$", file, ignore.case = TRUE)) {
    unlist(strsplit((if (ocr) pdftools::pdf_ocr_text else pdftools::pdf_text)(file), "\n", fixed = TRUE))
  } else {
    readLines(file, warn = FALSE, encoding = "UTF-8")
  }
  text <- gsub("[\u2010-\u2015\u2212\u2796\u00ad]", "-", iconv(enc2utf8(text), "UTF-8", "UTF-8", " "))
  text <- gsub("[\u2018\u2019\u02bc]", "'", gsub("[\u201c\u201d]", '"', text))
  text <- gsub("\ufb01", "fi", gsub("\ufb00", "ff", gsub("\ufb03", "ffi", text)))
  text <- cds_decode_text(gsub("[^ -~]", " ", text))
  # some forms repeat all answers as a list next to the original tables
  if (sum(grepl("\\S\\s{2,}[A-J]\\.\\d{3}\\s", text, perl = TRUE)) > 5L) {
    text <- sub("(?:^|\\s+)[A-J]\\.\\d{3}\\s.*$", "", text, perl = TRUE)
  }
  text[grepl("[^ ]", text)]
}

# Finds the lines containing an item's table, based on a line within the table (anchor).
cds_locate_item <- function(text, item) {
  patterns <- list(
    B1 = c(
      start = "^\\W*(?:cds[ -]*)?b1\\b|institutional enrollment",
      anchor = "other first[- ]|degree[- ]+seeking,? first",
      end = "racial|^\\W*(?:cds[ -]*)?b3\\b"
    ),
    G1 = c(
      start = "^\\W*(?:cds[ -]*)?g1\\b|full[- ]time,? tuition,? (?:and )?(?:required )?fees|do not include optional fees",
      anchor = "in[- ]+district|(?:private|public) institution|undergraduates?\\s*$",
      end = "^\\W*(?:cds[ -]*)?g2\\b|credits per term"
    ),
    G5 = c(
      start = "^\\W*(?:cds[ -]*)?g5\\b|estimated expenses|residents\\s+commuters|commuters\\s+commuters",
      anchor = "books",
      end = "^\\W*(?:cds[ -]*)?g6\\b|per[- ]credit"
    ),
    H1 = c(
      start = "^\\W*(?:cds[ -]*)?h1\\b|aid awarded to enrolled",
      anchor = "total scholarships|student loans",
      end = "^\\W*(?:cds[ -]*)?h2a?\\b|number of enrolled|awarded aid"
    )
  )[[item]]
  hits <- lapply(patterns, grep, text, perl = TRUE)
  for (anchor in hits$anchor) {
    start <- hits$start[hits$start <= anchor]
    if (length(start) && anchor - start[[length(start)]] < 70L) {
      # start from the first mention in a continuous set
      from <- length(start)
      while (from > 1L && start[[from]] - start[[from - 1L]] < 45L) from <- from - 1L
      end <- hits$end[hits$end > anchor]
      return(list(
        start = start[[from]],
        end = min(if (length(end)) end[[1L]] - 1L else length(text), anchor + 150L)
      ))
    }
  }
  NULL
}

# Finds the starting year by agreement between the file name, the B1 reporting date, and titles,
# any of which may be left over from another year.
cds_find_year <- function(text, file) {
  text <- gsub("\\s+", " ", paste(text, collapse = " "))
  first_years <- function(pattern, x) {
    found <- regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1L]]
    digits <- gsub("[^0-9]", "", found)
    start <- as.integer(substring(digits, 1L, nchar(digits) - 2L))
    # years are either 2 or 4 digits, and should be consecutive
    start <- ifelse(start > 9999L, start %/% 100L, start)
    start <- start[which((start + 1L) %% 100L == as.integer(substring(digits, nchar(digits) - 1L)))]
    ifelse(start < 100L, start + ifelse(start > 90L, 1900L, 2000L), start)
  }
  pair <- "(?:19|20)\\d\\d ?[-/] ?(?:19|20)?\\d\\d(?!\\d)"
  name <- gsub("%20", " ", basename(file), fixed = TRUE)
  from_name <- first_years("(?<!\\d)(?:19|20)\\d\\d[-_ ]*(?:19|20)?\\d\\d(?!\\d)", name)
  if (!length(from_name)) from_name <- first_years("(?<!\\d)\\d\\d[-_ ]?\\d\\d(?!\\d)", name)
  date <- regmatches(text, regexpr("reporting date or as of [a-z]+ \\d*,? ?\\d{4}", text))
  titles <- table(first_years(paste0(
    "(?:common data set|\\bcds)[^a-z0-9]{0,6}", pair, "|", pair, "[^a-z0-9]{0,6}common data set"
  ), gsub("(?:of|for|fall|academic|year) ", "", text)))
  if (!length(titles)) titles <- table(first_years(pair, text))
  candidates <- as.integer(c(
    if (length(from_name)) from_name[[1L]],
    if (length(date)) sub("^.*(\\d{4})$", "\\1", date),
    if (length(titles)) names(titles)[[which.max(titles)]]
  ))
  if (!length(candidates)) {
    return(NA_integer_)
  }
  candidates[[which.max(tabulate(match(candidates, candidates), length(candidates)))]]
}

# Reads in Mistral results, with markdown tables converted to aligned text.
cds_read_markdown <- function(file) {
  text <- unlist(strsplit(vapply(
    jsonlite::read_json(file)$pages, "[[", "", "markdown"
  ), "\n+"))
  # some values are in LaTeX, with spaces between characters
  text <- gsub("<br>", " ", sub("^#+\\s+", "", text), fixed = TRUE)
  text <- gsub("\\\\[a-z]+\\s?(?=\\{)|[{}]|\\\\(?=[$%])", "", text, perl = TRUE)
  text <- gsub("(?<=[0-9,]) (?=[0-9,]+(?:[ $|]|$))|(?<=[0-9]) (?=, ?[0-9])", "", text, perl = TRUE)
  is_table <- grepl("^\\|", text)
  is_divider <- is_table & grepl("--", text, fixed = TRUE) & !grepl("[A-Za-z0-9]", text)
  text <- text[!is_divider]
  table_lines <- which(is_table[!is_divider])
  for (rows in split(table_lines, cumsum(c(1L, diff(table_lines)) != 1L))) {
    cells <- strsplit(sub("^\\|\\s*", "", text[rows]), "\\s*\\|\\s*")
    text[rows] <- ""
    for (column in seq_len(max(lengths(cells)))) {
      values <- vapply(cells, function(r) if (length(r) < column) "" else r[[column]], "")
      text[rows] <- paste0(text[rows], values, strrep(" ", max(nchar(values)) - nchar(values) + 3L))
    }
  }
  # sets of totals are sometimes separated from their labels
  is_value <- grepl("^[0-9][0-9,]*\\s*$", text)
  starts <- which(is_value & !c(FALSE, is_value[-length(is_value)]))
  for (start in starts) {
    n <- match(FALSE, c(is_value, FALSE)[-seq_len(start)])
    labels <- start - rev(seq_len(n))
    if (n > 1L && labels[[1L]] > 0L && all(grepl("^[^0-9]*\\btotal\\b[^0-9]*$", text[labels], ignore.case = TRUE))) {
      values <- seq(start, start + n - 1L)
      text[labels] <- paste0(text[labels], "    ", text[values])
      text[values] <- ""
    }
  }
  text
}

# Some fonts have the wrong character codes, which leaves letters shifted by 29 places, without spaces.
cds_decode_text <- function(lines) {
  if (!any(grepl("7RWDO|6WXGHQW|&RPPRQ|JUDGXDWH|ILUVW", lines))) {
    return(lines)
  }
  terms <- paste0(
    "total|undergrad|graduate|student|gender|unknown|another|degree|seeking|first|year|other|men|full|",
    "part|time|enroll|instit|federal|state|scholar|grant|loan|need|parent|tuition|fees|food|housing|room|",
    "board|required|books|suppl|transport|expense|resident|commuter|athletic|award|self|help|work|aid|",
    "common|data|external|campus|home|private|public|district|address|information|elsewhere|report|racial|minimum|maximum|estimated|applicable|^(?:set|not|and)$"
  )
  # check marks and bullets
  lines <- sub("^(\\s*)9(?=\\s|$)", "\\1 ", lines, perl = TRUE)
  found <- gregexpr("[!-\\]]{3,}(?![a-z])", lines, perl = TRUE)
  has_any <- which(vapply(found, "[[", 0L, 1L) != -1L)
  lines[has_any] <- vapply(has_any, function(i) {
    line <- lines[[i]]
    runs <- regmatches(line, found[i])[[1L]]
    decoded <- vapply(runs, function(run) intToUtf8(utf8ToInt(run) + 29L), "")
    is_text <- grepl("^[A-Za-z]+$", decoded) & grepl(terms, decoded, perl = TRUE, ignore.case = TRUE) & grepl("[a-z]{2}", decoded)
    if (!any(is_text)) {
      return(line)
    }
    runs[is_text] <- paste0(gsub("(?<=[a-z])(?=[A-Z])", " ", decoded[is_text], perl = TRUE), "~")
    regmatches(line, found[i]) <- list(runs)
    line <- gsub("~", " ", gsub("~(?= |$)", "", line, perl = TRUE), fixed = TRUE)
    # keep values under their headers
    extra <- nchar(line) - nchar(lines[[i]])
    sub(sprintf("(?<=\\S)(\\s{2,}) {%d}(?=\\s*\\S)", extra), "\\1", line, perl = TRUE)
  }, "")
  gsub("*raduate", "Graduate", lines, fixed = TRUE)
}
