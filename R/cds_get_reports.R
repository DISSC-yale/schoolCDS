#' Download CDS Reports
#'
#' Download the CDS reports (PDF or Excel files) from a given school,
#' using URLs retrieved with \code{\link{cds_get_links}}.
#'
#' @param school Name of the school.
#' @param out_dir Path to an output directory, which should contain the output of
#'   \code{\link{cds_get_links}} in a \code{record/{school}} sub-directory.
#' @param extract Logical; if \code{FALSE}, will not save text from the report file.
#' @param check Logical; if \code{FALSE}, will not check if the file is a Common Data Set report.
#' @param overwrite Logical; if \code{TRUE}, will always try to download all reports.
#' @param verbose Logical; if \code{FALSE}, will not show status messages.
#' @examples
#' if (dir.exists("../../reports")) {
#'   manifest <- cds_get_reports("Yale University", "../../reports")
#'   manifest[1:2]
#' }
#' @return A list with an entry for each report, which is also saved as
#' \code{\{out_dir\}/record/\{school\}/manifest.json}:
#' \itemize{
#'   \item \strong{\code{url}}: Link to the report.
#'   \item \strong{\code{retrieved}}: Time the report was downloaded.
#'   \item \strong{\code{md5}}: MD5 sum of the report.
#' }
#' @export

cds_get_reports <- function(
  school, out_dir, extract = TRUE, check = TRUE, overwrite = FALSE, verbose = TRUE
) {
  dirs <- paste0(out_dir, "/", c("raw", "text", "record"), "/", school, "/")
  for (d in dirs) dir.create(d, FALSE, TRUE)
  links_file <- paste0(dirs[[3L]], "links.json")
  if (!file.exists(links_file)) {
    stop(paste0(
      "links file (", links_file, ") does not exist;\n",
      "use `get_report_links(", school, ", <url listing reports>, ", out_dir, ")` to create it."
    ))
  }
  links <- unlist(jsonlite::read_json(links_file)$links)
  manifest_file <- paste0(dirs[[3L]], "manifest.json")
  manifest <- if (file.exists(manifest_file)) jsonlite::read_json(manifest_file) else list()
  if (verbose) message("checking ", length(links), " files from ", school, "...")

  # assign file names
  is_file <- "\\.(?:pdf|xls[xm]?)$"
  recorded <- match(links, vapply(manifest, "[[", "", "url"))
  file_names <- names(manifest)[recorded]
  for (i in which(is.na(recorded))) {
    parts <- strsplit(sub("^https?://", "", sub("[?#].*$", "", links[[i]])), "/", fixed = TRUE)[[1L]]
    if (grepl("#", links[[i]], fixed = TRUE)) parts <- c(parts, utils::URLdecode(sub("^.*#", "", links[[i]])))
    parts <- gsub("[^A-Za-z0-9._%() +&,'-]+", "_", rev(parts))
    name <- parts[[1L]]
    if (!(name %in% names(manifest)) && !grepl(is_file, name, ignore.case = TRUE)) {
      name <- paste0(
        if (!grepl("[0-9]{2}|cds", name, ignore.case = TRUE)) paste0(parts[[2L]], "_"),
        substr(name, 1L, 80L), if (grepl("/:x:/|/spreadsheets/", links[[i]])) ".xlsx" else ".pdf"
      )
    }
    same_name <- which(utils::URLdecode(name) == vapply(names(manifest), utils::URLdecode, ""))
    if (length(same_name)) name <- names(manifest)[[same_name[[1L]]]]
    if (name %in% file_names) name <- paste0(parts[[2L]], "_", name)
    if (name %in% file_names) name <- sub("(?=\\.[a-z]+$)", paste0("_", i), name, perl = TRUE, ignore.case = TRUE)
    file_names[[i]] <- name
  }

  # each section is sometimes in a separate file
  is_report <- paste0(
    "address\\s+information|standards and definitions of data items|institutional\\s+enrollment\\W+(?:wo)?m|",
    "aid\\s+awarded\\s+to\\s+enrolled|expenses\\s+for\\s+a\\s+typical|tuition,\\s+required\\s+fees"
  )
  for (i in seq_along(links)) {
    link <- links[[i]]
    file_name <- file_names[[i]]
    info <- manifest[[file_name]]
    if (is.null(info)) info <- list(url = link, retrieved = "", md5 = "", removed = FALSE)
    report_file <- paste0(dirs[[1L]], file_name)
    text_file <- paste0(dirs[[2L]], sub(is_file, ".txt", file_name, ignore.case = TRUE))
    if (
      overwrite || !file.exists(report_file) && !file.exists(text_file) &&
        !(isTRUE(info$removed) && info$url == link)
    ) {
      if (verbose) message("  - downloading ", file_name)
      info$url <- link
      info$removed <- FALSE
      download_file <- tempfile()
      Sys.sleep(.5)
      req <- tryCatch(
        curl::curl_fetch_disk(
          cds_download_url(link), download_file,
          curl::new_handle(connecttimeout = 15L, timeout = 120L, cookiefile = "")
        ),
        error = function(e) list(status_code = 0L)
      )
      type <- if (req$status_code == 200) cds_file_type(readBin(download_file, "raw", 4L)) else NA
      if (!is.na(type)) {
        if (type != "pdf" && !grepl("xls[xm]?$", file_name, ignore.case = TRUE)) {
          manifest[[file_name]] <- NULL
          file_name <- sub("\\.[a-z]+$", paste0(".", type), file_name, ignore.case = TRUE)
          report_file <- paste0(dirs[[1L]], file_name)
        }
        file.copy(download_file, report_file, TRUE)
        info$retrieved <- date()
        info$md5 <- unname(tools::md5sum(report_file))
        if (file.exists(text_file)) unlink(text_file)
      } else {
        # other failures may be temporary
        info$removed <- req$status_code %in% c(200L, 404L, 410L)
        warning(school, " request failed for ", file_name, " (", req$status_code, ")", call. = FALSE)
      }
      unlink(download_file)
    } else if (verbose) {
      message("  - ", file_name, " retrieved ", info$retrieved)
    }
    if (extract && file.exists(report_file) && !file.exists(text_file)) {
      text <- tryCatch(
        paste(cds_extract_text(report_file), collapse = "\n"),
        error = function(e) NULL
      )
      if (is.null(text)) {
        info$removed <- TRUE
        unlink(report_file)
        if (verbose) message("    failed to read file: ", link)
      } else if (!grepl("[A-Za-z]{3}", text)) {
        if (verbose) message("    file has no text, so needs Optical Character Recognition: ", link)
      } else if (check && !grepl(is_report, paste(cds_decode_text(strsplit(text, "\n", fixed = TRUE)[[1L]]), collapse = "\n"), ignore.case = TRUE)) {
        info$removed <- TRUE
        unlink(report_file)
        if (verbose) message("    file does not appear to be a Common Data Set report: ", link)
      } else {
        writeLines(text, text_file, useBytes = TRUE)
      }
    }
    manifest[[file_name]] <- info
    jsonlite::write_json(manifest, manifest_file, auto_unbox = TRUE, pretty = TRUE)
  }
  invisible(manifest)
}

# Converts links to the pages of files on common hosts to direct links.
cds_download_url <- function(link) {
  link <- utils::URLencode(sub("#.*$", "", link))
  if (grepl("docs\\.google\\.com/(?:spreadsheets|document)/", link)) {
    sub(
      "/(spreadsheets|document)/(?:u/[0-9]+/)?d/([^/?]+).*$",
      paste0("/\\1/d/\\2/export?format=", if (grepl("spreadsheets", link)) "xlsx" else "pdf"), link
    )
  } else if (grepl("drive\\.google\\.com", link)) {
    sub("google\\.com/.*(?:/d/|[?&]id=)([^/&?]+).*$", "google.com/uc?export=download&id=\\1", link)
  } else if (grepl("\\.box\\.com/s/", link)) {
    sub("/s/([^/?]+).*$", "/shared/static/\\1.pdf", link)
  } else if (grepl("sharepoint\\.com/:[bx]:/", link)) {
    paste0(link, if (grepl("?", link, fixed = TRUE)) "&" else "?", "download=1")
  } else if (grepl("dropbox\\.com/", link)) {
    paste0(sub("[?&]dl=0", "", link), if (grepl("?", sub("[?&]dl=0", "", link), fixed = TRUE)) "&" else "?", "dl=1")
  } else {
    link
  }
}

# Extracts lines of text, with aligned columns.
cds_extract_text <- function(file) {
  if (!grepl("xls[xm]?$", file, ignore.case = TRUE)) {
    lines <- unlist(strsplit(pdftools::pdf_text(file), "\n", fixed = TRUE))
    # some files repeat lines, or are excessively wide
    lines <- sub("\\s+$", "", lines)
    is_repeat <- duplicated(lines) & nchar(lines) > 60L
    if (sum(is_repeat) > 1000L) lines <- lines[!is_repeat]
    scale <- max(nchar(lines), 0L, na.rm = TRUE) / 400
    if (scale > 2) {
      lines <- vapply(lines, function(line) {
        cells <- gregexpr("\\S+(?: \\S+)*", line, perl = TRUE)[[1L]]
        if (cells[[1L]] == -1L) {
          return("")
        }
        text <- regmatches(line, list(cells))[[1L]]
        out <- ""
        for (i in seq_along(text)) {
          out <- paste0(out, strrep(" ", max(if (i > 1L) 3L else 0L, cells[[i]] %/% scale - nchar(out))), text[[i]])
        }
        out
      }, "", USE.NAMES = FALSE)
    }
    return(lines)
  }
  sheets <- grep("definition", readxl::excel_sheets(file), ignore.case = TRUE, value = TRUE, invert = TRUE)
  lines <- unlist(lapply(sheets, function(sheet) {
    cells <- suppressMessages(as.matrix(readxl::read_excel(file, sheet, col_names = FALSE, col_types = "text")))
    if (!length(cells)) {
      return("")
    }
    cells[is.na(cells)] <- ""
    cells[] <- trimws(gsub("\\s+", " ", cells))
    is_long <- grepl("^-?[0-9]*\\.[0-9]{3,}(?:E-?[0-9]+)?$", cells)
    cells[is_long] <- format(round(as.numeric(cells[is_long]), 2), scientific = FALSE, trim = TRUE)
    # some forms are a list of questions and answers, followed by other information
    answers <- which(cells == "Answer", arr.ind = TRUE)
    if (nrow(answers)) cells <- cells[, seq_len(answers[1L, 2L]), drop = FALSE]
    # or repeat all answers as a list next to the original tables
    is_list <- which(colSums(matrix(grepl("^[A-J]\\.[0-9]{3}$", cells), nrow(cells))) > 5L)
    if (length(is_list) && is_list[[1L]] > 2L) cells <- cells[, seq_len(is_list[[1L]] - 1L), drop = FALSE]
    cells <- cells[, colSums(cells != "") != 0L, drop = FALSE]
    # longer text usually spans multiple columns
    for (column in seq_len(ncol(cells))) {
      width <- nchar(cells[, column])
      cells[, column] <- sprintf("%-*s", max(width[width < 130L], 1L), cells[, column])
    }
    trimws(apply(cells, 1L, paste, collapse = "   "), "right")
  }))
  is_repeat <- duplicated(lines) & nchar(lines) > 60L
  if (sum(is_repeat) > 1000L) lines[!is_repeat] else lines
}
