#' Get CDS Links
#'
#' Scrape links to individual CDS reports from school websites, including any pages about the
#' Common Data Set that the initial page links to.
#'
#' @param school Name of the school.
#' @param out_dir Path to an output directory.
#' @param url Link to the school's CDS page, containing links to individual reports, or to a
#'   single report. Can also be a vector of links, if reports are listed on multiple pages.
#' @param overwrite Logical; if \code{TRUE}, will always try to retrieve fresh links,
#'   rather than using a previous pull.
#' @param filter A regular expression that addresses or labels of links must match, for pages that
#'   list the reports of multiple schools (such as each campus in a system).
#' @examples
#' if (dir.exists("../../reports")) {
#'   report_links <- cds_get_links(
#'     "Yale University", "../../reports", "https://oir.yale.edu/common-data-set"
#'   )
#'   report_links
#' }
#' @return A list, which is also saved as \code{\{out_dir\}/record/\{school\}/links.json}:
#' \itemize{
#'   \item \strong{\code{school}}: Name of the school.
#'   \item \strong{\code{url}}: Link to the school's CDS page.
#'   \item \strong{\code{retrieved}}: Time the links were retrieved.
#'   \item \strong{\code{links}}: A vector of extracted links. Labels are added to the end of
#'     links that do not include a file name (after \code{#}).
#' }
#' @export

cds_get_links <- function(school, out_dir, url = NULL, overwrite = FALSE, filter = NULL) {
  results_file <- paste0(out_dir, "/record/", school, "/links.json")
  if (overwrite || !file.exists(results_file)) {
    if (is.null(url)) stop("specify url", call. = FALSE)
    is_cds <- "cds|common.{0,3}data"
    is_year <- "(?:19|20)[0-9]{2}|[0-9]{2}[_-][0-9]{2}"
    links <- NULL
    for (page in url) {
      found <- tryCatch(cds_read_links(page), error = function(e) {
        if (length(url) == 1L) stop(e) else warning(school, ": ", e$message, call. = FALSE)
      })
      if (is.data.frame(found)) links <- rbind(links, found)
    }
    if (is.null(links)) stop("no links found", call. = FALSE)
    links <- links[!duplicated(links$url), ]
    # pages about the reports may be on the same site, or may be redirects to files
    sites <- unique(sub("^.*?([^.]+\\.[^.]+)$", "\\1", vapply(url, function(u) curl::curl_parse_url(u)$host, "")))
    pages <- which(
      !links$is_file & !grepl("\\.(?!edu|php|htm|asp|cfm|jsp)[a-z]{3,4}$|/feed/?$", links$url, perl = TRUE) &
        (
          grepl(is_cds, links$label) &
            grepl(paste0("^https?://[^/]*(?:", paste(sites, collapse = "|"), ")/"), links$url, perl = TRUE) |
            grepl("drive\\.google\\.com/drive/(?:u/\\d/)?folders/", links$url, perl = TRUE) & (links$on_cds | grepl(is_cds, links$label)) |
            grepl(is_cds, links$text) & grepl(is_year, links$text)
        ) & !(sub("/$", "", links$url) %in% sub("/$", "", url))
    )
    for (page in utils::head(pages, 40L)) {
      found <- tryCatch(cds_read_links(links$url[[page]]), error = function(e) NULL)
      if (is.data.frame(found)) {
        links <- rbind(links, found)
      } else if (!is.null(found)) {
        links$is_file[[page]] <- TRUE
      }
    }
    links <- links[
      links$is_file & !duplicated(links$url) &
        !grepl("//[^/]*(?:commondataset\\.org|collegeboard\\.org|adobe\\.com)", links$url),
    ]
    if (!is.null(filter)) links <- links[grepl(filter, paste(links$url, links$label), perl = TRUE, ignore.case = TRUE), ]
    is_report <- grepl(is_cds, links$label) | links$on_cds & !grepl("\\.pdf", links$url, ignore.case = TRUE)
    has_year <- grepl(is_year, links$label)
    if (any(is_report)) {
      # others may be named only by year
      links <- links[is_report | has_year & !grepl("[a-z]{4}", gsub("\\(?pdf\\)?", "", links$text)), ]
    } else if (any(has_year)) {
      links <- links[has_year, ]
    }
    if (!length(links$url)) {
      warning("no report links found for ", school, call. = FALSE)
      return()
    }
    # links to file hosts do not always include file names
    unnamed <- nzchar(links$text) & !grepl("\\.(?:pdf|xls[xm]?)(?:$|[?])", links$url, ignore.case = TRUE)
    links$url[unnamed] <- paste0(links$url[unnamed], "#", vapply(links$text[unnamed], utils::URLencode, "", TRUE))
    dir.create(dirname(results_file), FALSE, TRUE)
    res <- list(school = school, url = url, retrieved = date(), links = links$url)
    jsonlite::write_json(res, results_file, auto_unbox = TRUE, pretty = TRUE)
  } else {
    res <- jsonlite::read_json(results_file, simplifyVector = TRUE)
  }
  invisible(res)
}

# Extracts all links from a page, with their address and text as labels, and
# identifies those that might be to report files. If the page is a file, returns its type.
cds_read_links <- function(url) {
  if (grepl("\\.(?:pdf|xls[xm]?)$", url, ignore.case = TRUE)) {
    return(data.frame(url = url, text = "", label = tolower(basename(url)), is_file = TRUE, on_cds = TRUE))
  }
  url <- sub("^.*/folders/([^/?]+).*$", "https://drive.google.com/embeddedfolderview?id=\\1", url)
  req <- curl::curl_fetch_memory(url, curl::new_handle(connecttimeout = 15L, timeout = 60L, cookiefile = ""))
  if (req$status_code != 200) {
    stop("request failed: ", req$status_code, call. = FALSE)
  }
  type <- cds_file_type(req$content)
  if (!is.na(type)) {
    return(type)
  }
  page <- iconv(rawToChar(req$content[req$content != 0]), "UTF-8", "UTF-8", "")
  page <- gsub("\\\\(?:/|u002[Ff])", "/", gsub("&quot;", '"', page, fixed = TRUE))
  base <- regmatches(page, regexec("<base[^>]+href=[\"']([^\"']+)", page, ignore.case = TRUE))[[1L]][2L]
  base <- if (is.na(base)) req$url else curl::curl_parse_url(base, req$url)$url
  anchors <- regmatches(page, gregexpr(
    "(?is)<a\\s[^>]*?href\\s*=\\s*(?:\"[^\"]+\"|'[^']+')[^>]*>.*?</a>", page,
    perl = TRUE
  ))[[1L]]
  # not all files are linked to from anchors
  files <- regmatches(page, gregexpr(
    "(?i)(?<=[\"'])[^\"'<>\\s][^\"'<>\n]*\\.(?:pdf|xls[xm]?)(?:[?#][^\"'<>\\s]*)?(?=[\"'])", page,
    perl = TRUE
  ))[[1L]]
  links <- data.frame(
    url = c(gsub("^[\"']|[\"']$", "", sub("(?is)^.*?href\\s*=\\s*(\"[^\"]+\"|'[^']+').*$", "\\1", anchors, perl = TRUE)), files),
    text = c(gsub("(?s)<[^>]*>|\\s+|&nbsp;", " ", anchors, perl = TRUE), character(length(files))),
    html = c(anchors, files)
  )
  # links are sometimes only described by their titles
  title <- sub("(?is)^<a\\s[^>]*?title=\"([^\"]*)\".*$", "\\1", links$html, perl = TRUE)
  is_vague <- grepl("^\\W*(?:(?:view|open|download|pdf)\\W*)*$", links$text, ignore.case = TRUE) & title != links$html
  links$text[is_vague] <- gsub("&nbsp;", " ", title[is_vague], fixed = TRUE)
  links$text <- tolower(trimws(gsub("\\s+", " ", links$text)))
  links$url <- gsub("&#0?38;|&amp;", "&", trimws(links$url))
  links$url <- vapply(links$url, function(link) {
    tryCatch(sub("#.*$", "", curl::curl_parse_url(gsub(" ", "%20", link, fixed = TRUE), base)$url), error = function(e) "")
  }, "")
  links <- links[grepl("^http", links$url), ]
  if (!nrow(links)) {
    return(NULL)
  }
  links$label <- tolower(gsub("%20", " ", paste(basename(dirname(links$url)), basename(links$url), links$text), fixed = TRUE))
  links$on_cds <- grepl("cds|common.{0,3}data", tolower(url))
  is_cds <- links$on_cds | grepl("cds|common.{0,3}data|(?:19|20)[0-9]{2}.{1,3}[0-9]{2}", links$label)
  links$is_file <- grepl("\\.(?:pdf|xls[xm]?)(?:$|[?&/])", links$url, ignore.case = TRUE) |
    is_cds & grepl(paste0(
      "drive\\.google\\.com/(?:file|open|uc)|drive\\.usercontent\\.google|docs\\.google\\.com/(?:spreadsheets|document)/|",
      "\\.box\\.com/(?:s|v|shared)/|sharepoint\\.com/:[bx]:/|dropbox\\.com/(?:s|scl/fi)/"
    ), links$url) |
    grepl("cds|common.{0,3}data|(?:19|20)[0-9]{2}.{1,3}[0-9]{2}", links$label) & (
      grepl("/(?:download|attachment|media|document|file)s?(?:/[^/]*)?/?(?:\\?.*)?$|viewcontent\\.cgi", links$url, ignore.case = TRUE) |
        grepl("file-pdf|application/pdf", links$html)
    )
  links[!duplicated(links$url), c("url", "text", "label", "is_file", "on_cds")]
}

# Identifies report files from their first bytes.
cds_file_type <- function(content) {
  start <- content[1:4]
  if (identical(start, charToRaw("%PDF"))) {
    "pdf"
  } else if (identical(start, as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
    "xlsx"
  } else if (identical(start, as.raw(c(0xd0, 0xcf, 0x11, 0xe0)))) {
    "xls"
  } else {
    NA_character_
  }
}
