#' Common Data Set Extracts
#'
#' Extracted portions of school Common Data Set reports.
#'
#' @format A \code{data.frame} with a report in each row, and fields in each column.
#' A few columns contain metadata:
#' \describe{
#'   \item{school}{Name of the school.}
#'   \item{source}{URL of the original PDF file.}
#'   \item{md5}{MD5 hash of the original PDF file.}
#'   \item{retrieved}{Date downloaded.}
#'   \item{processed}{Date processed.}
#'   \item{year}{Starting year of the report (e.g., 2023 for 2023-2024).}
#' }
#' The rest are named first by section and item number (e.g., B1), then by a combination
#' of levels such as the part, column name, and row name from the original table.
#'
#' Values are as printed in each report, even where a report's totals do not match its parts.
#' They are \code{NA} where a report is blank, or gives something other than a single number
#' (such as a range). Totals are only included if they are in the report.
#'
#' Reports that were published as separate files for each section are combined, in which case
#' \code{source} and \code{md5} are separated by spaces. Some schools published multiple versions of a
#' year's report; each version is included if its values differ.
#'
#' Years refer to the report rather than to each value: Costs (G1 and G5) are generally for the
#' following academic year, and financial aid (H1) may be for the previous academic year.
#' @examples
#' cds_data[1:10, c(
#'   "school", "retrieved", "B1_men_full_new_undergrad", "B1_women_full_new_undergrad"
#' )]
"cds_data"
