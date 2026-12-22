test_that("table extraction works", {
  table <- c(
    "                                        FIRST-YEAR      UNDERGRADUATES",
    "PRIVATE INSTITUTION:                       $50,000             $49,000",
    "In-state (out-of-district):               $12, 248             $12,248",
    "NONRESIDENT ALIENS:                                            $30,000",
    "                                            $1,500              $1,500",
    "Required fees:",
    "Room and board                         $9,000-$9,500            $9,250",
    "(on-campus):",
    "Room only                                      N/A              $5,000",
    "Board only (on-campus",
    "meal plan):                                 $4,250              $4,250"
  )
  rows <- list(
    private = "private inst[a-z]*", state = c("in-state", "district\\):?"), alien = "nonresident",
    fees = "required fees", food_room = c("room and board", "campus\\):?"), room = "room only",
    food = c("board only", "plan\\):?")
  )
  columns <- c(first = "first-year", all = "undergraduates")
  values <- cds_table_parser(table, rows, columns)
  expect_identical(values[order(names(values))], list(
    all_alien = 30000, all_fees = 1500, all_food = 4250, all_food_room = 9250,
    all_private = 49000, all_room = 5000, all_state = 12248,
    first_fees = 1500, first_food = 4250, first_private = 50000, first_state = 12248
  ))
  expect_identical(cds_table_parser("no table", rows, columns), list())
})

enrollment <- c(
  "Example College",
  "Common Data Set 2009-2010",
  "B1. Institutional Enrollment - Men and Women Provide numbers of students for each of the",
  "following categories as of the institution's official fall reporting date or as of October 15, 2009.",
  "                                      FULL-TIME              PART-TIME",
  "                                    Men      Women         Men      Women",
  "Undergraduates",
  "Degree-seeking, first-time",
  "freshmen                            100        110           1          2",
  "Other first-year, degree-",
  "seeking                              10         11           3          4",
  "All other degree-seeking            300        330           5          6",
  "Total degree-seeking                410        451           9         12",
  "All other undergraduates",
  "enrolled in credit courses                       1                      2",
  "Total undergraduates                410        452           9         14",
  "Graduate",
  "Degree-seeking, first-time           20         21           -          3",
  "All other degree-seeking             30         31                      4",
  "                 Page 2 of 30",
  "All other graduates enrolled",
  "in credit courses                     1          2           3          4",
  "Total graduate                       51         54           3         11",
  "Total all undergraduates: 885",
  "Total all graduate: 119",
  "GRAND TOTAL ALL STUDENTS: 1,004",
  "B2. Enrollment by Racial/Ethnic Category."
)
costs <- c(
  "G5. Provide the estimated expenses for a typical full-time undergraduate student:",
  "                                 Residents         Commuters            Commuters",
  "                                                (living at home)   (not living at home)",
  "Books and supplies                 $1,000             $1,000              $1,000",
  "Room only                                                                 $6,000",
  "Board only                                            $1,500              $3,000",
  "Transportation                $100 - $900               $800         $100 - $900",
  "Other expenses                     $1,200             $1,200              $1,200",
  "G6. Undergraduate per-credit-hour charges"
)
aid <- c(
  "H1. Enter total dollar amounts awarded to enrolled full-time and less than full-time students",
  "                                                     Need-based       Non-need-based",
  "                                                         $                  $",
  "Scholarships/Grants",
  "Federal                                              $1,000,000            $10,000",
  "State (i.e., all states, not only the state in",
  "which your institution is located)                     $500,000                 $0",
  "Institutional: Endowed scholarships, annual gifts",
  "(which are reported below)                           $9,000,000         $2,000,000",
  "Scholarships/grants from external sources",
  "(e.g., Kiwanis) not awarded by the college             $250,000           $300,000",
  "Total Scholarships/Grants                           $10,750,000         $2,310,000",
  "Self-Help",
  "Student loans from all sources (excluding",
  "parent loans)                                        $2,000,000           $900,000",
  "Federal Work-Study                                     $400,000",
  "Total Self-Help                                      $2,400,000           $900,000",
  "Parent Loans                                                              $700,000",
  "Athletic Awards                                              $0            $80,000",
  "H2. Number of Enrolled Students Receiving Aid"
)

test_that("reports are processed", {
  file <- tempfile(fileext = ".txt")
  writeLines(c(enrollment, costs, aid), file)
  expect_message(report <- cds_process_report("Example College", file), "failed to locate G1")
  values <- report$values
  item_values <- function(item) {
    found <- values[startsWith(names(values), item) & !is.na(values)]
    structure(found, names = sub("^.._", "", names(found)))
  }
  expect_identical(names(report$locations), c("B", "G", "H"))
  expect_true(values$year == 2009L)
  expect_identical(
    unlist(values[c("B1_undergrad", "B1_grad", "B1_total")], use.names = FALSE), c(885, 119, 1004)
  )
  expect_identical(values$B1_women_full_new_undergrad, 110)
  expect_identical(values$B1_women_part_credit_undergrad, 2)
  expect_identical(values$B1_men_part_new_grad, NA_real_)
  expect_identical(values$B1_women_part_other_grad, 4)
  expect_identical(values$G1_first_year_private, NA_real_)
  expect_identical(values$G5_commuter_home_food, 1500)
  expect_identical(values$G5_resident_transport, NA_real_)
  expect_identical(values$G5_commuter_home_transport, 800)
  expect_identical(values$G5_commuter_not_home_room, 6000)
  expect_identical(values$H1_need_scholarship_institutional, 9e6)
  expect_identical(values$H1_non_need_scholarship_state, 0)
  expect_identical(values$H1_need_self_federal, 4e5)
  expect_identical(values$H1_need_parent_loan, NA_real_)
  expect_identical(values$H1_non_need_parent_loan, 7e5)
  expect_true(all(cds_check_sums("B1", item_values("B1"))))
  expect_true(all(cds_check_sums("H1", item_values("H1"))))
  expect_error(cds_process_report("Example College", "missing.txt"), "does not exist")
})

test_that("alternate versions are used for missing items", {
  file <- tempfile(fileext = ".txt")
  writeLines(c(enrollment, aid), file)
  alternate <- tempfile(fileext = ".json")
  jsonlite::write_json(list(pages = list(list(markdown = paste(c(
    "# Common Data Set 2009-2010",
    "G5. Provide the estimated expenses for a typical full-time undergraduate student:",
    "|  | Residents | Commuters <br> (living at home) | Commuters <br> (not living at home) |",
    "| :-- | :--: | :--: | :--: |",
    "| Books and supplies | $\\$ 1,000$ | $\\$ 1,100$ | $\\$ 1,200$ |",
    "| Room only |  |  | $\\$ 6,000$ |",
    "| Transportation | varies | $\\$ 800$ | $\\$ 700$ |",
    "| Other expenses | $\\$ 1,200$ | $\\$ 1,200$ | $\\$ 1,200$ |",
    "G6. Undergraduate per-credit-hour charges"
  ), collapse = "\n")))), alternate, auto_unbox = TRUE)
  report <- suppressMessages(cds_process_report("Example College", file, alternate = alternate))
  expect_identical(report$locations$G$items$G5$file, alternate)
  expect_identical(report$values$G5_resident_book_supplies, 1000)
  expect_identical(report$values$G5_commuter_not_home_room, 6000)
  expect_identical(report$values$G5_commuter_not_home_transport, 700)
  expect_null(report$locations$B$items$B1$file)
  expect_identical(report$values$B1_total, 1004)
})

skip_if(!grepl("R_LIBS", getwd(), fixed = TRUE), "not downloading file")

test_that("full extraction works", {
  file <- tempfile(fileext = ".pdf")
  download.file(
    "https://oir.yale.edu/sites/default/files/cds_yale_2023-24_vf_20240320.pdf", file,
    mode = "wb"
  )
  if (file.exists(file)) {
    values <- cds_process_report("Yale University", file)$values
    expect_true(values$year == 2023L)
    expect_identical(
      as.integer(values[c("B1_undergrad", "B1_grad", "B1_total")]),
      c(6818L, 8263L, 15081L)
    )
    expect_true(values$B1_men_full_new_undergrad == 785L)
    expect_true(values$G1_total == 87150L)
    expect_true(values$G1_first_year_private == 67250L)
    expect_true(values$G5_resident_book_supplies == 3700L)
    expect_true(values$H1_need_scholarship_federal == 9661257L)
    expect_true(values$H1_non_need_parent_loan == 8334604L)
  }
})
