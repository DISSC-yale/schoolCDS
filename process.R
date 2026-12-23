library(schoolCDS)
source_dir <- "reports"
sources <- read.csv("reports/sources.csv")

cluster <- parallel::makeCluster(max(1L, parallel::detectCores() - 2L))

# collect new reports
collection_log <- parallel::parLapplyLB(cluster, split(sources, sources$school), function(source, source_dir) {
  log <- character()
  school <- source$school[[1L]]
  filter <- source$filter[[1L]]
  withCallingHandlers(
    {
      tryCatch(
        schoolCDS::cds_get_links(school, source_dir, source$url, TRUE, if (!filter %in% c(NA, "")) filter),
        error = function(e) warning("failed to retrieve links for ", school, ": ", e$message)
      )
      if (file.exists(paste0(source_dir, "/record/", school, "/links.json"))) {
        tryCatch(
          schoolCDS::cds_get_reports(school, source_dir),
          error = function(e) warning("failed to retrieve reports for ", school, ": ", e$message)
        )
      }
    },
    message = function(m) {
      log <<- c(log, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      log <<- c(log, paste0("  ! ", conditionMessage(w), "\n"))
      invokeRestart("muffleWarning")
    }
  )
  log
}, source_dir, chunk.size = 1L)
for (log in collection_log) message(grep("retrieved", log, value = TRUE, invert = TRUE))

# reformat Mistral results
for (file in list.files("reports/mistral", recursive = TRUE, full.names = TRUE)) {
  out_file <- sub("mistral", "mistral_text", sub("json", "md", file))
  dir.create(dirname(out_file), FALSE)
  write(paste(vapply(
    jsonlite::read_json(file)$pages, "[[", "", "markdown"
  ), collapse = "\n"), out_file)
}

# process reports
reports <- do.call(rbind, lapply(
  list.files(source_dir, "manifest", recursive = TRUE, full.names = TRUE), function(manifest_file) {
    school <- basename(dirname(manifest_file))
    manifest <- jsonlite::read_json(manifest_file)
    do.call(rbind, lapply(names(manifest), function(file) {
      data.frame(
        school = school,
        source = manifest[[file]]$url,
        md5 = manifest[[file]]$md5,
        retrieved = manifest[[file]]$retrieved,
        text = file.path(source_dir, "text", school, sub("\\.(?:pdf|xls[xm]?)$", ".txt", file, ignore.case = TRUE)),
        mistral = file.path(source_dir, "mistral", school, sub("\\.pdf$", ".json", file, ignore.case = TRUE))
      )
    }))
  }
))
reports <- reports[file.exists(reports$text), ]
reports <- reports[!duplicated(reports[c("school", "md5")]) & !duplicated(reports$text), ]
process_log <- parallel::parLapplyLB(cluster, split(reports, seq_len(nrow(reports))), function(report) {
  tryCatch(
    schoolCDS::cds_process_report(report$school, report$text, alternate = report$mistral),
    error = function(e) e$message
  )
}, chunk.size = 1L)
parallel::stopCluster(cluster)
names(process_log) <- reports$text
failed <- vapply(process_log, is.character, TRUE)
for (file in reports$text[failed]) message("failed to process ", file, ": ", process_log[[file]])

cds_data <- cbind(
  reports[!failed, c("school", "source", "md5", "retrieved")],
  processed = date(),
  do.call(rbind, unname(lapply(process_log[!failed], function(report) as.data.frame(report$values))))
)

# combine reports from the same school and year
is_value <- grepl("^[A-Z][0-9]_", colnames(cds_data))
items <- split(colnames(cds_data)[is_value], substr(colnames(cds_data)[is_value], 1L, 2L))
cds_data <- cds_data[rowSums(!is.na(cds_data[is_value])) != 0L, ]
cds_data <- do.call(rbind, lapply(split(cds_data, cds_data$school), function(reports) {
  # reports with the wrong year in their text can overlap with others
  name_years <- suppressWarnings(as.integer(
    sub("^[^#]*?((?:19|20)[0-9]{2}).*$", "\\1", basename(reports$source), perl = TRUE)
  ))
  misdated <- which(
    reports$year %in% reports$year[duplicated(reports$year)] & !duplicated(reports[is_value]) &
      !(name_years %in% reports$year) & abs(name_years - reports$year) == 1L
  )
  reports$year[misdated] <- name_years[misdated]
  do.call(rbind, lapply(split(reports, reports$year), function(versions) {
    if (nrow(versions) == 1L) {
      return(versions)
    }
    # sections may be in separate files, which are added to the most complete
    has_item <- do.call(cbind, lapply(items, function(columns) rowSums(!is.na(versions[columns])) != 0L))
    order <- order(rowSums(has_item), rowSums(!is.na(versions[is_value])), decreasing = TRUE)
    versions <- versions[order, ]
    has_item <- has_item[order, ]
    is_partial <- rowSums(has_item) < rowSums(has_item)[[1L]] | rowSums(has_item) < 3L
    is_partial[[1L]] <- FALSE
    for (i in which(is_partial)) {
      added <- has_item[i, ] & !has_item[1L, ]
      if (any(added)) {
        versions[1L, unlist(items[added])] <- versions[i, unlist(items[added])]
        for (column in c("source", "md5")) versions[[column]][[1L]] <- paste(versions[[column]][c(1L, i)], collapse = " ")
        has_item[1L, ] <- has_item[1L, ] | added
      }
    }
    versions <- versions[!is_partial, ]
    versions[!duplicated(versions[is_value]), ]
  }))
}))
rownames(cds_data) <- NULL
save(cds_data, file = "data/cds_data.rda", compress = "xz")
write.csv(cds_data, "docs/cds_data.csv", row.names = FALSE)
