library(schoolCDS)
source_dir <- "reports"
sources <- read.csv("reports/sources.csv")

# collect links
for (i in seq_len(nrow(sources))) {
  source <- sources[i, ]
  message("retrieving links for ", source$school, "...")
  cds_get_links(source$school, source_dir, source$url)
}

# download reports
for (school in sources$school) {
  cds_get_reports(school, source_dir)
}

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
        text = file.path(source_dir, "text", school, sub("pdf$", "txt", file, ignore.case = TRUE)),
        mistral = file.path(source_dir, "mistral", school, sub("pdf$", "json", file, ignore.case = TRUE))
      )
    }))
  }
))
reports <- reports[!duplicated(reports[c("school", "md5")]) & file.exists(reports$text), ]
cluster <- parallel::makeCluster(max(1L, parallel::detectCores() - 2L))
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
rownames(cds_data) <- NULL
save(cds_data, file = "data/cds_data.rda", compress = "xz")
write.csv(cds_data, "docs/cds_data.csv", row.names = FALSE)
