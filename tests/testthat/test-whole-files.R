# What other sessions can read while a file of a project is being written.
#
# Inside the app, saveRDS() is replaced by a stand-in. Each time the app writes
# a file, the stand-in first leaves that file as a write that was cut short
# would leave it, reads the projects as other sessions would at that moment,
# and then writes the file in full.

a_record <- function(id, submitter_key = NA) {
  data.frame(row_id = NA_real_, id = id, submitter_key = submitter_key,
             baseline_hr30 = 35, stringsAsFactors = FALSE)
}

# Runs `write` with the stand-in in place. `read` is a list of functions, each
# of which reads something. Returns the names of the files that were written,
# and what each read gave at each write: "whole", "nothing" when it returned
# NULL, or "unreadable" when it stopped.
reads_during <- function(write, read) {
  written <- character()
  seen <- character()
  assign("saveRDS", function(object, file, ...) {
    written <<- c(written, basename(file))
    writeBin(as.raw(0), file)
    for (one in read) {
      result <- "unreadable"
      utils::capture.output(result <- tryCatch(
        if (is.null(one())) "nothing" else "whole",
        error = function(e) "unreadable"
      ))
      seen <<- c(seen, result)
    }
    base::saveRDS(object, file, ...)
  }, envir = app)
  on.exit(rm("saveRDS", envir = app))
  write()
  list(written = written, seen = seen)
}

test_that("a project that is read while a record is being saved is read whole", {
  local_workdir()
  app$save_project("Demo Class", "CREATOR1", "SUBMIT01", data.frame())
  app$add_records("CREATOR1", a_record("p01"))

  during <- reads_during(
    write = function() app$add_records("CREATOR1", a_record("p02", "SUBMIT01")),
    read = list(
      function() app$read_project_data("CREATOR1"),
      function() app$load_project("CREATOR1"),
      function() app$load_project("SUBMIT01")
    )
  )

  expect_equal(during$written, c("data.rds.new", "submitter_usage.rds.new"))
  expect_equal(unique(during$seen), "whole")
  expect_equal(app$read_project_data("CREATOR1")$id, c("p01", "p02"))
  expect_true(app$load_project("SUBMIT01")$has_submitted)
  expect_length(list.files("projects", pattern = "[.]new$", recursive = TRUE), 0)
})

test_that("a project that is being created does not stop another from opening", {
  local_workdir()
  app$save_project("Second Class", "CREATOR2", "SUBMIT02", data.frame())

  # CREATOR1 comes before CREATOR2 when the folders are searched for a
  # submitter key, so the search for SUBMIT02 passes the new project first.
  during <- reads_during(
    write = function() app$save_project("First Class", "CREATOR1", "SUBMIT01", data.frame(),
                                        list(creator_name = "Test Instructor")),
    read = list(function() app$load_project("SUBMIT02"))
  )

  expect_equal(during$written, c("metadata.rds.new", "project_info.rds.new",
                                 "data.rds.new", "submitter_usage.rds.new"))
  expect_equal(unique(during$seen), "whole")
  expect_equal(app$load_project("CREATOR1")$project_info$creator_name, "Test Instructor")
  expect_equal(app$load_project("SUBMIT01")$access_type, "submitter")
  expect_length(list.files("projects", pattern = "[.]new$", recursive = TRUE), 0)
})
