# Managing the records of a project: a record is included or excluded, an
# excluded record can be restored or deleted for good once its ID is typed, an
# included record can be edited, and every change goes into the project's log.

sleep_file <- file.path(app_dir, "protocols", "sleep-habits-2026.csv")
sleep <- app$read_protocol(sleep_file)

# A second version of the example: the comments are removed, minutes of
# exercise are added, and the hours of sleep are refused above 12.
sleep_v2 <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  lines <- readLines(sleep_file)
  lines <- lines[!startsWith(lines, "comments,")]
  lines <- sub("^sleep_hours,(.*),hours,,0,24,4,11,2$", "sleep_hours,\\1,hours,,0,12,5,10,2", lines)
  lines <- c(lines, "exercise_minutes,Today,integer,How many minutes did you exercise today?,number,,minutes,,0,600,,,10")
  writeLines(lines, path)
  path
}

# Records of the example, ready for add_records().
sleep_records <- function(ids = c("s1", "s2"), hours = c(7.5, 11), place = c("Library", NA),
                          comments = c(NA, "Tired")) {
  data.frame(id = ids, timestamp = Sys.time(), submitter_key = NA, year_in_school = "2",
             sleep_hours = hours, screen_before_bed = "1", sleep_quality = 4, caffeine_drinks = 1,
             study_hours = 2, focus = 6, main_course = "1", study_place = place,
             comments = comments, stringsAsFactors = FALSE)
}

# A project of the example, made through the app. Returns its creator key.
sleep_project <- function() {
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  key
}

# The inputs of the edit dialog, holding the answers of `record`, with the
# answers given in `...` changed.
edit_inputs <- function(record, questionnaire, ...) {
  inputs <- lapply(questionnaire$element, function(element) record[[element]][1])
  names(inputs) <- paste0("edit_", questionnaire$element, "_input")
  changes <- list(...)
  inputs[paste0("edit_", names(changes), "_input")] <- changes
  inputs
}

test_that("records are stored as included, and a record from before version 2.1 is read so", {
  local_workdir()
  earlier <- data.frame(row_id = 1, id = "p01", timestamp = Sys.time(), submitter_key = NA,
                        baseline_hr30 = 35, stringsAsFactors = FALSE)
  app$save_project("Demo Class", "CREATOR1", "SUBMIT01", earlier)
  expect_equal(app$read_project_data("CREATOR1")$Status, "included")
  added <- app$add_records("CREATOR1", transform(earlier[, -1], id = "p02"))
  expect_true(added$added)
  stored <- readRDS(file.path("projects", "CREATOR1", "data.rds"))
  expect_equal(stored$id, c("p01", "p02"))
  expect_equal(stored$Status, c("included", "included"))
})

test_that("a question named status keeps its answers when a record is excluded", {
  local_workdir()
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("element,section,field_type,label,choices",
               'status,,choice,Your status,"1, Student | 2, Staff"',
               "hours,,number,Hours of sleep,"), path)
  app$save_project("Status Class", "CREATOR1", "SUBMIT01", data.frame(), questionnaire_path = path)
  app$add_records("CREATOR1", data.frame(id = c("a1", "a2"), timestamp = Sys.time(),
                                         submitter_key = NA, status = c("2", "1"), hours = c(7, 8),
                                         stringsAsFactors = FALSE))
  app$set_record_status("CREATOR1", 1, "excluded")
  stored <- app$read_project_data("CREATOR1")
  expect_equal(stored$status, c("2", "1"))
  expect_equal(stored$Status, c("excluded", "included"))
})

test_that("an excluded record stays on disk and is left out of the summary and both downloads", {
  local_workdir()
  key <- sleep_project()
  app$add_records(key, sleep_records())
  shiny::testServer(app$server, {
    open_project(session, key)
    session$setInputs(excludeRow = 2)
    expect_equal(rows_on_disk(key), 2)
    expect_equal(values$allRecords$Status, c("included", "excluded"))
    expect_equal(values$projectData$id, "s1")
    numbers <- html_table_rows(output$numberSummary)
    sleep_row <- Filter(function(row) row[1] == "sleep_hours", numbers)[[1]]
    expect_equal(sleep_row[3], "1")
    complete <- read.csv(output$downloadAllData)
    expect_equal(complete$id, "s1")
    expect_false("Status" %in% names(complete))
    expect_equal(nrow(read.csv(output$downloadDeidentifiedData)), 1)
  })
})

test_that("an excluded record keeps its ID taken and its submitter key used", {
  local_workdir()
  project <- NULL
  shiny::testServer(app$server, {
    create_project(session)
    project <<- values$currentProject
  })
  shiny::testServer(app$server, {
    open_project(session, project$submitter_keys[1])
    enter_participant(session, "p01")
  })
  app$set_record_status(project$creator_key, 1, "excluded")
  expect_equal(app$read_project_data(project$creator_key)$Status, "excluded")
  expect_true(app$load_project(project$submitter_keys[1])$has_submitted)
  shiny::testServer(app$server, {
    open_project(session, project$submitter_keys[1])
    click(session, "viewOnlyMode")
    screen <- as.character(output$uploadInterface$html)
    expect_true(grepl("Data Already Submitted", screen, fixed = TRUE))
  })
  again <- app$add_records(project$creator_key,
                           data.frame(id = "P01", timestamp = Sys.time(), submitter_key = NA,
                                      baseline_hr30 = 35, stringsAsFactors = FALSE))
  expect_false(again$added)
})

test_that("with every record excluded, the creator still has the table and its Restore button", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    enter_participant(session, "p01")
    session$setInputs(excludeRow = 1)
    click(session, "stopAddingData")
    expect_equal(nrow(values$projectData), 0)
    screen <- as.character(output$uploadInterface$html)
    expect_true(grepl("uploadedDataTable", screen, fixed = TRUE))
    expect_true(grepl("Current participants: 0, and 1 excluded", screen, fixed = TRUE))
    expect_error(output$uploadedDataTable, NA)
    table <- records_table()
    cells <- table$preRenderHook(table)$x$data
    expect_equal(cells[[3]], "p01")
    expect_match(cells[[5]], "restoreRow", fixed = TRUE)
    expect_match(cells[[5]], "Delete for Good", fixed = TRUE)
    expect_equal(cells[[6]], "excluded")
  })
})

test_that("a restored record counts again, and the log has both changes", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    key <- values$currentProject$creator_key
    enter_participant(session, "p01")
    session$setInputs(excludeRow = 1)
    expect_equal(nrow(values$projectData), 0)
    session$setInputs(restoreRow = 1)
    expect_equal(values$projectData$id, "p01")
    expect_equal(app$read_project_log(key)$action, c("add", "exclude", "restore"))
  })
})

test_that("only an excluded record is deleted for good, and only with its ID typed", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    key <- values$currentProject$creator_key
    enter_participant(session, "p01")
    enter_participant(session, "p02")
    session$setInputs(deleteRow = 2)
    expect_null(values$pendingDelete)
    expect_equal(rows_on_disk(key), 2)
    session$setInputs(excludeRow = 1)
    session$setInputs(deleteRow = 1, deleteConfirmId = "P01")
    click(session, "confirmDelete")
    expect_equal(rows_on_disk(key), 2)
    session$setInputs(deleteConfirmId = " p01 ")
    click(session, "confirmDelete")
    expect_equal(rows_on_disk(key), 1)
    expect_equal(app$read_project_data(key)$id, "p02")
    expect_equal(app$delete_for_good(key, 2, "p02")$reason, "included")
    expect_equal(rows_on_disk(key), 1)
  })
})

test_that("a record deleted for good leaves no ID and no answer in any file of its project", {
  local_workdir()
  key <- sleep_project()
  app$add_records(key, sleep_records(ids = c("s1", "withdrawn-07"), place = c("Library", "attic-desk"),
                                     comments = c(NA, "unicorn-pillow")))
  answers <- app$read_project_data(key)[2, sleep$element]
  answers$study_place <- "garden-shed"
  expect_equal(app$edit_record(key, 2, answers, sleep)$changed, "study_place")
  expect_true(app$upgrade_questionnaire(key, sleep_v2())$upgraded)
  app$set_record_status(key, 2, "excluded")
  expect_true(app$delete_for_good(key, 2, "withdrawn-07")$deleted)

  files <- list.files(file.path("projects", key), recursive = TRUE, full.names = TRUE)
  text <- unlist(lapply(files, function(file) {
    if (grepl("[.]rds$", file)) deparse(readRDS(file)) else readLines(file, warn = FALSE)
  }))
  for (word in c("withdrawn-07", "attic-desk", "garden-shed", "unicorn-pillow")) {
    expect_false(any(grepl(word, text, fixed = TRUE)), info = word)
  }
  expect_equal(app$read_project_data(key)$id, "s1")
  expect_equal(read.csv(file.path("projects", key, "versions", "removed_v1.csv"))$id, "s1")
  log <- app$read_project_log(key)
  expect_equal(log$action, c("add", "add", "edit", "upgrade", "exclude", "delete"))
  expect_equal(log$question[3], "study_place")
  expect_true(is.na(log$old[3]) && is.na(log$new[3]))
})

test_that("the row number of a record deleted for good is not given out again", {
  local_workdir()
  app$save_project("Demo Class", "CREATOR1", "SUBMIT01", data.frame())
  record <- function(id) {
    data.frame(id = id, timestamp = Sys.time(), submitter_key = NA, baseline_hr30 = 35,
               stringsAsFactors = FALSE)
  }
  app$add_records("CREATOR1", record(c("p01", "p02", "p03")))
  app$set_record_status("CREATOR1", 3, "excluded")
  expect_true(app$delete_for_good("CREATOR1", 3, "p03")$deleted)
  added <- app$add_records("CREATOR1", record("p04"))
  expect_equal(added$data$row_id, c(1, 2, 4))
  log <- app$read_project_log("CREATOR1")
  expect_equal(log$row_id[log$action == "add"], c("1", "2", "3", "4"))
  expect_equal(log$row_id[log$action == "delete"], "3")
})

test_that("an edit is checked as a new answer is, saved, and logged with both answers", {
  local_workdir()
  key <- sleep_project()
  app$add_records(key, sleep_records(ids = "s1", hours = 7.5, place = "Library", comments = NA))
  shiny::testServer(app$server, {
    open_project(session, key)
    record <- values$allRecords[1, ]
    session$setInputs(editRow = 1)
    do.call(session$setInputs, edit_inputs(record, sleep, sleep_hours = 30))
    click(session, "saveEdit")
    expect_equal(app$read_project_data(key)$sleep_hours, 7.5)
    do.call(session$setInputs, edit_inputs(record, sleep, sleep_hours = 8))
    click(session, "saveEdit")
    expect_equal(app$read_project_data(key)$sleep_hours, 8)
    expect_equal(values$projectData$sleep_hours, 8)
    edit <- app$read_project_log(key)
    edit <- edit[edit$action == "edit", ]
    expect_equal(unlist(edit[c("row_id", "question", "old", "new")], use.names = FALSE),
                 c("1", "sleep_hours", "7.5", "8"))
  })
})

test_that("an edit of a question marked as an identifier is logged without its answers", {
  local_workdir()
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("element,section,field_type,label,identifier", "full_name,,text,Your name,y",
               "hours,,number,Hours of sleep,"), path)
  questionnaire <- app$read_protocol(path)
  app$save_project("Named Class", "CREATOR1", "SUBMIT01", data.frame(), questionnaire_path = path)
  app$add_records("CREATOR1", data.frame(id = "n1", timestamp = Sys.time(), submitter_key = NA,
                                         full_name = "Ada Lovelace", hours = 7,
                                         stringsAsFactors = FALSE))
  result <- app$edit_record("CREATOR1", 1, data.frame(full_name = "Ada King", hours = 6.5),
                            questionnaire)
  expect_equal(result$changed, c("full_name", "hours"))
  expect_equal(app$read_project_data("CREATOR1")$full_name, "Ada King")
  log <- app$read_project_log("CREATOR1")
  expect_equal(log$question, c(NA, "full_name", "hours"))
  expect_true(is.na(log$old[2]) && is.na(log$new[2]))
  expect_equal(c(log$old[3], log$new[3]), c("7", "6.5"))
  expect_false(any(grepl("Ada", readLines(file.path("projects", "CREATOR1", "log.csv")))))
})

test_that("an edit from a page made before an upgrade, or of an excluded record, saves nothing", {
  local_workdir()
  key <- sleep_project()
  app$add_records(key, sleep_records())
  answers <- app$read_project_data(key)[1, sleep$element]
  answers$focus <- 9
  path <- sleep_v2()
  app$upgrade_questionnaire(key, path)
  before <- tools::md5sum(file.path("projects", key, "data.rds"))
  expect_true(app$edit_record(key, 1, answers, sleep)$stale)
  expect_equal(tools::md5sum(file.path("projects", key, "data.rds")), before)

  second <- app$read_protocol(path)
  app$set_record_status(key, 2, "excluded")
  answers <- app$read_project_data(key)[2, second$element]
  answers$focus <- 9
  expect_equal(app$edit_record(key, 2, answers, second)$reason, "excluded")
  expect_equal(app$edit_record(key, 7, answers, second)$reason, "gone")
  expect_equal(app$read_project_data(key)$focus, c(6, 6))
})

test_that("an upgrade keeps each record's status, checks excluded records too, and is logged", {
  local_workdir()
  refused_key <- sleep_project()
  app$add_records(refused_key, sleep_records(hours = c(7.5, 12.5)))
  app$set_record_status(refused_key, 2, "excluded")
  refused <- app$upgrade_questionnaire(refused_key, sleep_v2())
  expect_false(refused$upgraded)
  expect_match(refused$refused, "s2", fixed = TRUE)

  key <- sleep_project()
  app$add_records(key, sleep_records(hours = c(7.5, 11)))
  app$set_record_status(key, 2, "excluded")
  expect_true(app$upgrade_questionnaire(key, sleep_v2())$upgraded)
  expect_equal(app$read_project_data(key)$Status, c("included", "excluded"))
  log <- app$read_project_log(key)
  upgrade <- log[log$action == "upgrade", ]
  expect_equal(c(upgrade$old, upgrade$new), c("1", "2"))
})

test_that("the answers a version removed are given for the included records only", {
  local_workdir()
  key <- sleep_project()
  app$add_records(key, sleep_records(comments = c("Rested", "Tired")))
  app$upgrade_questionnaire(key, sleep_v2())
  shiny::testServer(app$server, {
    open_project(session, key)
    session$setInputs(excludeRow = 2, versionChoice = "1")
    removed <- read.csv(output$downloadRemovedAnswers)
    expect_equal(removed$id, "s1")
    expect_equal(removed$comments, "Rested")
  })
})

test_that("an individual report is built from the records included when it is downloaded", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    enter_participant(session, "p01")
    enter_participant(session, "p02")
    session$setInputs(reportParticipant = "p01")
    click(session, "generateReport")
    session$setInputs(excludeRow = 1)
    report <- paste(readLines(output$downloadReport, warn = FALSE), collapse = "\n")
    expect_true(grepl("No included record has this participant ID", report, fixed = TRUE))
  })
})

test_that("the analysis of the 2025 activity leaves out an excluded record", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    upload_file(session, demo_file)
    expect_true(grepl(">50<", as.character(output$completionOverview$html), fixed = TRUE))
    session$setInputs(excludeRow = 1)
    expect_equal(nrow(values$projectData), 49)
    expect_true(grepl(">49<", as.character(output$completionOverview$html), fixed = TRUE))
  })
})

test_that("a record of the 2025 activity is edited with its own form, apart from the entry form", {
  local_workdir()
  record <- data.frame(baseline_hr30 = 35, cognitive_gamescore = 70, baseline_stress = 3)
  form <- as.character(app$record_form(app$protocol, prefix = "edit_", record = record))
  expect_true(grepl('id="edit_baseline_hr30_input"', form, fixed = TRUE))
  expect_true(grepl('id="edit_cognitive_gamescore_input"', form, fixed = TRUE))
  expect_true(grepl('value="35"', form, fixed = TRUE))
  expect_false(grepl("_bpm_display", form, fixed = TRUE))
  entry <- as.character(app$record_form(app$protocol))
  expect_false(grepl("edit_", entry, fixed = TRUE))
  expect_true(grepl("baseline_bpm_display", entry, fixed = TRUE))

  shiny::testServer(app$server, {
    create_project(session)
    key <- values$currentProject$creator_key
    enter_participant(session, "p01", count = 35)
    session$setInputs(editRow = 1)
    stored <- values$allRecords[1, ]
    inputs <- list(edit_cognitive_gamescore_input = stored$cognitive_gamescore)
    for (prefix in app$section_prefixes) {
      inputs[[paste0("edit_", prefix, "_hr30_input")]] <- stored[[paste0(prefix, "_hr30")]]
      for (measure in names(app$affect_measures)) {
        inputs[[paste0("edit_", prefix, "_", measure, "_input")]] <- stored[[paste0(prefix, "_", measure)]]
      }
    }
    inputs$edit_baseline_hr30_input <- 40
    do.call(session$setInputs, inputs)
    click(session, "saveEdit")
    expect_equal(app$read_project_data(key)$baseline_hr30, 40)
    log <- app$read_project_log(key)
    expect_equal(log$question[log$action == "edit"], "baseline_hr30")
  })
})

test_that("the log names its columns and each action, and holds no participant ID", {
  local_workdir()
  key <- sleep_project()
  upload <- withr::local_tempfile(fileext = ".csv")
  write.csv(sleep_records(ids = c("up-31", "up-32"))[, c("id", sleep$element)], upload,
            row.names = FALSE)
  shiny::testServer(app$server, {
    open_project(session, key)
    upload_file(session, upload)
    session$setInputs(excludeRow = 1)
    session$setInputs(restoreRow = 1)
    expect_error(output$logTable, NA)
    section <- as.character(output$logSection$html)
    expect_true(grepl("downloadLog", section, fixed = TRUE))
    expect_false(grepl("made before version 2.1", section, fixed = TRUE))
  })
  log <- app$read_project_log(key)
  expect_equal(names(log), c("time", "action", "row_id", "key", "question", "old", "new"))
  expect_equal(log$action, c("upload", "upload", "exclude", "restore"))
  expect_false(any(grepl("up-3", readLines(file.path("projects", key, "log.csv")), fixed = TRUE)))
})

test_that("the log of a project made before version 2.1 says where it begins", {
  local_workdir()
  app$save_project("Old Class", "CREATOR1", "SUBMIT01", data.frame())
  metadata_file <- file.path("projects", "CREATOR1", "metadata.rds")
  metadata <- readRDS(metadata_file)
  metadata$log_since_creation <- NULL
  saveRDS(metadata, metadata_file)
  shiny::testServer(app$server, {
    open_project(session, "CREATOR1")
    expect_true(grepl("made before version 2.1", as.character(output$logSection$html), fixed = TRUE))
  })
})

test_that("the dialogs that edit a record and delete it for good put no space before a full stop", {
  local_workdir()
  dialog <- keep_dialogs()
  shiny::testServer(app$server, {
    create_project(session)
    enter_participant(session, "p01")
    session$setInputs(editRow = 1)
    expect_true(grepl("Participant ID: p01. The ID is not edited", dialog(), fixed = TRUE))
    session$setInputs(excludeRow = 1)
    session$setInputs(deleteRow = 1)
    expect_true(grepl("Record 1 has the participant ID p01.", dialog(), fixed = TRUE))
  })
})

test_that("where a project has nothing to show because every record is excluded, it says so", {
  local_workdir()
  excluded <- "Every record of this project is excluded. A record can be restored under Uploaded Data Management."
  key <- sleep_project()
  expect_true(app$add_records(key, sleep_records(ids = "s1", hours = 7.5, place = "Library", comments = NA))$added)
  shiny::testServer(app$server, {
    open_project(session, key)
    session$setInputs(excludeRow = 1)
    for (id in c("dataPreview", "questionnaireSummary", "chartsSection")) {
      shown <- as.character(output[[id]]$html)
      expect_true(grepl(excluded, shown, fixed = TRUE), info = id)
      expect_false(grepl("Please upload data first", shown, fixed = TRUE), info = id)
    }
    session$setInputs(restoreRow = 1)
    for (id in c("dataPreview", "questionnaireSummary", "chartsSection")) {
      expect_false(grepl("excluded", as.character(output[[id]]$html), fixed = TRUE), info = id)
    }
  })
  # A project of the 2025 activity, and a project that holds no record yet.
  shiny::testServer(app$server, {
    create_project(session)
    for (id in c("dataPreview", "dataAnalysis")) {
      shown <- as.character(output[[id]]$html)
      expect_true(grepl("Please upload data first.", shown, fixed = TRUE), info = id)
      expect_false(grepl("excluded", shown, fixed = TRUE), info = id)
    }
    enter_participant(session, "p01")
    session$setInputs(excludeRow = 1)
    for (id in c("dataPreview", "dataAnalysis")) {
      shown <- as.character(output[[id]]$html)
      expect_true(grepl(excluded, shown, fixed = TRUE), info = id)
      expect_false(grepl("Please upload data first", shown, fixed = TRUE), info = id)
    }
  })
})
