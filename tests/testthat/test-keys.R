# The submitter keys of a project: the list with the status of each key,
# revoking and restoring, labels, new keys, the key sheet, the check that a
# key saves one record, and what the log says about the keys.

rscript <- file.path(R.home("bin"), "Rscript")
submit_script <- file.path(app_dir, "tests", "testthat", "scripts", "submit_one.R")

# Opens the project in a second R process with a submitter key and submits
# one record there, as a second page would.
submit_elsewhere <- function(key, id) {
  system2(rscript, shQuote(c(submit_script, app_file, getwd(), key, id)),
          stdout = FALSE, stderr = FALSE)
}

a_record <- function(id, key = NA) {
  data.frame(id = id, timestamp = Sys.time(), submitter_key = key, baseline_hr30 = 35,
             stringsAsFactors = FALSE)
}

# A project with the submitter keys SUBMIT01 to SUBMIT03.
three_keys <- c("SUBMIT01", "SUBMIT02", "SUBMIT03")
demo_project <- function(creator_key = "CREATOR1", keys = three_keys) {
  app$save_project("Demo Class", creator_key, keys, data.frame())
}

# The text of every file of a project folder.
project_text <- function(creator_key) {
  files <- list.files(file.path("projects", creator_key), recursive = TRUE, full.names = TRUE)
  unlist(lapply(files, function(file) {
    if (grepl("[.]rds$", file)) deparse(readRDS(file)) else readLines(file, warn = FALSE)
  }))
}

# Keeps the dialogs that the server would show, until the test that called
# this ends, and returns a function that gives the text of the last one, with
# its tags removed and every run of spaces and line breaks made one space.
keep_dialogs <- function(env = parent.frame()) {
  shown <- NULL
  assign("showModal", function(ui, session = NULL) shown <<- ui, envir = app)
  withr::defer(rm("showModal", envir = app), envir = env)
  function(html = FALSE) {
    page <- as.character(shown)
    if (html) page else gsub("\\s+", " ", gsub("<[^>]+>", "", page))
  }
}

# Makes generate_project_key() give the keys of `queue`, one after the other,
# until the test that called this ends.
keys_from <- function(queue, env = parent.frame()) {
  original <- app$generate_project_key
  assign("generate_project_key", function() {
    key <- queue[1]
    queue <<- queue[-1]
    key
  }, envir = app)
  withr::defer(assign("generate_project_key", original, envir = app), envir = env)
}

test_that("the keys of a project are numbered in the order they were made, and start unused", {
  local_workdir()
  demo_project()
  keys <- app$read_project_keys("CREATOR1")
  expect_equal(keys$number, 1:3)
  expect_equal(keys$key, three_keys)
  expect_equal(keys$label, c("", "", ""))
  expect_equal(keys$revoked, c(FALSE, FALSE, FALSE))
  table <- app$key_table(keys, app$read_project_data("CREATOR1"))
  expect_equal(table$status, c("unused", "unused", "unused"))
  expect_true(all(is.na(table$record)))
})

test_that("a key is unused, used or revoked, and a used key names its record", {
  local_workdir()
  demo_project(keys = c(three_keys, "SUBMIT04"))
  app$add_records("CREATOR1", a_record("p01", "SUBMIT01"))
  app$add_records("CREATOR1", a_record("p02", "SUBMIT02"))
  app$set_record_status("CREATOR1", 1, "excluded")
  expect_equal(app$add_records("CREATOR1", a_record("p09", "SUBMIT01"))$key_problem, "used")
  expect_true(app$set_key_revoked("CREATOR1", 3, TRUE)$done)
  table <- app$key_table(app$read_project_keys("CREATOR1"), app$read_project_data("CREATOR1"))
  expect_equal(table$status, c("used", "used", "revoked", "unused"))
  expect_equal(table$record, c(1, 2, NA, NA))
  expect_equal(table$record_excluded, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(app$submitter_keys_table(table)$x$data$Record, c("1 (excluded)", "2", "", ""))
  expect_equal(app$key_counts_text(table), "Keys: 4. Unused: 1. Used: 2. Revoked: 1.")
})

test_that("a revoked key opens nothing, and a restored key opens the project again", {
  local_workdir()
  demo_project()
  expect_true(app$set_key_revoked("CREATOR1", 1, TRUE)$done)
  expect_false(app$set_key_revoked("CREATOR1", 1, TRUE)$done)
  expect_false(app$set_key_revoked("CREATOR1", 9, TRUE)$done)
  expect_equal(app$read_project_keys("CREATOR1")$revoked, c(TRUE, FALSE, FALSE))
  expect_equal(app$load_project("SUBMIT01")$access_type, "revoked")
  shiny::testServer(app$server, {
    open_project(session, "SUBMIT01")
    expect_equal(values$currentState, "home")
    expect_null(values$currentProject)
  })
  expect_true(app$set_key_revoked("CREATOR1", 1, FALSE)$done)
  expect_equal(app$load_project("SUBMIT01")$access_type, "submitter")
  shiny::testServer(app$server, {
    open_project(session, "SUBMIT01")
    expect_equal(values$currentState, "workspace")
    expect_null(values$keys)
  })
})

test_that("a page opened before its key was revoked saves nothing", {
  local_workdir()
  demo_project()
  shiny::testServer(app$server, {
    open_project(session, "SUBMIT01")
    app$set_key_revoked("CREATOR1", 1, TRUE)
    enter_participant(session, "p01")
    expect_equal(rows_on_disk("CREATOR1"), 0)
  })
  expect_equal(app$add_records("CREATOR1", a_record("p01", "SUBMIT01"))$key_problem, "revoked")
})

test_that("of two pages opened with one key, the second to save is refused", {
  local_workdir()
  project <- NULL
  shiny::testServer(app$server, {
    create_project(session)
    project <<- values$currentProject
  })
  key <- project$submitter_keys[1]
  shiny::testServer(app$server, {
    open_project(session, key)                               # the first page opens
    expect_equal(submit_elsewhere(key, "student-1"), 0)      # a second page opens and saves
    enter_participant(session, "student-2")                  # the first page saves
  })
  expect_equal(app$read_project_data(project$creator_key)$id, "student-1")
})

test_that("a used key saves no second record, and can be revoked while its record stays", {
  local_workdir()
  demo_project()
  app$add_records("CREATOR1", a_record("p01", "SUBMIT01"))
  again <- app$add_records("CREATOR1", a_record("p02", "SUBMIT01"))
  expect_false(again$added)
  expect_equal(again$key_problem, "used")
  expect_true(app$set_key_revoked("CREATOR1", 1, TRUE)$done)
  expect_equal(app$read_project_data("CREATOR1")$id, "p01")
  expect_equal(app$load_project("SUBMIT01")$access_type, "revoked")
  table <- app$key_table(app$read_project_keys("CREATOR1"), app$read_project_data("CREATOR1"))
  expect_equal(table$status[1], "revoked")
  expect_equal(table$record[1], 1)
})

test_that("a label is saved, changed and emptied, and one that is too long is refused", {
  local_workdir()
  demo_project()
  expect_true(app$set_key_label("CREATOR1", 2, "  Row 3, seat 14 ")$done)
  expect_equal(app$read_project_keys("CREATOR1")$label, c("", "Row 3, seat 14", ""))
  expect_false(app$set_key_label("CREATOR1", 2, "Row 3, seat 14")$done)
  expect_true(app$set_key_label("CREATOR1", 2, "Row 4")$done)
  long <- app$set_key_label("CREATOR1", 2, strrep("x", 101))
  expect_equal(long$problem, "long")
  expect_false(long$done)
  expect_equal(app$set_key_label("CREATOR1", 2, "two\nlines")$problem, "lines")
  expect_true(app$set_key_label("CREATOR1", 1, strrep("x", 100))$done)
  expect_equal(app$read_project_keys("CREATOR1")$label[2], "Row 4")
  expect_true(app$set_key_label("CREATOR1", 2, "")$done)
  expect_equal(app$read_project_keys("CREATOR1")$label[2], "")
  expect_false(app$set_key_label("CREATOR1", 9, "nobody")$done)
})

test_that("a label is in the key list and on the key sheet, and in no download of the data", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    key <- values$currentProject$creator_key
    first <- values$currentProject$submitter_keys[1]
    session$setInputs(labelKey = 1, keyLabelText = "Zelda-Quince")
    click(session, "saveKeyLabel")
    expect_equal(values$keys$label, c("Zelda-Quince", "", ""))
    expect_equal(submit_elsewhere(first, "student-1"), 0)
    click(session, "refreshProject")
    session$setInputs(excludeRow = 1)
    session$setInputs(restoreRow = 1)

    table <- keys_widget()
    cells <- table$preRenderHook(table)$x$data
    expect_equal(cells[[3]][1], "Zelda-Quince")
    sheet <- read.csv(output$downloadKeySheet, colClasses = "character")
    expect_equal(sheet$label, c("Zelda-Quince", "", ""))

    session$setInputs(reportParticipant = "student-1")
    click(session, "generateReport")
    downloads <- c(readLines(output$downloadAllData), readLines(output$downloadDeidentifiedData),
                   readLines(output$downloadReport, warn = FALSE), readLines(output$downloadLog))
    expect_false(any(grepl("Zelda-Quince", downloads, fixed = TRUE)))
    expect_false(any(grepl("Zelda-Quince", readLines(file.path("projects", key, "log.csv")),
                           fixed = TRUE)))
  })
})

test_that("a label is shown as it was typed", {
  keys <- data.frame(number = 1L, key = "SUBMIT01", label = "<em>Ana", revoked = FALSE,
                     stringsAsFactors = FALSE)
  table <- app$submitter_keys_table(app$key_table(keys, data.frame()))
  cells <- table$preRenderHook(table)$x$data
  expect_equal(cells[[3]], "&lt;em&gt;Ana")
  expect_match(cells[[6]], "^<button onclick=")
})

test_that("the log names a key by its number and never holds a key", {
  local_workdir()
  demo_project()
  added <- app$add_project_keys("CREATOR1", 2)
  app$set_key_revoked("CREATOR1", 2, TRUE)
  app$set_key_revoked("CREATOR1", 2, FALSE)
  app$set_key_label("CREATOR1", 1, "front row")
  log <- app$read_project_log("CREATOR1")
  expect_equal(names(log), c("time", "action", "row_id", "key", "question", "old", "new"))
  expect_equal(log$action, c("key_add", "key_add", "key_revoke", "key_restore", "key_label"))
  expect_equal(log$key, c("4", "5", "2", "2", "1"))
  expect_true(all(is.na(log$row_id)) && all(is.na(log$old)) && all(is.na(log$new)))
  text <- readLines(file.path("projects", "CREATOR1", "log.csv"))
  for (word in c(added$key, "front row")) {
    expect_false(any(grepl(word, text, fixed = TRUE)), info = word)
  }
})

test_that("the log table has a heading for each of its seven columns", {
  log <- app$log_rows("key_revoke", key = 3)
  table <- app$project_log_table(rbind(log, app$log_rows("exclude", 5)))
  headings <- regmatches(table$x$container, gregexpr("<th>[^<]*</th>", table$x$container))[[1]]
  expect_equal(gsub("</?th>", "", headings),
               c("Time", "Action", "Record", "Key", "Question", "Old Answer", "New Answer"))
  cells <- table$preRenderHook(table)$x$data
  expect_equal(cells[[2]], c("exclude", "key_revoke"))
  expect_equal(cells[[4]], c(NA, "3"))
})

test_that("a log written before the keys were logged is read with an empty column for them", {
  local_workdir()
  demo_project()
  writeLines(c("time,action,row_id,question,old,new", "2026-12-05 10:00:00,exclude,4,,,"),
             file.path("projects", "CREATOR1", "log.csv"))
  log <- app$read_project_log("CREATOR1")
  expect_equal(names(log), c("time", "action", "row_id", "key", "question", "old", "new"))
  expect_true(is.na(log$key))
  app$set_key_revoked("CREATOR1", 1, TRUE)
  log <- app$read_project_log("CREATOR1")
  expect_equal(log$action, c("exclude", "key_revoke"))
  expect_equal(log$row_id, c("4", NA))
  expect_equal(log$key, c(NA, "1"))
  expect_equal(app$highest_logged_row("CREATOR1"), 4)
})

test_that("new keys go to the end of the list and differ from every key in use", {
  local_workdir()
  demo_project()
  demo_project("CREATOR2", "SUBMIT09")
  keys_from(c("SUBMIT09", "CREATOR2", "SUBMIT01", "CREATOR1", "FRESH001", "FRESH001", "FRESH002"))
  keys <- app$add_project_keys("CREATOR1", 2)
  expect_equal(keys$key, c(three_keys, "FRESH001", "FRESH002"))
  expect_equal(keys$number, 1:5)
  app$set_key_revoked("CREATOR1", 2, TRUE)
  expect_equal(app$read_project_keys("CREATOR1")$key, c(three_keys, "FRESH001", "FRESH002"))
  expect_equal(app$load_project("FRESH002")$access_type, "submitter")
})

test_that("the keys of a new project differ from every key in use", {
  local_workdir()
  demo_project("CREATOR2", "SUBMIT09")
  keys_from(c("CREATOR2", "SUBMIT09", "NEWMAKER", "NEWSUB01", "NEWSUB01", "NEWMAKER", "NEWSUB02"))
  shiny::testServer(app$server, {
    create_project(session, participants = 2)
    expect_equal(values$currentProject$creator_key, "NEWMAKER")
    expect_equal(values$currentProject$submitter_keys, c("NEWSUB01", "NEWSUB02"))
    expect_equal(values$keys$key, c("NEWSUB01", "NEWSUB02"))
  })
})

test_that("keys added by the creator and a record saved in the meantime are both kept", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)                                  # the creator has the project open
    project <- values$currentProject
    expect_equal(submit_elsewhere(project$submitter_keys[1], "student-1"), 0)
    for (count in list(0, 2.5, 201, NA)) {
      session$setInputs(newKeyCount = count)
      click(session, "addKeys")
    }
    expect_length(values$currentProject$submitter_keys, 3)
    session$setInputs(newKeyCount = 2)
    click(session, "addKeys")                                # the creator adds two keys
    expect_length(values$currentProject$submitter_keys, 5)
    expect_equal(values$currentProject$submitter_keys[1:3], project$submitter_keys)
    expect_equal(app$read_project_keys(project$creator_key)$key, values$currentProject$submitter_keys)
    expect_equal(rows_on_disk(project$creator_key), 1)
    expect_equal(submit_elsewhere(values$currentProject$submitter_keys[5], "student-2"), 0)
    expect_setequal(app$read_project_data(project$creator_key)$id, c("student-1", "student-2"))
  })
})

test_that("the creator's page shows the keys as they are on disk after a reload", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    key <- values$currentProject$creator_key
    app$set_key_revoked(key, 2, TRUE)
    expect_equal(values$keys$revoked, c(FALSE, FALSE, FALSE))
    click(session, "refreshProject")
    expect_equal(values$keys$revoked, c(FALSE, TRUE, FALSE))
  })
})

test_that("deleting a record for good empties the label of its key, and the key can then be revoked", {
  local_workdir()
  demo_project()
  app$set_key_label("CREATOR1", 1, "Nia-Okafor")
  app$set_key_label("CREATOR1", 2, "Sam-Rivera")
  app$add_records("CREATOR1", a_record("p01", "SUBMIT01"))
  app$set_record_status("CREATOR1", 1, "excluded")
  expect_true(app$delete_for_good("CREATOR1", 1, "p01")$deleted)
  expect_equal(app$read_project_keys("CREATOR1")$label, c("", "Sam-Rivera", ""))
  expect_false(any(grepl("Nia-Okafor", project_text("CREATOR1"), fixed = TRUE)))
  log <- app$read_project_log("CREATOR1")
  expect_equal(log$action, c("key_label", "key_label", "add", "exclude", "key_label", "delete"))
  expect_equal(log$key, c("1", "2", NA, NA, "1", NA))
  table <- app$key_table(app$read_project_keys("CREATOR1"), app$read_project_data("CREATOR1"))
  expect_equal(table$status[1], "unused")
  expect_true(app$set_key_revoked("CREATOR1", 1, TRUE)$done)
  expect_equal(app$load_project("SUBMIT01")$access_type, "revoked")
})

test_that("the creator's page shows a key without its label once its record is deleted for good", {
  local_workdir()
  dialog <- keep_dialogs()
  shiny::testServer(app$server, {
    create_project(session)
    second <- values$currentProject$submitter_keys[2]
    session$setInputs(labelKey = 2, keyLabelText = "Nia-Okafor")
    click(session, "saveKeyLabel")
    session$setInputs(labelKey = 2)
    expect_true(grepl(paste0("A label notes who received the key ", second, "."), dialog(),
                      fixed = TRUE))
    expect_true(grepl('id="keyLabelText"', dialog(html = TRUE), fixed = TRUE))
    expect_true(grepl('value="Nia-Okafor"', dialog(html = TRUE), fixed = TRUE))
    expect_equal(submit_elsewhere(second, "student-1"), 0)
    click(session, "refreshProject")
    expect_equal(keys_with_status()$status, c("unused", "used", "unused"))
    session$setInputs(excludeRow = 1)
    session$setInputs(deleteRow = 1, deleteConfirmId = "student-1")
    expect_true(grepl(paste("The record was entered with key 2. After the deletion that key has",
                            "no label and reads as unused"), dialog(), fixed = TRUE))
    expect_true(grepl("revoke key 2 under Submitter Keys, before the deletion or after it.",
                      dialog(), fixed = TRUE))
    click(session, "confirmDelete")
    expect_equal(values$keys$label, c("", "", ""))
    expect_equal(keys_with_status()$status, c("unused", "unused", "unused"))
  })
})

test_that("the key sheet lists every key with its number, label and status, and not the creator key", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    project <- values$currentProject
    session$setInputs(labelKey = 2, keyLabelText = "back row")
    click(session, "saveKeyLabel")
    session$setInputs(revokeKey = 3)
    sheet <- read.csv(output$downloadKeySheet, colClasses = "character")
    expect_equal(names(sheet), c("number", "key", "label", "status"))
    expect_equal(sheet$number, c("1", "2", "3"))
    expect_equal(sheet$key, project$submitter_keys)
    expect_equal(sheet$label, c("", "back row", ""))
    expect_equal(sheet$status, c("unused", "unused", "revoked"))
    expect_false(any(grepl(project$creator_key, readLines(output$downloadKeySheet), fixed = TRUE)))
  })
})

test_that("the creator has the section of the keys, with the counts and the buttons of each key", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session, participants = 2)
    section <- as.character(output$keysSection$html)
    expect_true(grepl("Keys: 2. Unused: 2. Used: 0. Revoked: 0.", section, fixed = TRUE))
    expect_true(grepl("addKeys", section, fixed = TRUE))
    expect_true(grepl("downloadKeySheet", section, fixed = TRUE))
    expect_error(output$keysTable, NA)
    session$setInputs(revokeKey = 1)
    table <- keys_widget()
    cells <- table$preRenderHook(table)$x$data
    expect_equal(cells[[5]], c("revoked", "unused"))
    expect_match(cells[[6]][1], "restoreKey", fixed = TRUE)
    expect_match(cells[[6]][2], "revokeKey", fixed = TRUE)
    expect_match(cells[[6]][2], "labelKey", fixed = TRUE)
    expect_true(grepl("Revoked: 1.", as.character(output$keysSection$html), fixed = TRUE))
    session$setInputs(restoreKey = 1)
    expect_equal(values$keys$revoked, c(FALSE, FALSE))
  })
})
