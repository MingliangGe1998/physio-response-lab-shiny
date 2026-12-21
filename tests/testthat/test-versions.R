# Versions of a project's questionnaire: the history, the plan of an
# upgrade, the upgrade on disk, and a record entered on a page that was opened
# before an upgrade.

example_file <- file.path(app_dir, "protocols", "sleep-habits-2026.csv")
example <- app$read_protocol(example_file)

# A second version of the example: the comments are removed, minutes of
# exercise are added, the hours of sleep are refused above 12 and flagged
# outside 5 to 10, and focus becomes a number.
second_version <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  lines <- readLines(example_file)
  lines <- lines[!startsWith(lines, "comments,")]
  lines <- sub("^sleep_hours,(.*),hours,,0,24,4,11,2$", "sleep_hours,\\1,hours,,0,12,5,10,2", lines)
  lines <- sub("^focus,Today,integer,", "focus,Today,number,", lines)
  lines <- c(lines, "exercise_minutes,Today,integer,How many minutes did you exercise today?,number,,minutes,,0,600,,,10")
  writeLines(lines, path)
  path
}

records <- function(hours = c(7.5, 11)) {
  data.frame(row_id = 1:2, id = c("s1", "s2"), timestamp = Sys.time(), submitter_key = NA,
             year_in_school = c("2", "3"), sleep_hours = hours, screen_before_bed = c("1", "0"),
             sleep_quality = c(4, 3), caffeine_drinks = c(1, 0), study_hours = c(2, NA),
             focus = c(6, 8), main_course = c("1", "2"), study_place = c("Library", NA),
             comments = c("Tired", NA), stringsAsFactors = FALSE)
}

test_that("the second version of the test is what the test says it is", {
  second <- app$read_protocol(second_version())
  expect_equal(setdiff(example$element, second$element), "comments")
  expect_equal(setdiff(second$element, example$element), "exercise_minutes")
  expect_equal(unlist(second[second$element == "sleep_hours", c("refuse_above", "flag_below", "flag_above")]),
               c(refuse_above = 12, flag_below = 5, flag_above = 10))
  expect_equal(second$field_type[second$element == "focus"], "number")
})

test_that("a plan carries the answers over, empties a new question and leaves a removed one out", {
  second <- app$read_protocol(second_version())
  plan <- app$plan_upgrade(records(), example, second)
  expect_equal(plan$added, "exercise_minutes")
  expect_equal(plan$removed, "comments")
  expect_length(plan$kept, 9)
  expect_equal(names(plan$data), c("row_id", "id", "timestamp", "submitter_key", second$element))
  expect_equal(plan$data$sleep_hours, c(7.5, 11))
  expect_equal(plan$data$study_place, c("Library", NA))
  expect_true(all(is.na(plan$data$exercise_minutes)))
  expect_true(is.numeric(plan$data$exercise_minutes))
  expect_null(plan$refused)
  expect_equal(plan$flagged, 1)
  refused <- app$plan_upgrade(records(hours = c(7.5, 12.5)), example, second)$refused
  expect_match(refused, "s2", fixed = TRUE)
  expect_match(refused, "sleep_hours", fixed = TRUE)
})

test_that("an upgrade keeps every version, the removed answers and the history", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  app$add_records(key, records()[, -1])
  new_path <- second_version()
  result <- app$upgrade_questionnaire(key, new_path)
  expect_true(result$upgraded)
  folder <- file.path("projects", key)
  md5 <- function(path) unname(tools::md5sum(path))
  expect_equal(md5(file.path(folder, "versions", "protocol_v1.csv")), md5(example_file))
  expect_equal(md5(file.path(folder, "versions", "protocol_v2.csv")), md5(new_path))
  expect_equal(md5(file.path(folder, "protocol.csv")), md5(new_path))
  removed <- read.csv(file.path(folder, "versions", "removed_v1.csv"))
  expect_equal(names(removed), c("id", "comments"))
  expect_equal(removed$comments, c("Tired", NA))
  history <- app$read_version_history(key)
  expect_equal(history$version, 1:2)
  expect_equal(history$records[2], 2)
  expect_equal(history$added[2], "exercise_minutes")
  expect_equal(history$removed[2], "comments")
  stored <- app$read_project_data(key)
  expect_false("comments" %in% names(stored))
  expect_true("exercise_minutes" %in% names(stored))
  expect_identical(app$read_project_questionnaire(key), app$read_protocol(new_path))
  again <- app$upgrade_questionnaire(key, new_path)
  expect_true(again$same)
  expect_false(again$upgraded)
})

test_that("an upgrade that would refuse a stored answer changes nothing", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  app$add_records(key, records(hours = c(7.5, 12.5))[, -1])
  before <- tools::md5sum(file.path("projects", key, c("protocol.csv", "data.rds")))
  result <- app$upgrade_questionnaire(key, second_version())
  expect_false(result$upgraded)
  expect_match(result$refused, "s2", fixed = TRUE)
  expect_equal(tools::md5sum(file.path("projects", key, c("protocol.csv", "data.rds"))), before)
  expect_false(dir.exists(file.path("projects", key, "versions")))
  expect_equal(app$read_version_history(key)$version, 1)
})

test_that("a project made before versions is at version 1 since it was made", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  history <- app$read_version_history(key)
  expect_equal(history$version, 1)
  expect_false(is.na(history$began))
  expect_false(file.exists(file.path("projects", key, "history.rds")))
})

test_that("the creator checks a new version, upgrades, and downloads the old one", {
  local_workdir()
  new_path <- second_version()
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    key <- values$currentProject$creator_key
    app$add_records(key, records()[, -1])
    session$setInputs(upgradeFile = data.frame(name = "v2.csv", size = file.size(new_path),
                                               type = "text/csv", datapath = new_path,
                                               stringsAsFactors = FALSE))
    expect_true(grepl("versionsSection", as.character(output$mainUI$html), fixed = TRUE))
    click(session, "previewUpgrade")
    plan <- as.character(output$upgradePlan$html)
    for (part in c("version 2", "Records: 2", "exercise_minutes", "comments", "confirmUpgrade")) {
      expect_true(grepl(part, plan, fixed = TRUE), info = part)
    }
    expect_equal(app$read_version_history(key)$version, 1)
    click(session, "confirmUpgrade")
    expect_identical(values$questionnaire, app$read_protocol(new_path))
    expect_equal(values$versionHistory$version, 1:2)
    expect_true("exercise_minutes" %in% names(values$projectData))
    expect_true(grepl("version 2 of its questionnaire", as.character(output$versionsSection$html), fixed = TRUE))
    session$setInputs(versionChoice = "1")
    expect_equal(unname(tools::md5sum(output$downloadVersionProtocol)), unname(tools::md5sum(example_file)))
    expect_equal(read.csv(output$downloadRemovedAnswers)$comments, c("Tired", NA))
  })
})

test_that("a refused upgrade shows the answers and offers no button", {
  local_workdir()
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    app$add_records(values$currentProject$creator_key, records(hours = c(7.5, 12.5))[, -1])
    path <- second_version()
    session$setInputs(upgradeFile = data.frame(name = "v2.csv", size = file.size(path),
                                               type = "text/csv", datapath = path,
                                               stringsAsFactors = FALSE))
    click(session, "previewUpgrade")
    plan <- as.character(output$upgradePlan$html)
    expect_true(grepl("cannot be made", plan, fixed = TRUE))
    expect_false(grepl("confirmUpgrade", plan, fixed = TRUE))
  })
})

test_that("a record entered on a page opened before an upgrade is not saved", {
  local_workdir()
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    key <- values$currentProject$creator_key
    click(session, "selectManual")
    app$upgrade_questionnaire(key, second_version())
    session$setInputs(participantID = "s9", year_in_school_input = "1", sleep_hours_input = 8,
                      screen_before_bed_input = "0", sleep_quality_input = 3, caffeine_drinks_input = 0,
                      study_hours_input = 1, focus_input = 5, main_course_input = "1",
                      study_place_input = "Home", comments_input = "")
    click(session, "saveManualData")
    expect_equal(nrow(app$read_project_data(key)), 0)
    stale <- app$add_records(key, data.frame(id = "s9", timestamp = Sys.time(), submitter_key = NA),
                             example)
    expect_true(stale$stale)
    expect_false(stale$added)
  })
})

test_that("a project of the 2025 activity can move to a changed copy of its file", {
  local_workdir()
  changed <- withr::local_tempfile(fileext = ".csv")
  lines <- readLines(file.path(app_dir, "protocols", "bio3-2025.csv"))
  lines[2] <- sub(",20,60,", ",25,60,", lines[2], fixed = TRUE)
  writeLines(lines, changed)
  expect_false(app$is_bio3(app$read_protocol(changed)))
  key <- NULL
  shiny::testServer(app$server, {
    create_project(session)
    key <<- values$currentProject$creator_key
    page <- as.character(output$mainUI$html)
    expect_true(grepl("versionsSection", page, fixed = TRUE))
    expect_false(grepl("questionnaireSummary", page, fixed = TRUE))
  })
  expect_true(app$upgrade_questionnaire(key, changed)$upgraded)
  shiny::testServer(app$server, {
    open_project(session, key)
    expect_false(app$is_bio3(values$questionnaire))
    expect_true(grepl("questionnaireSummary", as.character(output$mainUI$html), fixed = TRUE))
  })
})

test_that("the downloads of an earlier version have names that a file can have", {
  local_workdir()
  new_path <- second_version()
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session, name = "Sleep/Study: 2026")
    key <- values$currentProject$creator_key
    app$add_records(key, records()[, -1])
    session$setInputs(upgradeFile = data.frame(name = "v2.csv", size = file.size(new_path),
                                               type = "text/csv", datapath = new_path,
                                               stringsAsFactors = FALSE))
    click(session, "previewUpgrade")
    click(session, "confirmUpgrade")
    session$setInputs(versionChoice = "1")
    expect_equal(basename(output$downloadVersionProtocol), "Sleep_Study_ 2026_protocol_v1.csv")
    expect_equal(basename(output$downloadRemovedAnswers), "Sleep_Study_ 2026_removed_v1.csv")
  })
})
