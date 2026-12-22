# Input that the app cannot store as it is given: an answer that is not a
# number, a column without a question, an upgrade that would lose an answer,
# and a number of participants that is not one. Each gets a message, and
# nothing is lost without one.

names_line <- "id,sleep_hours,sleep_quality,screen_before_bed"

# Every question of the example, so that no message speaks of a missing one.
every_question <- paste(c("id", app$read_protocol(app$builtin_questionnaires$sleep$path)$element), collapse = ",")

test_that("an upload with a number that cannot be read is refused, and the message names it", {
  after <- upload_to_new_project(file_of(c(names_line, "a1,7 hours,4,1", 'a2," 7,5 ",3,0', "a3,8,five,1", "a4,8,2,1")))
  expect_equal(nrow(after$records), 0)
  expect_equal(after$messages, paste("Nothing was uploaded. 3 values cannot be right: a1 sleep_hours = 7 hours;",
                                     "a2 sleep_hours = 7,5; a3 sleep_quality = five."))
})

test_that("the BIOL 3 activity refuses a pulse count that cannot be read", {
  class <- read.csv(demo_file, colClasses = "character", check.names = FALSE)
  class$baseline_hr30[50] <- "36 beats"
  path <- withr::local_tempfile(fileext = ".csv")
  write.csv(class, path, row.names = FALSE, na = "")
  id <- class[[grep("^(id|netid)$", names(class), ignore.case = TRUE)]][50]
  after <- upload_to_new_project(path, "bio3")
  expect_equal(nrow(after$records), 0)
  expect_equal(after$messages, paste0("Nothing was uploaded. 1 value cannot be right: ", id, " baseline_hr30 = 36 beats."))
})

test_that("an Excel file with a text or a time in place of a number is refused, far down as well", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  rows <- lapply(1:1100, function(i) list(paste0("p", i), 7, 4, "1"))
  rows[[2]][[2]] <- time_cell(7.5)
  rows[[1090]][[2]] <- "7 h"
  write_xlsx(path, c(list(as.list(strsplit(names_line, ",")[[1]])), rows))
  after <- upload_to_new_project(path)
  expect_equal(nrow(after$records), 0)
  expect_equal(after$messages, paste("Nothing was uploaded. 2 values cannot be right: p2 sleep_hours = 07:30;",
                                     "p1090 sleep_hours = 7 h."))
})

test_that("a missing answer is stored as empty, however it is written", {
  missing <- c("", "NA", "N/A", "na", "n/a", ".", " ", "NaN")
  after <- upload_to_new_project(file_of(c(names_line, paste0("a", seq_along(missing), ",", missing, ",4,1"), "b1, 7.5 ,4,1")))
  expect_equal(after$records$sleep_hours, c(rep(NA, length(missing)), 7.5))
  expect_equal(after$records$sleep_quality, rep(4, length(missing) + 1))
})

test_that("a file with every question gives one message, whatever other columns it has", {
  after <- upload_to_new_project(demo_file, "bio3")
  expect_equal(nrow(after$records), 50)
  expect_equal(after$messages, "Successfully uploaded 50 records.")

  after <- upload_to_new_project(file_of(c(paste0("StartDate,", every_question), "2026-12-01,a1,2,7,1,4,1,2,7,1,Home,None")))
  expect_equal(after$messages, "Successfully uploaded 1 record.")
})

test_that("a file without a column for a question is stored, and a message names the question", {
  after <- upload_to_new_project(file_of(c(sub("sleep_hours", "sleep_hour", every_question), "a1,2,7,1,4,1,2,7,1,Home,None")))
  expect_equal(after$records$sleep_quality, 4)
  expect_equal(after$messages, c(
    "Successfully uploaded 1 record.",
    paste("The file has no column for 1 question, which is empty in these records: sleep_hours.",
          "Columns that were left out: sleep_hour.")
  ))

  after <- upload_to_new_project(file_of(c("id,baseline_hr30", "a1,35")), "bio3")
  expect_match(after$messages[2], "^The file has no column for 49 questions, which are empty in these records: ")
  expect_match(after$messages[2], "prequiz_hr30(, [a-z_0-9]+){9}; and 39 more\\.$")
})

test_that("a file is refused when no column or more than one belongs to a question", {
  after <- upload_to_new_project(file_of(c("id,sleep,quality", "a1,7,4")))
  expect_equal(nrow(after$records), 0)
  expect_match(after$messages, "^Nothing was uploaded. The file has no column for any question")

  after <- upload_to_new_project(file_of(c("id,sleep_hours,sleep_quality,Sleep_Hours", "a1,,4,7")))
  expect_equal(nrow(after$records), 0)
  expect_equal(after$messages, "Nothing was uploaded. The file has more than one column for: sleep_hours.")

  after <- upload_to_new_project(file_of(c("NetID,id,sleep_hours", "a1,b1,7")))
  expect_equal(nrow(after$records), 0)
  expect_equal(after$messages, "Nothing was uploaded. The file has more than one column for: id.")
})

test_that("a file without a column for the participant ID is refused", {
  after <- upload_to_new_project(file_of(c("name,sleep_hours", "a1,7")))
  expect_equal(nrow(after$records), 0)
  expect_equal(after$messages, paste("Nothing was uploaded. The file has no column for the participant ID,",
                                     "which is named id or netid."))
  questionnaire <- file_of(c("element,section,field_type,label", "netid,,text,Your NetID?", "n,,number,N?"))
  after <- upload_to_questionnaire(questionnaire, file_of(c("netid,n", "f00,1")))
  expect_equal(nrow(after$records), 0)
  expect_match(after$messages, "which is named id.", fixed = TRUE)
})

# A project whose question `hours` is a text, with an answer in each record.
# Returns its creator key and the file of a version where it is a number.
text_to_number <- function(answers, env = parent.frame()) {
  local_workdir(env)
  version <- function(type) file_of(c("element,section,field_type,label", paste0("hours,,", type, ",Hours?"),
                                      "note,,text,Note?"), env = env)
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = list(datapath = version("text")))
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  app$add_records(key, data.frame(id = paste0("a", seq_along(answers)), hours = answers, note = "x",
                                  timestamp = Sys.time(), submitter_key = NA))
  list(key = key, new = version("number"))
}

test_that("an upgrade that would lose an answer is refused, and the answers stay", {
  project <- text_to_number(c("7", "about seven", NA))
  before <- app$read_project_data(project$key)
  result <- app$upgrade_questionnaire(project$key, project$new)
  expect_false(result$upgraded)
  expect_match(result$refused, "1 value cannot be right: a2 hours = about seven.", fixed = TRUE)
  expect_equal(app$read_project_data(project$key), before)
  expect_equal(app$read_project_questionnaire(project$key)$field_type, c("text", "text"))

  shiny::testServer(app$server, {
    open_project(session, project$key)
    session$setInputs(upgradeFile = list(datapath = project$new))
    click(session, "previewUpgrade")
    page <- output$upgradePlan$html
    expect_match(page, "a2 hours = about seven", fixed = TRUE)
    expect_no_match(page, "confirmUpgrade")
  })
})

test_that("an upgrade from text to a number is made when every answer is a number or missing", {
  project <- text_to_number(c("7", " 7.5 ", "n/a", NA))
  result <- app$upgrade_questionnaire(project$key, project$new)
  expect_true(result$upgraded)
  expect_equal(app$read_project_data(project$key)$hours, c(7, 7.5, NA, NA))
})

test_that("an upgrade from a number to a text keeps the digits", {
  local_workdir()
  version <- function(type, choices = "") {
    file_of(c("element,section,field_type,label,choices", paste0("n,,", type, ",N?,", choices)),
            env = parent.frame(2))
  }
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = list(datapath = version("number")))
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  app$add_records(key, data.frame(id = paste0("a", 1:4), n = c(100000, 0.1, 1234567.25, NA),
                                  timestamp = Sys.time(), submitter_key = NA))
  choices <- version("choice", '"100000, Many | 0.1, Few | 1234567.25, Odd"')
  expect_null(app$plan_upgrade(app$read_project_data(key), app$read_project_questionnaire(key),
                               app$read_protocol(choices))$refused)
  expect_true(app$upgrade_questionnaire(key, version("text"))$upgraded)
  expect_equal(app$read_project_data(key)$n, c("100000", "0.1", "1234567.25", NA))
})

# The inputs of the dialog that edits a record, by the kind of each.
sliders <- function(form) lengths(regmatches(form, gregexpr("js-range-slider", form)))
number_boxes <- function(form) lengths(regmatches(form, gregexpr(' type="number"', form)))

test_that("a rating that is missing in a record stays missing when the record is edited", {
  sleep <- app$read_protocol(app$builtin_questionnaires$sleep$path)
  rating <- sleep[sleep$element == "sleep_quality", ]
  input <- function(...) as.character(app$element_input(rating, "edit_", ...))
  expect_equal(c(sliders(input()), sliders(input(4)), sliders(input(NA))), c(1, 1, 0))
  expect_equal(number_boxes(input(NA)), 1)

  # The 2025 form: 42 ratings, and 8 numbers beside them.
  record <- as.data.frame(stats::setNames(rep(list(NA_real_), nrow(app$protocol)), app$protocol$element))
  form <- function(...) as.character(app$record_form(app$protocol, ...))
  expect_equal(c(sliders(form()), number_boxes(form())), c(42, 8))
  expect_equal(c(sliders(form("edit_", record)), number_boxes(form("edit_", record))), c(0, 50))
  record$med_stress <- 7
  expect_equal(c(sliders(form("edit_", record)), number_boxes(form("edit_", record))), c(1, 49))
})

test_that("an answer with a line break is edited in a box that keeps it", {
  row <- app$read_protocol(file_of(c("element,section,field_type,label,display", "t,,text,Text?,text")))
  expect_no_match(as.character(app$element_input(row, "edit_", "one line")), "<textarea")
  expect_match(as.character(app$element_input(row, "edit_", "two\nlines")), "<textarea")
})

test_that("the number of participants is a whole number from 1 to 1000", {
  local_workdir()
  messages <- keep_notifications()
  shiny::testServer(app$server, {
    session$setInputs(creatorName = "Test", creatorEmail = "t@example.org", institution = "Example",
                      className = "Class", schoolLevel = "college", questionnaireChoice = "sleep",
                      experimentStartDate = Sys.Date(), experimentEndDate = Sys.Date())
    for (given in c("30 students", "abc", "0", "-3", "2.5", "1001", "Inf")) {
      session$setInputs(expectedParticipants = given)
      click(session, "confirmCreate")
      expect_null(values$currentProject)
    }
    expect_equal(messages(), rep("Give the number of participants as a whole number from 1 to 1000.", 7))
    expect_length(list.files("projects"), 0)

    for (given in c("1", "1000")) {
      session$setInputs(expectedParticipants = given)
      click(session, "confirmCreate")
      expect_length(values$currentProject$submitter_keys, as.numeric(given))
    }
    expect_length(messages(), 7)
    expect_length(list.files("projects"), 2)
  })
})
