# The summary of a questionnaire other than the 2025 activity: its three
# tables, worked out by hand for a small set of records, and its section.

example_file <- file.path(app_dir, "protocols", "sleep-habits-2026.csv")
example <- app$read_protocol(example_file)

# Four records of the example. Some answers are missing, two hours of sleep
# and one count of drinks are outside their usual range, and nobody answered
# the hours of study or the comments.
records <- data.frame(
  id = c("s1", "s2", "s3", "s4"),
  year_in_school = c("2", "2", "4", NA),
  sleep_hours = c(7.5, 3, 12, NA),
  screen_before_bed = c("1", "0", "1", NA),
  sleep_quality = c(4, 2, 5, 3),
  caffeine_drinks = c(2, 8, NA, 0),
  study_hours = c(NA_real_, NA, NA, NA),
  focus = c(7, 7, 7, 7),
  main_course = c("1", "1", "1", "1"),
  study_place = c("Library", NA, "  ", "Home"),
  comments = c(NA_character_, NA, NA, NA),
  stringsAsFactors = FALSE
)

test_that("the numbers are summarized one row each, with the answers outside the usual range", {
  numbers <- app$number_summary(records, example)
  expect_equal(numbers$Element, c("sleep_hours", "sleep_quality", "caffeine_drinks", "study_hours", "focus"))
  sleep <- numbers[numbers$Element == "sleep_hours", ]
  expect_equal(unlist(sleep[c("Answered", "Mean", "SD", "Min", "Median", "Max", "Outside the Usual Range")]),
               c(Answered = 3, Mean = 7.5, SD = 4.5, Min = 3, Median = 7.5, Max = 12,
                 `Outside the Usual Range` = 2))
  caffeine <- numbers[numbers$Element == "caffeine_drinks", ]
  expect_equal(unlist(caffeine[c("Answered", "Mean", "SD", "Median", "Outside the Usual Range")]),
               c(Answered = 3, Mean = 3.33, SD = 4.16, Median = 2, `Outside the Usual Range` = 1))
  nobody <- numbers[numbers$Element == "study_hours", ]
  expect_equal(nobody$Answered, 0)
  expect_true(all(is.na(unlist(nobody[c("Mean", "SD", "Min", "Median", "Max")]))))
  expect_equal(nobody$`Outside the Usual Range`, 0)
  expect_equal(numbers$Question[1], "How many hours did you sleep last night?")
})

test_that("each answer of a choice is counted, the ones nobody gave included", {
  choices <- app$choice_summary(records, example)
  year <- choices[choices$Element == "year_in_school", ]
  expect_equal(year$Answer, c("First year", "Second year", "Third year", "Fourth year", "Other"))
  expect_equal(year$Count, c(0L, 2L, 0L, 1L, 0L))
  expect_equal(year$Percent, c(0, 66.7, 0, 33.3, 0))
  screen <- choices[choices$Element == "screen_before_bed", ]
  expect_equal(screen$Code, c("1", "0"))
  expect_equal(screen$Count, c(2L, 1L))
  course <- choices[choices$Element == "main_course", ]
  expect_equal(course$Count, c(4L, 0L, 0L, 0L, 0L))
  expect_equal(course$Percent, c(100, 0, 0, 0, 0))
  blank <- app$choice_summary(data.frame(screen_before_bed = c("1", "", " ")),
                              example[example$element == "screen_before_bed", ])
  expect_equal(blank$Count, c(1L, 0L))
  expect_equal(blank$Percent, c(100, 0))
})

test_that("a text question counts the answers that are not empty", {
  text <- app$text_summary(records, example)
  expect_equal(text$Element, c("study_place", "comments"))
  expect_equal(text$Answered, c(2L, 0L))
})

test_that("the summary section shows the three tables, and no chart of one question", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  added <- app$add_records(key, transform(records, timestamp = Sys.time(), submitter_key = NA))
  expect_true(added$added)
  shiny::testServer(app$server, {
    open_project(session, key)
    expect_true(grepl("questionnaireSummary", as.character(output$mainUI$html), fixed = TRUE))
    summary <- as.character(output$questionnaireSummary$html)
    for (part in c("Participants: 4", "numberSummary", "choiceSummary", "textSummary")) {
      expect_true(grepl(part, summary, fixed = TRUE), info = part)
    }
    expect_true(grepl("Outside the Usual Range", output$numberSummary, fixed = TRUE))
    expect_true(grepl("Second year", output$choiceSummary, fixed = TRUE))
    # The section Charts shows a chart for every question, so the summary has
    # none to choose.
    expect_false(grepl("summaryElement", summary, fixed = TRUE))
    expect_error(output$summaryPlot)
  })
})

test_that("a project of the 2025 activity has no such section, and text alone has one table and no chart", {
  local_workdir()
  only_text <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("element,section,field_type,label", "mood,,text,How do you feel?"), only_text)
  shiny::testServer(app$server, {
    create_project(session)
    expect_false(grepl("questionnaireSummary", as.character(output$mainUI$html), fixed = TRUE))
  })
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = data.frame(
      name = "mood.csv", size = file.size(only_text), type = "text/csv",
      datapath = only_text, stringsAsFactors = FALSE
    ))
    create_project(session)
    click(session, "selectManual")
    session$setInputs(participantID = "m1", mood_input = "Calm")
    click(session, "saveManualData")
    summary <- as.character(output$questionnaireSummary$html)
    expect_true(grepl("textSummary", summary, fixed = TRUE))
    expect_false(grepl("numberSummary", summary, fixed = TRUE))
    charts <- as.character(output$chartsSection$html)
    expect_true(grepl("No question of this questionnaire gets a chart.", charts, fixed = TRUE))
    expect_false(grepl("questionChart_", charts, fixed = TRUE))
    expect_true(grepl("How do you feel?", output$unchartedQuestions, fixed = TRUE))
  })
})
