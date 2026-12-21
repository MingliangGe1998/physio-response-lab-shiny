# The section Charts of a questionnaire other than the 2025 activity: what
# each chart shows, counted by hand for a small set of records, the questions
# that get no chart, and the section on the page of a creator.

example_file <- file.path(app_dir, "protocols", "sleep-habits-2026.csv")
example <- app$read_protocol(example_file)

question <- function(element, questionnaire = example) {
  questionnaire[questionnaire$element == element, , drop = FALSE]
}

# Four records of the example, the ones of test-questionnaire-summary.R. Some
# answers are missing, two hours of sleep and one count of drinks are outside
# their usual range, and nobody answered the hours of study or the comments.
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

# A questionnaire of one whole-number question, `steps`, with the refusing
# limits given.
whole_number <- function(refuse_below = "", refuse_above = "", env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c("element,section,field_type,label,refuse_below,refuse_above",
               paste0("steps,,integer,How many steps?,", refuse_below, ",", refuse_above)), path)
  app$read_protocol(path)
}

# A questionnaire with three questions marked as identifiers, one of each
# type, and a choice and a text question that are not marked.
marked_file <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c("element,section,field_type,label,choices,identifier",
               "student_number,,integer,Your student number,,y",
               "full_name,,text,Your name,,y",
               'lab_section,,choice,Your lab section,"1, Monday | 2, Tuesday",y',
               'mood,,choice,How do you feel?,"1, Good | 2, Not good",',
               "notes,,text,Anything else?,,"), path)
  path
}

# A project of the example with the four records, made through the app.
# Returns the project.
example_project <- function() {
  project <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    project <<- values$currentProject
  })
  added <- app$add_records(project$creator_key,
                           transform(records, timestamp = Sys.time(), submitter_key = NA))
  stopifnot(added$added)
  project
}

# The bars that a chart output draws, read from what the server sends to the
# page: the two axes, the width of each bar when it is given, and for bars on
# their side the order of the answers along the axis, from the bottom up.
drawn <- function(output_value) {
  figure <- jsonlite::fromJSON(output_value, simplifyVector = FALSE)$x
  trace <- figure$data[[1]]
  list(x = unlist(trace$x), y = unlist(trace$y), width = unlist(trace$width),
       orientation = trace$orientation, from_bottom = unlist(figure$layout$yaxis$categoryarray))
}

test_that("a choice has one bar for each answer in the order of the file, the ones nobody gave included", {
  chart <- app$question_chart(records, question("year_in_school"))
  expect_equal(chart$kind, "choice")
  expect_equal(chart$bars$label, c("First year", "Second year", "Third year", "Fourth year", "Other"))
  expect_equal(chart$bars$count, c(0L, 2L, 0L, 1L, 0L))
  expect_equal(c(chart$answered, chart$records, chart$outside), c(3, 4, 0))

  screen <- app$question_chart(records, question("screen_before_bed"))
  expect_equal(screen$bars$label, c("Yes", "No"))
  expect_equal(screen$bars$count, c(2L, 1L))
})

test_that("a rating and a count get one bar for each whole number of their refusing range", {
  quality <- app$question_chart(records, question("sleep_quality"))
  expect_equal(quality$kind, "values")
  expect_equal(quality$bars$label, c("1", "2", "3", "4", "5"))
  expect_equal(quality$bars$count, c(0L, 1L, 1L, 1L, 1L))
  expect_equal(c(quality$answered, quality$records, quality$outside), c(4, 4, 0))

  drinks <- app$question_chart(records, question("caffeine_drinks"))
  expect_equal(drinks$kind, "values")
  expect_equal(drinks$bars$label, as.character(0:20))
  expect_equal(drinks$bars$count, as.integer(0:20 %in% c(0, 2, 8)))
  expect_equal(c(drinks$answered, drinks$records, drinks$outside), c(3, 4, 1))

  focus <- app$question_chart(records, question("focus"))
  expect_equal(focus$bars$label, as.character(1:10))
  expect_equal(focus$bars$count, c(0L, 0L, 0L, 0L, 0L, 0L, 4L, 0L, 0L, 0L))
})

test_that("a whole number without both limits takes the range of its answers", {
  answers <- data.frame(id = c("a", "b", "c", "d"), steps = c(3, 5, 5, NA))
  for (questionnaire in list(whole_number(), whole_number(refuse_below = "0"),
                             whole_number(refuse_above = "100"))) {
    chart <- app$question_chart(answers, questionnaire)
    expect_equal(chart$kind, "values")
    expect_equal(chart$bars$label, c("3", "4", "5"))
    expect_equal(chart$bars$count, c(1L, 0L, 2L))
    expect_equal(c(chart$answered, chart$records), c(3, 4))
  }
  # With both limits, an answer outside them still gets its bar.
  chart <- app$question_chart(data.frame(id = c("a", "b"), steps = c(0, 3)), whole_number("1", "5"))
  expect_equal(chart$bars$label, as.character(0:5))
  expect_equal(chart$bars$count, c(1L, 0L, 0L, 1L, 0L, 0L))
})

test_that("21 whole numbers get a bar each, and 22 get a histogram", {
  answers <- data.frame(id = c("a", "b"), steps = c(10, 12))
  twenty_one <- app$question_chart(answers, whole_number("1", "21"))
  expect_equal(twenty_one$kind, "values")
  expect_equal(nrow(twenty_one$bars), 21)
  expect_equal(app$question_chart(answers, whole_number("0", "21"))$kind, "bins")

  by_answers <- app$question_chart(data.frame(id = c("a", "b"), steps = c(10, 30)), whole_number())
  expect_equal(by_answers$kind, "values")
  expect_equal(by_answers$bars$label, as.character(10:30))
  expect_equal(app$question_chart(data.frame(id = c("a", "b"), steps = c(10, 31)), whole_number())$kind,
               "bins")
})

test_that("any other number gets a histogram, with each answer in one bin", {
  hours <- app$question_chart(records, question("sleep_hours"))
  expect_equal(hours$kind, "bins")
  expect_equal(hours$bars$label, c("0 to 5", "5 to 10", "10 to 15"))
  expect_equal(hours$bars$count, c(1L, 1L, 1L))
  expect_equal(hours$bars$from, c(0, 5, 10))
  expect_equal(hours$bars$to, c(5, 10, 15))
  expect_equal(c(hours$answered, hours$records, hours$outside), c(3, 4, 2))

  # An answer on a bound is counted in the bin below it, and the lowest bound
  # in the first bin.
  on_bounds <- app$question_chart(data.frame(id = c("a", "b", "c"), sleep_hours = c(4, 6, 6.5)),
                                  question("sleep_hours"))
  expect_equal(on_bounds$bars$label, c("4 to 5", "5 to 6", "6 to 7"))
  expect_equal(on_bounds$bars$count, c(1L, 1L, 1L))

  # Twenty-three whole numbers, from 30 to 52, are too many for a bar each.
  counts <- app$question_chart(data.frame(id = as.character(30:52), steps = 30:52), whole_number())
  expect_equal(counts$kind, "bins")
  expect_equal(counts$bars$label, c("30 to 35", "35 to 40", "40 to 45", "45 to 50", "50 to 55"))
  expect_equal(counts$bars$count, c(6L, 5L, 5L, 5L, 2L))

  # A number that the file does not call whole gets a histogram even when
  # every answer is whole. So does a whole-number question that holds an
  # answer that is not whole, as it can after a change of its type.
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("element,section,field_type,label,refuse_below,refuse_above",
               "dose,,number,How much?,1,5"), path)
  whole_answers <- app$question_chart(data.frame(id = c("a", "b"), dose = c(2, 4)),
                                      app$read_protocol(path))
  expect_equal(whole_answers$kind, "bins")
  expect_equal(sum(whole_answers$bars$count), 2)
  not_whole <- app$question_chart(data.frame(id = c("a", "b"), steps = c(2, 3.5)), whole_number("1", "5"))
  expect_equal(not_whole$kind, "bins")
  expect_equal(sum(not_whole$bars$count), 2)

  expect_equal(app$chart_number(c(1000000, 0.00001, 2.5)), c("1000000", "0.00001", "2.5"))
})

test_that("a question nobody answered counts no answer", {
  study <- app$question_chart(records, question("study_hours"))
  expect_equal(c(study$answered, study$records, study$outside), c(0, 4, 0))
  expect_equal(nrow(study$bars), 0)

  steps <- app$question_chart(data.frame(id = "a", steps = NA_real_), whole_number("1", "3"))
  expect_equal(steps$answered, 0)
  expect_equal(steps$bars$count, c(0L, 0L, 0L))
  expect_equal(app$question_chart(data.frame(id = "a", steps = NA_real_), whole_number())$answered, 0)
})

test_that("the line under a chart counts the answers, and for a number the unusual ones", {
  expect_equal(app$chart_note(app$question_chart(records, question("year_in_school"))),
               "Answered by 3 of 4 records")
  expect_equal(app$chart_note(app$question_chart(records, question("sleep_hours"))),
               "Answered by 3 of 4 records; 2 outside the usual range")
  expect_equal(app$chart_note(app$question_chart(records[1, ], question("focus"))),
               "Answered by 1 of 1 record")
})

test_that("a text question and an identifier get no chart, each with its reason", {
  marked <- app$read_protocol(marked_file())
  expect_equal(app$charted_questions(marked)$element, "mood")
  without <- app$uncharted_questions(marked)
  expect_equal(without$Element, c("student_number", "full_name", "lab_section", "notes"))
  expect_equal(without$Reason, c(rep("Marked as an identifier", 3), "Text"))

  expect_equal(app$charted_questions(example)$element,
               c("year_in_school", "sleep_hours", "screen_before_bed", "sleep_quality",
                 "caffeine_drinks", "study_hours", "focus", "main_course"))
  expect_equal(app$uncharted_questions(example)$Question,
               c("Where did you study?", "Anything else about your sleep or your day?"))
})

test_that("two answers of a choice with one label are told apart by their codes", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("element,section,field_type,label,choices",
               'again,,choice,Would you come again?,"1, Yes | 2, Yes | 0, No"'), path)
  questionnaire <- app$read_protocol(path)
  chart <- app$question_chart(data.frame(id = c("a", "b", "c"), again = c("1", "2", "2")), questionnaire)
  expect_equal(chart$bars$label, c("Yes (1)", "Yes (2)", "No"))
  expect_equal(chart$bars$count, c(1L, 2L, 0L))
  expect_error(app$draw_question_chart(chart, questionnaire), NA)
})

test_that("the section has a part for each section of the form, the charts in the order of the file and the questions without one", {
  local_workdir()
  project <- example_project()
  shiny::testServer(app$server, {
    open_project(session, project$creator_key)
    page <- as.character(output$mainUI$html)
    expect_true(grepl("chartsSection", page, fixed = TRUE))
    expect_lt(regexpr("questionnaireSummary", page, fixed = TRUE), regexpr("chartsSection", page, fixed = TRUE))
    expect_false(grepl("summaryElement", as.character(output$questionnaireSummary$html), fixed = TRUE))

    section <- as.character(output$chartsSection$html)
    place <- function(text) regexpr(text, section, fixed = TRUE)[1]
    # Each part with its heading, each question in the order of the file, and
    # the list at the end.
    marks <- c("href=\"#chartPart_1\"", "About you", "id=\"chartPart_1\"", "questionChart_year_in_school",
               "href=\"#chartPart_2\"", "Last night", "id=\"chartPart_2\"", "questionChart_sleep_hours",
               "questionChart_screen_before_bed", "questionChart_sleep_quality",
               "href=\"#chartPart_3\"", "Today", "id=\"chartPart_3\"", "questionChart_caffeine_drinks",
               "How many hours have you studied today?", "No answers yet", "questionChart_focus",
               "questionChart_main_course", "Questions without a chart", "unchartedQuestions")
    places <- vapply(marks, place, 0)
    expect_true(all(places > 0), info = paste(marks[places < 0], collapse = ", "))
    expect_equal(order(places), seq_along(marks))
    # Eight questions are few enough for every part to start open.
    expect_equal(lengths(regmatches(section, gregexpr("class=\"collapse in\"", section, fixed = TRUE))), 3)
    expect_false(grepl("chart-part-title collapsed", section, fixed = TRUE))
    expect_true(grepl("1 question<", section, fixed = TRUE))
    expect_true(grepl("4 questions<", section, fixed = TRUE))
    # Nobody answered the hours of study, so no chart is asked for them.
    expect_false(grepl("questionChart_study_hours", section, fixed = TRUE))
    expect_equal(lengths(regmatches(section, gregexpr("No answers yet", section, fixed = TRUE))), 1)
    expect_equal(lengths(regmatches(section, gregexpr("id=\"questionChart_", section, fixed = TRUE))), 7)
    expect_true(grepl("Answered by 3 of 4 records; 2 outside the usual range", section, fixed = TRUE))
    expect_true(grepl("Answered by 0 of 4 records", section, fixed = TRUE))

    without <- output$unchartedQuestions
    expect_true(grepl("Where did you study?", without, fixed = TRUE))
    expect_true(grepl("Text", without, fixed = TRUE))
    expect_false(grepl("Marked as an identifier", without, fixed = TRUE))
  })
})

test_that("every chart draws the bars that were counted", {
  local_workdir()
  project <- example_project()
  shiny::testServer(app$server, {
    open_project(session, project$creator_key)
    for (element in c("year_in_school", "screen_before_bed", "main_course")) {
      chart <- app$question_chart(records, question(element))
      bars <- drawn(output[[paste0("questionChart_", element)]])
      expect_equal(bars$orientation, "h", info = element)
      expect_equal(bars$x, chart$bars$count, info = element)
      expect_equal(bars$y, chart$bars$label, info = element)
      # The first answer of the file is at the top.
      expect_equal(bars$from_bottom, rev(chart$bars$label), info = element)
    }
    for (element in c("sleep_quality", "caffeine_drinks", "focus")) {
      chart <- app$question_chart(records, question(element))
      bars <- drawn(output[[paste0("questionChart_", element)]])
      expect_equal(bars$x, as.numeric(chart$bars$label), info = element)
      expect_equal(bars$y, chart$bars$count, info = element)
    }
    hours <- drawn(output$questionChart_sleep_hours)
    expect_equal(hours$x, c(2.5, 7.5, 12.5))
    expect_equal(hours$y, c(1, 1, 1))
    expect_equal(hours$width, c(5, 5, 5))
  })
})

test_that("the first parts that hold twelve questions between them start open, and the first always does", {
  expect_equal(app$parts_open_at_start(c(1, 3, 4)), c(TRUE, TRUE, TRUE))
  expect_equal(app$parts_open_at_start(c(6, 6, 1)), c(TRUE, TRUE, FALSE))
  expect_equal(app$parts_open_at_start(c(7, 8, 7)), c(TRUE, FALSE, FALSE))
  expect_equal(app$parts_open_at_start(c(5, 8, 1)), c(TRUE, FALSE, FALSE))
  expect_equal(app$parts_open_at_start(13), TRUE)
  expect_equal(app$parts_open_at_start(c(13, 1)), c(TRUE, FALSE))

  # Three sections of five ratings each: the third part starts closed, and
  # its charts can still be drawn when it is opened.
  local_workdir()
  path <- withr::local_tempfile(fileext = ".csv")
  rating <- function(section, i) {
    paste0("q", section, i, ",Part ", section, ",integer,Rating ", section, i, ",slider,1,5")
  }
  writeLines(c("element,section,field_type,label,display,refuse_below,refuse_above",
               unlist(lapply(1:3, function(section) vapply(1:5, function(i) rating(section, i), "")))), path)
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = data.frame(
      name = "ratings.csv", size = file.size(path), type = "text/csv",
      datapath = path, stringsAsFactors = FALSE
    ))
    create_project(session)
    record <- data.frame(id = "r1", timestamp = Sys.time(), submitter_key = NA, stringsAsFactors = FALSE)
    for (element in values$questionnaire$element) record[[element]] <- 4
    expect_true(app$add_records(values$currentProject$creator_key, record)$added)
    click(session, "refreshProject")
    section <- as.character(output$chartsSection$html)
    expect_true(grepl("id=\"chartPart_1\" class=\"collapse in\"", section, fixed = TRUE))
    expect_true(grepl("id=\"chartPart_2\" class=\"collapse in\"", section, fixed = TRUE))
    expect_true(grepl("id=\"chartPart_3\" class=\"collapse\"", section, fixed = TRUE))
    expect_equal(lengths(regmatches(section, gregexpr("chart-part-title collapsed", section, fixed = TRUE))), 1)
    expect_equal(lengths(regmatches(section, gregexpr("aria-expanded=\"false\"", section, fixed = TRUE))), 1)
    expect_true(grepl("questionChart_q35", section, fixed = TRUE))
    expect_equal(drawn(output$questionChart_q35)$y, c(0, 0, 0, 1, 0))
  })
})

test_that("an excluded record is left out of every chart", {
  local_workdir()
  project <- example_project()
  shiny::testServer(app$server, {
    open_project(session, project$creator_key)
    session$setInputs(excludeRow = 2)
    expect_equal(drawn(output$questionChart_sleep_quality)$y, c(0, 0, 1, 1, 1))
    expect_equal(drawn(output$questionChart_year_in_school)$x, c(0, 1, 0, 1, 0))
    expect_equal(drawn(output$questionChart_sleep_hours)$y, c(1, 0, 1))
    section <- as.character(output$chartsSection$html)
    expect_true(grepl("Answered by 3 of 3 records", section, fixed = TRUE))
    expect_false(grepl("of 4 records", section, fixed = TRUE))
  })
})

test_that("a project without a record shows no chart", {
  local_workdir()
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "sleep")
    create_project(session)
    section <- as.character(output$chartsSection$html)
    expect_true(grepl("No data to chart yet. Please upload data first.", section, fixed = TRUE))
    expect_false(grepl("questionChart_", section, fixed = TRUE))
  })
})

test_that("the answers to a question marked as an identifier are nowhere in the section", {
  local_workdir()
  path <- marked_file()
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = data.frame(
      name = "marked.csv", size = file.size(path), type = "text/csv",
      datapath = path, stringsAsFactors = FALSE
    ))
    create_project(session)
    added <- app$add_records(values$currentProject$creator_key, data.frame(
      id = c("m1", "m2"), timestamp = Sys.time(), submitter_key = NA,
      student_number = c(987654, 987655), full_name = c("Ada Lovelace", "Alan Turing"),
      lab_section = c("1", "2"), mood = c("1", "1"), notes = c("Fine", NA),
      stringsAsFactors = FALSE
    ))
    expect_true(added$added)
    click(session, "refreshProject")
    section <- as.character(output$chartsSection$html)
    expect_true(grepl("questionChart_mood", section, fixed = TRUE))
    # The file names no section, so the one part is headed Questions.
    expect_true(grepl("href=\"#chartPart_1\"[^>]*>\\s*Questions\\s*<small", section))
    for (absent in c("questionChart_student_number", "questionChart_lab_section", "987654", "Ada Lovelace",
                     "Monday")) {
      expect_false(grepl(absent, section, fixed = TRUE), info = absent)
    }
    without <- output$unchartedQuestions
    expect_true(grepl("Your student number", without, fixed = TRUE))
    expect_true(grepl("Marked as an identifier", without, fixed = TRUE))
    expect_equal(drawn(output$questionChart_mood)$x, c(2, 0))
    # No chart is made for an identifier, so the page could not ask for one.
    expect_error(output$questionChart_student_number)
    expect_error(output$questionChart_lab_section)
  })
})

test_that("a project of the 2025 activity and a submitter have no such section", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    enter_participant(session, "p01")
    expect_false(grepl("chartsSection", as.character(output$mainUI$html), fixed = TRUE))
    expect_error(output$questionChart_baseline_hr30)
  })
  project <- example_project()
  shiny::testServer(app$server, {
    open_project(session, project$submitter_keys[1])
    expect_false(grepl("chartsSection", as.character(output$mainUI$html), fixed = TRUE))
    expect_error(output$chartsSection)
    expect_error(output$questionChart_sleep_quality)
  })
})
