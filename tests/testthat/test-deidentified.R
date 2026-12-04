# The download without identifiers: the answers to the questions marked as
# identifiers left out, a number in place of the participant ID, and no time.

marked_file <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c("element,section,field_type,label,choices,identifier",
               "full_name,,text,Your name,,y",
               "school_email,,text,Your school e-mail,,Y",
               'mood,,choice,How do you feel?,"1, Good | 2, Not good",',
               "hours,,number,Hours of sleep,,"), path)
  path
}

test_that("the marked answers, the ID, the time and the key are left out", {
  questionnaire <- app$read_protocol(marked_file())
  records <- data.frame(row_id = c(4, 9), id = c("ada01", "alan02"), timestamp = Sys.time(),
                        submitter_key = c("k1", NA), full_name = c("Ada Lovelace", "Alan Turing"),
                        school_email = c("ada@example.org", "alan@example.org"),
                        mood = c("1", NA), hours = c(7, 6.5), stringsAsFactors = FALSE)
  shared <- app$deidentified_data(records, questionnaire)
  expect_equal(names(shared), c("participant", "mood", "hours"))
  expect_equal(shared$participant, 1:2)
  expect_equal(shared$hours, c(7, 6.5))
  expect_match(app$deidentified_note(questionnaire), "Your name; Your school e-mail.", fixed = TRUE)
})

test_that("a project of an uploaded questionnaire offers both downloads", {
  local_workdir()
  path <- marked_file()
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = data.frame(
      name = "marked.csv", size = file.size(path), type = "text/csv",
      datapath = path, stringsAsFactors = FALSE
    ))
    create_project(session)
    click(session, "selectManual")
    session$setInputs(participantID = "ada01", full_name_input = "Ada Lovelace",
                      school_email_input = "ada@example.org", mood_input = "1", hours_input = 7)
    click(session, "saveManualData")
    page <- as.character(output$mainUI$html)
    expect_true(grepl("downloadDeidentifiedData", page, fixed = TRUE))
    expect_true(grepl("Questions marked as identifiers: Your name; Your school e-mail.", page, fixed = TRUE))
    shared_text <- readLines(output$downloadDeidentifiedData)
    expect_false(any(grepl("Ada|ada01|ada@example.org", shared_text)))
    shared <- read.csv(output$downloadDeidentifiedData)
    expect_equal(names(shared), c("participant", "mood", "hours"))
    complete <- read.csv(output$downloadAllData)
    expect_equal(complete$full_name, "Ada Lovelace")
  })
})

test_that("a project of the 2025 activity offers it too, with the answers and no ID", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session)
    click(session, "selectManual")
    enter_participant(session, "netid42")
    click(session, "stopAddingData")
    report <- as.character(output$reportGeneration$html)
    expect_true(grepl("downloadDeidentifiedData", report, fixed = TRUE))
    expect_true(grepl("No question of this questionnaire is marked as an identifier.", report, fixed = TRUE))
    shared <- read.csv(output$downloadDeidentifiedData)
    expect_equal(names(shared), c("participant", app$protocol$element))
    expect_false(any(grepl("netid42", readLines(output$downloadDeidentifiedData))))
  })
})
