# The sentence on the protocol file in the dialog that creates a project, and
# the keys in the dialog that follows it.

test_that("the sentence on the protocol file has no space before its punctuation", {
  shown <- NULL
  # The dialog is kept here instead of being shown.
  assign("showModal", function(ui, session = NULL) shown <<- ui, envir = app)
  withr::defer(rm("showModal", envir = app))
  shiny::testServer(app$server, {
    click(session, "createProject")
  })
  html <- as.character(shown)
  for (id in c("downloadProtocolBio3", "downloadProtocolExample", "downloadProtocolBlank")) {
    expect_true(grepl(paste0('id="', id, '"'), html, fixed = TRUE), info = id)
  }
  text <- gsub("\\s+", " ", gsub("<[^>]+>", "", html))
  expect_true(grepl(paste("To start one, download the BIOL 3 file, the example or a blank file.",
                          "The format of the file describes each column."), text, fixed = TRUE))
})

test_that("the dialog with the keys of a new project has no space before a colon", {
  local_workdir()
  dialog <- keep_dialogs()
  shiny::testServer(app$server, {
    create_project(session, participants = 2)
  })
  expect_true(grepl("Participant 1: ", dialog(), fixed = TRUE))
  expect_true(grepl("Participant 2: ", dialog(), fixed = TRUE))
  expect_false(grepl("Participant 1 :", dialog(), fixed = TRUE))
})
