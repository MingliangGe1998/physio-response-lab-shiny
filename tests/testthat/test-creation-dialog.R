# The sentence on the protocol file in the dialog that creates a project.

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
