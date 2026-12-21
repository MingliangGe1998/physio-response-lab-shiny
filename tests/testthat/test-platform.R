# The pages name the platform, and the BIOL 3 activity is its example.

test_that("the header and the home page name the platform and its example", {
  expect_equal(app$platform_name, "Questionnaire Data Collection and Analysis Platform")
  expect_true(grepl(app$platform_name, as.character(app$ui), fixed = TRUE))
  shiny::testServer(app$server, {
    home <- as.character(output$mainUI$html)
    for (part in c(app$platform_name, "About This Platform", "The Example: the BIOL 3 Activity",
                   "a protocol file of your", "in full or without identifiers")) {
      expect_true(grepl(part, home, fixed = TRUE), info = part)
    }
    expect_false(grepl("Physiological Response Lab", home, fixed = TRUE))
  })
})

test_that("the file of keys is headed with the name of the platform", {
  local_workdir()
  shiny::testServer(app$server, {
    create_project(session, participants = 2)
    keys <- readLines(output$downloadKeys)
    expect_equal(keys[1], paste(app$platform_name, "- Access Keys"))
    expect_true(any(grepl("Participant 2: ", keys, fixed = TRUE)))
  })
})

test_that("the home page names the seven sections of the BIOL 3 activity", {
  shiny::testServer(app$server, {
    home <- gsub("\\s+", " ", gsub("<[^>]+>", "", as.character(output$mainUI$html)))
    expect_true(grepl("The form has seven sections: Pre-Quiz, Post-Quiz, and the five sections",
                      home, fixed = TRUE))
    expect_false(grepl("five experimental sections", home, fixed = TRUE))
    expect_length(app$experiment_sections, 7)
    for (section in app$experiment_sections) {
      expect_true(grepl(section, home, fixed = TRUE), info = section)
    }
  })
})

test_that("the page has the name of the platform as its title", {
  head <- as.character(htmltools::renderTags(app$ui)$head)
  expect_true(grepl(paste0("<title>", app$platform_name, "</title>"), head, fixed = TRUE))
})
