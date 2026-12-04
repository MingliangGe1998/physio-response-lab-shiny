# Projects with a questionnaire of their own: the choice when a project is
# made, the protocol file in its folder, and the form, upload, preview and
# export built from that file.

bio3_file <- file.path(app_dir, "protocols", "bio3-2025.csv")
example_file <- file.path(app_dir, "protocols", "sleep-habits-2026.csv")
example <- app$read_protocol(example_file)

# Makes a project with the questionnaire `choice`, and with `file` as the
# uploaded protocol file when `choice` is "upload".
create_with <- function(session, choice, file = NULL) {
  session$setInputs(questionnaireChoice = choice)
  if (!is.null(file)) {
    session$setInputs(questionnaireFile = data.frame(
      name = basename(file), size = file.size(file), type = "text/csv",
      datapath = file, stringsAsFactors = FALSE
    ))
  }
  create_project(session)
}

# One answer for each element of the example, as the form would send them.
example_answers <- function(id) {
  list(participantID = id, year_in_school_input = "2", sleep_hours_input = 7.5,
       screen_before_bed_input = "0", sleep_quality_input = 4, caffeine_drinks_input = 2,
       study_hours_input = 3, focus_input = 7, main_course_input = "3",
       study_place_input = "  Library  ", comments_input = "")
}

project_keys <- function() list.dirs("projects", full.names = FALSE, recursive = FALSE)

test_that("a project made with the example keeps its protocol file and opens with it", {
  local_workdir()
  key <- NULL
  submitter <- NULL
  shiny::testServer(app$server, {
    create_with(session, "sleep")
    key <<- values$currentProject$creator_key
    submitter <<- values$currentProject$submitter_keys[1]
    expect_identical(values$questionnaire, example)
    expect_false(app$is_bio3(values$questionnaire))
    click(session, "closeProject")
    expect_identical(values$questionnaire, app$protocol)
  })
  stored <- file.path("projects", key, "protocol.csv")
  expect_equal(unname(tools::md5sum(stored)), unname(tools::md5sum(example_file)))
  for (opening in c(key, submitter)) {
    shiny::testServer(app$server, {
      open_project(session, opening)
      expect_identical(values$questionnaire, example)
    })
  }
})

test_that("a project of the 2025 activity keeps the file too, and one without it opens as 2025", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    create_project(session)
    key <<- values$currentProject$creator_key
    expect_true(app$is_bio3(values$questionnaire))
  })
  stored <- file.path("projects", key, "protocol.csv")
  expect_equal(unname(tools::md5sum(stored)), unname(tools::md5sum(bio3_file)))
  # A project made by version 1.1.0 has no protocol file.
  file.remove(stored)
  shiny::testServer(app$server, {
    open_project(session, key)
    expect_true(app$is_bio3(values$questionnaire))
  })
})

test_that("an uploaded protocol file is checked before a project is made", {
  local_workdir()
  broken <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("element,section,field_type,label", "mood,,choice,How do you feel?"), broken)
  good <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("element,section,field_type,label", "mood,,text,How do you feel?"), good)
  shiny::testServer(app$server, {
    create_with(session, "upload")
    expect_null(values$currentProject)
    create_with(session, "upload", broken)
    expect_null(values$currentProject)
    expect_length(project_keys(), 0)
    create_with(session, "upload", good)
    expect_equal(values$questionnaire$element, "mood")
    expect_equal(values$questionnaire$display, "text")
  })
  expect_length(project_keys(), 1)
})

test_that("a changed copy of the 2025 file is not the 2025 activity", {
  changed <- app$protocol
  changed$flag_above[1] <- 61
  expect_false(app$is_bio3(changed))
  expect_true(app$is_bio3(app$read_protocol(bio3_file)))
  expect_false(app$is_bio3(example))
})

# The opening tags of one kind in a piece of HTML, such as every <input ...>.
# The checks below look at each tag whole, so the order of its attributes,
# which can change between versions of Shiny, does not matter.
opening_tags <- function(html, tag) {
  regmatches(html, gregexpr(paste0("<", tag, "\\b[^>]*>"), html))[[1]]
}

test_that("the form of the example has one input of the right kind for each element", {
  local_workdir()
  shiny::testServer(app$server, {
    create_with(session, "sleep")
    click(session, "selectManual")
    form <- as.character(output$uploadInterface$html)
    for (element in example$element) {
      expect_true(grepl(paste0('id="', element, '_input"'), form, fixed = TRUE), info = element)
    }
    inputs <- opening_tags(form, "input")
    radio_in <- function(name) sum(grepl('type="radio"', inputs, fixed = TRUE) &
                                     grepl(paste0('name="', name, '"'), inputs, fixed = TRUE))
    expect_equal(radio_in("year_in_school_input"), 5)
    expect_equal(radio_in("screen_before_bed_input"), 2)
    expect_equal(sum(grepl('id="main_course_input"', opening_tags(form, "select"), fixed = TRUE)), 1)
    expect_equal(sum(grepl('id="comments_input"', opening_tags(form, "textarea"), fixed = TRUE)), 1)
    focus <- inputs[grepl('id="focus_input"', inputs, fixed = TRUE)]
    expect_length(focus, 1)
    for (attribute in c('class="js-range-slider"', 'data-min="1"', 'data-max="10"')) {
      expect_true(grepl(attribute, focus, fixed = TRUE), info = attribute)
    }
    sleep <- inputs[grepl('id="sleep_hours_input"', inputs, fixed = TRUE)]
    expect_length(sleep, 1)
    for (attribute in c('type="number"', 'min="0"', 'max="24"')) {
      expect_true(grepl(attribute, sleep, fixed = TRUE), info = attribute)
    }
    expect_true(grepl("How many hours did you sleep last night? (hours)", form, fixed = TRUE))
    expect_true(grepl("Usual range: 4 to 11.", form, fixed = TRUE))
    expect_true(grepl("Usual range: up to 5.", form, fixed = TRUE))
    expect_false(grepl("hr30", form, fixed = TRUE))
  })
})

test_that("the form of the example stores each answer by its type", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    create_with(session, "sleep")
    key <<- values$currentProject$creator_key
    click(session, "selectManual")
    do.call(session$setInputs, example_answers("s01"))
    click(session, "saveManualData")
  })
  stored <- app$read_project_data(key)
  expect_equal(nrow(stored), 1)
  expect_equal(stored$sleep_hours, 7.5)
  expect_equal(stored$focus, 7)
  expect_identical(stored$screen_before_bed, "0")
  expect_identical(stored$main_course, "3")
  expect_identical(stored$study_place, "Library")
  expect_true(is.na(stored$comments))
})

test_that("the form of the example stores nothing when a value is refused", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    create_with(session, "sleep")
    key <<- values$currentProject$creator_key
    click(session, "selectManual")
    answers <- example_answers("s01")
    answers$sleep_hours_input <- 30
    do.call(session$setInputs, answers)
    click(session, "saveManualData")
    answers$sleep_hours_input <- 12
    answers$caffeine_drinks_input <- 8
    do.call(session$setInputs, answers)
    click(session, "saveManualData")
  })
  stored <- app$read_project_data(key)
  expect_equal(nrow(stored), 1)
  expect_equal(stored$sleep_hours, 12)
  expect_equal(app$check_values(stored$caffeine_drinks, "caffeine_drinks", example), "flag")
})

test_that("a file uploaded to the example is read as text, and a wrong code stores nothing", {
  local_workdir()
  key <- NULL
  upload <- function(session, rows) {
    path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
    writeLines(c(paste(c("id", example$element), collapse = ","), rows), path)
    upload_file(session, path)
  }
  shiny::testServer(app$server, {
    create_with(session, "sleep")
    key <<- values$currentProject$creator_key
    upload(session, c("s01,1,8,1,3,0,2,4,1,Home,Fine",
                      "s02,4,6.5,0,2,3,5,6,5, Desk , "))
    upload(session, "s03,01,8,1,3,0,2,4,1,Home,")
  })
  stored <- app$read_project_data(key)
  expect_equal(stored$id, c("s01", "s02"))
  expect_identical(stored$year_in_school, c("1", "4"))
  expect_equal(stored$sleep_hours, c(8, 6.5))
  expect_identical(stored$study_place, c("Home", "Desk"))
  expect_identical(stored$comments, c("Fine", NA))
})

test_that("the template, the preview and the export of the example have its columns", {
  local_workdir()
  shiny::testServer(app$server, {
    create_with(session, "sleep")
    click(session, "selectManual")
    do.call(session$setInputs, example_answers("s01"))
    click(session, "saveManualData")
    template <- read.csv(output$downloadTemplate, colClasses = "character")
    expect_equal(names(template), c("id", example$element))
    expect_equal(nrow(template), 3)
    expect_true(all(as.matrix(template[example$element]) == ""))
    exported <- read.csv(output$downloadAllData)
    expect_true(all(c("id", example$element) %in% names(exported)))
    expect_false(any(c("row_id", "submitter_key") %in% names(exported)))
    protocol_copy <- output$downloadProjectProtocol
    expect_equal(unname(tools::md5sum(protocol_copy)), unname(tools::md5sum(example_file)))
    for (name in c("mainUI", "dataPreview", "completionOverview", "recordsPreview")) {
      expect_error(output[[name]], NA, info = name)
    }
    expect_true(grepl("Records with Every Answer", as.character(output$completionOverview$html)))
  })
})

test_that("the creation dialog offers the two files and a blank one", {
  local_workdir()
  shiny::testServer(app$server, {
    expect_error(click(session, "createProject"), NA)
    expect_equal(unname(tools::md5sum(output$downloadProtocolBio3)), unname(tools::md5sum(bio3_file)))
    expect_equal(unname(tools::md5sum(output$downloadProtocolExample)), unname(tools::md5sum(example_file)))
    expect_equal(readLines(output$downloadProtocolBlank), paste(app$protocol_file_columns, collapse = ","))
  })
})

test_that("a submitter key of the example saves one record and cannot be used again", {
  local_workdir()
  key <- NULL
  submitter <- NULL
  shiny::testServer(app$server, {
    create_with(session, "sleep")
    key <<- values$currentProject$creator_key
    submitter <<- values$currentProject$submitter_keys[2]
  })
  shiny::testServer(app$server, {
    open_project(session, submitter)
    click(session, "selectManual")
    do.call(session$setInputs, example_answers(submitter))
    click(session, "saveManualData")
    expect_equal(nrow(values$projectData), 1)
  })
  shiny::testServer(app$server, {
    open_project(session, submitter)
    screen <- as.character(output$uploadInterface$html)
    expect_true(grepl("Data Already Submitted", screen, fixed = TRUE))
  })
  expect_identical(app$read_project_data(key)$submitter_key, submitter)
})
