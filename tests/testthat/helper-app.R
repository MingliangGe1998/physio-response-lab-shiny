# Shared setup for all tests.
# Loads the objects defined in app.R (helpers, ui, server) without starting a
# server, and provides small drivers for the server-side workflow.

app_dir   <- normalizePath(file.path("..", ".."), mustWork = TRUE)
app_file  <- file.path(app_dir, "app.R")
demo_file <- file.path(app_dir, "data", "simulated_bio3_data.csv")

app <- new.env(parent = globalenv())
# chdir: app.R reads the protocol file from its own folder when it is loaded.
suppressPackageStartupMessages(sys.source(app_file, envir = app, chdir = TRUE))

hr_columns <- function() paste0(app$section_prefixes, "_hr30")

affect_columns <- function() {
  as.vector(t(outer(app$section_prefixes, names(app$affect_measures), paste, sep = "_")))
}

# The app stores projects in ./projects relative to the working directory,
# so every test gets its own empty working folder.
local_workdir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(dir, .local_envir = env)
  invisible(dir)
}

# Action buttons only fire when their value changes.
.clicks <- new.env()
click <- function(session, id) {
  n <- get0(id, envir = .clicks, ifnotfound = 0) + 1
  assign(id, n, envir = .clicks)
  do.call(session$setInputs, stats::setNames(list(n), id))
}

create_project <- function(session, participants = 3, name = "Demo Class") {
  session$setInputs(
    creatorName = "Test Instructor",
    creatorEmail = "instructor@example.org",
    institution = "Example College",
    expectedParticipants = as.character(participants),
    experimentStartDate = Sys.Date(),
    experimentEndDate = Sys.Date() + 7,
    className = name,
    schoolLevel = "college",
    projectDescription = ""
  )
  click(session, "confirmCreate")
  click(session, "continueToWorkspace")
}

open_project <- function(session, key) {
  session$setInputs(recallKey = key)
  click(session, "confirmRecall")
}

# Fill the manual entry form for one participant and press "Save Data".
# `count` is the 30-second pulse count used for every section.
enter_participant <- function(session, id, count = 35, rating = 5, score = 80) {
  values <- list(participantID = id, cognitive_gamescore_input = score)
  for (prefix in app$section_prefixes) {
    values[[paste0(prefix, "_hr30_input")]] <- count
    for (measure in names(app$affect_measures)) {
      values[[paste0(prefix, "_", measure, "_input")]] <- rating
    }
  }
  do.call(session$setInputs, values)
  click(session, "saveManualData")
}

upload_file <- function(session, path) {
  click(session, "selectFile")
  session$setInputs(uploadFile = data.frame(
    name = basename(path),
    size = file.size(path),
    type = "text/csv",
    datapath = path,
    stringsAsFactors = FALSE
  ))
}

# Writes a small Excel file: one sheet whose rows are given as lists of
# cells. A text becomes a text cell and a number a number cell. A number
# wrapped in time_cell() or date_cell() gets that format, as Excel gives one
# to a cell where 7:30 or a date was typed. The program zip packs the file.
time_cell <- function(hours) structure(hours / 24, style = 1)
date_cell <- function(date) structure(as.numeric(as.Date(date)) + 25569, style = 2)

write_xlsx <- function(path, rows) {
  cell_xml <- function(cell, row, column) {
    where <- paste0(LETTERS[column], row)
    if (is.na(cell)) return("")
    if (is.character(cell)) {
      return(sprintf('<c r="%s" t="inlineStr"><is><t>%s</t></is></c>', where, cell))
    }
    style <- attr(cell, "style")
    sprintf('<c r="%s" s="%d"><v>%s</v></c>', where, if (is.null(style)) 0L else as.integer(style),
            format(as.numeric(cell), digits = 17, scientific = FALSE))
  }
  row_xml <- vapply(seq_along(rows), function(r) {
    cells <- vapply(seq_along(rows[[r]]), function(k) cell_xml(rows[[r]][[k]], r, k), "")
    paste0('<row r="', r, '">', paste(cells, collapse = ""), "</row>")
  }, "")
  main <- "http://schemas.openxmlformats.org/spreadsheetml/2006/main"
  office <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  package <- "http://schemas.openxmlformats.org/package/2006"
  parts <- c(
    "[Content_Types].xml" = paste0(
      '<Types xmlns="', package, '/content-types">',
      '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
      '<Default Extension="xml" ContentType="application/xml"/>',
      '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>',
      '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>',
      '<Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/></Types>'),
    "_rels/.rels" = paste0(
      '<Relationships xmlns="', package, '/relationships"><Relationship Id="rId1" Type="', office,
      '/officeDocument" Target="xl/workbook.xml"/></Relationships>'),
    "xl/workbook.xml" = paste0(
      '<workbook xmlns="', main, '" xmlns:r="', office,
      '"><sheets><sheet name="Answers" sheetId="1" r:id="rId1"/></sheets></workbook>'),
    "xl/_rels/workbook.xml.rels" = paste0(
      '<Relationships xmlns="', package, '/relationships"><Relationship Id="rId1" Type="', office,
      '/worksheet" Target="worksheets/sheet1.xml"/><Relationship Id="rId2" Type="', office,
      '/styles" Target="styles.xml"/></Relationships>'),
    # Number formats of Excel: 0 is plain, 20 is a time, 14 is a date.
    "xl/styles.xml" = paste0(
      '<styleSheet xmlns="', main, '"><fonts count="1"><font/></fonts><fills count="1"><fill/></fills>',
      '<borders count="1"><border/></borders><cellStyleXfs count="1"><xf/></cellStyleXfs><cellXfs count="3">',
      '<xf numFmtId="0"/><xf numFmtId="20" applyNumberFormat="1"/><xf numFmtId="14" applyNumberFormat="1"/>',
      '</cellXfs></styleSheet>'),
    "xl/worksheets/sheet1.xml" = paste0(
      '<worksheet xmlns="', main, '"><sheetData>', paste(row_xml, collapse = ""), "</sheetData></worksheet>")
  )
  folder <- withr::local_tempdir()
  for (name in names(parts)) {
    file <- file.path(folder, name)
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    writeLines(paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>', parts[[name]]), file,
               useBytes = TRUE)
  }
  path <- normalizePath(path, mustWork = FALSE)
  withr::with_dir(folder, utils::zip(path, names(parts), flags = "-q -X", zip = Sys.which("zip")))
  invisible(path)
}

# The number of records a project holds in storage now. It asks the app's own
# storage function, so it does not count what a session holds in memory.
rows_on_disk <- function(creator_key) {
  nrow(app$read_project_data(creator_key))
}

# Cells of an HTML table as a list of character vectors, one per row.
html_table_rows <- function(html) {
  rows <- regmatches(html, gregexpr("<tr[^>]*>.*?</tr>", html, perl = TRUE))[[1]]
  lapply(rows, function(row) {
    cells <- regmatches(row, gregexpr("<t[dh][^>]*>.*?</t[dh]>", row, perl = TRUE))[[1]]
    trimws(gsub("<[^>]+>", "", cells))
  })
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

# Keeps the notifications that the server would show, until the test that
# called this ends, and returns a function that gives their texts in order.
keep_notifications <- function(env = parent.frame()) {
  shown <- character()
  assign("showNotification", function(ui, ...) shown <<- c(shown, as.character(ui)), envir = app)
  withr::defer(rm("showNotification", envir = app), envir = env)
  function() shown
}

# Writes a CSV file from its lines, in UTF-8 unless another encoding is given,
# and removes it when the test that called this ends. `mark` puts a byte order
# mark at its start.
file_of <- function(lines, encoding = "UTF-8", mark = FALSE, end = "\n", env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  bytes <- iconv(paste0(paste(enc2utf8(lines), collapse = end), end), "UTF-8", encoding, toRaw = TRUE)[[1]]
  writeBin(c(if (mark) as.raw(c(0xef, 0xbb, 0xbf)), bytes), path)
  path
}

# Uploads a file to a new project, of the example on sleep and study unless
# another questionnaire is named. Returns the records as they are on disk and
# the messages that the page showed.
upload_to_new_project <- function(path, questionnaire = "sleep") {
  local_workdir()
  messages <- keep_notifications()
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = questionnaire)
    create_project(session)
    key <<- values$currentProject$creator_key
    upload_file(session, path)
  })
  list(records = app$read_project_data(key), messages = messages())
}

# Uploads a file to a new project of the questionnaire in a file.
upload_to_questionnaire <- function(questionnaire, path) {
  local_workdir()
  messages <- keep_notifications()
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = list(datapath = questionnaire))
    create_project(session)
    key <<- values$currentProject$creator_key
    upload_file(session, path)
  })
  list(records = app$read_project_data(key), messages = messages())
}
