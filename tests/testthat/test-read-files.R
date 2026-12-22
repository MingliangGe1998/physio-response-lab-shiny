# Reading an uploaded file and a protocol file as they are written: each value
# in its own column and row, or a message that names the row.

read_lines_as_csv <- function(lines, ...) app$read_csv_text(file_of(lines), ...)

names_line <- "id,sleep_hours,sleep_quality,study_place"

test_that("a CSV file is read as text, with quotation marks, line breaks and empty values", {
  # R writes a missing value as NA without quotation marks, and the answer "NA"
  # within them.
  read <- read_lines_as_csv(c("id,place,note", 'a1,"Home, upstairs","He said ""no"""',
                              'a2,"two', 'lines",', "a3,01,NA", 'a4,"NA",N/A'), na = "NA")
  expect_equal(read, data.frame(id = c("a1", "a2", "a3", "a4"),
                                place = c("Home, upstairs", "two\nlines", "01", "NA"),
                                note = c('He said "no"', "", NA, "N/A")))
  expect_equal(read_lines_as_csv(c("a,b", "x,"))$b, "")
})

test_that("a byte order mark, other line ends and blank lines change nothing", {
  lines <- c("id,place", "a1,Caf\u00e9", "a2,Library")
  plain <- app$read_csv_text(file_of(lines))
  expect_equal(plain$place, c("Caf\u00e9", "Library"))
  expect_equal(app$read_csv_text(file_of(lines, mark = TRUE)), plain)
  expect_equal(app$read_csv_text(file_of(lines, end = "\r\n")), plain)
  expect_equal(app$read_csv_text(file_of(lines, end = "\r")), plain)
  expect_equal(app$read_csv_text(file_of(c("", lines[1:2], "", lines[3], ""))), plain)
})

test_that("the files of the repository are read as read.csv() reads them", {
  for (file in c(demo_file, file.path(app_dir, "protocols", c("bio3-2025.csv", "sleep-habits-2026.csv")))) {
    expect_equal(app$read_csv_text(file, na = "NA"),
                 read.csv(file, colClasses = "character", na.strings = "NA", check.names = FALSE))
  }
})

test_that("a row that ends early is empty after its end, and empty values past the last column are left out", {
  expect_equal(read_lines_as_csv(c("id,a,b", "a1,1"))$b, "")
  expect_equal(read_lines_as_csv(c("id,a", "a1,1,", "a2,2,")), data.frame(id = c("a1", "a2"), a = c("1", "2")))
})

test_that("a value past the last column stops the reading and names the row", {
  expect_error(read_lines_as_csv(c("id,a", "a1,1", "a2,2,3")), "row 3 has a value past the last column")
  # A row is counted as a spreadsheet shows it: a blank row counts, and an
  # answer with a line break stays in one row.
  expect_error(read_lines_as_csv(c("id,a", "", 'a1,"two', 'lines"', "a2,2,3")), "row 4 has a value")
})

test_that("a quotation mark out of place stops the reading and names the row", {
  problem <- function(lines) tryCatch(read_lines_as_csv(lines), error = conditionMessage)
  expect_match(problem(c("id,a", 'a1,"Home', "a2,x", "a3,y")), "^row 2 has a quotation mark")
  expect_match(problem(c("id,a", "a1,x", 'a2,"Home')), "^row 3 has a quotation mark")
  expect_match(problem(c("id,a", 'a1,"Home', 'a2,"Library', "a3,y")), "^row 2 has a quotation mark")
  expect_match(problem(c("id,a", "a1,x", 'a2,5" tall')), "^row 3 has a quotation mark")
})

test_that("a file that is not UTF-8 or is empty is not read", {
  lines <- c("id,place", "a1,Caf\u00e9")
  expect_error(app$read_csv_text(file_of(lines, "CP1252")), "not saved as UTF-8")
  expect_error(app$read_csv_text(file_of(lines, "UTF-16LE")), "not saved as UTF-8")
  expect_error(app$read_csv_text(file_of("")), "the file is empty")
})

test_that("a questionnaire in another encoding is refused, and one in UTF-8 is read whole", {
  lines <- c("element,section,field_type,label", "q1,,integer,One?", "q2,,text,Which caf\u00e9?",
             "q3,,integer,Three?", "q4,,integer,Four?")
  expect_error(app$read_protocol(file_of(lines, "CP1252")),
               "The protocol file cannot be used: the file is not saved as UTF-8")
  for (mark in c(FALSE, TRUE)) {
    read <- app$read_protocol(file_of(lines, mark = mark))
    expect_equal(read$element, c("q1", "q2", "q3", "q4"))
    expect_equal(read$label[2], "Which caf\u00e9?")
  }
})

test_that("the choices of a questionnaire without quotation marks are named by their row", {
  expect_error(app$read_protocol(file_of(c("element,section,field_type,label,choices", "a,,integer,One?,",
                                           "b,,choice,Two?,1, Yes | 0, No"))),
               "The protocol file cannot be used: row 3 has a value past the last column")
})

test_that("a project made with a questionnaire that is refused now still opens", {
  local_workdir()
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = list(datapath = file_of(
      c("element,section,field_type,label", "q1,,number,One?", "q2,,text,Two?"))))
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  app$add_records(key, data.frame(id = "a1", q1 = 5, q2 = "x", timestamp = Sys.time(), submitter_key = NA))
  stored <- file.path("projects", key, "protocol.csv")

  # What earlier versions took: quotation marks inside a label, and a file
  # that is not UTF-8.
  lines <- c("element,section,field_type,label", 'q1,,number,Is it 5" or 6"?', "q2,,text,Two?")
  file.copy(file_of(lines), stored, overwrite = TRUE)
  expect_error(app$read_protocol(stored), "row 2 has a quotation mark")
  expect_equal(app$read_project_questionnaire(key)$element, c("q1", "q2"))
  lines <- c("element,section,field_type,label", "q1,,number,One?", "q2,,text,Which caf\u00e9?")
  file.copy(file_of(lines, "CP1252"), stored, overwrite = TRUE)
  expect_error(app$read_protocol(stored), "not saved as UTF-8")
  suppressWarnings(shiny::testServer(app$server, {
    open_project(session, key)
    expect_equal(values$allRecords$id, "a1")
    expect_equal(values$questionnaire$element, c("q1", "q2"))
  }))
})

test_that("an upload never moves an answer to another column or record", {
  # The first five rows and the later ones: read.csv() treats them differently.
  for (before in c(1, 6)) {
    rows <- paste0("a", seq_len(before), ",7,4,Home")
    after <- upload_to_new_project(file_of(c(names_line, rows, "b1,6,3,Library, upstairs")))
    expect_equal(nrow(after$records), 0)
    expect_match(after$messages, paste0("^Upload failed: row ", before + 2, " has a value past the last column"))
  }
  after <- upload_to_new_project(file_of(c(names_line, "a1,7,4,Home,", "a2,6,3,Library,")))
  expect_equal(after$records$id, c("a1", "a2"))
  expect_equal(after$records$sleep_hours, c(7, 6))
})

test_that("an upload does not lose the rows after a quotation mark that is not closed", {
  after <- upload_to_new_project(file_of(c(names_line, 'a1,7,4,"Home', "a2,6,3,Library", "a3,8,2,Home")))
  expect_equal(nrow(after$records), 0)
  expect_match(after$messages, "^Upload failed: row 2 has a quotation mark")
})

test_that("a file with a byte order mark is uploaded", {
  after <- upload_to_new_project(file_of(c(names_line, "a1,7,4,Caf\u00e9"), mark = TRUE))
  expect_equal(after$records$id, "a1")
  expect_equal(after$records$study_place, "Caf\u00e9")
})

test_that("an answer or an ID with the words of a survey header keeps its record", {
  after <- upload_to_new_project(file_of(c(names_line, "a1,7,4,the start date of term", "siqid,6,3,Home",
                                       paste0("b", 1:10, ",7,4,Home"), "Import12,6,3,Home")))
  expect_equal(after$records$id, c("a1", "siqid", paste0("b", 1:10), "Import12"))
  expect_equal(after$records$study_place[1], "the start date of term")

  # A first record whose number is refused is a record too.
  after <- upload_to_new_project(file_of(c(names_line, "a1,30,,the start date of term", "a2,6,3,Home")))
  expect_equal(nrow(after$records), 0)
  expect_match(after$messages, "a1 sleep_hours = 30", fixed = TRUE)
})

test_that("the header rows of a survey export are left out, and the records after them are not", {
  after <- upload_to_new_project(file_of(c(
    paste0("StartDate,", names_line, ",screen_before_bed"),
    "Start Date,Please enter your ID,How many hours?,Rate your sleep,Where did you study?,A screen?",
    paste(sprintf('"{""ImportId"":""QID%d""}"', 1:6), collapse = ","),
    "2026-12-01,a1,7,4,Home,1", "2026-12-01,a2,,,Response ID on the door,"
  )))
  expect_equal(after$records$id, c("a1", "a2"))
  expect_equal(after$records$sleep_hours, c(7, NA))
  expect_equal(after$records$screen_before_bed, c("1", NA))
})

test_that("NA and N/A are answers of a text, and missing for a choice without such a code", {
  questionnaire <- file_of(c("element,section,field_type,label,choices", "t,,text,Text?,",
                             'c,,choice,Choice?,"N/A, None | EU, Europe"', 'd,,choice,Choice?,"1, One"'))
  after <- upload_to_questionnaire(questionnaire, file_of(
    c("id,t,c,d", "a1,N/A,N/A,N/A", 'a2,"NA",EU,NA', "a3,NA,NA,1")))
  expect_equal(after$records$t, c("N/A", "NA", NA))
  expect_equal(after$records$c, c("N/A", "EU", NA))
  expect_equal(after$records$d, c(NA, NA, "1"))
  expect_error(app$read_protocol(file_of(c("element,section,field_type,label,choices",
                                           'c,,choice,Choice?,"NA, None | EU, Europe"'))),
               "c: NA cannot be a code")
})

test_that("a question named netid keeps its answers", {
  questionnaire <- file_of(c("element,section,field_type,label", "netid,,text,Your NetID?", "n,,number,N?"))
  after <- upload_to_questionnaire(questionnaire, file_of(c("id,netid,n", "p1,f00,1")))
  expect_equal(after$records$id, "p1")
  expect_equal(after$records$netid, "f00")
})

test_that("an export that is uploaded to a new project gives the same answers", {
  questionnaire <- file_of(c("element,section,field_type,label,display,choices", "t,,text,Text?,textarea,",
                             'c,,choice,Choice?,,"01, One | 02, Two"', "n,,number,N?,,"))
  given <- file_of(c("id,t,c,n", '001,"a, ""b""', 'c",01,100000.5', "100000,N/A,,", 'QID3,"NA",02,0.1'))
  local_workdir()
  export <- withr::local_tempfile(fileext = ".csv")
  first <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = list(datapath = questionnaire))
    create_project(session)
    upload_file(session, given)
    first <<- values$allRecords
    file.copy(output$downloadAllData, export)
  })
  expect_equal(first$t, c('a, "b"\nc', "N/A", "NA"))
  second <- upload_to_questionnaire(questionnaire, export)$records
  expect_equal(second[c("id", "t", "c", "n")], first[c("id", "t", "c", "n")])
})

test_that("a file with the names of the columns alone holds no record", {
  after <- upload_to_new_project(file_of(names_line))
  expect_equal(nrow(after$records), 0)
  expect_equal(after$messages, "Upload failed: the file holds no record")
  after <- upload_to_new_project(file_of(c(names_line, " , ,,", "a1,7,4,Home")))
  expect_equal(after$records$id, "a1")
})

test_that("an Excel file is read cell by cell", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  write_xlsx(path, list(
    list("id", "a", "a"),
    list(100000, 7.5, "x"),
    list("p2", time_cell(7.5), date_cell("2026-07-08")),
    list(1234567, NA, "NA"),
    list("p4", 0.1 + 0.2, 1)
  ))
  read <- app$read_excel_text(path)
  expect_equal(names(read), c("id", "a", "a"))
  expect_equal(read[[1]], c("100000", "p2", "1234567", "p4"))
  expect_equal(read[[2]], c("7.5", "07:30", NA, "0.3"))
  expect_equal(read[[3]], c("x", "2026-07-08", "NA", "1"))
})

test_that("an upload of an Excel file keeps each ID and each answer", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  write_xlsx(path, c(
    list(list("id", "sleep_hours", "sleep_quality", "study_place")),
    list(list(100000, 7.5, 4, "Home"), list(200001, 6, 3, date_cell("2026-07-08")))
  ))
  after <- upload_to_new_project(path)
  expect_equal(after$records$id, c("100000", "200001"))
  expect_equal(after$records$sleep_hours, c(7.5, 6))
  expect_equal(after$records$sleep_quality, c(4, 3))
  expect_equal(after$records$study_place, c("Home", "2026-07-08"))
})

test_that("the answers that an upgrade removed keep their codes in a deletion and in a download", {
  local_workdir()
  before <- file_of(c("element,section,field_type,label,choices", 'code,,choice,Code?,"01, One | 02, Two"',
                      "note,,text,Note?,", "n,,integer,N?,"))
  after <- file_of(c("element,section,field_type,label", "n,,integer,N?"))
  key <- NULL
  shiny::testServer(app$server, {
    session$setInputs(questionnaireChoice = "upload", questionnaireFile = list(datapath = before))
    create_project(session)
    key <<- values$currentProject$creator_key
  })
  app$add_records(key, data.frame(id = c("001", "002", "003", "004"), code = c("01", "02", "01", NA),
                                  note = c("NA", "x", "y", NA), n = 1:4, timestamp = Sys.time(), submitter_key = NA))
  expect_true(app$upgrade_questionnaire(key, after)$upgraded)
  app$set_record_status(key, 3, "excluded")
  expect_true(app$delete_for_good(key, 3, "003")$deleted)

  kept <- app$read_csv_text(file.path("projects", key, "versions", "removed_v1.csv"), na = "NA")
  expect_equal(kept, data.frame(id = c("001", "002", "004"), code = c("01", "02", NA), note = c("NA", "x", NA)))

  shiny::testServer(app$server, {
    open_project(session, key)
    session$setInputs(versionChoice = "1")
    expect_equal(app$read_csv_text(output$downloadRemovedAnswers, na = "NA"), kept)
  })
})
