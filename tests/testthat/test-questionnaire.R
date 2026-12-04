# Protocol files: their format, the file of 2025 against the form, and the
# check of a value for each of the four types.

example_file <- file.path(app_dir, "protocols", "sleep-habits-2026.csv")

# Writes the lines of a protocol file to a temporary file and reads it.
read_lines_as_protocol <- function(...) {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c(...), path)
  app$read_protocol(path)
}
header <- "element,section,field_type,label,display,choices,unit,identifier,refuse_below,refuse_above,flag_below,flag_above,position"

test_that("the file of 2025 has the columns of the format, in order", {
  first_line <- readLines(file.path(app_dir, "protocols", "bio3-2025.csv"), n = 1)
  expect_equal(strsplit(first_line, ",")[[1]], app$protocol_file_columns)
  expect_equal(names(app$protocol), app$protocol_file_columns)
  expect_true(all(app$protocol$field_type == "integer"))
  expect_equal(as.vector(table(app$protocol$display)), c(8, 42))
  expect_false(any(app$protocol$identifier))
})

test_that("each label and section of the file of 2025 is what the form shows", {
  rows <- split(app$protocol, seq_len(nrow(app$protocol)))
  for (row in rows) {
    prefix <- sub("_.*$", "", row$element)
    measure <- sub("^[^_]*_", "", row$element)
    expected <- if (measure == "hr30") app$pulse_label
      else if (measure == "gamescore") app$score_label
      else unname(app$affect_measures[measure])
    expect_equal(row$label, expected, info = row$element)
    expect_equal(row$section, app$experiment_sections[match(prefix, app$section_prefixes)],
                 info = row$element)
  }
  expect_equal(app$protocol$unit[app$protocol$display == "slider"], rep("", 42))
})

test_that("the example file has an element of each type and each display", {
  example <- app$read_protocol(example_file)
  expect_setequal(example$field_type, c("integer", "number", "text", "choice"))
  expect_setequal(example$display, c("number", "slider", "text", "textarea", "radio", "dropdown"))
  expect_equal(example$position, seq_len(nrow(example)))
  expect_equal(app$parse_choices(example$choices[example$element == "screen_before_bed"]),
               data.frame(code = c("1", "0"), label = c("Yes", "No")))
})

test_that("each type accepts, refuses and misses values as the format says", {
  example <- app$read_protocol(example_file)
  check <- function(values, element) app$check_values(values, element, example)
  expect_equal(check(c(3, "3", " 3 ", 2.5, 6, 0, "", NA, "abc"), "sleep_quality"),
               c("ok", "ok", "ok", "refuse", "refuse", "refuse", "missing", "missing", "missing"))
  expect_equal(check(c(7.5, 4, 11, 3.5, 12, 0, 24, -0.5, 25), "sleep_hours"),
               c("ok", "ok", "ok", "flag", "flag", "flag", "flag", "refuse", "refuse"))
  expect_equal(check(c("Inf", Inf, -Inf, "1e400", NaN), "study_hours"),
               c("refuse", "refuse", "refuse", "refuse", "missing"))
  expect_equal(check(c("Library", "  ", "", NA, "Inf"), "study_place"),
               c("ok", "missing", "missing", "missing", "ok"))
  expect_equal(check(c("1", 1, " 0 ", "01", "2", "Yes", "", NA), "screen_before_bed"),
               c("ok", "ok", "ok", "refuse", "refuse", "refuse", "missing", "missing"))
})

test_that("a value that is not finite is refused in the protocol of 2025", {
  expect_equal(app$check_values(c(Inf, -Inf), "baseline_hr30"), c("refuse", "refuse"))
  expect_equal(app$check_values(c(Inf, -Inf), "cognitive_gamescore"), c("refuse", "refuse"))
})

test_that("a file is read as text, so an empty column and the order of position hold", {
  lines <- c(header, sprintf("q%02d,S,integer,Question %d,,,,,,,,,%d", 12:1, 12:1, 12:1))
  read <- read_lines_as_protocol(lines)
  expect_equal(read$element, sprintf("q%02d", 1:12))
  expect_equal(read$choices, rep("", 12))
  expect_equal(read$display, rep("number", 12))
  only_required <- read_lines_as_protocol("element,section,field_type,label",
                                          "a,,text,A", "b,,number,B", ",,,")
  expect_equal(only_required$element, c("a", "b"))
  expect_equal(only_required$display, c("text", "number"))
  expect_equal(only_required$position, 1:2)
  expect_equal(only_required$refuse_below, c(NA_real_, NA_real_))
})

test_that("a file that breaks the format is refused, naming the element", {
  expect_error(read_lines_as_protocol(header, "a,S,date,A,,,,,,,,,1"), "a: the type 'date'")
  expect_error(read_lines_as_protocol(header, "a,S,choice,A,,,,,,,,,1"), "a: a choice needs its choices")
  expect_error(read_lines_as_protocol(header, "a,S,text,A,,,,,,,,,1", "a,S,text,B,,,,,,,,,2"),
               "a: the element is given twice")
  expect_error(read_lines_as_protocol(header, 'a,S,choice,A,,"1, Yes | 1, Again",,,,,,,1'),
               "a: the code 1 is given twice")
  expect_error(read_lines_as_protocol(header, "a,S,integer,A,slider,,,,1,,,,1"),
               "a: a slider needs refuse_below and refuse_above")
  expect_error(read_lines_as_protocol(header, "a,S,text,A,,,,,0,,,,1"), "a: only a number has limits")
  expect_error(read_lines_as_protocol(header, "Bad name,S,text,A,,,,,,,,,1"), "Bad name: a name has")
  expect_error(read_lines_as_protocol("element,section,field_type,label,colour", "a,S,text,A,red"),
               "unknown column colour")
  expect_error(read_lines_as_protocol(header, "a,S,text,A,,,,,,,,,1", "b,S,text,B,,,,,,,,,1"),
               "position holds each number from 1 to 2 once")
  expect_error(read_lines_as_protocol(header, "id,S,text,A,,,,,,,,,1"), "id: this name is used by the data table")
  expect_error(read_lines_as_protocol(header, "a,S,text,A,slider,,,,,,,,1"), "a: a text is shown as text or textarea")
  expect_error(read_lines_as_protocol(header, "a,S,text,A,,,,yes,,,,,1"), "a: identifier is y or empty")
  expect_error(read_lines_as_protocol(header, 'a,S,text,A,,"1, Yes",,,,,,,1'), "a: only a choice has choices")
  expect_error(read_lines_as_protocol(header, "a,S,number,A,,,,,5,1,,,1"), "a: refuse_below is above refuse_above")
  expect_error(read_lines_as_protocol(header, "a,S,number,A,,,,,,,9,2,1"), "a: flag_below is above flag_above")
  expect_error(read_lines_as_protocol(header, "a,S,number,A,,,,,low,,,,1"), "a: refuse_below is not a number")
  expect_error(read_lines_as_protocol("element,section,label", "a,S,A"), "missing column field_type")
  expect_error(read_lines_as_protocol(header, 'a,S,choice,A,,"Yes | 0, No",,,,,,,1'),
               "a: a choice has no code before its comma")
  expect_error(read_lines_as_protocol(header, 'a,S,choice,A,,"1, | 0, No",,,,,,,1'),
               "a: a choice has no label after its comma")
  expect_error(read_lines_as_protocol(header, "a,S,text,A,,,,,,,,,1", "b,S,text,B,,,,,,,,,3"),
               "position holds each number from 1 to 2 once")
})
