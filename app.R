library(shiny)
library(DT)
library(tidyverse)
library(readxl)
library(plotly)
library(shinycssloaders)
library(shinyjs)
library(filelock)

# Define experimental sections and measures based on protocol
experiment_sections <- c("Pre-Quiz", "Post-Quiz", "Baseline", "City Sounds and Images", 
                         "Nature Sounds and Images", "Cognitive Test", "Guided Meditation")

section_prefixes <- c("prequiz", "postquiz", "baseline", "city", "nature", "cognitive", "med")

affect_measures <- c(
  stress = "Rate your overall level of stress",
  neck = "Rate the tension in your neck/shoulders", 
  chest = "Rate the tension in your chest/stomach",
  sweat = "Rate your sweatiness",
  breath = "Rate the elevation of your heartrate/breathing",
  mouth = "Rate the dryness of your mouth"
)

# The labels of the pulse count and of the cognitive test score, as the form
# shows them. The protocol file gives the same words for these elements.
pulse_label <- "30-second pulse count"
score_label <- "Cognitive Test Score"

# Optional documents for the home page. A download button is shown for each
# file that is present in the docs/ folder.
protocol_file <- file.path("docs", "protocol.docx")
guide_file <- file.path("docs", "facilitators_guide.docx")

# A protocol file describes one questionnaire: one row for each element, in
# the shape of a REDCap data dictionary. protocols/README.md explains it. The
# first four columns must be in the file; an optional column that is left out
# counts as empty in every row.
protocol_file_columns <- c("element", "section", "field_type", "label",
                           "display", "choices", "unit", "identifier",
                           "refuse_below", "refuse_above", "flag_below", "flag_above",
                           "position")
required_protocol_columns <- c("element", "section", "field_type", "label")

# The four types of an element, and the ways a form can ask for each. The first
# way is used when the file leaves `display` empty.
field_displays <- list(
  integer = c("number", "slider"),
  number = c("number", "slider"),
  text = c("text", "textarea"),
  choice = c("radio", "dropdown")
)

# Names that the data table already uses, so no element may take them.
reserved_elements <- c("row_id", "id", "timestamp", "submitter_key")

# Splits the choices of one element, written as "1, Yes | 0, No", into a table
# of codes and labels, in their order. Spaces around a code or a label are
# removed. A choice without a comma gets an empty code.
parse_choices <- function(text) {
  parts <- trimws(strsplit(text, "|", fixed = TRUE)[[1]])
  parts <- parts[parts != ""]
  comma <- regexpr(",", parts, fixed = TRUE)
  data.frame(
    code = trimws(ifelse(comma > 0, substr(parts, 1, comma - 1), "")),
    label = trimws(ifelse(comma > 0, substring(parts, comma + 1), parts)),
    stringsAsFactors = FALSE
  )
}

# Reads a CSV file as text: a table with a column for each name in its first
# row. A value in `na` that stands without quotation marks becomes NA, as R
# writes a missing value; one within them is an answer. It stops, and names
# the row, where a value has no column or a quotation mark is out of place.
# read.csv() goes on there: it moves the answers to other columns, makes a
# new record of them, or takes the rows that follow into one answer. A row is
# counted as a spreadsheet shows it, with the names of the columns in row 1.
# It also stops at a file that is not UTF-8, because a wrong guess of the
# encoding would change a letter without a sign.
read_csv_text <- function(path, na = character()) {
  bytes <- readBin(path, "raw", file.size(path))
  if (any(bytes == as.raw(0)) || !validUTF8(rawToChar(bytes))) {
    stop("the file is not saved as UTF-8; in Excel, save it as \"CSV UTF-8 (Comma delimited)\"",
         call. = FALSE)
  }
  # Excel starts such a file with a byte order mark, which is not a part of it.
  if (identical(head(bytes, 3), as.raw(c(0xef, 0xbb, 0xbf)))) bytes <- bytes[-(1:3)]
  text <- paste0(gsub("\r\n?", "\n", rawToChar(bytes), useBytes = TRUE), "\n")

  # A comma or a line end closes a value when the quotation marks before it
  # come in pairs.
  bytes <- charToRaw(text)
  outside <- cumsum(bytes == charToRaw("\"")) %% 2 == 0
  ends <- which(outside & (bytes == charToRaw(",") | bytes == charToRaw("\n")))
  line_end <- bytes[ends] == charToRaw("\n")
  row <- cumsum(c(1, line_end))
  left_open <- length(ends) == 0 || ends[length(ends)] < length(bytes)
  Encoding(text) <- "bytes"
  value <- substring(text, c(1, ends[-length(ends)] + 1)[seq_along(ends)], ends - 1)
  Encoding(value) <- "UTF-8"

  # A value with a quotation mark in it stands between two of them, and one
  # that belongs to the value is written twice.
  quoted <- grepl("\"", value, fixed = TRUE)
  whole <- grepl("^[ \t]*\"(?:[^\"]++|\"\")*+\"[ \t]*$", value, perl = TRUE)
  misplaced <- c(row[seq_along(value)][quoted & !whole], if (left_open) row[length(row)])
  if (length(misplaced) > 0) {
    stop("row ", misplaced[1], " has a quotation mark that is not closed or is inside a value; ",
         "a value that holds one is put in quotation marks, with each one inside it written twice",
         call. = FALSE)
  }
  value[quoted] <- gsub("\"\"", "\"", sub("(?s)^[ \t]*\"(.*)\"[ \t]*$", "\\1", value[quoted], perl = TRUE), fixed = TRUE)
  value[!quoted & value %in% na] <- NA

  values <- split(value, row[seq_along(value)])
  blank <- vapply(values, function(x) length(x) == 1 && (is.na(x) || trimws(x) == ""), NA)
  values <- values[!blank]
  if (length(values) == 0) {
    stop("the file is empty", call. = FALSE)
  }
  names <- values[[1]]
  names[is.na(names)] <- ""
  records <- values[-1]
  for (i in seq_along(records)) {
    past <- records[[i]][-seq_along(names)]
    if (any(!is.na(past) & trimws(past) != "")) {
      stop("row ", names(records)[i], " has a value past the last column; a value that holds a ",
           "comma is put in quotation marks", call. = FALSE)
    }
  }
  # A row that ends early is empty in the columns after its end.
  columns <- lapply(seq_along(names), function(k) {
    given <- vapply(records, `[`, "", k, USE.NAMES = FALSE)
    given[lengths(records) < k] <- ""
    given
  })
  if (length(records) == 0) columns <- rep(list(character()), length(names))
  stats::setNames(as.data.frame(columns, stringsAsFactors = FALSE,
                                col.names = paste0("V", seq_along(names))), names)
}

# Numbers as text, with their digits: 100000 and not 1e+05.
number_text <- function(x) {
  text <- vapply(x, format, "", digits = 15, scientific = FALSE, trim = TRUE)
  text[is.na(x)] <- NA
  unname(text)
}

# Reads the first sheet of an Excel file as text, each cell by itself.
# read_excel() gives a whole column one type, guessed from its first 1000
# rows, and that type loses a text further down and turns a time into a part
# of a day. An empty cell is NA.
read_excel_text <- function(path) {
  cell_text <- function(cell) {
    if (length(cell) != 1 || is.na(cell)) {
      NA_character_
    } else if (inherits(cell, "POSIXct")) {
      # A cell with a time and no date has the first day of Excel's calendar.
      day <- if (format(cell, "%Y") != "1899") format(cell, "%Y-%m-%d")
      time <- sub(":00$", "", format(cell, "%H:%M:%S"))
      paste(c(day, if (is.null(day) || time != "00:00") time), collapse = " ")
    } else if (is.numeric(cell)) {
      number_text(cell)
    } else {
      as.character(cell)
    }
  }
  cells <- read_excel(path, col_types = "list", .name_repair = "minimal")
  columns <- lapply(cells, function(column) vapply(column, cell_text, ""))
  stats::setNames(as.data.frame(columns, stringsAsFactors = FALSE,
                                col.names = paste0("V", seq_along(columns))), names(cells))
}

# Reads a protocol file and checks it. Every column is read as text first and
# then converted by its meaning, so an empty column stays empty text. Stops
# with one message that names up to ten problems and the element each is in.
# Returns the elements in the order of `position`, with the limits as numbers.
# `stored` is for the copy that a project keeps: a project made before
# version 2.2.1 can hold a file that read_csv_text() refuses, and it is read
# as it was when the project was made, so that the project still opens.
read_protocol <- function(path, stored = FALSE) {
  raw <- tryCatch(read_csv_text(path), error = function(e) {
    if (stored) {
      return(utils::read.csv(path, colClasses = "character", na.strings = character(),
                             check.names = FALSE, fileEncoding = "UTF-8-BOM"))
    }
    stop("The protocol file cannot be used: ", conditionMessage(e), ".", call. = FALSE)
  })
  names(raw) <- trimws(names(raw))
  # A spreadsheet can save rows that hold only commas; they are not elements.
  if (nrow(raw) > 0) raw <- raw[rowSums(trimws(as.matrix(raw)) != "") > 0, , drop = FALSE]
  problems <- character()
  unknown <- setdiff(names(raw), protocol_file_columns)
  if (length(unknown) > 0) {
    problems <- c(problems, paste0("unknown column ", paste(unknown, collapse = ", ")))
  }
  missing_columns <- setdiff(required_protocol_columns, names(raw))
  if (length(missing_columns) > 0) {
    problems <- c(problems, paste0("missing column ", paste(missing_columns, collapse = ", ")))
  }
  if (length(problems) == 0 && nrow(raw) == 0) {
    problems <- "the file holds no element"
  }
  if (length(problems) > 0) {
    stop("The protocol file cannot be used: ", paste(problems, collapse = "; "), ".", call. = FALSE)
  }

  for (column in setdiff(protocol_file_columns, names(raw))) raw[[column]] <- ""
  raw <- as.data.frame(lapply(raw[protocol_file_columns], trimws), stringsAsFactors = FALSE)
  raw$field_type <- tolower(raw$field_type)
  raw$display <- tolower(raw$display)
  raw$identifier <- tolower(raw$identifier)
  where <- ifelse(raw$element == "", paste("row", seq_len(nrow(raw)) + 1), raw$element)
  number_or_na <- function(x) suppressWarnings(as.numeric(ifelse(x == "", NA, x)))

  for (i in seq_len(nrow(raw))) {
    row <- raw[i, ]
    say <- function(text) problems <<- c(problems, paste0(where[i], ": ", text))
    if (row$element == "") {
      say("the element has no name")
    } else if (!grepl("^[a-z][a-z0-9_]*$", row$element)) {
      say("a name has lower-case letters, digits and underscores, and starts with a letter")
    } else if (row$element %in% reserved_elements) {
      say("this name is used by the data table")
    }
    if (row$label == "") say("the label is empty")
    if (!row$field_type %in% names(field_displays)) {
      say(paste0("the type '", row$field_type, "' is not one of ",
                 paste(names(field_displays), collapse = ", ")))
      next
    }
    displays <- field_displays[[row$field_type]]
    if (row$display != "" && !row$display %in% displays) {
      say(paste0("a ", row$field_type, " is shown as ", paste(displays, collapse = " or ")))
    }
    if (!row$identifier %in% c("", "y")) say("identifier is y or empty")

    is_number <- row$field_type %in% c("integer", "number")
    limits <- c("refuse_below", "refuse_above", "flag_below", "flag_above")
    given <- limits[unlist(row[limits]) != ""]
    if (!is_number && length(given) > 0) {
      say(paste0("only a number has limits, and this one gives ", paste(given, collapse = ", ")))
    }
    for (column in given) {
      value <- number_or_na(row[[column]])
      if (is.na(value) || !is.finite(value)) say(paste0(column, " is not a number"))
    }
    if (is_number) {
      below <- number_or_na(row$refuse_below); above <- number_or_na(row$refuse_above)
      if (!is.na(below) && !is.na(above) && below > above) say("refuse_below is above refuse_above")
      low <- number_or_na(row$flag_below); high <- number_or_na(row$flag_above)
      if (!is.na(low) && !is.na(high) && low > high) say("flag_below is above flag_above")
      if (row$display == "slider" && (is.na(below) || is.na(above))) {
        say("a slider needs refuse_below and refuse_above")
      }
    }

    if (row$field_type == "choice") {
      if (row$choices == "") {
        say("a choice needs its choices, written as 1, Yes | 0, No")
      } else {
        choices <- parse_choices(row$choices)
        if (any(choices$code == "")) say("a choice has no code before its comma")
        if (any(choices$label == "")) say("a choice has no label after its comma")
        twice <- unique(choices$code[duplicated(choices$code) & choices$code != ""])
        if (length(twice) > 0) say(paste0("the code ", paste(twice, collapse = ", "), " is given twice"))
        if (!stored && "NA" %in% choices$code) {
          say("NA cannot be a code, because it stands for a missing answer in a file")
        }
      }
    } else if (row$choices != "") {
      say("only a choice has choices")
    }
  }
  twice <- unique(raw$element[duplicated(raw$element) & raw$element != ""])
  for (element in twice) problems <- c(problems, paste0(element, ": the element is given twice"))

  if (all(raw$position == "")) {
    raw$position <- as.character(seq_len(nrow(raw)))
  }
  position <- suppressWarnings(as.numeric(raw$position))
  if (any(is.na(position)) || !setequal(position, seq_len(nrow(raw))) || anyDuplicated(position) > 0) {
    problems <- c(problems, paste0("position holds each number from 1 to ", nrow(raw), " once"))
  }
  if (length(problems) > 0) {
    shown <- head(problems, 10)
    if (length(problems) > 10) shown <- c(shown, paste("and", length(problems) - 10, "more"))
    stop("The protocol file cannot be used: ", paste(shown, collapse = "; "), ".", call. = FALSE)
  }

  # Converted before the rows are put in order, so that 10 comes after 9.
  for (column in c("refuse_below", "refuse_above", "flag_below", "flag_above")) {
    raw[[column]] <- number_or_na(raw[[column]])
  }
  raw$position <- as.integer(position)
  raw$identifier <- raw$identifier == "y"
  raw$display <- ifelse(raw$display == "",
                        vapply(raw$field_type, function(type) field_displays[[type]][1], ""),
                        raw$display)
  raw <- raw[order(raw$position), ]
  rownames(raw) <- NULL
  raw
}

# The protocol of the 2025 activity, read from the protocols folder. The file
# is the source, so a limit is changed there and not in this code.
protocol <- read_protocol(file.path("protocols", "bio3-2025.csv"))

# The name of the platform, as its pages show it.
platform_name <- "Questionnaire Data Collection and Analysis Platform"

# The questionnaires that come with the app. A new project takes one of these
# or a protocol file that its creator uploads. The paths are made whole here,
# while the working folder is the app's own.
builtin_questionnaires <- list(
  bio3 = list(label = "BIOL 3 activity, 2025",
              path = normalizePath(file.path("protocols", "bio3-2025.csv"))),
  sleep = list(label = "Example: sleep and study",
               path = normalizePath(file.path("protocols", "sleep-habits-2026.csv")))
)

# A project of the 2025 activity keeps the screens made for it: the form with
# the heart rate, the analysis and the reports. Any other questionnaire, a
# changed copy of the 2025 file among them, gets screens built from its file.
is_bio3 <- function(questionnaire) {
  identical(questionnaire, protocol)
}

# Sorts each value of one element into "missing", "refuse", "flag" or "ok",
# using that element of the protocol. Spaces around a value are removed first,
# and an empty value is missing. For a number, text that is not a number and
# NaN are missing, and a value that is not finite is refused. A value equal to
# a limit is inside it, and an empty limit refuses and flags nothing. A choice
# is compared with its codes as text. Text is accepted when it is not empty.
check_values <- function(values, element, questionnaire = protocol) {
  rows <- questionnaire[questionnaire$element == element, , drop = FALSE]
  if (nrow(rows) != 1) {
    stop("The protocol holds ", nrow(rows), " elements named '", element,
         "', where one is needed.", call. = FALSE)
  }
  limit <- rows[1, ]

  if (limit$field_type %in% c("text", "choice")) {
    text <- trimws(as.character(values))
    outcome <- rep("ok", length(text))
    if (limit$field_type == "choice") {
      outcome[!text %in% parse_choices(limit$choices)$code] <- "refuse"
    }
    outcome[is.na(text) | text == ""] <- "missing"
    return(outcome)
  }

  numbers <- if (is.numeric(values)) values else suppressWarnings(as.numeric(trimws(as.character(values))))
  outcome <- rep("ok", length(numbers))
  outcome[is.na(numbers)] <- "missing"

  # A value outside the refusing limits cannot be right, and neither can a
  # value that is not finite. Where the element takes whole numbers only, a
  # fraction cannot be right either.
  outside <- !is.na(numbers) & (
    !is.finite(numbers) |
      (!is.na(limit$refuse_below) & numbers < limit$refuse_below) |
      (!is.na(limit$refuse_above) & numbers > limit$refuse_above) |
      (limit$field_type == "integer" & numbers != round(numbers))
  )
  outcome[outside] <- "refuse"

  # A value outside the flagging limits is stored and flagged for the manager
  # to check.
  unusual <- !is.na(numbers) &
    ((!is.na(limit$flag_below) & numbers < limit$flag_below) |
       (!is.na(limit$flag_above) & numbers > limit$flag_above))
  outcome[unusual & outcome == "ok"] <- "flag"

  outcome
}

# One limit of one element of the protocol, read by the name of its column.
protocol_limit <- function(element, column) {
  protocol[[column]][protocol$element == element]
}

# The ways to write a missing number in a file, after the spaces around it
# are removed.
missing_number <- "^NA$|^N/A$|^na$|^n/a$|^\\.$|^$"

# Which values of a column are text that is neither a number nor a missing
# answer, such as "7 hours". Stored as a number, such a value would be lost.
is_unreadable_number <- function(values) {
  if (is.numeric(values)) {
    return(rep(FALSE, length(values)))
  }
  text <- trimws(as.character(values))
  numbers <- suppressWarnings(as.numeric(text))
  !is.na(text) & !grepl(missing_number, text) & is.na(numbers) & !is.nan(numbers)
}

# Describes the values that cannot be right, in the order of the
# questionnaire's elements. `records` is a table with a column `id`, and only
# its columns that the questionnaire names are checked. A number may be given
# as text, as a file holds it. Returns NULL when no value is refused.
refused_message <- function(records, upload = FALSE, questionnaire = protocol) {
  entries <- character()
  for (element in questionnaire$element[questionnaire$element %in% names(records)]) {
    refused <- check_values(records[[element]], element, questionnaire) == "refuse"
    if (is_numeric_type(questionnaire$field_type[questionnaire$element == element])) {
      refused <- refused | is_unreadable_number(records[[element]])
    }
    for (row in which(refused)) {
      entry <- paste0(element, " = ", trimws(records[[element]][row]))
      if (upload) {
        entry <- paste0(records$id[row], " ", entry)
      }
      entries <- c(entries, entry)
    }
  }
  if (length(entries) == 0) {
    return(NULL)
  }

  # The first ten entries are named, with a count of the rest.
  list_text <- paste(head(entries, 10), collapse = "; ")
  if (length(entries) > 10) {
    list_text <- paste0(list_text, "; and ", length(entries) - 10, " more")
  }

  if (upload) {
    count <- if (length(entries) == 1) "1 value" else paste(length(entries), "values")
    paste0("Nothing was uploaded. ", count, " cannot be right: ", list_text, ".")
  } else {
    paste0("Not saved. These values cannot be right: ", list_text, ".")
  }
}

# Function to generate unique project key
generate_project_key <- function() {
  chars <- c(letters, LETTERS, 0:9)
  paste0(sample(chars, 8, replace = TRUE), collapse = "")
}

# Function to clean column names; netid becomes id
clean_column_names <- function(names, questionnaire = protocol) {
  names <- trimws(names)
  names <- gsub("[^a-zA-Z0-9_]", "", names)
  names <- tolower(names)
  # Convert netid to id for consistency, unless netid is a question itself
  if (!"netid" %in% questionnaire$element) {
    names <- gsub("^netid$", "id", names)
  }
  return(names)
}

# Finds the extra header rows of a survey export, which come before the first
# record. A record is a row with a number where a number is asked for or with a
# code of a choice, so an answer that uses the words of a header does not make
# a header of its row.
detect_header_rows <- function(df, questionnaire = protocol) {
  header_patterns <- c(
    "Start Date", "StartDate", "start date",
    "ImportId", "QID", "\\{.*\\}",
    "Response Type", "Response ID",
    "Please enter", "Rate your"
  )
  
  is_record <- rep(FALSE, nrow(df))
  for (element in intersect(questionnaire$element[questionnaire$field_type != "text"], names(df))) {
    outcome <- check_values(df[[element]], element, questionnaire)
    number <- is_numeric_type(questionnaire$field_type[questionnaire$element == element])
    is_record <- is_record | (if (number) outcome != "missing" else outcome %in% c("ok", "flag"))
  }
  n_check <- min(10, which(is_record)[1] - 1, nrow(df), na.rm = TRUE)
  header_rows <- c()
  
  for (i in seq_len(n_check)) {
    row_values <- as.character(unlist(df[i, ]))
    if (any(grepl(paste(header_patterns, collapse = "|"), row_values, ignore.case = TRUE))) {
      header_rows <- c(header_rows, i)
    }
  }
  
  return(header_rows)
}

# Function to validate uploaded data; the ID column may be named id or netid
validate_uploaded_data <- function(df) {
  report <- list(
    has_errors = FALSE,
    valid_ids = 0,
    id_issues = character()
  )
  
  # Check for an ID column named id or netid
  id_cols <- grep("^(id|netid)$", names(df), value = TRUE, ignore.case = TRUE)
  if (length(id_cols) == 0) {
    report$id_issues <- "ID column not found!"
    report$has_errors <- TRUE
  } else {
    # Use the first matching column and rename to 'id'
    if (tolower(id_cols[1]) != "id") {
      names(df)[tolower(names(df)) == tolower(id_cols[1])] <- "id"
    }
    
    df$id <- trimws(as.character(df$id))
    
    empty_ids <- which(is.na(df$id) | df$id == "")
    if(length(empty_ids) > 0) {
      report$id_issues <- c(report$id_issues, 
                            sprintf("%d rows with empty ID", length(empty_ids)))
      report$has_errors <- TRUE
    }
    
    report$valid_ids <- length(unique(df$id[!is.na(df$id) & df$id != "" & !grepl("\\{|\\}|Import|QID", df$id)]))
  }
  
  return(report)
}

# Function to safely convert to numeric
safe_numeric_conversion <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub(missing_number, NA, x)
  result <- suppressWarnings(as.numeric(x))
  return(result)
}

# The columns of the data that hold the answers: one for each element of the
# questionnaire, in its order.
protocol_columns <- function(questionnaire = protocol) {
  questionnaire$element
}

# Whether an element holds a number, and so is stored as one.
is_numeric_type <- function(field_type) {
  field_type %in% c("integer", "number")
}

# Reduces an uploaded table to the participant ID and the columns of the
# questionnaire. A survey export also carries IP addresses, names, e-mail
# addresses and coordinates; none of these is stored. A column that the file
# lacks is added as missing, so an uploaded record has the same columns as a
# record entered by hand. A number is stored as a number, and a text or a
# choice as text without the spaces around it.
keep_protocol_columns <- function(df, questionnaire = protocol) {
  kept <- data.frame(id = trimws(as.character(df$id)), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(questionnaire))) {
    col <- questionnaire$element[i]
    numeric <- is_numeric_type(questionnaire$field_type[i])
    if (!col %in% names(df)) {
      kept[[col]] <- if (numeric) NA_real_ else NA_character_
    } else if (numeric) {
      kept[[col]] <- safe_numeric_conversion(df[[col]])
    } else {
      text <- trimws(as.character(df[[col]]))
      text[text == ""] <- NA
      kept[[col]] <- text
    }
  }
  kept
}

# Compares the columns of an uploaded file with the questionnaire. `refused` is
# the reason not to store the file, or NULL. `note` says which questions the
# file has no column for, and names the columns that were left out, where a
# misspelled name shows; it is NULL when every question has its column.
compare_columns <- function(names, questionnaire) {
  listed <- function(x) {
    paste0(paste(head(x, 10), collapse = ", "),
           if (length(x) > 10) paste("; and", length(x) - 10, "more"))
  }
  twice <- unique(names[duplicated(names) & names %in% c("id", questionnaire$element)])
  lacking <- setdiff(questionnaire$element, names)
  left_out <- setdiff(names, c("id", "", questionnaire$element))
  refused <- if (!"id" %in% names) {
    paste0("Nothing was uploaded. The file has no column for the participant ID, which is named id",
           if (!"netid" %in% questionnaire$element) " or netid", ".")
  } else if (length(twice) > 0) {
    paste0("Nothing was uploaded. The file has more than one column for: ", listed(twice), ".")
  } else if (length(lacking) == nrow(questionnaire)) {
    paste("Nothing was uploaded. The file has no column for any question of this questionnaire.",
          "The template has a column for each.")
  }
  note <- if (length(lacking) > 0) {
    paste0("The file has no column for ", length(lacking),
           if (length(lacking) == 1) " question, which is" else " questions, which are",
           " empty in these records: ", listed(lacking), ".",
           if (length(left_out) > 0) paste0(" Columns that were left out: ", listed(left_out), "."))
  }
  list(refused = refused, note = note)
}

# Empties the cells of an uploaded table that stand for a missing choice or
# ID: `NA` and `N/A`, unless the question has a choice with that code. A text
# keeps them, as it does in the form, and refused_message() and
# safe_numeric_conversion() know the ones of a number.
empty_missing_cells <- function(df, questionnaire) {
  choices <- questionnaire$element[questionnaire$field_type == "choice"]
  for (name in intersect(c("id", choices), names(df))) {
    codes <- if (name != "id") parse_choices(questionnaire$choices[questionnaire$element == name])$code
    cells <- trimws(df[[name]])
    cells[cells %in% setdiff(c("", "NA", "N/A"), codes)] <- NA
    df[[name]] <- cells
  }
  df
}

# The name of a project as part of the name of a file to download. A sign
# that Windows does not allow in the name of a file becomes an underscore, and
# so does a control character. Letters of any language stay.
file_name_part <- function(text) {
  gsub("[/\\\\:*?\"<>|[:cntrl:]]", "_", text)
}

# Copies a file; used to store the protocol file of a project whole.
copy_file <- function(from, to) {
  if (!file.copy(from, to, overwrite = TRUE)) {
    stop("Could not copy ", from, call. = FALSE)
  }
}

# The questionnaire of a project, read from the protocol file in its folder.
# A project made before a questionnaire could be chosen has no such file and
# is a project of the 2025 activity.
read_project_questionnaire <- function(creator_key) {
  path <- file.path("projects", creator_key, "protocol.csv")
  if (file.exists(path)) read_protocol(path, stored = TRUE) else protocol
}

# Row numbers for `n` new records. They continue from the highest number in
# use, or from `after` when that is higher, so two records never share a
# number. The app passes the highest number in the project's log as `after`,
# so the number of a record deleted for good is not given out again.
next_row_ids <- function(data, n = 1, after = 0) {
  highest <- max(c(if (nrow(data) > 0) data$row_id, after))
  highest + seq_len(n)
}

# Each record of a project is included or excluded, in its column `Status`.
# An excluded record stays in the project and is left out of the summaries,
# the analysis, the reports and the downloads. A record stored before version
# 2.1 has no such column and is included. The name starts with a capital
# letter, so no question of a questionnaire can have it.
with_status <- function(data) {
  if (ncol(data) > 0 && !"Status" %in% names(data)) {
    data$Status <- rep("included", nrow(data))
  }
  data
}

# The records of a table that are not excluded.
included_records <- function(data) {
  data <- with_status(data)
  if (ncol(data) == 0) {
    return(data)
  }
  data[data$Status != "excluded", , drop = FALSE]
}

# How many participants a table holds, with the excluded ones counted apart.
participants_text <- function(label, data) {
  data <- with_status(data)
  if (nrow(data) == 0) {
    return(paste0(label, ": 0"))
  }
  excluded <- data$Status == "excluded"
  text <- paste0(label, ": ", length(unique(data$id[!excluded])))
  if (any(excluded)) {
    text <- paste0(text, ", and ", length(unique(data$id[excluded])), " excluded")
  }
  text
}

# The log of a project, `log.csv` in its folder: one row for each change to
# its records or its submitter keys since version 2.1, with the time, the
# action, the record's row number or the key's number, the question, and the
# old and the new answer. It never holds a participant ID, a key or the label
# of a key. It holds no answer to a question marked as an identifier, and
# none of a record deleted for good.
log_columns <- c("time", "action", "row_id", "key", "question", "old", "new")

read_project_log <- function(creator_key) {
  path <- file.path("projects", creator_key, "log.csv")
  if (!file.exists(path)) {
    empty <- stats::setNames(rep(list(character()), length(log_columns)), log_columns)
    return(as.data.frame(empty, stringsAsFactors = FALSE))
  }
  log <- read.csv(path, colClasses = "character", na.strings = "", stringsAsFactors = FALSE)
  # A log written before the keys were logged has no column for them
  if (!"key" %in% names(log)) {
    log$key <- rep(NA_character_, nrow(log))
  }
  log[, log_columns, drop = FALSE]
}

# Rows of the log, one for each row number or each number of a key given.
log_rows <- function(action, row_id = NA, question = NA, old = NA, new = NA, key = NA) {
  data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), action = action,
             row_id = as.character(row_id), key = as.character(key),
             question = as.character(question), old = as.character(old),
             new = as.character(new), stringsAsFactors = FALSE)
}

# Writes the log of a project whole: the answers in the earlier rows of the
# records numbered in `forget` are emptied, and `rows` are added at the end.
write_project_log <- function(creator_key, rows = NULL, forget = NULL) {
  log <- read_project_log(creator_key)
  if (length(forget) > 0) {
    gone <- log$row_id %in% as.character(forget)
    log$old[gone] <- NA
    log$new[gone] <- NA
  }
  if (!is.null(rows)) {
    log <- rbind(log, rows[, log_columns])
  }
  write_whole(log, file.path("projects", creator_key, "log.csv"), write.csv,
              row.names = FALSE, na = "")
}

# The highest row number that the log of a project names, or 0.
highest_logged_row <- function(creator_key) {
  numbers <- suppressWarnings(as.numeric(read_project_log(creator_key)$row_id))
  if (any(!is.na(numbers))) max(numbers, na.rm = TRUE) else 0
}

# The submitter keys of a project, from its `metadata.rds`: one row for each
# key ever made for it, in the order they were made. The number of a key is
# its place in that order and never changes, since no key leaves the list.
# `revoked_keys` holds the keys that are revoked and `key_labels` the label
# of each key that has one. A project made before version 2.1 has neither,
# and none of its keys is revoked or labelled.
project_keys <- function(metadata) {
  keys <- as.character(metadata$submitter_keys)
  labels <- as.list(metadata$key_labels)
  label <- vapply(keys, function(key) {
    value <- labels[[key]]
    if (is.null(value) || is.na(value)) "" else as.character(value)
  }, character(1), USE.NAMES = FALSE)
  data.frame(number = seq_along(keys), key = keys, label = label,
             revoked = keys %in% as.character(metadata$revoked_keys),
             stringsAsFactors = FALSE)
}

read_project_keys <- function(creator_key) {
  project_keys(readRDS(file.path("projects", creator_key, "metadata.rds")))
}

# The keys of a project with their status, worked out from the keys and from
# every record of the project: `revoked`, or else `used` when a record
# entered with the key is in the project, included or excluded, or else
# `unused`. `record` is the row number of that record, and `record_excluded`
# says whether it is excluded.
key_table <- function(keys, data) {
  data <- with_status(data)
  keys$record <- rep(NA_real_, nrow(keys))
  keys$record_excluded <- rep(FALSE, nrow(keys))
  if (nrow(data) > 0 && "submitter_key" %in% names(data)) {
    at <- match(keys$key, data$submitter_key)
    keys$record <- data$row_id[at]
    keys$record_excluded <- !is.na(at) & data$Status[at] %in% "excluded"
  }
  keys$status <- ifelse(keys$revoked, "revoked",
                        ifelse(!is.na(keys$record), "used", "unused"))
  keys
}

# The key sheet of a project: each key with its number, its label and its
# status. It does not hold the creator key.
key_sheet <- function(keys, data) {
  key_table(keys, data)[, c("number", "key", "label", "status")]
}

# One sentence on how many keys a project has in each status.
key_counts_text <- function(keys) {
  count <- function(status) sum(keys$status == status)
  sprintf("Keys: %d. Unused: %d. Used: %d. Revoked: %d.", nrow(keys), count("unused"),
          count("used"), count("revoked"))
}

# Every key in use: the creator key and the submitter keys of every project.
keys_in_use <- function() {
  if (!dir.exists("projects")) {
    return(character())
  }
  folders <- list.dirs("projects", full.names = FALSE, recursive = FALSE)
  keys <- folders
  for (folder in folders) {
    file <- file.path("projects", folder, "metadata.rds")
    if (file.exists(file)) {
      keys <- c(keys, as.character(readRDS(file)$submitter_keys))
    }
  }
  keys
}

# `n` new keys that differ from each other and from every key in use.
new_keys <- function(n) {
  taken <- keys_in_use()
  made <- character()
  while (length(made) < n) {
    key <- generate_project_key()
    if (!key %in% c(taken, made)) {
      made <- c(made, key)
    }
  }
  made
}

# Changes the keys of a project in its `metadata.rds`, without taking the
# lock. `change` gets the metadata and returns a list with the new metadata
# and rows for the log, or NULL to leave the file as it is. The file is
# written whole, and the log after it. Returns the keys as they are on disk
# after the call.
write_project_keys <- function(creator_key, change) {
  path <- file.path("projects", creator_key, "metadata.rds")
  result <- change(readRDS(path))
  if (!is.null(result)) {
    write_whole(result$metadata, path)
    if (!is.null(result$log)) {
      write_project_log(creator_key, result$log)
    }
  }
  read_project_keys(creator_key)
}

# The same under the lock of the project's data, which every change of the
# records takes too, so a change of the keys and a record saved at the same
# moment are made one after the other.
update_project_keys <- function(creator_key, change) {
  lock <- filelock::lock(file.path("projects", creator_key, "data.lock"), timeout = 10000)
  if (is.null(lock)) {
    stop("the project is being saved by someone else, please try again")
  }
  on.exit(filelock::unlock(lock))
  write_project_keys(creator_key, change)
}

# Adds `n` new keys at the end of a project's list, so their numbers continue.
add_project_keys <- function(creator_key, n) {
  update_project_keys(creator_key, function(metadata) {
    made <- new_keys(n)
    first <- length(metadata$submitter_keys) + 1
    metadata$submitter_keys <- c(as.character(metadata$submitter_keys), made)
    list(metadata = metadata, log = log_rows("key_add", key = first - 1 + seq_len(n)))
  })
}

# Revokes the key with the number `number`, or restores it. A revoked key
# opens nothing and saves nothing; its record, if it has one, stays as it is.
# Returns whether the key changed, and the keys as they are on disk.
set_key_revoked <- function(creator_key, number, revoked) {
  done <- FALSE
  keys <- update_project_keys(creator_key, function(metadata) {
    key <- as.character(metadata$submitter_keys)[number]
    if (length(key) != 1 || is.na(key) || (key %in% metadata$revoked_keys) == revoked) {
      return(NULL)
    }
    before <- as.character(metadata$revoked_keys)
    metadata$revoked_keys <- if (revoked) c(before, key) else setdiff(before, key)
    done <<- TRUE
    list(metadata = metadata,
         log = log_rows(if (revoked) "key_revoke" else "key_restore", key = number))
  })
  list(done = done, keys = keys)
}

# The longest label a key can have.
key_label_limit <- 100

# Gives the key with the number `number` a label, or empties its label. A
# label notes who received the key, so it can hold a name: it is kept with
# the keys and shown in the key list and on the key sheet only. A label
# longer than the limit or with a line break is refused, as `problem` says.
set_key_label <- function(creator_key, number, label) {
  label <- trimws(as.character(label))
  if (length(label) != 1 || is.na(label)) {
    label <- ""
  }
  problem <- if (nchar(label) > key_label_limit) "long" else if (grepl("[\r\n]", label)) "lines"
  if (!is.null(problem)) {
    return(list(done = FALSE, problem = problem, keys = read_project_keys(creator_key)))
  }
  done <- FALSE
  keys <- update_project_keys(creator_key, function(metadata) {
    key <- as.character(metadata$submitter_keys)[number]
    labels <- as.list(metadata$key_labels)
    old <- if (length(key) == 1 && !is.na(key)) labels[[key]]
    if (length(key) != 1 || is.na(key) || identical(if (is.null(old)) "" else old, label)) {
      return(NULL)
    }
    labels[[key]] <- if (label == "") NULL else label
    metadata$key_labels <- labels
    done <<- TRUE
    list(metadata = metadata, log = log_rows("key_label", key = number))
  })
  list(done = done, problem = NULL, keys = keys)
}

# Empties the label of the key `key`, when it has one. Called under the lock
# of the project's data when the record entered with the key is deleted for
# good.
forget_key_label <- function(creator_key, key) {
  write_project_keys(creator_key, function(metadata) {
    labels <- as.list(metadata$key_labels)
    if (is.null(labels[[key]])) {
      return(NULL)
    }
    labels[[key]] <- NULL
    metadata$key_labels <- labels
    list(metadata = metadata,
         log = log_rows("key_label", key = match(key, as.character(metadata$submitter_keys))))
  })
}

# Writes `object` to `file` by writing it under a name that ends in `.new` and
# then moving that file onto `file`. The move replaces an old file in one step,
# so a reader sees the old file or the new one, never part of one.
write_whole <- function(object, file, writer = saveRDS, ...) {
  partial <- paste0(file, ".new")
  writer(object, partial, ...)
  if (!file.rename(partial, file)) {
    stop("Could not replace ", file, call. = FALSE)
  }
}

# Writes the data table of a project, with the two files derived from it:
# the record of which submitter keys have been used, and a CSV copy.
write_project_data <- function(creator_key, data, submitter_keys) {
  project_path <- file.path("projects", creator_key)
  write_whole(data, file.path(project_path, "data.rds"))
  
  submitter_usage <- list()
  if (nrow(data) > 0 && "submitter_key" %in% names(data)) {
    for (key in submitter_keys) {
      submitter_usage[[key]] <- any(data$submitter_key == key, na.rm = TRUE)
    }
  }
  write_whole(submitter_usage, file.path(project_path, "submitter_usage.rds"))
  
  # The copy is rewritten even when no record is left, so that it never
  # holds records that were deleted.
  if (ncol(data) > 0) {
    write_whole(data, file.path(project_path, "data_backup.csv"), write.csv, row.names = FALSE)
  }
}

# Reads the data table of a project from disk.
read_project_data <- function(creator_key) {
  data <- readRDS(file.path("projects", creator_key, "data.rds"))
  if (is.null(data)) data.frame() else with_status(data)
}

# Changes the data table of a project on disk.
#
# Several people use a project at once, and each session holds its own copy
# of the table. Writing such a copy back would erase the records that other
# sessions saved in the meantime. So every change goes through this function:
# it takes a file lock, reads the table as it is on disk now, applies `change`
# to it and writes the result. `change` gets the current table and returns the
# new one, or NULL to leave the file as it is. It can also return a list with
# the new table as `data`, rows for the log as `log`, and as `forget` the row
# numbers of records whose answers leave the log. The log is written after
# the table, under the same lock, so a change whose table is not written
# leaves no row in it.
#
# Returns the table as it is on disk after the call.
update_project_data <- function(creator_key, change) {
  project_path <- file.path("projects", creator_key)
  lock <- filelock::lock(file.path(project_path, "data.lock"), timeout = 10000)
  if (is.null(lock)) {
    stop("the project is being saved by someone else, please try again")
  }
  on.exit(filelock::unlock(lock))
  
  current <- read_project_data(creator_key)
  updated <- change(current)
  if (is.null(updated)) {
    return(current)
  }
  log <- NULL
  forget <- NULL
  if (!is.data.frame(updated)) {
    log <- updated$log
    forget <- updated$forget
    updated <- updated$data
  }
  
  submitter_keys <- readRDS(file.path(project_path, "metadata.rds"))$submitter_keys
  write_project_data(creator_key, updated, submitter_keys)
  if (!is.null(log) || length(forget) > 0) {
    write_project_log(creator_key, log, forget)
  }
  updated
}

# Adds records to a project. If one of the IDs is already in the project,
# nothing is added and the IDs in question are returned in `duplicates`. If
# two of the new records have one ID between them, in any letter case,
# nothing is added and those IDs are returned in `repeated`.
# When `questionnaire` is given and the project has moved to another version
# of its questionnaire since, nothing is added and `stale` is TRUE, because
# the records follow the version they were entered with. A submitter key
# saves one record: when a record comes with a key that is revoked, or that
# already has a record in the project, included or excluded, nothing is added
# and `key_problem` is "revoked" or "used". This is checked here, under the
# lock, so that two pages opened with one key cannot both save. The new
# records are included, and the log gains a row for each, with `action` as
# its action.
add_records <- function(creator_key, records, questionnaire = NULL, action = "add") {
  duplicates <- character()
  repeated <- character()
  stale <- FALSE
  key_problem <- NULL
  data <- update_project_data(creator_key, function(current) {
    if (!is.null(questionnaire) &&
        !identical(questionnaire, read_project_questionnaire(creator_key))) {
      stale <<- TRUE
      return(NULL)
    }
    given <- unique(stats::na.omit(as.character(records$submitter_key)))
    if (length(given) > 0) {
      keys <- read_project_keys(creator_key)
      key_problem <<- if (any(given %in% keys$key[keys$revoked])) {
        "revoked"
      } else if (any(given %in% current$submitter_key)) {
        "used"
      }
      if (!is.null(key_problem)) {
        return(NULL)
      }
    }
    lower <- tolower(records$id)
    repeated <<- unique(records$id[lower %in% lower[duplicated(lower)]])
    duplicates <<- unique(records$id[lower %in% tolower(current$id)])
    if (length(repeated) > 0 || length(duplicates) > 0) {
      return(NULL)
    }
    records$row_id <- next_row_ids(current, nrow(records), highest_logged_row(creator_key))
    records$Status <- rep("included", nrow(records))
    list(data = rbind(current, records),
         log = if (nrow(records) > 0) log_rows(action, records$row_id))
  })
  list(added = !stale && is.null(key_problem) && length(duplicates) == 0 && length(repeated) == 0,
       duplicates = duplicates, repeated = repeated, data = data, stale = stale,
       key_problem = key_problem)
}

# What an upload says when it is refused for its IDs: the ones that the file
# has more than once, and the ones that the project already holds.
upload_id_message <- function(result) {
  paste(c(
    if (length(result$repeated) > 0) {
      paste0("These IDs are in the file more than once: ",
             paste(result$repeated, collapse = ", "), ".")
    },
    if (length(result$duplicates) > 0) {
      paste0("These IDs are already in the project: ",
             paste(result$duplicates, collapse = ", "), ".")
    },
    "Nothing was uploaded."
  ), collapse = " ")
}

# The versions of a project's questionnaire, oldest first: the number of each,
# when it began, how many records the project held then, and the questions it
# added and removed. A project that has never been upgraded is at version 1.
read_version_history <- function(creator_key) {
  path <- file.path("projects", creator_key, "history.rds")
  if (file.exists(path)) {
    return(readRDS(path))
  }
  metadata_path <- file.path("projects", creator_key, "metadata.rds")
  began <- if (file.exists(metadata_path)) readRDS(metadata_path)$created_date else NULL
  data.frame(version = 1L, began = if (is.null(began)) as.POSIXct(NA) else began,
             records = 0L, added = "", removed = "", stringsAsFactors = FALSE)
}

# The records of a project in the shape of another version of its
# questionnaire: the answers to the questions that stay are carried over and
# converted to their new type, a new question is empty in every record, and a
# removed question is left out. An answer that cannot be converted is empty
# here, and plan_upgrade() refuses the upgrade then. The ID, the time, the
# submitter key and the status stay.
migrate_data <- function(data, new) {
  if (ncol(data) == 0) {
    return(data)
  }
  base <- intersect(c("row_id", "id", "timestamp", "submitter_key", "Status"), names(data))
  migrated <- data[, base, drop = FALSE]
  for (i in seq_len(nrow(new))) {
    element <- new$element[i]
    numeric <- is_numeric_type(new$field_type[i])
    if (!element %in% names(data)) {
      migrated[[element]] <- if (numeric) rep(NA_real_, nrow(data)) else rep(NA_character_, nrow(data))
    } else if (numeric) {
      migrated[[element]] <- safe_numeric_conversion(as.character(data[[element]]))
    } else {
      answers <- data[[element]]
      text <- trimws(if (is.numeric(answers)) number_text(answers) else as.character(answers))
      text[text == ""] <- NA
      migrated[[element]] <- text
    }
  }
  migrated
}

# What moving the records of a project to another version of its
# questionnaire would do: the questions kept, added and removed, the records
# in their new shape, how many answers would be outside the usual range, and
# the message about any answer that the new version refuses, or NULL. The
# answers are checked as they are stored now, before they are converted. An
# upgrade is made only when no answer is refused, as an upload with such a
# value is not stored.
plan_upgrade <- function(data, old, new) {
  migrated <- migrate_data(data, new)
  answers <- data
  answers[] <- lapply(data, function(x) if (is.numeric(x)) number_text(x) else x)
  flagged <- 0
  if (nrow(migrated) > 0) {
    for (element in new$element) {
      flagged <- flagged + sum(check_values(migrated[[element]], element, new) == "flag")
    }
  }
  list(
    kept = intersect(old$element, new$element),
    added = setdiff(new$element, old$element),
    removed = setdiff(old$element, new$element),
    data = migrated,
    flagged = flagged,
    refused = if (nrow(migrated) > 0) refused_message(answers, upload = TRUE, questionnaire = new)
  )
}

# Moves a project to the version of its questionnaire in the protocol file at
# `new_path`. Under the lock of the project's data, the plan is made again
# from the records on disk; when no answer is refused, the version being
# left, the answers to its removed questions and the new version are kept in
# the folder `versions`, the history gains a row, and the protocol file and
# the records are replaced. Returns whether it upgraded, and else why not.
upgrade_questionnaire <- function(creator_key, new_path) {
  new <- read_protocol(new_path)
  project_path <- file.path("projects", creator_key)
  versions_path <- file.path(project_path, "versions")
  result <- list(upgraded = FALSE, same = FALSE, refused = NULL, plan = NULL)
  data <- update_project_data(creator_key, function(current) {
    old <- read_project_questionnaire(creator_key)
    if (identical(old, new)) {
      result$same <<- TRUE
      return(NULL)
    }
    plan <- plan_upgrade(current, old, new)
    result$plan <<- plan
    if (!is.null(plan$refused)) {
      result$refused <<- plan$refused
      return(NULL)
    }
    history <- read_version_history(creator_key)
    version <- max(history$version)
    dir.create(versions_path, showWarnings = FALSE)
    stored <- file.path(project_path, "protocol.csv")
    write_whole(if (file.exists(stored)) stored else builtin_questionnaires$bio3$path,
                file.path(versions_path, paste0("protocol_v", version, ".csv")), copy_file)
    removed_columns <- intersect(plan$removed, names(current))
    if (length(removed_columns) > 0 && nrow(current) > 0) {
      write_whole(current[, c("id", removed_columns), drop = FALSE],
                  file.path(versions_path, paste0("removed_v", version, ".csv")),
                  write.csv, row.names = FALSE)
    }
    write_whole(new_path, file.path(versions_path, paste0("protocol_v", version + 1, ".csv")),
                copy_file)
    history <- rbind(history, data.frame(
      version = version + 1L, began = Sys.time(), records = nrow(current),
      added = paste(plan$added, collapse = ", "), removed = paste(plan$removed, collapse = ", "),
      stringsAsFactors = FALSE
    ))
    write_whole(history, file.path(project_path, "history.rds"))
    write_whole(new_path, stored, copy_file)
    result$upgraded <<- TRUE
    list(data = plan$data, log = log_rows("upgrade", old = version, new = version + 1))
  })
  result$data <- data
  result
}

# Deletes one record from a project. `check`, when given, is called under the
# lock with the table on disk, and the record is deleted only if it returns
# TRUE. The log gains a row for the deletion, with no answer, and the answers
# that its earlier rows held for the record are emptied.
delete_record <- function(creator_key, row_id, check = NULL) {
  update_project_data(creator_key, function(current) {
    if (!row_id %in% current$row_id || (!is.null(check) && !isTRUE(check(current)))) {
      return(NULL)
    }
    list(data = current[current$row_id != row_id, , drop = FALSE],
         log = log_rows("delete", row_id), forget = row_id)
  })
}

# Excludes a record, or restores one, by its row number. Returns whether the
# record changed, and the table as it is on disk after the call.
set_record_status <- function(creator_key, row_id, status) {
  done <- FALSE
  data <- update_project_data(creator_key, function(current) {
    row <- which(current$row_id == row_id)
    if (length(row) != 1 || current$Status[row] == status) {
      return(NULL)
    }
    current$Status[row] <- status
    done <<- TRUE
    list(data = current, log = log_rows(if (status == "excluded") "exclude" else "restore", row_id))
  })
  list(done = done, data = data)
}

# Removes the rows with the ID `id` from each file of answers that an upgrade
# removed, `versions/removed_v<n>.csv`. Those files hold the ID and no row
# number. They are read as text, so that the answers of the other records are
# written back as they were, a code such as 01 among them.
forget_removed_answers <- function(creator_key, id) {
  files <- list.files(file.path("projects", creator_key, "versions"),
                      pattern = "^removed_v[0-9]+[.]csv$", full.names = TRUE)
  for (file in files) {
    answers <- read_csv_text(file, na = "NA")
    if (any(answers$id == id)) {
      write_whole(answers[answers$id != id, , drop = FALSE], file, write.csv, row.names = FALSE)
    }
  }
}

# Deletes an excluded record for good, once the creator has typed its ID.
# Under the lock it checks again that the record is there, that it is
# excluded and that the typed ID, without spaces around it, is its own. The
# rows with that ID then leave the files of removed answers, the key the
# record was entered with loses its label, and after them the record leaves
# the data, so a write that fails leaves the record in place, still excluded.
# Returns whether it was deleted, and else why not: "gone", "included" or
# "id".
delete_for_good <- function(creator_key, row_id, typed_id) {
  # `check` runs only when the record is there
  reason <- "gone"
  data <- delete_record(creator_key, row_id, check = function(current) {
    row <- which(current$row_id == row_id)
    reason <<- if (current$Status[row] != "excluded") {
      "included"
    } else if (!identical(trimws(as.character(typed_id)), current$id[row])) {
      "id"
    }
    if (!is.null(reason)) {
      return(FALSE)
    }
    forget_removed_answers(creator_key, current$id[row])
    key <- current$submitter_key[row]
    if (length(key) == 1 && !is.na(key)) {
      forget_key_label(creator_key, key)
    }
    TRUE
  })
  list(deleted = is.null(reason), reason = reason, data = data)
}

# Changes the answers of one included record. `answers` holds the new answer
# to each question of `questionnaire`, the version the page was made from; a
# question it does not hold keeps its answer.
# Nothing is saved when the project has moved to another version since
# (`stale`), or when the record is gone or excluded (`reason`). Each changed
# answer adds a row to the log, with the old and the new answer unless the
# question is marked as an identifier. Returns the questions changed.
edit_record <- function(creator_key, row_id, answers, questionnaire) {
  stale <- FALSE
  reason <- NULL
  changed <- character()
  data <- update_project_data(creator_key, function(current) {
    if (!identical(questionnaire, read_project_questionnaire(creator_key))) {
      stale <<- TRUE
      return(NULL)
    }
    row <- which(current$row_id == row_id)
    reason <<- if (length(row) != 1) "gone" else if (current$Status[row] == "excluded") "excluded"
    if (!is.null(reason)) {
      return(NULL)
    }
    log <- NULL
    for (i in seq_len(nrow(questionnaire))) {
      element <- questionnaire$element[i]
      if (!element %in% names(answers)) {
        next
      }
      new <- answers[[element]][1]
      old <- current[[element]][row]
      if (identical(as.character(old), as.character(new))) {
        next
      }
      current[[element]][row] <- new
      changed <<- c(changed, element)
      shown <- !questionnaire$identifier[i]
      log <- rbind(log, log_rows("edit", row_id, element, if (shown) old else NA,
                                 if (shown) new else NA))
    }
    if (is.null(log)) {
      return(NULL)
    }
    list(data = current, log = log)
  })
  list(changed = changed, stale = stale, reason = reason, data = data)
}

# Function to save project, with a record of which submitter keys were used
save_project <- function(project_name, creator_key, submitter_keys, data, project_info = NULL,
                         questionnaire_path = NULL) {
  if (!dir.exists("projects")) {
    dir.create("projects")
  }
  
  project_path <- file.path("projects", creator_key)
  if (!dir.exists(project_path)) {
    dir.create(project_path, recursive = TRUE)
  }
  
  metadata <- list(
    name = project_name,
    project_name = project_name,
    creator_key = creator_key,
    submitter_keys = submitter_keys,
    created_date = Sys.time(),
    last_modified = Sys.time(),
    log_since_creation = TRUE  # made with version 2.1 or later
  )
  
  tryCatch({
    # The protocol file comes first, so a project that can be opened always
    # has its questionnaire.
    if (!is.null(questionnaire_path)) {
      write_whole(questionnaire_path, file.path(project_path, "protocol.csv"), copy_file)
    }

    write_whole(metadata, file.path(project_path, "metadata.rds"))
    
    if (!is.null(project_info)) {
      write_whole(project_info, file.path(project_path, "project_info.rds"))
    }
    
    if (is.null(data)) {
      data <- data.frame()
    }
    write_project_data(creator_key, data, submitter_keys)
    
    return(TRUE)
  }, error = function(e) {
    showNotification(paste("Error saving project:", e$message), type = "error")
    return(FALSE)
  })
}

# Function to load a project by creator key or by submitter key
load_project <- function(key) {
  # First try as creator key
  project_path <- file.path("projects", key)
  
  if (dir.exists(project_path)) {
    # This is a creator key
    tryCatch({
      metadata <- readRDS(file.path(project_path, "metadata.rds"))
      data <- readRDS(file.path(project_path, "data.rds"))
      
      project_info <- NULL
      info_file <- file.path(project_path, "project_info.rds")
      if (file.exists(info_file)) {
        project_info <- readRDS(info_file)
      }
      
      submitter_usage <- NULL
      usage_file <- file.path(project_path, "submitter_usage.rds")
      if (file.exists(usage_file)) {
        submitter_usage <- readRDS(usage_file)
      }
      
      metadata$last_accessed <- Sys.time()
      
      if (is.null(data) || (is.data.frame(data) && nrow(data) == 0)) {
        csv_file <- file.path(project_path, "data_backup.csv")
        if (file.exists(csv_file)) {
          data <- read.csv(csv_file, stringsAsFactors = FALSE)
        }
      }
      
      return(list(
        metadata = metadata, 
        data = data,
        access_type = "creator",
        project_info = project_info,
        submitter_usage = submitter_usage,
        questionnaire = read_project_questionnaire(key)
      ))
    }, error = function(e) {
      print(paste("Error loading project:", e$message))
      return(NULL)
    })
  }
  
  # If not a creator key, search all projects for submitter key
  if (dir.exists("projects")) {
    all_projects <- list.dirs("projects", full.names = FALSE, recursive = FALSE)
    
    for (proj_key in all_projects) {
      metadata_file <- file.path("projects", proj_key, "metadata.rds")
      if (file.exists(metadata_file)) {
        metadata <- readRDS(metadata_file)
        
        # Check if this is a submitter key
        if (!is.null(metadata$submitter_keys) && key %in% metadata$submitter_keys) {
          # A revoked key opens nothing
          if (key %in% metadata$revoked_keys) {
            return(list(access_type = "revoked"))
          }
          data_file <- file.path("projects", proj_key, "data.rds")
          data <- if (file.exists(data_file)) readRDS(data_file) else data.frame()
          
          project_info <- NULL
          info_file <- file.path("projects", proj_key, "project_info.rds")
          if (file.exists(info_file)) {
            project_info <- readRDS(info_file)
          }
          
          # Check if this submitter key has been used
          has_submitted <- FALSE
          if (!is.null(data) && nrow(data) > 0 && "submitter_key" %in% names(data)) {
            has_submitted <- any(data$submitter_key == key, na.rm = TRUE)
          }
          
          return(list(
            metadata = metadata,
            data = data,
            access_type = "submitter",
            submitter_key = key,
            has_submitted = has_submitted,
            project_info = project_info,
            questionnaire = read_project_questionnaire(proj_key)
          ))
        }
      }
    }
  }
  
  return(NULL)
}

# Table of saved records for the creator, each record with its buttons and
# then its status: Edit and Exclude for an included record, Restore and Delete
# for Good for an excluded one. Only the Actions column holds HTML; the other
# columns are escaped, so a participant ID is shown as it was typed.
uploaded_data_table <- function(data, can_delete) {
  data <- with_status(data)
  button <- function(input, row_id, label) {
    sprintf('<button onclick="Shiny.setInputValue(\'%s\', %d, {priority: \'event\'})">%s</button>',
            input, row_id, label)
  }
  display_data <- data %>%
    select(row_id, id, timestamp) %>%
    mutate(
      Actions = if (can_delete) {
        ifelse(data$Status == "excluded",
               paste(button("restoreRow", row_id, "Restore"),
                     button("deleteRow", row_id, "Delete for Good")),
               paste(button("editRow", row_id, "Edit"),
                     button("excludeRow", row_id, "Exclude")))
      } else {
        "N/A"
      },
      Status = data$Status
    )

  datatable(display_data,
            escape = c("row_id", "id", "timestamp", "Status"),
            options = list(pageLength = 10))
}

# Table of a project's submitter keys for its creator, from key_table(): each
# key with its number, its label, the record entered with it, its status and
# its buttons, Label and Revoke or Restore. Only the Actions column holds
# HTML; the other columns are escaped, so a label is shown as it was typed.
submitter_keys_table <- function(keys) {
  button <- function(input, number, label) {
    sprintf('<button onclick="Shiny.setInputValue(\'%s\', %d, {priority: \'event\'})">%s</button>',
            input, number, label)
  }
  display <- data.frame(
    Number = keys$number,
    Key = keys$key,
    Label = keys$label,
    Record = ifelse(is.na(keys$record), "",
                    paste0(keys$record, ifelse(keys$record_excluded, " (excluded)", ""))),
    Status = keys$status,
    Actions = paste(button("labelKey", keys$number, "Label"),
                    ifelse(keys$revoked, button("restoreKey", keys$number, "Restore"),
                           button("revokeKey", keys$number, "Revoke"))),
    stringsAsFactors = FALSE
  )
  datatable(display, rownames = FALSE,
            escape = c("Number", "Key", "Label", "Record", "Status"),
            options = list(pageLength = 10))
}

# Table of a project's log for its creator, the newest change first, with a
# heading for each of the columns of the log.
project_log_table <- function(log) {
  names(log) <- c("Time", "Action", "Record", "Key", "Question", "Old Answer", "New Answer")
  datatable(log[rev(seq_len(nrow(log))), , drop = FALSE], rownames = FALSE,
            options = list(pageLength = 10))
}

# Custom CSS
custom_css <- "
  :root {
    --dartmouth-green: #00693e;
    --forest-green: #12312b;
    --light-green: #e8f4ed;
    --accent-green: #4a9b6f;
  }
  
  body {
    font-family: 'Open Sans', 'Helvetica Neue', Arial, sans-serif;
    background-color: #f8f9fa;
  }
  
  .app-header {
    background: white;
    padding: 15px 30px;
    box-shadow: 0 2px 4px rgba(0,0,0,0.1);
    position: fixed;
    top: 0;
    left: 0;
    right: 0;
    z-index: 1000;
    display: flex;
    align-items: center;
    justify-content: space-between;
  }
  
  .app-content {
    margin-top: 100px;
    padding: 20px;
  }
  
  .project-card {
    background: white;
    border-radius: 12px;
    padding: 40px;
    margin: 20px;
    box-shadow: 0 4px 6px rgba(0, 0, 0, 0.1);
    transition: all 0.3s ease;
    cursor: pointer;
    border: 2px solid transparent;
    text-align: center;
  }
  
  .project-card:hover {
    transform: translateY(-5px);
    box-shadow: 0 8px 15px rgba(0, 0, 0, 0.15);
    border-color: var(--dartmouth-green);
  }
  
  .project-card h3 {
    color: var(--dartmouth-green);
    margin-bottom: 20px;
    font-size: 24px;
  }
  
  .project-card .icon {
    font-size: 48px;
    color: var(--accent-green);
    margin-bottom: 20px;
  }
  
  .btn-dartmouth {
    background-color: var(--dartmouth-green);
    color: white;
    border: none;
    padding: 12px 30px;
    font-size: 16px;
    border-radius: 5px;
    transition: all 0.3s ease;
  }
  
  .btn-dartmouth:hover {
    background-color: var(--forest-green);
    color: white;
  }
  
  .project-bar {
    background: var(--light-green);
    border: 1px solid var(--dartmouth-green);
    padding: 15px 30px;
    margin-bottom: 30px;
    border-radius: 8px;
    display: flex;
    align-items: center;
    justify-content: space-between;
  }
  
  .section-container {
    background: white;
    padding: 30px;
    margin-bottom: 30px;
    border-radius: 10px;
    box-shadow: 0 2px 4px rgba(0,0,0,0.1);
  }
  
  .section-header {
    color: var(--dartmouth-green);
    border-bottom: 2px solid var(--light-green);
    padding-bottom: 15px;
    margin-bottom: 25px;
  }

  .chart-grid {
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(min(340px, 100%), 1fr));
    gap: 20px;
    margin-bottom: 20px;
  }
  
  .chart-part-title,
  .chart-part-title:hover,
  .chart-part-title:focus {
    color: inherit;
    text-decoration: none;
    cursor: pointer;
  }
  
  .chart-part-title small {
    color: var(--dartmouth-green);
    margin-left: 8px;
  }
  
  .chart-part-title.collapsed .chart-part-hide,
  .chart-part-title:not(.collapsed) .chart-part-show {
    display: none;
  }

  .chart-box h5 {
    font-weight: bold;
    margin-bottom: 5px;
  }

  .chart-note {
    color: #666;
    font-size: 13px;
  }
  
  .key-display {
    background-color: #f0f0f0;
    padding: 15px;
    border-radius: 5px;
    font-family: 'Courier New', monospace;
    font-size: 18px;
    text-align: center;
    letter-spacing: 2px;
    border: 2px dashed var(--dartmouth-green);
    margin: 20px 0;
  }
  
  .phase-box {
    margin-bottom: 15px;
    padding: 15px;
    background-color: #ffffff;
    border-radius: 8px;
    border: 1px solid #e0e0e0;
  }
  
  .phase-box h5 {
    color: var(--dartmouth-green);
    margin-bottom: 15px;
    font-weight: 600;
  }
  
  .welcome-section {
    background: linear-gradient(135deg, var(--dartmouth-green) 0%, var(--forest-green) 100%);
    color: white;
    padding: 40px;
    border-radius: 10px;
    margin-bottom: 30px;
    text-align: center;
  }
  
  .protocol-summary {
    background: white;
    padding: 30px;
    margin: 20px 0;
    border-radius: 10px;
    box-shadow: 0 2px 4px rgba(0,0,0,0.1);
  }
  
  .protocol-section {
    background: #f8f9fa;
    border-left: 4px solid var(--dartmouth-green);
    padding: 15px;
    margin: 15px 0;
  }
  
  .submitter-keys-display {
    background-color: #f8f9fa;
    padding: 20px;
    border-radius: 8px;
    margin-top: 20px;
    max-height: 300px;
    overflow-y: auto;
  }
  
  .submitter-key-item {
    background-color: white;
    padding: 10px 15px;
    margin: 5px 0;
    border-radius: 5px;
    border: 1px solid #e0e0e0;
    font-family: 'Courier New', monospace;
    display: flex;
    justify-content: space-between;
    align-items: center;
  }
  
  .selection-card {
    border: 2px solid #e0e0e0;
    border-radius: 10px;
    padding: 30px;
    margin: 20px;
    cursor: pointer;
    transition: all 0.3s ease;
    background-color: white;
    box-shadow: 0 2px 4px rgba(0,0,0,0.1);
  }
  
  .selection-card:hover {
    border-color: var(--dartmouth-green);
    box-shadow: 0 4px 8px rgba(0,0,0,0.15);
    transform: translateY(-2px);
  }
  
  .upload-success {
    background-color: #e8f4ed;
    border: 1px solid var(--dartmouth-green);
    border-radius: 8px;
    padding: 20px;
    margin: 20px 0;
    text-align: center;
  }
  
  .stat-notes {
    background-color: #f8f9fa;
    border-left: 4px solid var(--dartmouth-green);
    padding: 15px;
    margin-top: 20px;
    font-size: 14px;
    border-radius: 5px;
  }
  
  .stat-notes h5 {
    color: var(--dartmouth-green);
    margin-bottom: 10px;
    font-weight: 600;
  }
  
  .completion-grid {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(250px, 1fr));
    gap: 15px;
    margin: 20px 0;
  }
  
  .completion-card {
    background: white;
    border: 1px solid #e0e0e0;
    border-radius: 8px;
    padding: 15px;
    text-align: center;
    box-shadow: 0 2px 4px rgba(0,0,0,0.05);
  }
  
  .completion-percentage {
    font-size: 24px;
    font-weight: bold;
    color: var(--dartmouth-green);
    margin-bottom: 5px;
  }
  
  .completion-label {
    font-size: 12px;
    color: #666;
  }
  
  .submitter-warning {
    background-color: #fff3cd;
    border: 1px solid #ffeaa7;
    border-radius: 5px;
    padding: 15px;
    margin: 20px 0;
    color: #856404;
  }
"

# Define UI
ui <- fluidPage(
  title = platform_name,
  useShinyjs(),
  
  tags$head(
    tags$style(HTML(custom_css))
  ),
  
  # Fixed header
  div(class = "app-header",
      div(
        tags$h3(platform_name, 
                style = "margin: 0; color: #00693e; font-weight: 600;")
      )
  ),
  
  # Main content
  div(class = "app-content",
      # Conditional UI based on state
      uiOutput("mainUI")
  )
)

# Define Server
# The text under a number that has a usual range, or NULL when it has none.
usual_range_text <- function(row) {
  low <- row$flag_below
  high <- row$flag_above
  if (!is.na(low) && !is.na(high)) {
    paste0("Usual range: ", format(low), " to ", format(high), ".")
  } else if (!is.na(low)) {
    paste0("Usual range: ", format(low), " or more.")
  } else if (!is.na(high)) {
    paste0("Usual range: up to ", format(high), ".")
  }
}

# Where a slider starts: the middle of its range, as a whole number for an
# integer. A slider always gives a value, so its element is never missing.
slider_start <- function(row) {
  middle <- (row$refuse_below + row$refuse_above) / 2
  if (row$field_type == "integer") floor(middle) else middle
}

# The choices of an element, as the inputs of Shiny take them: the labels
# shown, each naming its code.
choice_inputs <- function(row) {
  choices <- parse_choices(row$choices)
  stats::setNames(choices$code, choices$label)
}

# The input of one element of a questionnaire. It is named after the element,
# with "_input" at its end, as the inputs of the 2025 form are, and with
# `prefix` before it. It starts with the answer `value`, or empty without one.
# An answer that is missing in a stored record is NA. A slider cannot show
# that, and saving it would store the middle of its range as an answer, so the
# question gets a number box instead. A text with a line break gets a text
# area, because a text box would take the break out.
element_input <- function(row, prefix = "", value = NULL) {
  id <- paste0(prefix, row$element, "_input")
  given <- !is.null(value) && length(value) == 1 && !is.na(value)
  label <- if (row$unit != "") paste0(row$label, " (", row$unit, ")") else row$label
  integer_step <- if (row$field_type == "integer") 1 else NA
  display <- if (row$display == "slider" && !is.null(value) && !given) {
    "number"
  } else if (row$display == "text" && given && grepl("\n", value)) {
    "textarea"
  } else {
    row$display
  }
  switch(display,
         number = tagList(
           numericInput(id, label, value = if (given) as.numeric(value) else NA,
                        min = row$refuse_below, max = row$refuse_above, step = integer_step),
           if (!is.null(usual_range_text(row))) helpText(usual_range_text(row))
         ),
         slider = sliderInput(id, label, min = row$refuse_below, max = row$refuse_above,
                              value = if (given) as.numeric(value) else slider_start(row),
                              step = if (row$field_type == "integer") 1 else NULL,
                              ticks = TRUE),
         text = textInput(id, label, value = if (given) as.character(value) else ""),
         textarea = textAreaInput(id, label, value = if (given) as.character(value) else "",
                                  rows = 3),
         radio = radioButtons(id, label, choices = choice_inputs(row),
                              selected = if (given) as.character(value) else character(0)),
         dropdown = selectInput(id, label, choices = c("Choose one" = "", choice_inputs(row)),
                                selected = if (given) as.character(value)))
}

# The form of a questionnaire other than the 2025 activity: one box for each
# section, in the order the file gives them, with the inputs of its elements.
# `prefix` starts the name of each input, and the inputs start with the
# answers of `record`, a record of the project, when one is given.
questionnaire_form <- function(questionnaire, prefix = "", record = NULL) {
  sections <- unique(questionnaire$section)
  tagList(lapply(sections, function(section) {
    rows <- questionnaire[questionnaire$section == section, , drop = FALSE]
    div(class = "phase-box",
        if (section != "") h5(strong(section)),
        lapply(seq_len(nrow(rows)), function(i) {
          element_input(rows[i, ], prefix, if (!is.null(record)) record[[rows$element[i]]][1])
        }))
  }))
}

# Empties the form of a questionnaire for the next participant.
clear_questionnaire_form <- function(session, questionnaire) {
  for (i in seq_len(nrow(questionnaire))) {
    row <- questionnaire[i, ]
    id <- paste0(row$element, "_input")
    switch(row$display,
           number = updateNumericInput(session, id, value = NA),
           slider = updateSliderInput(session, id, value = slider_start(row)),
           text = updateTextInput(session, id, value = ""),
           textarea = updateTextAreaInput(session, id, value = ""),
           radio = updateRadioButtons(session, id, selected = character(0)),
           dropdown = updateSelectInput(session, id, selected = ""))
  }
}

# The value of one input of the form, as it is stored: a number for an
# integer or a number, text without the spaces around it otherwise, and NA
# for an input left empty.
form_value <- function(value, field_type) {
  numeric <- is_numeric_type(field_type)
  if (is.null(value) || length(value) == 0 || is.na(value[1])) {
    return(if (numeric) NA_real_ else NA_character_)
  }
  if (numeric) {
    return(as.numeric(value))
  }
  value <- trimws(as.character(value))
  if (value == "") NA_character_ else value
}

# The form of the 2025 activity: one box for each section, with its pulse
# count, the score in the cognitive section, and its ratings. `prefix` and
# `record` work as in questionnaire_form(). The entry form, which has no
# prefix, also shows the heart rate worked out from each count.
bio3_form <- function(prefix = "", record = NULL) {
  answer <- function(column, empty) {
    value <- if (!is.null(record)) record[[column]][1]
    if (is.null(value) || is.na(value)) empty else value
  }
  fluidRow(
    lapply(1:length(experiment_sections), function(i) {
      section <- experiment_sections[i]
      section_prefix <- section_prefixes[i]

      column(6,
             div(class = "phase-box",
                 h5(strong(paste0(i, ". ", section))),

                 numericInput(paste0(prefix, section_prefix, "_hr30_input"),
                              paste0(pulse_label, ":"),
                              value = answer(paste0(section_prefix, "_hr30"), NA),
                              min = protocol_limit(paste0(section_prefix, "_hr30"), "refuse_below"),
                              max = protocol_limit(paste0(section_prefix, "_hr30"), "refuse_above")),
                 helpText(paste0("Usual range: ",
                                 protocol_limit(paste0(section_prefix, "_hr30"), "flag_below"),
                                 " to ",
                                 protocol_limit(paste0(section_prefix, "_hr30"), "flag_above"),
                                 ".")),

                 if (prefix == "") uiOutput(paste0(section_prefix, "_bpm_display")),

                 if(section == "Cognitive Test") {
                   tagList(
                     hr(),
                     numericInput(paste0(prefix, section_prefix, "_gamescore_input"),
                                  paste0(score_label, ":"),
                                  value = answer("cognitive_gamescore", NA),
                                  min = protocol_limit("cognitive_gamescore", "refuse_below"),
                                  max = protocol_limit("cognitive_gamescore", "refuse_above"))
                   )
                 },

                 hr(),

                 h6("Self-Report Measures (1-10 scale):"),

                 # A rating that is missing in a record gets an empty number
                 # box, as in element_input().
                 lapply(names(affect_measures), function(measure) {
                   id <- paste0(prefix, section_prefix, "_", measure, "_input")
                   rating <- answer(paste0(section_prefix, "_", measure), NA)
                   if (!is.null(record) && is.na(rating)) {
                     return(numericInput(id, affect_measures[measure], value = NA,
                                         min = 1, max = 10, step = 1))
                   }
                   sliderInput(id, affect_measures[measure], min = 1, max = 10,
                               value = if (is.na(rating)) 5 else rating,
                               step = 1, ticks = TRUE)
                 })
             )
      )
    })
  )
}

# The form of a project's questionnaire, to enter a record or to edit one.
record_form <- function(questionnaire, prefix = "", record = NULL) {
  if (is_bio3(questionnaire)) {
    bio3_form(prefix, record)
  } else {
    questionnaire_form(questionnaire, prefix, record)
  }
}

# The answers given in a form, as one row of a table with a column for each
# question. `prefix` starts the name of each input: "" in the entry form and
# "edit_" in the dialog that edits a record.
form_answers <- function(input, questionnaire, prefix = "") {
  row <- list()
  if (!is_bio3(questionnaire)) {
    for (i in seq_len(nrow(questionnaire))) {
      element <- questionnaire$element[i]
      row[[element]] <- form_value(input[[paste0(prefix, element, "_input")]],
                                   questionnaire$field_type[i])
    }
  } else for (section_prefix in section_prefixes) {
    hr_value <- input[[paste0(prefix, section_prefix, "_hr30_input")]]
    row[[paste0(section_prefix, "_hr30")]] <- ifelse(is.na(hr_value), NA, hr_value)

    if (section_prefix == "cognitive") {
      score_value <- input[[paste0(prefix, "cognitive_gamescore_input")]]
      row$cognitive_gamescore <- ifelse(is.na(score_value), NA, score_value)
    }

    for (measure in names(affect_measures)) {
      row[[paste0(section_prefix, "_", measure)]] <-
        input[[paste0(prefix, section_prefix, "_", measure, "_input")]]
    }
  }
  as.data.frame(row, stringsAsFactors = FALSE)
}

# The page given in place of an individual report when no included record
# has the participant ID.
not_included_report <- paste(
  "<!DOCTYPE html>",
  "<html><head><meta charset=\"utf-8\"><title>No report</title></head>",
  "<body><p>No included record has this participant ID, so there is no report for it.</p></body></html>",
  sep = "\n"
)

# A summary of the numbers of a questionnaire: one row for each integer or
# number, with how many answered it, the usual statistics of the answers, and
# how many answers are outside the usual range.
number_summary <- function(data, questionnaire) {
  rows <- questionnaire[is_numeric_type(questionnaire$field_type), , drop = FALSE]
  summary <- lapply(seq_len(nrow(rows)), function(i) {
    element <- rows$element[i]
    values <- if (element %in% names(data)) as.numeric(data[[element]]) else numeric()
    answered <- values[!is.na(values)]
    statistic <- function(f) if (length(answered) > 0) round(f(answered), 2) else NA_real_
    data.frame(
      Element = element,
      Question = rows$label[i],
      Answered = length(answered),
      Mean = statistic(mean),
      SD = if (length(answered) > 1) round(sd(answered), 2) else NA_real_,
      Min = statistic(min),
      Median = statistic(median),
      Max = statistic(max),
      `Outside the Usual Range` = sum(check_values(values, element, questionnaire) == "flag"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, summary)
}

# A summary of the choices of a questionnaire: one row for each answer of each
# choice, in the order of the file, with how many gave it and their share of
# those who answered the question. An answer nobody gave has a count of 0.
choice_summary <- function(data, questionnaire) {
  rows <- questionnaire[questionnaire$field_type == "choice", , drop = FALSE]
  summary <- lapply(seq_len(nrow(rows)), function(i) {
    element <- rows$element[i]
    choices <- parse_choices(rows$choices[i])
    given <- if (element %in% names(data)) trimws(as.character(data[[element]])) else character()
    given <- given[!is.na(given) & given != ""]
    count <- vapply(choices$code, function(code) sum(given == code), 0)
    data.frame(
      Element = element,
      Question = rows$label[i],
      Answer = choices$label,
      Code = choices$code,
      Count = as.integer(count),
      Percent = if (length(given) > 0) round(count / length(given) * 100, 1) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, summary)
}

# A summary of the text questions: how many answered each one. The answers
# themselves are in the table of records.
text_summary <- function(data, questionnaire) {
  rows <- questionnaire[questionnaire$field_type == "text", , drop = FALSE]
  answered <- vapply(rows$element, function(element) {
    if (!element %in% names(data)) return(0L)
    text <- trimws(as.character(data[[element]]))
    sum(!is.na(text) & text != "")
  }, 0L)
  data.frame(Element = rows$element, Question = rows$label, Answered = unname(answered),
             stringsAsFactors = FALSE)
}

# A whole-number question gets one bar for each whole number when its values
# span at most this many of them, and a histogram otherwise.
chart_value_span <- 21

# The section Charts has one part for each section of the questionnaire, and
# a chart is drawn when its part is open. The first parts that hold this many
# questions or fewer between them start open, and the first part always does.
charts_open_at_start <- 12

# Which parts start open. `sizes` is the number of charted questions in each
# part, in the order of the file.
parts_open_at_start <- function(sizes) {
  seq_along(sizes) == 1 | cumsum(sizes) <= charts_open_at_start
}

# The questions of a questionnaire that get a chart: the numbers and the
# choices that are not marked as identifiers.
charted_questions <- function(questionnaire) {
  questionnaire[questionnaire$field_type != "text" & !questionnaire$identifier, , drop = FALSE]
}

# The questions that get no chart, each with its reason. A bar for each value
# of an identifier would show the values, so an identifier has no chart,
# whatever its type.
uncharted_questions <- function(questionnaire) {
  rows <- questionnaire[questionnaire$field_type == "text" | questionnaire$identifier, , drop = FALSE]
  data.frame(Element = rows$element, Question = rows$label,
             Reason = ifelse(rows$identifier, "Marked as an identifier", "Text"),
             stringsAsFactors = FALSE)
}

# A number as a chart writes it: without an exponent and without spaces.
chart_number <- function(numbers) {
  vapply(numbers, function(number) format(number, trim = TRUE, scientific = FALSE), "")
}

# What the chart of one question shows, worked out here so that the page only
# draws it. `row` is one row of the questionnaire, a number or a choice.
# `kind` is "choice", with a bar for each answer in the order of the file;
# "values", with a bar for each whole number of the range; or "bins", a
# histogram with the bins of hist(), where a bin holds the answers above its
# lower bound and up to its upper bound, and the first bin its lower bound
# too. `bars` gives each bar its label and its count, and for a histogram the
# bounds of its bin. `answered` counts the records with an answer, `records`
# all of them, and `outside` the answers of a number outside its usual range.
question_chart <- function(data, row) {
  element <- row$element
  given <- if (element %in% names(data)) data[[element]] else rep(NA, nrow(data))

  if (row$field_type == "choice") {
    counts <- choice_summary(data, row)
    text <- trimws(as.character(given))
    # Two answers with one label are told apart by their codes.
    twice <- counts$Answer %in% counts$Answer[duplicated(counts$Answer)]
    return(list(
      kind = "choice",
      bars = data.frame(label = ifelse(twice, paste0(counts$Answer, " (", counts$Code, ")"), counts$Answer),
                        count = counts$Count, stringsAsFactors = FALSE),
      answered = sum(!is.na(text) & text != ""), records = nrow(data), outside = 0L
    ))
  }

  numbers <- suppressWarnings(as.numeric(given))
  answered <- numbers[is.finite(numbers)]
  counts <- list(answered = length(answered), records = nrow(data),
                 outside = sum(check_values(numbers, element, row) == "flag"))

  # A whole number takes the refusing range when the file gives both limits,
  # widened by any answer outside it, and the range of its answers otherwise.
  if (row$field_type == "integer" && all(answered == round(answered))) {
    low <- ceiling(row$refuse_below)
    high <- floor(row$refuse_above)
    if (is.na(low) || is.na(high)) {
      low <- if (length(answered) > 0) min(answered) else NA
      high <- if (length(answered) > 0) max(answered) else NA
    } else {
      low <- min(low, answered)
      high <- max(high, answered)
    }
    if (!is.na(low) && !is.na(high) && high >= low && high - low + 1 <= chart_value_span) {
      value <- seq(low, high)
      return(c(list(
        kind = "values",
        bars = data.frame(label = chart_number(value),
                          count = vapply(value, function(v) sum(answered == v), 0L),
                          stringsAsFactors = FALSE)
      ), counts))
    }
  }

  if (length(answered) == 0) {
    bars <- data.frame(label = character(), count = integer(), from = numeric(), to = numeric(),
                       stringsAsFactors = FALSE)
    return(c(list(kind = "bins", bars = bars), counts))
  }
  bins <- graphics::hist(answered, plot = FALSE)
  from <- bins$breaks[-length(bins$breaks)]
  to <- bins$breaks[-1]
  c(list(
    kind = "bins",
    bars = data.frame(label = paste(chart_number(from), "to", chart_number(to)),
                      count = as.integer(bins$counts), from = from, to = to, stringsAsFactors = FALSE)
  ), counts)
}

# The line under a chart: how many records answered the question, and for a
# number how many answers are outside its usual range, when there are any.
chart_note <- function(chart) {
  note <- paste("Answered by", chart$answered, "of", chart$records,
                if (chart$records == 1) "record" else "records")
  if (chart$outside > 0) {
    note <- paste0(note, "; ", chart$outside, " outside the usual range")
  }
  note
}

# Draws the bars that question_chart() gives, and decides nothing itself. The
# bars of a choice lie on their side, with the first answer at the top.
draw_question_chart <- function(chart, row) {
  bars <- chart$bars
  count_axis <- c(list(title = "Participants", rangemode = "tozero"),
                  if (max(bars$count, 0) <= 10) list(dtick = 1))
  if (chart$kind == "choice") {
    figure <- plot_ly(x = bars$count, y = factor(bars$label, levels = rev(bars$label)),
                      type = "bar", orientation = "h",
                      hovertemplate = "%{y}: %{x}<extra></extra>") %>%
      layout(xaxis = count_axis, yaxis = list(title = "", automargin = TRUE))
  } else {
    answer_title <- if (row$unit != "") row$unit else "Answer"
    if (chart$kind == "values") {
      value <- as.numeric(bars$label)
      figure <- plot_ly(x = value, y = bars$count, type = "bar",
                        hovertemplate = "%{x}: %{y}<extra></extra>") %>%
        layout(xaxis = c(list(title = answer_title), if (length(value) <= 12) list(dtick = 1)),
               yaxis = count_axis)
    } else {
      # The width of a bar is set on the trace: plot_ly() takes `width` as
      # the width of the whole chart.
      figure <- plot_ly() %>%
        add_trace(x = (bars$from + bars$to) / 2, y = bars$count, width = bars$to - bars$from,
                  text = bars$label, textposition = "none", type = "bar",
                  marker = list(line = list(color = "white", width = 1)),
                  hovertemplate = "%{text}: %{y}<extra></extra>") %>%
        layout(bargap = 0, xaxis = list(title = answer_title), yaxis = count_axis)
    }
  }
  figure %>% layout(margin = list(t = 10)) %>% config(displaylogo = FALSE)
}

# The height of a chart on the page. A choice with many answers gets room for
# each of its bars.
chart_height <- function(chart) {
  if (chart$kind == "choice") max(260, 30 * nrow(chart$bars) + 90) else 260
}

# The data of a project without what can identify a person, for sharing: the
# answers to the questions marked as identifiers are left out, the
# participant ID is replaced by a number in the order of the records, and the
# time of each record and the submitter key are dropped.
deidentified_data <- function(data, questionnaire) {
  kept <- setdiff(intersect(questionnaire$element, names(data)),
                  questionnaire$element[questionnaire$identifier])
  cbind(data.frame(participant = seq_len(nrow(data))), data[, kept, drop = FALSE])
}

# One sentence on what the download without identifiers leaves out.
deidentified_note <- function(questionnaire) {
  marked <- questionnaire$label[questionnaire$identifier]
  questions <- if (length(marked) == 0) {
    "No question of this questionnaire is marked as an identifier."
  } else {
    paste0("Questions marked as identifiers: ", paste(marked, collapse = "; "), ".")
  }
  paste("The copy without identifiers gives each participant a number in place of the ID,",
        "leaves out the time of each record and the answers to the questions marked as",
        "identifiers.", questions)
}

server <- function(input, output, session) {
  
  # Reactive values
  values <- reactiveValues(
    currentState = "home",  # "home" or "workspace"
    currentProject = NULL,
    projectData = data.frame(),  # The included records of the open project
    allRecords = data.frame(),  # Every record of it, the excluded ones too
    pendingDelete = NULL,  # The record a deletion for good waits on
    pendingEdit = NULL,  # The record being edited, with its questionnaire
    keys = NULL,  # The submitter keys of the open project, for its creator
    pendingLabel = NULL,  # The number of the key whose label is being edited
    uploadMethod = NULL,
    tempKeys = NULL,
    accessType = NULL,  # "creator" or "submitter"
    submitterKey = NULL,  # Store current submitter key
    continueAddingData = FALSE,  # Flag for continuous data addition
    questionnaire = protocol,  # The questionnaire of the open project
    versionHistory = NULL,  # The versions of that questionnaire
    upgradePlan = NULL  # What an upgrade to a new version would do
  )

  # What a section says when it has no included record to show: `none_yet`
  # when the project holds no record, and otherwise that every record is
  # excluded and where one is restored.
  no_records_text <- function(none_yet) {
    if (nrow(values$allRecords) > 0) {
      paste("Every record of this project is excluded.",
            "A record can be restored under Uploaded Data Management.")
    } else {
      none_yet
    }
  }

  # Sets the records of the session from a table of every record: all of them
  # in values$allRecords, for the records table and for the check of a
  # submitter's key, and the included ones in values$projectData, for the
  # summaries, the analysis, the reports and the downloads.
  set_records <- function(data) {
    data <- with_status(if (is.null(data)) data.frame() else data)
    values$allRecords <- data
    values$projectData <- included_records(data)
  }

  # Sets the keys of the session from the keys as they are on disk, with
  # their labels and which are revoked. values$currentProject$submitter_keys
  # stays the list of every key.
  set_keys <- function(keys) {
    values$keys <- keys
    if (!is.null(keys) && !is.null(values$currentProject)) {
      values$currentProject$submitter_keys <- keys$key
    }
  }
  
  # Main UI renderer: single page workflow
  output$mainUI <- renderUI({
    if (values$currentState == "home") {
      # Home page UI
      tagList(
        div(class = "welcome-section",
            h1(platform_name)
        ),
        
        # What the platform does, and its example
        div(class = "protocol-summary",
            h3("About This Platform", style = "color: #00693e; margin-bottom: 20px;"),
            p("This platform hands out a questionnaire, collects the answers and manages the data.
               A project holds one questionnaire, chosen when the project is made: the BIOL 3
               activity of 2025, a short example on sleep and study, or a protocol file of your
               own, one row for each question. The project gives one key to its creator and one
               to each participant. Answers come in through a form or as a file, and each value
               is checked against the questionnaire. The creator can see the records, a summary
               of the answers with a chart for every number and every choice, and the export,
               in full or without identifiers. A project of the BIOL 3 activity shows its own
               analysis and reports in place of the summary and the charts. The creator can also
               edit or exclude a record and revoke a key, and the project keeps a log of these
               changes. A project keeps the version of its questionnaire that it was made with,
               and its creator can move it to a new version with its data."),
            h3("The Example: the BIOL 3 Activity", style = "color: #00693e; margin: 25px 0 20px;"),
            p("This activity facilitates data collection for understanding physiological responses to different stimuli.
               The form has seven sections: Pre-Quiz, Post-Quiz, and the five sections of the experimental
               protocol below, which are designed to elicit various physiological and psychological states:"),
            
            div(class = "protocol-section",
                h5("Experimental Protocol"),
                tags$ol(
                  tags$li(tags$strong("Baseline (5 minutes):"), " Participants sit quietly to establish baseline physiological measures"),
                  tags$li(tags$strong("City Sounds and Images (5 minutes):"), " Exposure to recorded urban environments"),
                  tags$li(tags$strong("Nature Sounds and Images (5 minutes):"), " Exposure to recorded natural environments"),
                  tags$li(tags$strong("Cognitive Test (8 minutes):"), " Arithmetic challenge using the Optiver 80 in 8 game"),
                  tags$li(tags$strong("Guided Meditation (5 minutes):"), " Structured meditation session")
                ),
                p("Between each section, participants have 2-3 minutes to return to baseline.")
            ),
            
            div(class = "protocol-section",
                h5("Data Collection"),
                p("At the end of each section, participants:"),
                tags$ul(
                  tags$li("Self-measure heart rate by counting pulse for 30 seconds at radial or carotid artery"),
                  tags$li("Complete self-report measures on six physiological and psychological dimensions (10-point scale)")
                )
            ),
            
            # Download buttons for the protocol and the facilitator's guide
            if (file.exists(protocol_file) || file.exists(guide_file)) {
              tagList(
                br(),
                fluidRow(
                  column(6,
                         if (file.exists(protocol_file)) {
                           downloadButton("downloadProtocol", "Download Complete Protocol", 
                                          class = "btn btn-primary btn-lg btn-block")
                         }
                  ),
                  column(6,
                         if (file.exists(guide_file)) {
                           downloadButton("downloadGuide", "Download Facilitator's Guide", 
                                          class = "btn btn-info btn-lg btn-block")
                         }
                  )
                )
              )
            }
        ),
        
        fluidRow(
          column(12,
                 h2("Select an Option", 
                    style = "text-align: center; margin-bottom: 40px; color: #12312b;")
          )
        ),
        
        fluidRow(
          column(6,
                 div(class = "project-card",
                     div(class = "icon", icon("folder-open")),
                     h3("Project Recall"),
                     p("Access and continue working on existing projects"),
                     p("Enter your 8-character project key to retrieve your data"),
                     br(),
                     actionButton("openRecall", "Open Project", 
                                  class = "btn-dartmouth")
                 )
          ),
          
          column(6,
                 div(class = "project-card",
                     div(class = "icon", icon("plus-circle")),
                     h3("New Project Create"),
                     p("Start a new data collection project"),
                     p("Choose the BIOL 3 activity or the example, or upload a questionnaire of your own"),
                     br(),
                     actionButton("createProject", "Create Project", 
                                  class = "btn-dartmouth")
                 )
          )
        )
      )
    } else if (values$currentState == "workspace") {
      # Workspace UI
      tagList(
        # Project bar
        div(class = "project-bar",
            div(
              h4(values$currentProject$name, style = "margin: 0;"),
              p(paste("Key:", ifelse(values$accessType == "creator", 
                                     values$currentProject$creator_key, 
                                     values$submitterKey)), 
                style = "margin: 0; font-family: monospace;"),
              p(paste("Access Type:", values$accessType), 
                style = "margin: 0; font-style: italic; color: #666;")
            ),
            div(
              actionButton("refreshProject", "Refresh Data", icon = icon("sync"), 
                           class = "btn btn-success"),
              actionButton("closeProject", "Close Project", icon = icon("times"), 
                           class = "btn btn-warning", style = "margin-left: 10px;")
            )
        ),
        
        # Conditional content based on access type
        if (values$accessType == "submitter") {
          # Submitter view: limited functionality
          tagList(
            div(class = "submitter-warning",
                icon("info-circle"), " ",
                strong("Submitter Access: "), 
                "You can only submit data once with this key. After submission, you can only view the data."
            ),
            
            # Data Upload Section
            div(class = "section-container",
                h2(class = "section-header", icon("upload"), " Data Upload"),
                uiOutput("uploadInterface")
            ),
            
            # Data Preview Section: limited view
            div(class = "section-container",
                h2(class = "section-header", icon("eye"), " Data Preview"),
                p("You can view overall project statistics but not individual data."),
                uiOutput("limitedDataPreview")
            )
          )
        } else if (!is_bio3(values$questionnaire)) {
          # Creator view of any other questionnaire: entry, the records and
          # the export
          tagList(
            div(class = "section-container",
                h2(class = "section-header", icon("upload"), " Data Upload"),
                uiOutput("uploadInterface")
            ),
            div(class = "section-container",
                h2(class = "section-header", icon("eye"), " Data Preview"),
                uiOutput("dataPreview")
            ),
            div(class = "section-container",
                h2(class = "section-header", icon("chart-bar"), " Summary"),
                uiOutput("questionnaireSummary")
            ),
            div(class = "section-container",
                h2(class = "section-header", icon("chart-area"), " Charts"),
                uiOutput("chartsSection")
            ),
            div(class = "section-container",
                h2(class = "section-header", icon("download"), " Export"),
                p("Download every record, with one column for each element of the questionnaire."),
                downloadButton("downloadAllData", "Download Complete Data (CSV)",
                               class = "btn btn-success btn-lg"),
                downloadButton("downloadDeidentifiedData", "Download Without Identifiers (CSV)",
                               class = "btn btn-success btn-lg"),
                downloadButton("downloadProjectProtocol", "Download the Protocol File",
                               class = "btn btn-default btn-lg"),
                p(style = "margin-top: 10px;", deidentified_note(values$questionnaire))
            ),
            div(class = "section-container",
                h2(class = "section-header", icon("key"), " Submitter Keys"),
                uiOutput("keysSection")
            ),
            div(class = "section-container",
                h2(class = "section-header", icon("history"), " Questionnaire Versions"),
                uiOutput("versionsSection")
            ),
            div(class = "section-container",
                h2(class = "section-header", icon("list"), " Log of Changes"),
                uiOutput("logSection")
            )
          )
        } else {
          # Creator view: full functionality
          tagList(
            # Data Upload Section
            div(class = "section-container",
                h2(class = "section-header", icon("upload"), " Data Upload"),
                uiOutput("uploadInterface")
            ),
            
            # Data Preview Section
            div(class = "section-container",
                h2(class = "section-header", icon("eye"), " Data Preview"),
                uiOutput("dataPreview")
            ),
            
            # Data Analysis Section
            div(class = "section-container",
                h2(class = "section-header", icon("chart-line"), " Data Analysis"),
                uiOutput("dataAnalysis")
            ),
            
            # Report Generation Section
            div(class = "section-container",
                h2(class = "section-header", icon("file-pdf"), " Report Generation"),
                uiOutput("reportGeneration")
            ),
            
            # Submitter Keys Section
            div(class = "section-container",
                h2(class = "section-header", icon("key"), " Submitter Keys"),
                uiOutput("keysSection")
            ),

            # Questionnaire Versions Section
            div(class = "section-container",
                h2(class = "section-header", icon("history"), " Questionnaire Versions"),
                uiOutput("versionsSection")
            ),

            # Log Section
            div(class = "section-container",
                h2(class = "section-header", icon("list"), " Log of Changes"),
                uiOutput("logSection")
            )
          )
        }
      )
    }
  })
  
  # Download handlers for the two optional documents
  output$downloadProtocol <- downloadHandler(
    filename = function() {
      basename(protocol_file)
    },
    content = function(file) {
      file.copy(protocol_file, file)
    }
  )
  
  output$downloadGuide <- downloadHandler(
    filename = function() {
      basename(guide_file)
    },
    content = function(file) {
      file.copy(guide_file, file)
    }
  )
  
  # Handle project creation
  observeEvent(input$createProject, {
    showModal(modalDialog(
      title = "Create New Project",
      size = "l",
      
      fluidRow(
        column(6,
               textInput("creatorName", "Creator Name:*", 
                         placeholder = "Your full name"),
               textInput("creatorEmail", "Email Address:*", 
                         placeholder = "your.email@example.com"),
               textInput("institution", "Institution/School:*", 
                         placeholder = "e.g., Dartmouth College")
        ),
        column(6,
               selectizeInput("expectedParticipants", "Expected Number of Participants:*",
                              choices = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100, 150, 200),
                              selected = 30,
                              options = list(create = TRUE, 
                                             placeholder = 'Select or type a number')),
               dateInput("experimentStartDate", "Experiment Start Date:*", 
                         value = Sys.Date()),
               dateInput("experimentEndDate", "Expected End Date:*", 
                         value = Sys.Date() + 7)
        )
      ),
      
      fluidRow(
        column(12,
               textInput("className", "Class/Group Name:*", 
                         placeholder = "e.g., Biology Spring 2025"),
               selectInput("schoolLevel", "School Level:*",
                           choices = list(
                             "Elementary School" = "elementary",
                             "Middle School" = "middle",
                             "High School" = "high",
                             "College" = "college",
                             "Adult (Non-College)" = "adult"
                           )),
               textAreaInput("projectDescription", "Project Description (Optional):",
                             placeholder = "Any additional information about this project...",
                             rows = 3)
        )
      ),

      fluidRow(
        column(12,
               radioButtons("questionnaireChoice", "Questionnaire:*",
                            choices = c(stats::setNames(names(builtin_questionnaires),
                                                        vapply(builtin_questionnaires, `[[`, "", "label")),
                                        "Upload a protocol file" = "upload"),
                            selected = "bio3"),
               conditionalPanel(
                 condition = "input.questionnaireChoice == 'upload'",
                 fileInput("questionnaireFile", "Protocol file (CSV):", accept = ".csv")
               ),
               # With .noWS = "after", no space comes between a link and the punctuation after it.
               p(style = "color: #666; font-size: 12px;",
                 "A protocol file has one row for each question. To start one, download ",
                 downloadLink("downloadProtocolBio3", "the BIOL 3 file", .noWS = "after"), ", ",
                 downloadLink("downloadProtocolExample", "the example"), " or ",
                 downloadLink("downloadProtocolBlank", "a blank file", .noWS = "after"),
                 ". ",
                 tags$a(href = "https://github.com/MingliangGe1998/physio-response-lab-shiny/blob/main/protocols/README.md",
                        target = "_blank", "The format of the file"),
                 " describes each column.")
        )
      ),
      
      p("* Required fields", style = "color: #666; font-size: 12px;"),
      
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirmCreate", "Create Project", class = "btn-dartmouth")
      )
    ))
  })
  
  observeEvent(input$confirmCreate, {
    # Validate required fields
    if(is.null(input$creatorName) || input$creatorName == "" ||
       is.null(input$creatorEmail) || input$creatorEmail == "" ||
       is.null(input$institution) || input$institution == "" ||
       is.null(input$className) || input$className == "" ||
       is.null(input$expectedParticipants) || input$expectedParticipants == "") {
      showNotification("Please fill in all required fields", type = "error")
      return()
    }
    
    # The number of participants can be typed, and each one gets a key
    num_participants <- suppressWarnings(as.numeric(input$expectedParticipants))
    if (length(num_participants) != 1 || is.na(num_participants) ||
        num_participants != round(num_participants) ||
        num_participants < 1 || num_participants > 1000) {
      showNotification("Give the number of participants as a whole number from 1 to 1000.",
                       type = "error")
      return()
    }
    
    # The questionnaire: one that comes with the app, or the uploaded file,
    # which is checked before the project is made.
    choice <- if (is.null(input$questionnaireChoice)) "bio3" else input$questionnaireChoice
    questionnaire_path <- if (choice == "upload") {
      input$questionnaireFile$datapath
    } else {
      builtin_questionnaires[[choice]]$path
    }
    if (is.null(questionnaire_path)) {
      showNotification("Please choose a protocol file for the questionnaire", type = "error")
      return()
    }
    questionnaire <- tryCatch(read_protocol(questionnaire_path), error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = NULL)
      NULL
    })
    if (is.null(questionnaire)) {
      return()
    }
    
    # The creator key and one submitter key for each expected participant,
    # each different from the others and from every key in use
    keys <- new_keys(num_participants + 1)
    creator_key <- keys[1]
    submitter_keys <- keys[-1]
    
    # Create project info
    school_level_labels <- list(
      "elementary" = "Elementary School",
      "middle" = "Middle School",
      "high" = "High School",
      "college" = "College",
      "adult" = "Adult (Non-College)"
    )
    
    project_info <- list(
      project_name = input$className,
      creator_name = input$creatorName,
      creator_email = input$creatorEmail,
      institution = input$institution,
      class_name = input$className,
      expected_participants = input$expectedParticipants,
      start_date = as.character(input$experimentStartDate),
      end_date = as.character(input$experimentEndDate),
      school_level = input$schoolLevel,
      school_level_display = school_level_labels[[input$schoolLevel]],
      description = input$projectDescription,
      created_timestamp = as.character(Sys.time())
    )
    
    values$currentProject <- list(
      name = input$className,
      key = creator_key,
      creator_key = creator_key,
      submitter_keys = submitter_keys,
      created = Sys.time()
    )
    
    set_records(data.frame())
    values$accessType <- "creator"
    values$continueAddingData <- TRUE  # Enter edit mode immediately
    values$questionnaire <- questionnaire
    values$upgradePlan <- NULL
    
    # Store keys for download
    values$tempKeys <- list(
      creator = creator_key,
      submitters = submitter_keys,
      project_name = input$className
    )
    
    save_project(input$className, creator_key, submitter_keys, data.frame(), project_info,
                 questionnaire_path)
    values$versionHistory <- read_version_history(creator_key)
    set_keys(read_project_keys(creator_key))
    
    removeModal()
    
    # Show success modal with submitter keys
    showModal(modalDialog(
      title = "Project Created Successfully",
      size = "l",
      h4("Your project has been created!"),
      
      div(
        div(style = "font-size: 14px; color: #666; margin-bottom: 5px;", 
            tags$strong("Creator Key (Full Access):")),
        div(class = "key-display", creator_key)
      ),
      
      div(class = "submitter-keys-display",
          h5(paste("Submitter Keys for", num_participants, "Participants:")),
          p("Each participant should use one unique key to submit their data."),
          lapply(1:length(submitter_keys), function(i) {
            div(class = "submitter-key-item",
                span(paste0("Participant ", i, ":")),
                span(style = "font-weight: bold;", submitter_keys[i])
            )
          })
      ),
      
      p(style = "margin-top: 20px;", 
        tags$strong("Important:"), 
        "Save these keys! The Creator Key provides full access. Each Submitter Key allows one participant to submit their data once."),
      
      downloadButton("downloadKeys", "Download Keys as Text File", class = "btn btn-info"),
      
      footer = actionButton("continueToWorkspace", "Continue to Data Entry", class = "btn-dartmouth"),
      easyClose = FALSE
    ))
  })
  
  # The protocol files offered as a start for a new questionnaire
  output$downloadProtocolBio3 <- downloadHandler(
    filename = function() "bio3-2025.csv",
    content = function(file) copy_file(builtin_questionnaires$bio3$path, file)
  )
  output$downloadProtocolExample <- downloadHandler(
    filename = function() "sleep-habits-2026.csv",
    content = function(file) copy_file(builtin_questionnaires$sleep$path, file)
  )
  output$downloadProtocolBlank <- downloadHandler(
    filename = function() "protocol.csv",
    content = function(file) writeLines(paste(protocol_file_columns, collapse = ","), file)
  )
  
  # The protocol file of the open project
  output$downloadProjectProtocol <- downloadHandler(
    filename = function() paste0(file_name_part(values$currentProject$name), "_protocol.csv"),
    content = function(file) {
      stored <- file.path("projects", values$currentProject$creator_key, "protocol.csv")
      copy_file(if (file.exists(stored)) stored else builtin_questionnaires$bio3$path, file)
    }
  )
  
  # Download keys handler
  output$downloadKeys <- downloadHandler(
    filename = function() {
      req(values$tempKeys)
      paste0(file_name_part(values$tempKeys$project_name), "_keys_", Sys.Date(), ".txt")
    },
    content = function(file) {
      req(values$tempKeys)
      keys_text <- paste0(
        platform_name, " - Access Keys\n",
        "===============================================\n",
        "Project: ", values$tempKeys$project_name, "\n",
        "Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n",
        "===============================================\n\n",
        "CREATOR KEY (Full Access - DO NOT SHARE):\n",
        values$tempKeys$creator, "\n\n",
        "-----------------------------------------------\n",
        "SUBMITTER KEYS (Distribute one key per participant):\n",
        "-----------------------------------------------\n",
        paste0("Participant ", 1:length(values$tempKeys$submitters), ": ", 
               values$tempKeys$submitters, collapse = "\n")
      )
      writeLines(keys_text, file)
    }
  )
  
  observeEvent(input$continueToWorkspace, {
    values$currentState <- "workspace"
    removeModal()
  })
  
  # Handle project recall by creator key or submitter key
  observeEvent(input$openRecall, {
    showModal(modalDialog(
      title = "Recall Project",
      textInput("recallKey", "Enter Project Key:", 
                placeholder = "8-character key (Creator or Submitter)"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirmRecall", "Open", class = "btn-dartmouth")
      )
    ))
  })
  
  observeEvent(input$confirmRecall, {
    req(input$recallKey)
    
    project_data <- load_project(input$recallKey)

    if (identical(project_data$access_type, "revoked")) {
      showNotification(revoked_message, type = "error", duration = NULL)
      return()
    }

    if (!is.null(project_data)) {
      values$currentProject <- list(
        name = project_data$metadata$project_name,
        key = project_data$metadata$creator_key,
        creator_key = project_data$metadata$creator_key,
        submitter_keys = project_data$metadata$submitter_keys,
        created = project_data$metadata$created_date
      )
      set_records(project_data$data)
      values$accessType <- project_data$access_type
      values$questionnaire <- project_data$questionnaire
      values$versionHistory <- read_version_history(project_data$metadata$creator_key)
      values$upgradePlan <- NULL
      set_keys(if (project_data$access_type == "creator") {
        read_project_keys(project_data$metadata$creator_key)
      })

      if (project_data$access_type == "submitter") {
        values$submitterKey <- project_data$submitter_key
        
        # Check if submitter has already submitted
        if (project_data$has_submitted) {
          showModal(modalDialog(
            title = "Data Already Submitted",
            p("You have already submitted data with this key."),
            p("You can view project statistics but cannot submit new data."),
            footer = tagList(
              modalButton("Cancel"),
              actionButton("viewOnlyMode", "Continue to View", class = "btn btn-info")
            )
          ))
          return()
        }
      }
      
      values$currentState <- "workspace"
      removeModal()
      
      # For creators, ask if they want to continue adding data
      if (project_data$access_type == "creator" && nrow(values$allRecords) > 0) {
        showModal(modalDialog(
          title = "Project Loaded",
          p(paste("Project:", project_data$metadata$project_name)),
          p(participants_text("Current participants", values$allRecords)),
          h5("Would you like to:"),
          footer = tagList(
            actionButton("continueAddingExisting", "Continue Adding Data", class = "btn btn-primary"),
            actionButton("viewDataOnly", "View Data Only", class = "btn btn-info")
          )
        ))
      } else if (project_data$access_type == "creator") {
        values$continueAddingData <- TRUE
      }
      
      showNotification("Project loaded successfully!", type = "message")
    } else {
      showNotification("Invalid project key or project not found", type = "error")
    }
  })
  
  # Handle view only mode for submitters who already submitted
  observeEvent(input$viewOnlyMode, {
    values$currentState <- "workspace"
    removeModal()
  })
  
  # Handle continue adding for existing projects
  observeEvent(input$continueAddingExisting, {
    values$continueAddingData <- TRUE
    removeModal()
  })
  
  observeEvent(input$viewDataOnly, {
    values$continueAddingData <- FALSE
    removeModal()
  })
  
  # Runs a change to the project file. If it fails, the user is told and
  # NULL is returned.
  try_save <- function(expr) {
    tryCatch(expr, error = function(e) {
      showNotification(paste("Could not save:", conditionMessage(e)), type = "error")
      NULL
    })
  }
  
  # Said when a record was entered with a version of the questionnaire that
  # the project has left since the page was opened.
  stale_message <- paste("The questionnaire of this project has moved to a new version since you",
                         "opened it, so nothing was saved. Close the project and open it again",
                         "to use the new version.")

  # Said to the holder of a submitter key that is revoked, and of one that
  # has already saved its record.
  revoked_message <- paste("This key has been revoked. The person who runs the project can",
                           "restore it.")
  used_message <- "A record has already been saved with this key, so nothing was saved."
  
  # The versions of the questionnaire, and the upgrade to a new one
  output$versionsSection <- renderUI({
    req(values$accessType == "creator", values$versionHistory)
    history <- values$versionHistory
    tagList(
      p(paste0("This project uses version ", max(history$version), " of its questionnaire. ",
               "A record entered on a page opened before an upgrade is not saved.")),
      tableOutput("versionTable"),
      fluidRow(
        column(4, selectInput("versionChoice", "Version:", choices = rev(history$version))),
        column(8, br(),
               downloadButton("downloadVersionProtocol", "Download Its Protocol File",
                              class = "btn btn-default"),
               uiOutput("removedAnswersButton", inline = TRUE))
      ),
      h4("Upgrade to a New Version"),
      p("Upload the protocol file of the new version. The app shows what the upgrade would do",
        "before anything changes: the answers to the questions that stay are carried over, a",
        "new question is empty in every record, and the answers to a removed question are kept",
        "in a file of the version being left."),
      fileInput("upgradeFile", "Protocol file of the new version (CSV):", accept = ".csv"),
      actionButton("previewUpgrade", "Check the New Version", class = "btn btn-primary"),
      uiOutput("upgradePlan")
    )
  })
  
  output$versionTable <- renderTable({
    req(values$versionHistory)
    history <- values$versionHistory
    data.frame(
      Version = history$version,
      Began = ifelse(is.na(history$began), "", format(history$began, "%Y-%m-%d %H:%M")),
      `Records Then` = history$records,
      `Questions Added` = history$added,
      `Questions Removed` = history$removed,
      check.names = FALSE
    )
  })
  
  # The file of a version, and of the answers that leaving it removed
  version_file <- function(name) {
    file.path("projects", values$currentProject$creator_key, "versions", name)
  }
  output$removedAnswersButton <- renderUI({
    req(input$versionChoice)
    if (file.exists(version_file(paste0("removed_v", input$versionChoice, ".csv")))) {
      downloadButton("downloadRemovedAnswers", "Download the Answers It Removed",
                     class = "btn btn-default")
    }
  })
  output$downloadVersionProtocol <- downloadHandler(
    filename = function() paste0(file_name_part(values$currentProject$name), "_protocol_v", input$versionChoice, ".csv"),
    content = function(file) {
      kept <- version_file(paste0("protocol_v", input$versionChoice, ".csv"))
      current <- file.path("projects", values$currentProject$creator_key, "protocol.csv")
      source <- if (file.exists(kept)) kept else if (file.exists(current)) current
                else builtin_questionnaires$bio3$path
      copy_file(source, file)
    }
  )
  output$downloadRemovedAnswers <- downloadHandler(
    filename = function() paste0(file_name_part(values$currentProject$name), "_removed_v", input$versionChoice, ".csv"),
    content = function(file) {
      # The answers of the records that are included
      answers <- read_csv_text(version_file(paste0("removed_v", input$versionChoice, ".csv")), na = "NA")
      write.csv(answers[answers$id %in% values$projectData$id, , drop = FALSE], file,
                row.names = FALSE)
    }
  )
  
  observeEvent(input$previewUpgrade, {
    req(values$accessType == "creator")
    values$upgradePlan <- NULL
    if (is.null(input$upgradeFile)) {
      showNotification("Please choose the protocol file of the new version", type = "error")
      return()
    }
    key <- values$currentProject$creator_key
    new <- tryCatch(read_protocol(input$upgradeFile$datapath), error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = NULL)
      NULL
    })
    if (is.null(new)) {
      return()
    }
    current <- read_project_questionnaire(key)
    if (identical(current, new)) {
      showNotification("This file is the version that the project uses now.", type = "warning")
      return()
    }
    values$upgradePlan <- list(
      plan = plan_upgrade(read_project_data(key), current, new),
      path = input$upgradeFile$datapath,
      version = max(values$versionHistory$version) + 1
    )
  })
  
  output$upgradePlan <- renderUI({
    req(values$upgradePlan)
    plan <- values$upgradePlan$plan
    listed <- function(x) if (length(x) == 0) "none" else paste(x, collapse = ", ")
    div(style = "margin-top: 15px;",
        h5(paste("What the upgrade to version", values$upgradePlan$version, "would do")),
        tags$ul(
          tags$li(paste("Records:", nrow(plan$data))),
          tags$li(paste("Questions kept, with their answers:", length(plan$kept))),
          tags$li(paste("Questions added, empty in every record:", listed(plan$added))),
          tags$li(paste("Questions removed, their answers kept in a file:", listed(plan$removed))),
          tags$li(paste("Answers outside the usual range of the new version:", plan$flagged))
        ),
        if (!is.null(plan$refused)) {
          div(class = "alert alert-danger",
              p("The upgrade cannot be made, because the new version refuses answers that the",
                "project holds. Change the new version or those records first."),
              p(plan$refused))
        } else {
          actionButton("confirmUpgrade", paste("Upgrade to Version", values$upgradePlan$version),
                       class = "btn btn-success")
        }
    )
  })
  
  observeEvent(input$confirmUpgrade, {
    req(values$accessType == "creator", values$upgradePlan)
    key <- values$currentProject$creator_key
    result <- try_save(upgrade_questionnaire(key, values$upgradePlan$path))
    if (is.null(result)) {
      return()
    }
    if (result$same) {
      values$upgradePlan <- NULL
      showNotification("This file is the version that the project uses now.", type = "warning")
      return()
    }
    if (!result$upgraded) {
      # The records changed since the check, and the new version refuses
      # some of them now
      values$upgradePlan$plan <- result$plan
      showNotification("The upgrade was not made. See the answers that the new version refuses.",
                       type = "error")
      return()
    }
    values$questionnaire <- read_project_questionnaire(key)
    set_records(result$data)
    values$versionHistory <- read_version_history(key)
    values$upgradePlan <- NULL
    shinyjs::reset("upgradeFile")
    showNotification(paste("The project now uses version", max(values$versionHistory$version),
                           "of its questionnaire."), type = "message")
  })
  
  # Reload the project data from disk. Every change is written when it is
  # made, so there is nothing to save; this shows what others have submitted.
  observeEvent(input$refreshProject, {
    req(values$currentProject)
    set_records(read_project_data(values$currentProject$creator_key))
    if (identical(values$accessType, "creator")) {
      set_keys(read_project_keys(values$currentProject$creator_key))
    }
    showNotification(paste("Data reloaded. Participants:", length(unique(values$projectData$id))),
                     type = "message")
  })
  
  # Handle close project
  observeEvent(input$closeProject, {
    values$currentState <- "home"
    values$currentProject <- NULL
    set_records(data.frame())
    values$pendingDelete <- NULL
    values$pendingEdit <- NULL
    values$keys <- NULL
    values$pendingLabel <- NULL
    values$uploadMethod <- NULL
    values$accessType <- NULL
    values$submitterKey <- NULL
    values$continueAddingData <- FALSE
    values$questionnaire <- protocol
    values$versionHistory <- NULL
    values$upgradePlan <- NULL
  })
  
  # Upload interface
  output$uploadInterface <- renderUI({
    # Nothing to show when no project is open (it was just closed)
    req(values$accessType)
    
    # Check if submitter has already submitted
    if (values$accessType == "submitter") {
      # %in% and not ==: records from the creator have no submitter key, and
      # a comparison with NA would select them
      # Every record: a key whose record is excluded stays used
      submitter_data <- values$allRecords[values$allRecords$submitter_key %in% values$submitterKey, ]
      if (nrow(submitter_data) > 0) {
        return(
          div(class = "upload-success",
              h4("Data Already Submitted"),
              p("You have already submitted data with this key."),
              p(paste("Your ID:", submitter_data$id[1])),
              p("Contact the project creator if you need to modify your submission.")
          )
        )
      }
    }
    
    # Show existing data for creators
    # Every record, so that the table and its Restore buttons stay when every
    # record is excluded
    if (values$accessType == "creator" && nrow(values$allRecords) > 0 && !values$continueAddingData) {
      return(
        tagList(
          div(class = "upload-success",
              h4("Data already exists in this project"),
              p(participants_text("Current participants", values$allRecords)),
              actionButton("startAddingData", "Continue Adding Data", 
                           class = "btn-dartmouth", icon = icon("plus"))
          ),
          hr(),
          h4("Uploaded Data Management"),
          p(participants_text("Total participants", values$allRecords)),
          DT::dataTableOutput("uploadedDataTable")
        )
      )
    }
    
    # Data entry mode
    if (values$continueAddingData || values$accessType == "submitter") {
      if (is.null(values$uploadMethod)) {
        # Choose upload method
        tagList(
          h3("Select Data Upload Method", style = "text-align: center; margin-bottom: 30px;"),
          fluidRow(
            column(6,
                   div(class = "selection-card",
                       icon("keyboard", class = "fa-3x", style = "color: #4a9b6f; margin-bottom: 20px;"),
                       h4("Manual Data Entry"),
                       p("Enter data directly into the application form"),
                       actionButton("selectManual", "Select Manual Entry", 
                                    class = "btn-dartmouth btn-block")
                   )
            ),
            column(6,
                   div(class = "selection-card",
                       icon("file-upload", class = "fa-3x", style = "color: #4a9b6f; margin-bottom: 20px;"),
                       h4("File Upload"),
                       p("Upload CSV or Excel file with multiple participants"),
                       if (values$accessType == "submitter") {
                         p(style = "color: red;", "Note: File upload is only available for creators")
                       } else {
                         actionButton("selectFile", "Select File Upload", 
                                      class = "btn-dartmouth btn-block")
                       }
                   )
            )
          ),
          if (values$accessType == "creator") {
            tagList(
              hr(),
              actionButton("stopAddingData", "Cancel", class = "btn btn-default")
            )
          }
        )
      } else if (values$uploadMethod == "manual") {
        # Manual entry form
        tagList(
          actionButton("backToUploadChoice", "← Change Upload Method", class = "btn btn-default"),
          hr(),
          h4("Manual Data Entry"),
          
          textInput("participantID", "Participant ID:", 
                    placeholder = "e.g., student01",
                    value = if(values$accessType == "submitter") values$submitterKey else ""),
          
          if (values$accessType == "submitter") {
            p(style = "color: #666; font-style: italic;", 
              "Your ID has been auto-filled with your submitter key")
          },
          
          record_form(values$questionnaire),

          br(),
          actionButton("saveManualData", "Save Data", 
                       icon = icon("save"),
                       class = "btn-dartmouth btn-lg btn-block")
        )
      } else if (values$uploadMethod == "file") {
        # File upload form
        tagList(
          actionButton("backToUploadChoice", "← Change Upload Method", class = "btn btn-default"),
          hr(),
          h4("File Upload"),
          
          fileInput("uploadFile", "Choose File:",
                    accept = c(".csv", ".xlsx", ".xls")),
          
          downloadButton("downloadTemplate", "Download Template", 
                         class = "btn-dartmouth"),
          
          uiOutput("uploadStatus")
        )
      }
    }
  })
  
  # Handle start adding data
  observeEvent(input$startAddingData, {
    values$continueAddingData <- TRUE
    values$uploadMethod <- NULL
  })
  
  # Handle stop adding data
  observeEvent(input$stopAddingData, {
    values$continueAddingData <- FALSE
    values$uploadMethod <- NULL
  })
  
  # Upload method selection
  observeEvent(input$selectManual, {
    values$uploadMethod <- "manual"
  })
  
  observeEvent(input$selectFile, {
    if (values$accessType != "submitter") {
      values$uploadMethod <- "file"
    }
  })
  
  observeEvent(input$backToUploadChoice, {
    values$uploadMethod <- NULL
  })
  
  # Calculate and display BPM
  lapply(section_prefixes, function(prefix) {
    output[[paste0(prefix, "_bpm_display")]] <- renderUI({
      pulse_count <- input[[paste0(prefix, "_hr30_input")]]
      if(!is.null(pulse_count) && !is.na(pulse_count) && pulse_count > 0) {
        bpm <- pulse_count * 2
        tags$p(
          style = "color: #00693e; font-weight: bold;",
          sprintf("Calculated heart rate: %d BPM", bpm)
        )
      }
    })
  })
  
  # Save manual data
  observeEvent(input$saveManualData, {
    if(is.null(input$participantID) || trimws(input$participantID) == "") {
      showNotification("Please enter participant ID", type = "error")
      return()
    }
    
    questionnaire <- values$questionnaire
    new_row <- cbind(
      data.frame(
        row_id = NA_real_,  # given when the record is added to the project file
        id = trimws(input$participantID),
        timestamp = Sys.time(),
        submitter_key = if(values$accessType == "submitter") values$submitterKey else NA,
        stringsAsFactors = FALSE
      ),
      form_answers(input, questionnaire)
    )

    refused <- refused_message(new_row, upload = FALSE, questionnaire = questionnaire)
    if (!is.null(refused)) {
      showNotification(refused, type = "error")
      return()
    }
    
    # Add the record to the project file. The duplicate check is made there,
    # against the records on disk.
    result <- try_save(add_records(values$currentProject$creator_key, new_row, questionnaire))
    if (is.null(result)) {
      return()
    }
    set_records(result$data)
    if (result$stale) {
      showNotification(stale_message, type = "error", duration = NULL)
      return()
    }
    if (!is.null(result$key_problem)) {
      showNotification(if (result$key_problem == "revoked") revoked_message else used_message,
                       type = "error", duration = NULL)
      return()
    }
    if (!result$added) {
      showNotification("This ID already exists in the project!", type = "error")
      return()
    }
    
    if (values$accessType == "submitter") {
      showNotification("Data submitted successfully!", type = "message")
      values$continueAddingData <- FALSE
      values$uploadMethod <- NULL
    } else {
      # For creators, just show success notification and clear form
      showNotification(paste("Data saved for participant", input$participantID), type = "message")
      
      # Clear inputs for next entry
      updateTextInput(session, "participantID", value = "")
      if (!is_bio3(questionnaire)) {
        clear_questionnaire_form(session, questionnaire)
      } else for(prefix in section_prefixes) {
        updateNumericInput(session, paste0(prefix, "_hr30_input"), value = NA)
        if(prefix == "cognitive") {
          updateNumericInput(session, "cognitive_gamescore_input", value = NA)
        }
        for(measure in names(affect_measures)) {
          updateSliderInput(session, paste0(prefix, "_", measure, "_input"), value = 5)
        }
      }
    }
  })
  
  # Uploaded data table: every record, the excluded ones too
  records_table <- reactive({
    if(nrow(values$allRecords) == 0) {
      return(data.frame(Message = "No data uploaded yet"))
    }

    uploaded_data_table(values$allRecords, values$accessType == "creator")
  })
  output$uploadedDataTable <- DT::renderDataTable(records_table())

  # Exclude a record, or restore one
  change_status <- function(row_id, status) {
    req(values$accessType == "creator")
    result <- try_save(set_record_status(values$currentProject$creator_key, row_id, status))
    if (is.null(result)) {
      return()
    }
    set_records(result$data)
    if (result$done) {
      showNotification(paste("Record", row_id, if (status == "excluded") "excluded" else "restored"),
                       type = "message")
    }
  }
  observeEvent(input$excludeRow, change_status(input$excludeRow, "excluded"))
  observeEvent(input$restoreRow, change_status(input$restoreRow, "included"))

  # Delete an excluded record for good, once its ID is typed in a dialog
  observeEvent(input$deleteRow, {
    req(values$accessType == "creator")
    record <- values$allRecords[values$allRecords$row_id %in% input$deleteRow, , drop = FALSE]
    if (nrow(record) != 1) {
      return()
    }
    if (record$Status != "excluded") {
      showNotification("Only an excluded record can be deleted for good. Exclude it first.",
                       type = "warning")
      return()
    }
    values$pendingDelete <- record$row_id
    # The number of the key the record was entered with, if it has one
    key_number <- if (!is.null(values$keys)) match(record$submitter_key, values$keys$key) else NA
    showModal(modalDialog(
      title = paste("Delete Record", record$row_id, "for Good"),
      p("Record ", record$row_id, " has the participant ID ",
        tags$strong(record$id, .noWS = "after"), "."),
      p("Deleting it removes its answers from the project, from the files of earlier versions",
        "and from the log, which keeps only that a record was deleted. It cannot be undone."),
      p("After the deletion the ID can be entered again."),
      if (!is.na(key_number)) {
        p("The record was entered with key ", tags$strong(key_number, .noWS = "after"),
          ". After the deletion that key has no label and reads as unused, so its participant",
          "could submit again. To prevent that, revoke key ", tags$strong(key_number),
          " under Submitter Keys, before the deletion or after it.")
      },
      textInput("deleteConfirmId", "Type the participant ID of this record to confirm:"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirmDelete", "Delete for Good", class = "btn btn-danger")
      )
    ))
  })

  observeEvent(input$confirmDelete, {
    req(values$accessType == "creator", values$pendingDelete)
    result <- try_save(delete_for_good(values$currentProject$creator_key, values$pendingDelete,
                                       input$deleteConfirmId))
    if (is.null(result)) {
      return()
    }
    set_records(result$data)
    set_keys(read_project_keys(values$currentProject$creator_key))
    if (!result$deleted) {
      showNotification(switch(result$reason,
                              id = "The ID typed is not the ID of this record. Nothing was deleted.",
                              included = "The record is no longer excluded. Nothing was deleted.",
                              gone = "The record is no longer in the project."),
                       type = "error")
      if (result$reason == "id") {
        return()
      }
    } else {
      showNotification("The record was deleted for good.", type = "message")
    }
    values$pendingDelete <- NULL
    removeModal()
  })

  # Edit an included record in a dialog with the project's form, filled with
  # its answers. The names of the dialog's inputs start with "edit_", so they
  # are not those of the entry form.
  observeEvent(input$editRow, {
    req(values$accessType == "creator")
    record <- values$allRecords[values$allRecords$row_id %in% input$editRow, , drop = FALSE]
    if (nrow(record) != 1) {
      return()
    }
    if (record$Status == "excluded") {
      showNotification("Restore the record before you edit it.", type = "warning")
      return()
    }
    values$pendingEdit <- list(row_id = record$row_id, questionnaire = values$questionnaire)
    showModal(modalDialog(
      title = paste("Edit Record", record$row_id),
      p("Participant ID: ", tags$strong(record$id, .noWS = "after"),
        ". The ID is not edited: to change it,",
        "exclude the record and enter it again."),
      record_form(values$questionnaire, prefix = "edit_", record = record),
      size = "l",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("saveEdit", "Save Changes", class = "btn-dartmouth")
      )
    ))
  })

  observeEvent(input$saveEdit, {
    req(values$accessType == "creator", values$pendingEdit)
    edit <- values$pendingEdit
    answers <- form_answers(input, edit$questionnaire, prefix = "edit_")
    refused <- refused_message(answers, upload = FALSE, questionnaire = edit$questionnaire)
    if (!is.null(refused)) {
      showNotification(refused, type = "error")
      return()
    }
    result <- try_save(edit_record(values$currentProject$creator_key, edit$row_id, answers,
                                   edit$questionnaire))
    if (is.null(result)) {
      return()
    }
    set_records(result$data)
    values$pendingEdit <- NULL
    removeModal()
    if (result$stale) {
      showNotification(stale_message, type = "error", duration = NULL)
    } else if (!is.null(result$reason)) {
      showNotification(if (result$reason == "excluded") {
        "The record was excluded after the dialog opened. Nothing was saved."
      } else {
        "The record is no longer in the project. Nothing was saved."
      }, type = "error")
    } else if (length(result$changed) == 0) {
      showNotification("No answer was changed.", type = "message")
    } else {
      showNotification(paste("Saved. Questions changed:", paste(result$changed, collapse = ", ")),
                       type = "message")
    }
  })

  # The submitter keys of the project, for its creator, with the status of
  # each worked out from every record
  keys_with_status <- reactive({
    req(values$accessType == "creator", values$keys)
    key_table(values$keys, values$allRecords)
  })

  output$keysSection <- renderUI({
    req(values$accessType == "creator", values$keys)
    tagList(
      p(key_counts_text(keys_with_status())),
      p("Each participant gets one key, and a key saves one record. A revoked key opens",
        "nothing and can be restored. A label notes who received a key. It can hold a name,",
        "so it is shown here and on the key sheet and nowhere else."),
      DT::dataTableOutput("keysTable"),
      div(style = "margin-top: 15px;",
          numericInput("newKeyCount", "Number of new keys (1 to 200):", value = 1, min = 1,
                       max = 200, step = 1, width = "250px"),
          actionButton("addKeys", "Add Keys", class = "btn-dartmouth", icon = icon("plus")),
          downloadButton("downloadKeySheet", "Download the Key Sheet (CSV)",
                         class = "btn btn-default")
      )
    )
  })

  keys_widget <- reactive(submitter_keys_table(keys_with_status()))
  output$keysTable <- DT::renderDataTable(keys_widget())

  output$downloadKeySheet <- downloadHandler(
    filename = function() paste0(file_name_part(values$currentProject$name), "_keys_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(key_sheet(values$keys, values$allRecords), file, row.names = FALSE)
    }
  )

  # Revoke a key, or restore one
  change_key <- function(number, revoked) {
    req(values$accessType == "creator")
    result <- try_save(set_key_revoked(values$currentProject$creator_key, number, revoked))
    if (is.null(result)) {
      return()
    }
    set_keys(result$keys)
    if (result$done) {
      showNotification(paste("Key", number, if (revoked) "revoked" else "restored"),
                       type = "message")
    }
  }
  observeEvent(input$revokeKey, change_key(input$revokeKey, TRUE))
  observeEvent(input$restoreKey, change_key(input$restoreKey, FALSE))

  # Give a key a label, change it or empty it, in a dialog
  observeEvent(input$labelKey, {
    req(values$accessType == "creator", values$keys)
    key <- values$keys[values$keys$number %in% input$labelKey, , drop = FALSE]
    if (nrow(key) != 1) {
      return()
    }
    values$pendingLabel <- key$number
    showModal(modalDialog(
      title = paste("Label of Key", key$number),
      p("A label notes who received the key ", tags$strong(key$key, .noWS = "after"), ".",
        "Leave it empty to remove the label."),
      textInput("keyLabelText", paste0("Label (up to ", key_label_limit, " characters):"),
                value = key$label),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("saveKeyLabel", "Save Label", class = "btn-dartmouth")
      )
    ))
  })

  observeEvent(input$saveKeyLabel, {
    req(values$accessType == "creator", values$pendingLabel)
    result <- try_save(set_key_label(values$currentProject$creator_key, values$pendingLabel,
                                     input$keyLabelText))
    if (is.null(result)) {
      return()
    }
    set_keys(result$keys)
    if (!is.null(result$problem)) {
      showNotification(paste0("A label has at most ", key_label_limit,
                              " characters, on one line. Nothing was saved."), type = "error")
      return()
    }
    values$pendingLabel <- NULL
    removeModal()
    if (result$done) {
      showNotification("Label saved.", type = "message")
    }
  })

  # Add keys at the end of the list
  observeEvent(input$addKeys, {
    req(values$accessType == "creator")
    n <- suppressWarnings(as.numeric(input$newKeyCount))
    if (length(n) != 1 || is.na(n) || n != round(n) || n < 1 || n > 200) {
      showNotification("Give a whole number of new keys, from 1 to 200.", type = "error")
      return()
    }
    keys <- try_save(add_project_keys(values$currentProject$creator_key, n))
    if (is.null(keys)) {
      return()
    }
    set_keys(keys)
    showNotification(paste(n, if (n == 1) "key added." else "keys added."), type = "message")
  })

  # The log of the project's changes, for its creator, shown again after
  # every change
  output$logSection <- renderUI({
    req(values$accessType == "creator", values$currentProject)
    metadata <- readRDS(file.path("projects", values$currentProject$creator_key, "metadata.rds"))
    tagList(
      if (!isTRUE(metadata$log_since_creation)) {
        p("This project was made before version 2.1 of the app, so its log begins with the",
          "first change made since.")
      },
      p("Each change to the records adds a row: the time, the action, the record's number,",
        "and for an edit the question, its old answer and its new one. Each change to the",
        "submitter keys adds a row with the number of the key. The log holds no participant",
        "ID, no key, no label of a key, no answer to a question marked as an identifier, and",
        "no answer of a record deleted for good."),
      DT::dataTableOutput("logTable"),
      downloadButton("downloadLog", "Download the Log (CSV)", class = "btn btn-default")
    )
  })

  output$logTable <- DT::renderDataTable({
    req(values$currentProject)
    values$allRecords
    values$keys
    project_log_table(read_project_log(values$currentProject$creator_key))
  })

  output$downloadLog <- downloadHandler(
    filename = function() paste0(file_name_part(values$currentProject$name), "_log_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(read_project_log(values$currentProject$creator_key), file, row.names = FALSE,
                na = "")
    }
  )

  # Handle file upload
  observeEvent(input$uploadFile, {
    req(input$uploadFile)
    
    if (values$accessType == "submitter") {
      showNotification("File upload is only available for creators", type = "error")
      return()
    }
    
    tryCatch({
      ext <- tools::file_ext(input$uploadFile$datapath)
      
      # Read as text, so that a code such as 01 stays as it was written
      if(ext == "csv") {
        df <- read_csv_text(input$uploadFile$datapath, na = "NA")
      } else if(ext %in% c("xlsx", "xls")) {
        df <- read_excel_text(input$uploadFile$datapath)
      } else {
        stop("Unsupported file format")
      }
      
      # Clean column names (netid becomes id)
      names(df) <- clean_column_names(names(df), values$questionnaire)
      columns <- compare_columns(names(df), values$questionnaire)
      if (!is.null(columns$refused)) {
        showNotification(columns$refused, type = "error")
        return()
      }
      df <- empty_missing_cells(df, values$questionnaire)
      
      # Detect and remove header rows
      header_rows <- detect_header_rows(df, values$questionnaire)
      if (length(header_rows) > 0) {
        df <- df[-header_rows, ]
      }
      
      # Remove empty rows
      empty_rows <- which(apply(df, 1, function(x) all(is.na(x) | trimws(x) == "")))
      if (length(empty_rows) > 0) {
        df <- df[-empty_rows, ]
      }
      if (nrow(df) == 0) {
        stop("the file holds no record")
      }
      
      # Validate data
      validation_report <- validate_uploaded_data(df)
      
      if(validation_report$has_errors) {
        showNotification("Data validation failed. Please check your file format.", type = "error")
        return()
      }
      
      # Checked as the file gives them, before a number is stored as one
      refused <- refused_message(df, upload = TRUE, questionnaire = values$questionnaire)
      if (!is.null(refused)) {
        showNotification(refused, type = "error")
        return()
      }
      
      # Keep the ID and the columns of the questionnaire
      df <- keep_protocol_columns(df, values$questionnaire)
      
      # Add metadata
      df$timestamp <- Sys.time()
      df$submitter_key <- NA
      
      # Add the records to the project file. The IDs are checked there,
      # against the records on disk and among the rows of the file.
      result <- add_records(values$currentProject$creator_key, df, values$questionnaire,
                            action = "upload")
      set_records(result$data)
      if (result$stale) {
        showNotification(stale_message, type = "error", duration = NULL)
        return()
      }
      if (!result$added) {
        showNotification(upload_id_message(result), type = "error")
        return()
      }
      
      showNotification(paste("Successfully uploaded", nrow(df),
                             if (nrow(df) == 1) "record." else "records."), type = "message")
      if (!is.null(columns$note)) {
        showNotification(columns$note, type = "warning", duration = NULL)
      }
      
      # Reset file input
      shinyjs::reset("uploadFile")
      
    }, error = function(e) {
      showNotification(paste("Upload failed:", e$message), type = "error")
    })
  })
  
  # Handle upload more
  observeEvent(input$uploadMore, {
    removeModal()
    values$uploadMethod <- NULL
  })
  
  # Handle finish uploading
  observeEvent(input$finishUploading, {
    removeModal()
    values$continueAddingData <- FALSE
    values$uploadMethod <- NULL
  })
  
  # Download template
  output$downloadTemplate <- downloadHandler(
    filename = function() {
      paste("data_template_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      template <- data.frame(
        id = c("example1", "example2", "example3")
      )
      
      # Any other questionnaire: its columns, to be filled in
      if (!is_bio3(values$questionnaire)) {
        for (element in values$questionnaire$element) {
          template[[element]] <- NA
        }
        write.csv(template, file, row.names = FALSE, na = "")
        return(invisible())
      }
      
      for(prefix in section_prefixes) {
        template[[paste0(prefix, "_hr30")]] <- c(35, 38, 33)
        
        for(measure in names(affect_measures)) {
          template[[paste0(prefix, "_", measure)]] <- c(5, 6, 4)
        }
      }
      
      template$cognitive_gamescore <- c(65, 72, 78)
      
      write.csv(template, file, row.names = FALSE)
    }
  )
  
  # Limited data preview for submitters
  output$limitedDataPreview <- renderUI({
    if(nrow(values$projectData) == 0) {
      return(p("No data in project yet."))
    }
    
    tagList(
      h4("Project Statistics"),
      p(paste("Total participants:", length(unique(values$projectData$id)))),
      p(paste("Total records:", nrow(values$projectData))),
      p(paste("Last update:", format(max(values$projectData$timestamp), "%Y-%m-%d %H:%M")))
    )
  })
  
  # Full data preview for creators
  output$dataPreview <- renderUI({
    if(nrow(values$projectData) == 0) {
      return(p(no_records_text("No data to preview yet. Please upload data first.")))
    }
    
    if (!is_bio3(values$questionnaire)) {
      return(tagList(
        h4("Data Completion Overview"),
        uiOutput("completionOverview"),
        h4("Records"),
        DT::dataTableOutput("recordsPreview") %>% withSpinner()
      ))
    }
    
    tagList(
      h4("Data Completion Overview"),
      uiOutput("completionOverview"),
      
      h4("Heart Rate Data (BPM)"),
      DT::dataTableOutput("heartRatePreview") %>% withSpinner(),
      br(),
      h4("Self-Report Affect Measures"),
      DT::dataTableOutput("affectPreview") %>% withSpinner(),
      br(),
      h4("Statistical Summary"),
      verbatimTextOutput("statSummary")
    )
  })
  
  # Completion overview
  output$completionOverview <- renderUI({
    if(nrow(values$projectData) == 0) return(NULL)
    
    data <- values$projectData
    total_participants <- nrow(data)
    
    if (!is_bio3(values$questionnaire)) {
      complete <- sum(complete.cases(data[intersect(values$questionnaire$element, names(data))]))
      return(div(class = "completion-grid",
                 div(class = "completion-card",
                     div(class = "completion-percentage",
                         paste0(round(complete / total_participants * 100, 1), "%")),
                     div(class = "completion-label", "Records with Every Answer")
                 ),
                 div(class = "completion-card",
                     div(class = "completion-percentage", total_participants),
                     div(class = "completion-label", "Total Participants")
                 )
      ))
    }
    
    # Calculate completion for heart rate
    hr_complete <- sum(complete.cases(data[paste0(section_prefixes, "_hr30")]))
    hr_percentage <- round((hr_complete / total_participants) * 100, 1)
    
    # Calculate completion for affect measures
    affect_cols <- c()
    for(prefix in section_prefixes) {
      for(measure in names(affect_measures)) {
        affect_cols <- c(affect_cols, paste0(prefix, "_", measure))
      }
    }
    affect_complete <- sum(complete.cases(data[affect_cols]))
    affect_percentage <- round((affect_complete / total_participants) * 100, 1)
    
    div(class = "completion-grid",
        div(class = "completion-card",
            div(class = "completion-percentage", paste0(hr_percentage, "%")),
            div(class = "completion-label", "Heart Rate Complete")
        ),
        div(class = "completion-card",
            div(class = "completion-percentage", paste0(affect_percentage, "%")),
            div(class = "completion-label", "Affect Measures Complete")
        ),
        div(class = "completion-card",
            div(class = "completion-percentage", total_participants),
            div(class = "completion-label", "Total Participants")
        )
    )
  })
  
  # The records of any other questionnaire, one column for each element.
  # Every cell is escaped, so a text answer is shown as it was typed.
  output$recordsPreview <- DT::renderDataTable({
    if(nrow(values$projectData) == 0) return(NULL)
    records <- values$projectData %>%
      select(id, any_of(values$questionnaire$element))
    datatable(records, options = list(scrollX = TRUE), escape = TRUE)
  })
  
  # The summary of any other questionnaire: a table for its numbers, one for
  # its choices and one for its text questions.
  output$questionnaireSummary <- renderUI({
    req(values$accessType == "creator")
    if (nrow(values$projectData) == 0) {
      return(p(no_records_text("No data to summarize yet. Please upload data first.")))
    }
    questionnaire <- values$questionnaire
    has <- function(types) any(questionnaire$field_type %in% types)
    tagList(
      p(paste("Participants:", length(unique(values$projectData$id)))),
      if (has(c("integer", "number"))) tagList(h4("Numbers"), tableOutput("numberSummary")),
      if (has("choice")) tagList(h4("Choices"), tableOutput("choiceSummary")),
      if (has("text")) tagList(h4("Text answers"), tableOutput("textSummary"))
    )
  })
  
  output$numberSummary <- renderTable(number_summary(values$projectData, values$questionnaire),
                                      na = "")
  output$choiceSummary <- renderTable(choice_summary(values$projectData, values$questionnaire),
                                      na = "")
  output$textSummary <- renderTable(text_summary(values$projectData, values$questionnaire))
  
  # The charts of any other questionnaire: one for every number and every
  # choice that is not marked as an identifier, in a part for each section of
  # the form, and after them the questions that get no chart. A part opens
  # and closes at a click on its heading, and the page draws a chart only
  # while its part is open.
  output$chartsSection <- renderUI({
    req(values$accessType == "creator")
    if (nrow(values$projectData) == 0) {
      return(p(no_records_text("No data to chart yet. Please upload data first.")))
    }
    questionnaire <- values$questionnaire
    charted <- charted_questions(questionnaire)
    sections <- unique(charted$section)
    open <- parts_open_at_start(vapply(sections, function(section) sum(charted$section == section), 0L))
    tagList(
      if (nrow(charted) == 0) p("No question of this questionnaire gets a chart."),
      lapply(seq_along(sections), function(k) {
        rows <- charted[charted$section == sections[k], , drop = FALSE]
        part <- paste0("chartPart_", k)
        div(class = "chart-part",
            h4(tags$a(class = if (open[k]) "chart-part-title" else "chart-part-title collapsed",
                      `data-toggle` = "collapse", href = paste0("#", part),
                      `aria-expanded` = if (open[k]) "true" else "false",
                      if (sections[k] != "") sections[k] else "Questions",
                      tags$small(class = "chart-part-count",
                                 paste0(nrow(rows), if (nrow(rows) == 1) " question" else " questions")),
                      tags$small(class = "chart-part-show", "Show"),
                      tags$small(class = "chart-part-hide", "Hide"))),
            div(id = part, class = if (open[k]) "collapse in" else "collapse",
                div(class = "chart-grid", lapply(seq_len(nrow(rows)), function(i) {
                  chart <- question_chart(values$projectData, rows[i, , drop = FALSE])
                  div(class = "chart-box",
                      h5(rows$label[i]),
                      if (chart$answered == 0) {
                        p("No answers yet")
                      } else {
                        plotlyOutput(paste0("questionChart_", rows$element[i]),
                                     height = paste0(chart_height(chart), "px"))
                      },
                      p(class = "chart-note", chart_note(chart)))
                }))))
      }),
      if (nrow(questionnaire) > nrow(charted)) tagList(
        h4("Questions without a chart"),
        tableOutput("unchartedQuestions")
      )
    )
  })

  output$unchartedQuestions <- renderTable(uncharted_questions(values$questionnaire))

  # One chart for each question of the open questionnaire that gets one. They
  # are set again when the questionnaire changes, as after an upgrade.
  observe({
    questionnaire <- values$questionnaire
    req(is.data.frame(questionnaire), !is_bio3(questionnaire))
    charted <- charted_questions(questionnaire)
    lapply(seq_len(nrow(charted)), function(i) {
      row <- charted[i, , drop = FALSE]
      output[[paste0("questionChart_", row$element)]] <- renderPlotly({
        req(values$accessType == "creator")
        draw_question_chart(question_chart(values$projectData, row), row)
      })
    })
  })
  
  # Heart rate preview
  output$heartRatePreview <- DT::renderDataTable({
    if(nrow(values$projectData) == 0) return(NULL)
    
    hr_data <- values$projectData %>%
      select(id, all_of(paste0(section_prefixes, "_hr30")))
    
    hr_cols <- paste0(section_prefixes, "_hr30")
    hr_data[hr_cols] <- hr_data[hr_cols] * 2  # Convert to BPM
    
    names(hr_data) <- c("Participant", paste0(experiment_sections, " (BPM)"))
    
    datatable(hr_data, options = list(scrollX = TRUE))
  })
  
  # Affect preview
  output$affectPreview <- DT::renderDataTable({
    if(nrow(values$projectData) == 0) return(NULL)
    
    affect_data <- values$projectData %>%
      select(id, matches("_(stress|neck|chest|sweat|breath|mouth)$")) %>%
      pivot_longer(cols = -id,
                   names_to = c("section", "measure"),
                   names_pattern = "(.*)_(.*)",
                   values_to = "value") %>%
      mutate(
        section = factor(section, levels = section_prefixes,
                         labels = experiment_sections),
        measure = factor(measure, levels = names(affect_measures),
                         labels = affect_measures)
      ) %>%
      pivot_wider(names_from = section, values_from = value)
    
    datatable(affect_data, options = list(scrollX = TRUE))
  })
  
  # Statistical summary
  output$statSummary <- renderPrint({
    if(nrow(values$projectData) == 0) {
      cat("No data available for analysis")
      return()
    }
    
    data <- values$projectData
    
    cat("=== Statistical Summary ===\n\n")
    cat("Project:", values$currentProject$name, "\n")
    cat("Total Participants:", length(unique(data$id)), "\n\n")
    
    cat("Heart Rate Summary (BPM):\n")
    cat("Section                      n    Mean    SD      Min     Max\n")
    cat("------------------------------------------------------------\n")
    
    for(i in 1:length(experiment_sections)) {
      hr_data <- data[[paste0(section_prefixes[i], "_hr30")]] * 2
      hr_data <- hr_data[!is.na(hr_data)]
      
      if(length(hr_data) > 0) {
        cat(sprintf("%-25s %4d  %6.1f  %6.1f  %6.0f  %6.0f\n",
                    experiment_sections[i],
                    length(hr_data),
                    mean(hr_data),
                    sd(hr_data),
                    min(hr_data),
                    max(hr_data)))
      } else {
        cat(sprintf("%-25s    0     N/A     N/A     N/A     N/A\n", experiment_sections[i]))
      }
    }
  })
  
  # Data Analysis: only for creators
  output$dataAnalysis <- renderUI({
    # Nothing to show when no project is open (it was just closed)
    req(values$accessType)
    
    if(values$accessType != "creator") {
      return(p("Analysis features are only available for project creators."))
    }
    
    if(nrow(values$projectData) == 0) {
      return(p(no_records_text("No data to analyze yet. Please upload data first.")))
    }
    
    tagList(
      tabsetPanel(
        tabPanel("Heart Rate Analysis",
                 plotlyOutput("heartRatePlot", height = "500px") %>% withSpinner(),
                 br(),
                 h4("Statistical Tests"),
                 tableOutput("heartRateStats")
        ),
        
        tabPanel("Affect Measures Analysis",
                 selectInput("affectMeasure", "Select Measure:",
                             choices = names(affect_measures),
                             selected = "stress"),
                 plotlyOutput("affectPlot", height = "500px") %>% withSpinner()
        )
      )
    )
  })
  
  # Heart rate plot
  output$heartRatePlot <- renderPlotly({
    if(nrow(values$projectData) == 0) return(NULL)
    
    hr_data <- values$projectData %>%
      select(id, all_of(paste0(section_prefixes, "_hr30"))) %>%
      mutate(across(all_of(paste0(section_prefixes, "_hr30")), ~. * 2)) %>%
      pivot_longer(cols = -id,
                   names_to = "section",
                   values_to = "bpm") %>%
      mutate(section = factor(section,
                              levels = paste0(section_prefixes, "_hr30"),
                              labels = experiment_sections))
    
    plot_ly(hr_data, x = ~section, y = ~bpm, type = "box",
            marker = list(color = "#00693e")) %>%
      layout(title = "Heart Rate Distribution Across Sections",
             xaxis = list(title = ""),
             yaxis = list(title = "Heart Rate (BPM)"),
             showlegend = FALSE)
  })
  
  # Heart rate statistics
  output$heartRateStats <- renderTable({
    if(nrow(values$projectData) < 3) {
      return(data.frame(Message = "Need at least 3 participants for statistical tests"))
    }
    
    data <- values$projectData
    baseline_hr <- data$baseline_hr30 * 2
    
    results <- data.frame(
      Section = experiment_sections[experiment_sections != "Baseline"],
      `Mean Difference (BPM)` = numeric(6),
      `P-value` = character(6),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    
    idx <- 1
    for(i in 1:length(section_prefixes)) {
      if(experiment_sections[i] != "Baseline") {
        section_hr <- data[[paste0(section_prefixes[i], "_hr30")]] * 2
        
        if(sum(!is.na(baseline_hr) & !is.na(section_hr)) >= 3) {
          diff <- mean(section_hr - baseline_hr, na.rm = TRUE)
          test <- wilcox.test(baseline_hr, section_hr, paired = TRUE, exact = FALSE)
          
          results$`Mean Difference (BPM)`[idx] <- round(diff, 1)
          results$`P-value`[idx] <- ifelse(test$p.value < 0.001, "< 0.001", 
                                           sprintf("%.3f", test$p.value))
        } else {
          results$`Mean Difference (BPM)`[idx] <- NA
          results$`P-value`[idx] <- "N/A"
        }
        idx <- idx + 1
      }
    }
    
    results
  }, striped = TRUE, hover = TRUE)
  
  # Affect plot
  output$affectPlot <- renderPlotly({
    req(input$affectMeasure)
    if(nrow(values$projectData) == 0) return(NULL)
    
    affect_data <- values$projectData %>%
      select(id, all_of(paste0(section_prefixes, "_", input$affectMeasure))) %>%
      pivot_longer(cols = -id,
                   names_to = "section",
                   values_to = "rating") %>%
      mutate(section = factor(section,
                              levels = paste0(section_prefixes, "_", input$affectMeasure),
                              labels = experiment_sections))
    
    plot_ly(affect_data, x = ~section, y = ~rating, type = "box",
            marker = list(color = "#4a9b6f")) %>%
      layout(title = paste("Distribution of", affect_measures[input$affectMeasure]),
             xaxis = list(title = ""),
             yaxis = list(title = "Rating (1-10)", range = c(0, 11)),
             showlegend = FALSE)
  })
  
  # Report Generation: only for creators
  output$reportGeneration <- renderUI({
    # Nothing to show when no project is open (it was just closed)
    req(values$accessType)
    
    if(values$accessType != "creator") {
      return(p("Report generation is only available for project creators."))
    }
    
    if(nrow(values$projectData) == 0) {
      return(p("No data available for report generation."))
    }
    
    tagList(
      fluidRow(
        column(6,
               h4("Generate Individual Reports"),
               selectInput("reportParticipant", "Select Participant:",
                           choices = unique(values$projectData$id)),
               br(),
               actionButton("generateReport", "Generate Report",
                            class = "btn-dartmouth"),
               br(), br(),
               conditionalPanel(
                 condition = "input.generateReport > 0",
                 downloadButton("downloadReport", "Download Report",
                                class = "btn btn-primary")
               )
        ),
        column(6,
               h4("Export Complete Dataset"),
               p("Download the complete dataset with all variables"),
               downloadButton("downloadAllData", "Download Complete Data (CSV)",
                              class = "btn btn-success btn-lg"),
               br(), br(),
               downloadButton("downloadDeidentifiedData", "Download Without Identifiers (CSV)",
                              class = "btn btn-success btn-lg"),
               p(style = "margin-top: 10px;", deidentified_note(values$questionnaire))
        )
      )
    )
  })
  
  # Generate report
  observeEvent(input$generateReport, {
    req(input$reportParticipant)
    showNotification("Report generated successfully!", type = "message")
  })
  
  # Download report
  output$downloadReport <- downloadHandler(
    filename = function() {
      safe_id <- gsub("[^A-Za-z0-9_-]", "_", input$reportParticipant)
      paste0(safe_id, "_PhysiologyReport_", Sys.Date(), ".html")
    },
    content = function(file) {
      # Built from the included records when it is downloaded, so a record
      # excluded after Generate Report was pressed is not reported
      data <- values$projectData
      participant_data <- if (nrow(data) > 0) {
        data %>% filter(id == input$reportParticipant) %>% slice(1)
      } else {
        data
      }

      # Generate HTML report
      html_content <- if (nrow(participant_data) == 0) {
        not_included_report
      } else {
        generate_html_report(participant_data, values$projectData, input$reportParticipant)
      }
      # useBytes keeps the text as UTF-8, which is what the report declares
      writeLines(html_content, file, useBytes = TRUE)
    }
  )
  
  # Download all data
  output$downloadAllData <- downloadHandler(
    filename = function() {
      paste0(file_name_part(values$currentProject$name), "_complete_dataset_", Sys.Date(), ".csv")
    },
    content = function(file) {
      # Export complete dataset
      complete_data <- values$projectData %>%
        select(-any_of(c("row_id", "submitter_key", "Status")))
      
      write.csv(complete_data, file, row.names = FALSE)
    }
  )
  
  # Download the data without what can identify a person
  output$downloadDeidentifiedData <- downloadHandler(
    filename = function() {
      paste0(file_name_part(values$currentProject$name), "_without_identifiers_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(deidentified_data(values$projectData, values$questionnaire), file, row.names = FALSE)
    }
  )
}

# Function to generate HTML report
generate_html_report <- function(individual_data, class_data, participant_id) {
  
  # The ID is typed by the participant and goes into HTML below.
  participant_id <- htmltools::htmlEscape(participant_id)
  
  n_participants <- length(unique(class_data$id))
  
  # Calculate heart rate data
  hr_individual <- individual_data %>%
    select(all_of(paste0(section_prefixes, "_hr30"))) %>%
    mutate_all(~. * 2) %>%
    as.numeric()
  
  hr_class_mean <- class_data %>%
    select(all_of(paste0(section_prefixes, "_hr30"))) %>%
    mutate_all(~. * 2) %>%
    summarise_all(~mean(., na.rm = TRUE)) %>%
    as.numeric()
  
  hr_class_sd <- class_data %>%
    select(all_of(paste0(section_prefixes, "_hr30"))) %>%
    mutate_all(~. * 2) %>%
    summarise_all(~sd(., na.rm = TRUE)) %>%
    as.numeric()
  
  # HTML template
  html_content <- paste0('
<!DOCTYPE html>
<html>
<head>
  <meta charset="utf-8">
  <title>Physiological Response Analysis Report - ', participant_id, '</title>
  <style>
    body { 
      font-family: "Open Sans", Arial, sans-serif; 
      margin: 40px;
      color: #333;
      line-height: 1.6;
    }
    .header { 
      display: flex; 
      justify-content: space-between; 
      border-bottom: 3px solid #00693e; 
      padding-bottom: 20px; 
      margin-bottom: 30px;
    }
    h1, h2, h3 { color: #00693e; }
    table { 
      border-collapse: collapse; 
      width: 100%; 
      margin-bottom: 20px; 
    }
    th, td { 
      border: 1px solid #ddd; 
      padding: 10px; 
    }
    th { 
      background-color: #00693e; 
      color: white; 
    }
    tr:nth-child(even) {
      background-color: #f9f9f9;
    }
    .summary-box { 
      background-color: #e8f4ed; 
      padding: 20px; 
      border-radius: 8px; 
      margin-bottom: 25px;
      border: 1px solid #00693e;
    }
    .note {
      background-color: #f5f5f5;
      padding: 15px;
      border-left: 4px solid #00693e;
      margin-top: 20px;
    }
  </style>
</head>
<body>
  <div class="header">
    <div>
      <h1>Physiological Response Analysis Report</h1>
      <p><strong>Participant ID:</strong> ', participant_id, '</p>
      <p><strong>Report Generated:</strong> ', format(Sys.Date(), "%B %d, %Y"), '</p>
    </div>
  </div>
  
  <div class="summary-box">
    <h3>Study Overview</h3>
    <p>This report summarizes your physiological and self-reported responses during the in-class activity.</p>
    <p><strong>Total participants in class:</strong> ', n_participants, '</p>
  </div>
  
  <h2>1. Heart Rate Analysis</h2>
  <table>
    <tr>
      <th>Section</th>
      <th>Your Heart Rate (BPM)</th>
      <th>Class Average &plusmn; SD</th>
      <th>Difference from Class</th>
    </tr>')
  
  for(i in 1:length(experiment_sections)) {
    diff <- round(hr_individual[i] - hr_class_mean[i], 1)
    diff_text <- ifelse(diff > 0, paste0("+", diff), as.character(diff))
    
    html_content <- paste0(html_content, '
    <tr>
      <td>', experiment_sections[i], '</td>
      <td>', ifelse(is.na(hr_individual[i]), "N/A", hr_individual[i]), '</td>
      <td>', round(hr_class_mean[i], 1), ' &plusmn; ', round(hr_class_sd[i], 1), '</td>
      <td>', ifelse(is.na(hr_individual[i]), "N/A", diff_text), '</td>
    </tr>')
  }
  
  html_content <- paste0(html_content, '
  </table>
  
  <h2>2. Self-Report Affect Measures</h2>')
  
  for(measure in names(affect_measures)) {
    html_content <- paste0(html_content, '
  <h3>', affect_measures[measure], '</h3>
  <table>
    <tr>
      <th>Section</th>
      <th>Your Rating</th>
      <th>Class Average</th>
    </tr>')
    
    for(i in 1:length(experiment_sections)) {
      ind_rating <- individual_data[[paste0(section_prefixes[i], "_", measure)]]
      class_mean <- mean(class_data[[paste0(section_prefixes[i], "_", measure)]], na.rm = TRUE)
      
      html_content <- paste0(html_content, '
    <tr>
      <td>', experiment_sections[i], '</td>
      <td>', ind_rating, '</td>
      <td>', round(class_mean, 1), '</td>
    </tr>')
    }
    
    html_content <- paste0(html_content, '</table>')
  }
  
  if("cognitive_gamescore" %in% names(individual_data)) {
    cognitive_score <- individual_data$cognitive_gamescore
    if(!is.na(cognitive_score)) {
      class_cognitive_mean <- mean(class_data$cognitive_gamescore, na.rm = TRUE)
      
      html_content <- paste0(html_content, '
  <h2>3. Cognitive Test Performance</h2>
  <table>
    <tr>
      <th>Measure</th>
      <th>Your Score</th>
      <th>Class Average</th>
    </tr>
    <tr>
      <td>Cognitive Test Score</td>
      <td>', cognitive_score, '</td>
      <td>', round(class_cognitive_mean, 1), '</td>
    </tr>
  </table>')
    }
  }
  
  html_content <- paste0(html_content, '
  <div class="note">
    <h4>Important Notes:</h4>
    <ul>
      <li>Heart rate measurements are based on 30-second pulse counts, converted to beats per minute (BPM)</li>
      <li>Individual variations in physiological responses are normal and expected</li>
      <li>This report is for educational purposes to help understand physiological stress responses</li>
    </ul>
  </div>
</body>
</html>')
  
  return(html_content)
}

# Run the application
shinyApp(ui = ui, server = server)