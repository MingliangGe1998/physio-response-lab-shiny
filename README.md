# Questionnaire Data Collection and Analysis Platform

A Shiny app for handing out a questionnaire, collecting the answers and managing the data. Anyone can make a project with a questionnaire of their own, give a key to each participant, take answers through a form or as a file, and look at the records, a summary, charts and an export. Each value is checked against the questionnaire when it comes in. The creator of a project can edit or exclude a record and revoke a key, and the project keeps a log of these changes. The 2025 BIOL 3 activity at Dartmouth comes with the app as a built-in example, to use as it is or to adapt as a template.

The app grew from a tool for that activity, and the repository keeps the tool's name. I built the tool in 2025 as a Research Data Analyst at Dartmouth, for the BIOL 3 class. That year 48 students answered in a Qualtrics survey, and I uploaded the export to the app for the analysis. Students could not yet submit through the app itself. Version 1 of this repository holds that tool, the tests written for it before release, and the fixes that followed. Version 2 makes it a platform for any questionnaire, version 2.1 adds the management of the records and of the keys, and version 2.2 adds a chart for every number and every choice. Version 2.2.1 fixes defects that lost or changed answers.

![Heart rate by section in the BIOL 3 example, with the test of each section against baseline](screenshots/analysis.png)

## Writing a questionnaire

A questionnaire is a protocol file: a CSV file in the shape of a REDCap data dictionary, with one row for each question. Four columns are required:

| Column | What it holds |
|---|---|
| `element` | The name of the question, which is also its column in the data |
| `section` | The heading it appears under, which may be empty |
| `field_type` | `integer`, `number`, `text` or `choice` |
| `label` | The question as the form asks it |

Other columns give the answers of a choice (`1, Yes | 0, No`), the unit of a number, how the form shows a question (a number box, a slider, a text box, a text area, radio buttons or a list), whether its answers can identify a person, and two ranges for a number: one outside which a value is refused, and a usual range outside which a value is kept and flagged. `protocols/README.md` describes every column and how a value is checked.

The first three lines of the example on sleep and study, `protocols/sleep-habits-2026.csv`:

```
element,section,field_type,label,display,choices,unit,identifier,refuse_below,refuse_above,flag_below,flag_above,position
year_in_school,About you,choice,Your year in school,radio,"1, First year | 2, Second year | 3, Third year | 4, Fourth year | 5, Other",,,,,,,1
sleep_hours,Last night,number,How many hours did you sleep last night?,number,,hours,,0,24,4,11,2
```

When a project is made, its creator chooses the BIOL 3 activity, this example, or a file of their own, which the app checks before it makes the project. A file with a problem makes no project, and the message names the problems it finds and where each one is. The same dialog offers the two files and a blank file to start from.

## What the app does

A project holds one questionnaire. Creating a project gives its creator a creator key and one submitter key for each expected participant. The project keeps its own copy of the protocol file, so a later change to a file in `protocols/` does not change it.

Answers come in through a form, one participant at a time, or as a CSV or Excel file for the whole group. A CSV file has to be saved as UTF-8. A survey export can be uploaded as it is. The app drops the extra header rows, reads a `netid` column as the participant ID unless the questionnaire has a question of that name, and keeps the ID and the columns of the questionnaire. Names, e-mail addresses, IP addresses and coordinates in the file are not stored unless the questionnaire asks for them.

A project holds each participant ID once, whatever the letter case. An entry or a file with an ID that the project already holds is not stored, and neither is a file that has one ID in two rows. The message of an upload names the IDs.

A value that cannot be right is refused on the form and in an upload: a number outside its refusing range, a fraction where a whole number is asked for, or a code that is not one of the answers of a choice. An upload also refuses a text where a number is asked for, such as `7 hours`. An upload that holds such a value is not stored at all, and the message lists each such value with its participant ID and column, up to ten of them. A value outside the usual range is stored and flagged.

A CSV file is refused when a row has a value past the last column or a quotation mark that is not closed, because its answers could then land under another question. The message gives the number of the row. A file with two columns for one question is refused, and so is a file without a column for any question. When only some questions have no column, the records are stored, and a second message names those questions and the columns that were left out, where a misspelled name shows.

A submitter key saves one record. Several people can work in one project at the same time, because every change is written to the project file at once: the app takes a file lock, reads the file again, applies the change and writes the result. Whether a key has already saved a record is checked at that point, under the lock, so two pages opened with the same key cannot both save. A file is written under another name first and then moved into place in one step, so a project that is opened during a save is never read half written.

A project stays on the version of its questionnaire that it was made with. Its creator can move it to a new version: the app shows first what would change, carries the answers over to the questions that stay, refuses the upgrade while the new version would refuse a stored answer, and keeps every earlier version and the answers to removed questions in the project folder.

For the creator the app shows the records, a summary of the answers, charts and an export. The summary has a table for the numbers, one for the choices and one for the text questions. The export comes in full or without identifiers. The copy without identifiers leaves out the answers to the questions marked as identifiers, gives each participant a number in place of the ID, and leaves out the time of each record. Its rows stay in the order in which the records were entered.

The section Charts has one chart for every number and every choice, in a part for each section of the questionnaire. A choice gets a bar for each of its answers, the ones nobody gave included. A whole number whose range holds at most 21 values, such as a rating from 1 to 10, gets a bar for each value, and any other number gets a histogram. Under each chart the app says how many records answered the question, and for a number it adds how many answers are outside the usual range when there are any. A text question has no chart, and neither has a question marked as an identifier, because a bar for each value of an identifier would show the values; the section lists these questions after the charts. The first parts that hold up to twelve questions between them start open, and the first part always does. The others open at a click on their heading, and a chart is drawn when its part is open.

![The first seven charts of the example on sleep and study, with made-up records](screenshots/charts.png)

The creator manages the records in the table that lists them. A record can be edited in a dialog that shows the project's form, and it can be excluded and restored. An excluded record stays in the project and is left out of the summary, the charts, the analysis, the reports and the exports, while its ID stays taken and its key stays used. An excluded record can be deleted for good after its participant ID is typed. The number of a record is never given to another record.

The creator manages the submitter keys in a list. Each key has its number, a label, the record entered with it and a status: unused, used or revoked. A revoked key opens nothing, and it can be restored. A label notes who received a key. It can hold a name, so it is shown in the list and on the key sheet and nowhere else, and it is emptied when the record entered with the key is deleted for good. The creator can add keys and download the key sheet as a CSV file at any time.

Every project keeps a log of these changes: the time, the action, the number of the record or of the key, and for an edit the question with its old and its new answer. The log holds no participant ID, no key, no label, no answer to a question marked as an identifier, and no answer of a record deleted for good. The creator can read it in the app and download it.

## The BIOL 3 example

### The course

BIOL 3 at Dartmouth, Mindful Physiology, is a human physiology course that includes mindfulness practice. The course and a pilot study of it in the spring term of 2023, before this app was built, are described in:

Zhuoya Zhang, Brother Chân Pháp Lưu and Diane Gilbert-Diamond (2024). [Acceptability, engagement, and preliminary efficacy of a college human physiology course with integrated mindfulness practice to support student wellbeing](https://doi.org/10.3389/fpsyg.2024.1365778). *Frontiers in Psychology* 15, 1365778.

### The activity

In the activity, students count their own pulse and rate how they feel at seven points in a class session. The app calls these points sections and names them Pre-Quiz, Post-Quiz, Baseline, City Sounds and Images, Nature Sounds and Images, Cognitive Test and Guided Meditation. At the end of each one a student counts their pulse for 30 seconds and rates six things from 1 to 10: overall stress, tension in the neck and shoulders, tension in the chest and stomach, sweatiness, how raised their heart rate and breathing are, and dryness of the mouth. The cognitive test also gives a score.

A project of this activity keeps the screens made for it. The app shows how complete the data is, each participant's heart rate in beats per minute, box plots of heart rate and of each rating by section, and a Wilcoxon signed-rank test of each section against baseline. It writes an HTML report for any participant, with their values beside the class mean. The activity's protocol file, `protocols/bio3-2025.csv`, refuses a pulse count below 0, a rating outside 1 to 10, a cognitive score above 80, or a fraction in any of them. With each pulse count the form shows its usual range, 20 to 60 beats in 30 seconds. A changed copy of the BIOL 3 file counts as another questionnaire and gets the screens that any other questionnaire gets.

![Individual report](screenshots/report.png)

The two screenshots of this example show the simulated data. The screenshot of the charts, further up, shows 40 made-up records of the example on sleep and study.

## Running it

The app needs R and eight packages:

```r
install.packages(c("shiny", "DT", "tidyverse", "readxl", "plotly",
                   "shinycssloaders", "shinyjs", "filelock"))
```

Download or clone the repository and start the app from R:

```r
shiny::runApp("path/to/physio-response-lab-shiny")
```

To try it, create a project with the BIOL 3 activity, choose File Upload, and upload `data/simulated_bio3_data.csv`. To try a questionnaire of your own, download the example or the blank file in the dialog that creates a project, fill it in, and upload it in the same dialog.

It was tested with R 4.5.0, Shiny 1.11.1 and plotly 4.11.0 on macOS. On Linux it was tested with R 4.3.3, Shiny 1.8.0 and plotly 4.10.4, and with R 4.6.2, Shiny 1.14.0 and plotly 4.12.1.

## Data

`data/simulated_bio3_data.csv` holds 50 simulated participants in the layout of the class's survey export. No data from the class is in this repository.

The app writes its projects to a `projects/` folder next to `app.R`, and that folder is listed in `.gitignore`. Each project folder holds the data, the log of changes, a copy of the project's protocol file and, after an upgrade, the earlier versions. On a host that does not keep files between restarts, the projects are lost when the app restarts.

Anyone who has a key can use it, and the creator of a project can revoke a submitter key. The app has no accounts or passwords.

## Tests

```
Rscript tests/testthat.R
```

The tests need the `testthat` and `withr` packages, and the program `zip`, with which they make small Excel files. They drive the server logic without a browser. The statistics tests recompute the heart-rate summary and the Wilcoxon table from the simulated file and compare them with what the app shows.

## History of the repository

The first commit is the app as it was used with the class in 2025. The second adds the tests. Fourteen of them fail at that commit, one for each defect found when the app was checked before release:

- A notification of a type Shiny does not accept ended the session after a manual entry was saved, and again when a project was opened by its key.
- Of two students who submitted at the same time, the second overwrote the first.
- The instructor's Save erased the records submitted since the instructor had opened the project.
- A record that was deleted last came back when the project was opened again.
- Manual entry and file upload could not be used in the same project (two tests).
- A row number was reused after a delete, and the next delete removed two participants.
- The table of statistical tests showed two empty columns.
- The simulated data held beats per minute and ratings from 1 to 100, where the app expects 30-second counts and ratings from 1 to 10 (two tests).
- Identifying columns of a survey export were stored and exported.
- A participant ID was written into the report without escaping.
- Once the instructor had added any record, every student was told their data had already been submitted.
- The report declared no character set.

The commits after that fix these defects, one or a few in each commit, and the test for a defect passes from the commit that fixes it. The other commits fix two smaller problems found along the way, prepare the public version, rename the defect tests and add this README.

That is version 1.0.0, tagged `v1.0.0`. Version 1.1.0 adds the protocol file and the check of each value against it, keeps the simulated cognitive scores and the example values of the upload template within the score's limit of 80, writes the files of a project whole, and adds tests for each of these.

Version 2.0.0 makes the app a platform for any questionnaire. It adds the format of a protocol file with four types of question, a questionnaire for each project, the form, upload, summary and export built from that file, the download without identifiers, versions of a questionnaire with an upgrade that moves the data to the new version, and tests for each of these. One result changes for the BIOL 3 activity: a value that is not finite, such as `Inf`, is now refused where it was flagged.

Version 2.1.0 adds the management of the data. Records can be edited, excluded, restored and deleted for good. The submitter keys are listed with their status and can be labeled, revoked, restored and added to. Each project keeps a log of these changes. This version also fixes three defects that every earlier version had. A submitter key was checked for an earlier record on the page only, so two pages opened with the same unused key could each save a record. This README said that a participant with a key could enter a record once, which was true of one page and not of two. The check is now made when the record is written. An uploaded file with one participant ID in two rows was stored with both rows, and it is now refused. The home page spoke of five sections where the form of the BIOL 3 activity has seven, and it now names the seven.

Version 2.2.0 adds the section Charts, with a chart for every number and every choice of a questionnaire, and takes the chart of one question out of the summary. It also fixes four small defects. The page had no title. The dialog with the keys of a new project put a space before a colon. A project whose records were all excluded asked for an upload where it had nothing to show, and it now says that every record is excluded. The name of a download kept every sign of the name of the project, and a sign that Windows does not allow in the name of a file is now replaced by an underscore.

Version 2.2.1 fixes defects that lost or changed answers. Most of them are in the reading of an uploaded file, where every earlier version could lose or change an answer and still report that the upload had succeeded:

- A number that could not be read, such as `7 hours`, was stored as empty.
- When a row of a CSV file had one value more than the first row, as with a comma in a text without quotation marks, the answers moved to other columns, or the value became a record of its own.
- The rows after a quotation mark that was never closed were left out.
- A record was left out when one of its answers, or its ID, held words that the header rows of a survey export have, such as "start date" or "QID".
- The text answers `NA` and `N/A` were stored as empty (from version 2.0.0 on).
- A column with a misspelled name was left out, and so was the second of two columns for one question.
- In an Excel file, the ID 100000 was stored as `1e+05`, a text after 1000 rows of numbers was stored as empty, and a time such as 7:30 could be stored as a part of a day.

An upgrade of a questionnaire could lose answers too, in the versions from 2.0.0 on. When a text question became a number, the answers that were not numbers were deleted, and nothing said so. When a number became a text, 100000 became `1e+05`. When a question was removed, its answers were kept in a file, and a code such as `01` became `1` in the download of that file and, from version 2.1.0 on, in the file itself after a record was deleted for good.

In the versions 2.1.0 and 2.2.0, the dialog that edits a record put a value in the place of a missing rating: the middle of the slider, which is 5 in the BIOL 3 activity. Saving any change stored it as an answer, and the log lists it. The dialog also took the line breaks out of an answer in a text box.

Two defects are in the dialog that makes a project. A protocol file that was not saved as UTF-8 was cut at its first accent, and the questions after it were missing from the project, in the versions from 2.0.0 on. In every version, text in the number of participants ended the session, and 0 made a project without a submitter key.

If a project took its answers from a file with an earlier version, compare its records with that file. If records with missing ratings were edited, look for these ratings in the log of the project.

One such defect is still open. When a number field of the form holds something that is not a number, such as `7-8`, the browser hands the app an empty value, and the record is saved without that answer. The next version is planned to stop at such a field.

## Acknowledgement

I thank my professor, Dr. Gilbert-Diamond.

## License

MIT. See `LICENSE`.

Mingliang Ge (Allen Ge)
