# Protocol files

A protocol file describes one questionnaire. It is a CSV file with one row for
each question, which this app calls an element, and it follows the shape of a
REDCap data dictionary. The app checks every value it receives against the
element it belongs to.

The file is saved as UTF-8, which Excel calls "CSV UTF-8 (Comma delimited)". A
file in another encoding is refused, because a letter with an accent could not
be read from it with certainty. A value that holds a comma, such as the answers
of a choice, stands in quotation marks: `"1, Yes | 0, No"`.

Two files are here:

- `bio3-2025.csv` is the protocol of the 2025 BIOL 3 activity: 50 elements over
  seven sections, a pulse count and six ratings in each, and one cognitive test
  score.
- `sleep-habits-2026.csv` is a short example we wrote ourselves about sleep and
  study. It is not a validated scale. It uses each type and each way of showing
  a question.

## A project and its questionnaire

Whoever makes a project chooses its questionnaire: one of the two files here,
or a protocol file of their own, which they upload. The app checks an uploaded
file before it makes the project, and names the problems it finds. The dialog
also offers the two files and a blank file to start from.

The project keeps its own copy of the file, as `protocol.csv` in its folder, so
a later change to a file here does not change a project that exists. A project
made before a questionnaire could be chosen has no copy, and its questionnaire
is the 2025 activity.

A project whose file holds the same as `bio3-2025.csv` has the screens made
for that activity: the form with the heart rate, the analysis and the reports.
Any other questionnaire, a changed copy of that file among them, gets screens
built from its file: a form with one box for each section, an upload with a
template of its columns, a table of the records, a summary of the answers, a
chart for every number and every choice, and the export of the data and of the
protocol file.

The summary has a table for the numbers (how many answered, the mean, standard
deviation, minimum, median and maximum, and how many answers are outside the
usual range), a table for the choices (how many gave each answer, and their
share of those who answered), and a table for the text questions (how many
answered).

The section Charts has one chart for every number and every choice: a bar for
each answer of a choice, a bar for each value of a whole number whose range
holds at most 21 values, and a histogram for any other number. A text element
has no chart, and neither has an element marked `y` in `identifier`.

## Versions of a questionnaire

A project keeps the version of its questionnaire that it was made with while
it collects data. Its creator can move it to a new version by uploading the
protocol file of that version in the section Questionnaire Versions. Before
anything changes, the app shows what the upgrade would do. The answers to the
questions that stay are carried over and converted to their new type, a new
question is empty in every record, and the answers to a removed question are
kept in a file of the version being left. Every stored answer is checked
against the new version, and the upgrade is not made while the new version
refuses one of them, or while a question that becomes a number holds a text
that is not one. The summary, the charts and the export follow the new
version.

The project folder keeps the protocol file of each version in `versions/`,
and its history records when each version began, how many records the
project held then, and which questions it added and removed. A page that was
opened before an upgrade saves no record afterwards; it asks to open the
project again.

## Data without identifiers

Every project, a project of the 2025 activity included, can download its data
in full or without identifiers. The copy without identifiers leaves out the
answers to the elements marked `y` in `identifier`, gives each participant a
number in place of the participant ID, and leaves out the time of each record.
Only the creator of the project marks what can identify a person, so a text
answer that names someone stays in the copy unless its element is marked.

## Columns

The first four columns are required. Any other column may be left out of the
file, and then it counts as empty in every row. A column with any other name is
refused. Spaces around a value are removed, and the order of the columns does
not matter.

| Column | Required | What it holds |
|---|---|---|
| `element` | yes | The name of the element, which is also the name of its column in the data. Lower-case letters, digits and underscores, starting with a letter. Each name is used once. `row_id`, `id`, `timestamp` and `submitter_key` are taken by the data table. |
| `section` | yes | The heading the question appears under. It may be empty. |
| `field_type` | yes | `integer`, `number`, `text` or `choice`. |
| `label` | yes | The question as the form asks it. |
| `display` | no | How the form asks it. See the table of types below. Empty means the first way listed for the type. |
| `choices` | for a choice | The answers of a choice, written as `1, Yes \| 0, No`: a code, a comma and a label for each answer, with a bar between answers. Each code is used once. Only a choice has choices. |
| `unit` | no | The unit of a number, such as `hours`. |
| `identifier` | no | `y` for an element whose answers can identify a person, such as a name, otherwise empty. The download without identifiers leaves these answers out, and the section Charts draws no chart for them. |
| `refuse_below`, `refuse_above` | no | The range a number must be in. A value outside it is refused. |
| `flag_below`, `flag_above` | no | The usual range of a number. A value outside it is kept and flagged for the person who manages the data to look at. |
| `position` | no | The order of the elements, 1 for the first. Each number from 1 to the number of elements is used once. Empty in every row means the order of the rows. |

## Types

| Type | Ways to show it | A value is accepted when |
|---|---|---|
| `integer` | `number`, `slider` | it is a whole number inside the refusing range |
| `number` | `number`, `slider` | it is a number inside the refusing range |
| `text` | `text`, `textarea` | it is not empty |
| `choice` | `radio`, `dropdown` | it is one of the codes |

A slider needs both `refuse_below` and `refuse_above`, which become its ends.
It starts in the middle of its range and always gives a value, so its element
is never missing on the form. When a stored record has no answer to it, the
dialog that edits the record shows an empty number box in its place. Only a
number has limits. A value equal to a limit is inside it, and an empty limit
refuses and flags nothing.

## How a value is checked

Each value ends up as missing, refused, flagged or accepted.

- An empty value is missing, whatever the type.
- For a number, `NA`, `N/A`, `na`, `n/a`, a full stop and `NaN` are missing. A
  value that is not finite, such as `Inf`, is refused. In an uploaded file, and
  in an upgrade to a new version, any other text where a number is asked for is
  refused, such as `7 hours` or `7,5`.
- For a choice, `NA` and `N/A` are missing in an uploaded file, unless `N/A` is
  one of its codes. `NA` cannot be a code.
- For a text, `N/A` is an answer. `NA` is one too, unless it stands in a CSV
  file without quotation marks, as R writes a missing value.
- A choice is compared with its codes as text, so `01` is not the code `1`. It
  is stored as its code, and an uploaded file is read as text for this reason.

## Where the columns come from

The columns match these columns of a REDCap data dictionary:

| This file | REDCap |
|---|---|
| `element` | Variable / Field Name |
| `section` | Section Header |
| `field_type` and `display` | Field Type, with Text Validation Type for a number |
| `label` | Field Label |
| `choices` | Choices, Calculations, OR Slider Labels |
| `unit` | Field Note |
| `identifier` | Identifier? |
| `flag_below`, `flag_above` | Text Validation Min and Max |
| `refuse_below`, `refuse_above` | Text Validation Min and Max with `@FORCE-MINMAX` in Field Annotation |

REDCap warns about a value outside Min and Max and still saves it, which is
what a flag does here. With `@FORCE-MINMAX` it refuses the value instead.
REDCap can leave out the fields marked `Identifier?` when it exports data, and
the download without identifiers does the same here.
