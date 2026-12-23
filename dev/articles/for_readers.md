# Maximizing the fun of exploring a Saros-based report - for the readers

## Scope

This article is for readers of a report made with saros, such as a
survey report on a website, in Word or as a PDF. Reading a report takes
no R.

The figures and tables below are made from `ex_survey`, the example
survey of saros. Their labels are in English, and a report may use other
words, in its own language.

## Figures of answer categories

Most figures show the answers to a set of questions with the same answer
categories. Each bar is one question, and its parts are the categories,
as a percentage of those who answered the question. Here the answers are
split by gender, with one bar for each group:

The numbers in the bars are the percentages. A very small share, below 1
%, has no number, as it would not fit.

### In the web version

The figures of a report on a website respond to the mouse:

- **Point at a part of a bar** to see what it holds: the category, the
  question, the group, the percentage, and how many it rests on. *n
  (cell)* is the number who chose that category, *N (per independent
  var; valid)* the number in the group who answered the question, and *N
  (total; valid)* the number who answered it in all.
- **The category lights up** in every bar, so that it is easy to follow
  down the figure. Pointing at a category in the legend does the same.
- **Click a part of a bar** to see the same in a message box, with the
  names of the variables in the data. It helps when you write to the
  authors of the report about a result.
- **The button in the top right corner**, which appears when you point
  at the figure, saves it as a PNG image.

Many reports also have links by each figure to download its data, as a
CSV file that opens in a spreadsheet such as Excel, or the figure as an
image.

## Tables

The same answers can be shown as a table, with one row for each question
and group, the percentage for each category, and the number who
answered:

| How much do you like living in | Gender | Not at all (%) | A bit (%) | A lot (%) | Total (N) |
|:---|:---|:---|:---|:---|---:|
| Beijing | Males | 42 | 48 | 11 | 151 |
| Beijing | Females | 44 | 48 | 8 | 149 |
| Brussels | Males | 51 | 38 | 11 | 151 |
| Brussels | Females | 45 | 46 | 9 | 149 |
| Budapest | Males | 48 | 44 | 8 | 151 |
| Budapest | Females | 45 | 48 | 7 | 149 |

## Figures of numbers

Answers that are numbers, such as years of experience, are shown with
their spread:

- The coloured shape is wider where more respondents gave about that
  value.
- The box inside it covers the middle half of the answers, and the line
  across the box is the median: half answered less, half more. The lines
  out of the box reach the answers that are not far from the rest. If
  the report shows them, a point beyond the lines is an answer far from
  the rest.
- The label gives the median. In the web version, pointing at it shows
  more: the mean (M), the standard deviation (SD), the median and its
  absolute deviation (MAD), the range of the middle half (IQR), and the
  number of answers and of missing answers.
- A group with few answers, usually fewer than 20, has no shape and no
  box, only a label with its mean. Its median could reveal what one
  person answered.

## How many answered

A figure’s caption or title often gives the number of respondents it
rests on, such as *N = 300*. When the questions were answered by
different numbers of people, it gives the range, such as *N =
\[280-300\]*. The percentages are of those who answered each question,
not of everyone asked.

## When a result is not shown

Some results are left out, and the report says so:

> Not shown, as too few have answered or the answers vary too little.

A result is left out when too few answered, or when nearly everyone gave
the same answer. A result that rests on a handful of people tells
little, and could reveal what someone answered. Each report sets its own
limits.

## Reports for one group

A report can be written for one group, such as one university, and set
the group against everyone else. Its figures and tables then come in
pairs, or in tabs: one for the group, one for the others, and sometimes
one for everyone.

A question that is left out for the group is left out for the others
too, even when many of them answered. Otherwise the group’s result could
be worked out from the others and everyone.

For the same reason, a question that is left out for a small group can
be left out for a larger group too, or the comparison with the others
can be left out in every report. Otherwise the small group’s result
could be worked out from the reports of the other groups.

## The Word and PDF versions

The figures in a Word or PDF report are pictures without the features of
the web version: read the numbers in the bars and the tables. Some Word
reports have Word’s own charts instead, where right-clicking a chart and
choosing *Edit Data* shows the numbers behind it.
