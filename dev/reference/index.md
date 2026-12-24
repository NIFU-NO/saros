# Package index

## The main function you will use

You use this function with the `type`-argument to create most things
you’ll need.

- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  : Embed Interactive Plot of Various Kinds Using Tidyselect Syntax

## Get, set and reset global options

Global options allow you to easily set defaults for all your makeme
function calls, so you basically do not need to specify the same
arguments throughout. data, dep and indep will still need to be
specified.

- [`global_settings_get()`](https://nifu-no.github.io/saros/dev/reference/global_settings_get.md)
  : Get Global Options for saros-functions
- [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  : Get Global Options for saros-functions
- [`global_settings_reset()`](https://nifu-no.github.io/saros/dev/reference/global_settings_reset.md)
  : Reset Global Options for saros-functions
- [`global_settings_set_language()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set_language.md)
  : Set Every Text for the Reader in One Language

## Read the log of what the hide rules hid

- [`read_hide_log()`](https://nifu-no.github.io/saros/dev/reference/read_hide_log.md)
  : Read the Hide Log

## Gets the possible data_label and type options for the makeme()-arguments

- [`get_data_label_opts()`](https://nifu-no.github.io/saros/dev/reference/get_data_label_opts.md)
  : Get Valid Data Labels for Figures and Tables

- [`get_makeme_types()`](https://nifu-no.github.io/saros/dev/reference/get_makeme_types.md)
  :

  Get all registered options for the type-argument in the
  `makeme`-function

## Save output and create a link to it on rendering

- [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  : Save data to a file and return a Markdown link

- [`make_link(`*`<default>`*`)`](https://nifu-no.github.io/saros/dev/reference/make_link.default.md)
  : Save data to a file and return a Markdown link

- [`make_link(`*`<list>`*`)`](https://nifu-no.github.io/saros/dev/reference/make_link.list.md)
  : Save data to a file and return a Markdown link

- [`make_file_links()`](https://nifu-no.github.io/saros/dev/reference/make_file_links.md)
  : Create Markdown Links to Files with Document Titles

- [`ggsaver()`](https://nifu-no.github.io/saros/dev/reference/ggsaver.md)
  :

  Wrapper Function for
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  with Palette Support

- [`quarto_pdf_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_pdf_post_render.md)
  : Quarto Post-Render: Enrich PDF Files with DOCX Titles

- [`quarto_docx_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_docx_post_render.md)
  : Quarto Post-Render: Repair Tables in Word Files

- [`check_quarto_website_index()`](https://nifu-no.github.io/saros/dev/reference/check_quarto_website_index.md)
  : Check Quarto Website Folders for Missing index.qmd

## Advanced Palette-Retrieving ggiraph::girafe wrapper

- [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  : Pull global plotting settings before displaying plot

## Generate figure captions and Quarto tabsets

- [`crowd_output()`](https://nifu-no.github.io/saros/dev/reference/crowd_output.md)
  : Universal Output Function for Crowd Plots and Tables
- [`is_rendering()`](https://nifu-no.github.io/saros/dev/reference/is_rendering.md)
  : Detect if Running in knitr/Quarto Rendering Context
- [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  : Generate Figure Title Suffix with N Range and Optional Download
  Links
- [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md)
  : Note for the Reader About Hidden Questions
- [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  : Convert List of Plots to Quarto Tabset
- [`crowd_plots_as_officer()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_officer.md)
  : Convert List of Plots to officer-Compatible Format
- [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  : Write Plots to Word Document (DOCX)
- [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
  : Convert List of Tables to Quarto Tabset

## Make an index of related questions

- [`add_index()`](https://nifu-no.github.io/saros/dev/reference/add_index.md)
  [`index_note()`](https://nifu-no.github.io/saros/dev/reference/add_index.md)
  : Add an Index: the Average of Related Questions

## Show the key figures of a mesos group

- [`key_figures()`](https://nifu-no.github.io/saros/dev/reference/key_figures.md)
  : Table with the Key Figures of a Mesos Group

## Compute optimal figure heights for the built-in cat_plot

- [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md)
  : Estimate figure height for a horizontal bar chart
- [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  [`fig_height_h_barchart2.ggplot()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  [`fig_height_h_barchart2.ms_chart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  [`fig_height_h_barchart2.default()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  : Estimate figure height for a horizontal bar chart

## Obtain sample size range for a makeme-object (experimental)

- [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  : Provides a range (or single value) for N in data, given dep and
  indep

- [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  [`n_range2.ggplot()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  [`n_range2.ms_chart()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  [`n_range2.default()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  :

  Provides a range (or single value) for N in a plot object from
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)

## Retrieve metadata attached to saros output objects

- [`get_dep_label_prefix()`](https://nifu-no.github.io/saros/dev/reference/get_dep_label_prefix.md)
  : Retrieve the dep label prefix from a saros output object

## Convert cat_plot-object to simple conditional text interpretations

- [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  : Extract Text Summary from Categorical Mesos Plots

## Insert text from a data frame by chunk name

- [`insert_text()`](https://nifu-no.github.io/saros/dev/reference/insert_text.md)
  : Insert Text from a Data Frame by Chunk Name

## Detect the current output format

- [`output_format()`](https://nifu-no.github.io/saros/dev/reference/output_format.md)
  : Detect the Current Output Format

## Only relevant when expanding the S3 system with your own functions

- [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  : Method for Creating Saros Contents

## Example dataset

- [`ex_survey`](https://nifu-no.github.io/saros/dev/reference/ex_survey.md)
  : ex_survey: Mockup dataset of a survey.
