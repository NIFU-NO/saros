# ex_survey: Mockup dataset of a survey.

A dataset containing fake respondents' answers to survey questions. The
first three, x1_sex, x2_human and x3_nationality, are intended to be
independent variables, and f_uni the groups of a mesos report, whereas
the remaining are dependent. The underscore \_ in variable names
separates item groups (prefix) from items (suffix) (i.e. a_1-a_9 =\> a +
1-9), whereas ' - ' separates the same for labels. The latter
corresponds with the default in SurveyXact.

## Usage

``` r
ex_survey
```

## Format

A data frame with 300 rows and 32 variables:

- x1_sex:

  Gender

- x2_human:

  Is respondent human?

- x3_nationality:

  Where is the respondent born?

- a_1:

  Do you consent to the following? - Agreement \#1

- a_2:

  Do you consent to the following? - Agreement \#2

- a_3:

  Do you consent to the following? - Agreement \#3

- a_4:

  Do you consent to the following? - Agreement \#4

- a_5:

  Do you consent to the following? - Agreement \#5

- a_6:

  Do you consent to the following? - Agreement \#6

- a_7:

  Do you consent to the following? - Agreement \#7

- a_8:

  Do you consent to the following? - Agreement \#8

- a_9:

  Do you consent to the following? - Agreement \#9

- b_1:

  How much do you like living in - Beijing

- b_2:

  How much do you like living in - Brussels

- b_3:

  How much do you like living in - Budapest

- c_1:

  How many years of experience do you have in - Company A

- c_2:

  How many years of experience do you have in - Company B

- d_1:

  Rate your degree of confidence doing the following - Driving

- d_2:

  Rate your degree of confidence doing the following - Drinking

- d_3:

  Rate your degree of confidence doing the following - Driving

- d_4:

  Rate your degree of confidence doing the following - Dancing

- e_1:

  How often do you do the following? - Eat

- e_2:

  How often do you do the following? - Eavesdrop

- e_3:

  How often do you do the following? - Exercise

- e_4:

  How often do you do the following? - Encourage someone whom you have
  only recently met and who struggles with simple tasks that they cannot
  achieve by themselves

- p_1:

  To what extent do you agree or disagree to the following policies -
  Red Party

- p_2:

  To what extent do you agree or disagree to the following policies -
  Green Party

- p_3:

  To what extent do you agree or disagree to the following policies -
  Yellow Party

- p_4:

  To what extent do you agree or disagree to the following policies -
  Blue Party

- f_uni:

  Which of the following universities would you prefer to study at?

- open_comments:

  Do you have any comments to the survey?

- resp_status:

  Response status

## Examples

``` r
str(ex_survey[c("x1_sex", "b_1", "c_1", "f_uni")])
#> tibble [300 × 4] (S3: tbl_df/tbl/data.frame)
#>  $ x1_sex: Factor w/ 2 levels "Males","Females": 1 2 1 2 1 1 2 2 2 1 ...
#>   ..- attr(*, "label")= chr "Gender"
#>  $ b_1   : Factor w/ 3 levels "Not at all","A bit",..: 1 1 2 1 2 1 2 2 2 1 ...
#>   ..- attr(*, "label")= chr "How much do you like living in - Beijing"
#>  $ c_1   : num [1:300] 17.6 32.1 22.9 21.5 17.7 17.6 20.4 13.6 12.1 16.5 ...
#>   ..- attr(*, "label")= chr "How many years of experience do you have in - Company A"
#>  $ f_uni : chr [1:300] "Uni of E" "Uni of A" "Uni of D" "Uni of B" ...
#>   ..- attr(*, "label")= chr "Which of the following universities would you prefer to study at?"
makeme(data = ex_survey, dep = b_1:b_3, type = "cat_table_html")
#> # A tibble: 3 × 5
#>   How much do you like li…¹ `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>                     <chr>            <chr>       <chr>             <int>
#> 1 Beijing                   43               48          9                   300
#> 2 Brussels                  48               42          10                  300
#> 3 Budapest                  46               46          8                   300
#> # ℹ abbreviated name: ¹​`How much do you like living in`
```
