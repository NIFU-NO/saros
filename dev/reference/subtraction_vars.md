# Questions to Hide Against Subtraction

Internal helper for `makeme(hide_against_subtraction = )` (#779). When
the hide rules hide a question for one group of `mesos_var`, the reports
of the other groups can give its result away: everyone minus the groups
that are shown is the groups that are hidden. This works out, from the
data of all the groups, what the report of each group hides, and what
must be hidden in addition. Every report comes to the same answer, as
long as they have the same data and settings.

## Usage

``` r
subtraction_vars(args, call = rlang::caller_env())
```

## Arguments

- args:

  List of makeme function arguments.

- call:

  The call to name in an error.

## Value

A list named by crowd, with the questions to hide for it.

## Details

The hidden groups together are a group whose result is known, so they
must pass the rules that protect respondents, as any group must. The
rules on how many of those asked have answered are not among them. A
group without valid answers has nothing to protect.

With `mesos_parent_var`, the reports also show the result of the parent,
so the same goes for the hidden groups of each parent. The total of a
parent whose groups are all hidden is not shown, and such parents are
together what is left of everyone.
