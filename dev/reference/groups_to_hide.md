# Groups to Hide Next to Those Already Hidden

Internal helper of
[`subtraction_vars()`](https://nifu-no.github.io/saros/dev/reference/subtraction_vars.md)
(#779), for one question.

## Usage

``` r
groups_to_hide(n, hidden, parents = NULL, is_safe)
```

## Arguments

- n:

  Number of valid answers, named by group. Every group has some.

- hidden:

  Logical, whether the report of each group hides the question.

- parents:

  The parent of each group, or `NULL` without parents.

- is_safe:

  Function of the names of some groups: whether their result together
  may be known.

## Value

The names of the groups to hide in addition: the smallest ones, one at a
time until the hidden groups are safe together.
