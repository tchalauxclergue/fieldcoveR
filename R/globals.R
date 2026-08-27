# Column names used bare inside dplyr verbs (non-standard evaluation): they are
# resolved against the data at run time, but 'R CMD check' has no way of
# knowing that and reports them as undefined global variables. The same holds
# for ':=', which is only ever parsed - tidy evaluation intercepts it inside
# 'mutate()' and never evaluates it as a function.
utils::globalVariables(
  c(
    # grouping columns of 'relative.crop.Cfactor()' and 'simplify.fields.Cfactor()'
    "year",
    "year.focus",
    "period.focus",
    # dynamic column naming inside 'dplyr::mutate()'
    ":="
  )
)
