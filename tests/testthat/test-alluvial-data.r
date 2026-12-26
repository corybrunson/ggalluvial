titanic_alluvia <- as.data.frame(Titanic)
null_wt <- NULL

# `is_alluvia_form()` tests

test_that("`is_alluvia_form` recognizes alluvia-format Titanic data", {
  expect_message(is_alluvia_form(titanic_alluvia), "[Mm]issing")
  expect_true(is_alluvia_form(titanic_alluvia, axes = c("Class", "Sex")))
  expect_true(is_alluvia_form(titanic_alluvia, axes = 1:4))
  expect_true(is_alluvia_form(titanic_alluvia, Class, Sex, Age))
  expect_true(is_alluvia_form(titanic_alluvia, axes = c("Class", "Sex"),
                              weight = "Freq"))
  expect_true(is_alluvia_form(titanic_alluvia, axes = 1:4, weight = 5))
  expect_true(is_alluvia_form(titanic_alluvia, Class, Sex, Age, weight = Freq))
  expect_true(is_alluvia_form(titanic_alluvia, Class, Sex, weight = !!null_wt))
})

# `to_lodes_form()` tests

test_that("`to_lodes_form` consistently formats Titanic data", {
  expect_equivalent(to_lodes_form(titanic_alluvia, axes = c("Class", "Sex")),
                    to_lodes_form(titanic_alluvia, axes = 1:2))
  expect_equivalent(to_lodes_form(titanic_alluvia, axes = c("Class", "Sex")),
                    to_lodes_form(titanic_alluvia, Class, Sex))
  expect_equivalent(to_lodes_form(titanic_alluvia, axes = c("Class", "Sex"),
                                  diffuse = "Class"),
                    to_lodes_form(titanic_alluvia, axes = 1:2,
                                  diffuse = 1))
  expect_equivalent(to_lodes_form(titanic_alluvia, axes = c("Class", "Sex"),
                                  diffuse = "Class"),
                    to_lodes_form(titanic_alluvia, Class, Sex,
                                  diffuse = Class))
})

# preparation for next tests
titanic_lodes <- suppressWarnings(to_lodes_form(
  transform(titanic_alluvia, Index = 1:nrow(titanic_alluvia)),
  key = "Variable", value = "Value", id = "Index", axes = 1:4,
  factor_key = TRUE
))
titanic_lodes$Value <-
  factor(titanic_lodes$Value,
         levels = do.call(c, lapply(titanic_alluvia[, 1:4], levels)))

# `is_lodes_form()` tests

test_that("`is_lodes_form` recognizes lodes-format Titanic data", {
  expect_error(is_lodes_form(titanic_lodes))
  expect_true(is_lodes_form(titanic_lodes,
                            key = "Variable", value = "Value", id = "Index"))
  expect_true(is_lodes_form(titanic_lodes,
                            key = Variable, value = Value, id = Index))
  expect_true(is_lodes_form(titanic_lodes,
                            key = 3, value = 4, id = 2))
  expect_true(is_lodes_form(titanic_lodes,
                            key = "Variable", value = "Value", id = "Index",
                            weight = "Freq"))
  expect_true(is_lodes_form(titanic_lodes,
                            key = 3, value = 4, id = 2,
                            weight = 1))
  expect_true(is_lodes_form(titanic_lodes,
                            key = Variable, value = Value, id = Index,
                            weight = Freq))
  expect_true(is_lodes_form(titanic_lodes,
                            key = Variable, value = Value, id = Index,
                            weight = !!null_wt))
})

# `to_alluvia_form()` tests

test_that("`to_alluvia_form` consistently formats Titanic data", {
  expect_equivalent(to_alluvia_form(titanic_lodes,
                                    key = "Variable", value = "Value",
                                    id = "Index"),
                    to_alluvia_form(titanic_lodes,
                                    key = 3, value = 4, id = 2))
  expect_equivalent(to_alluvia_form(titanic_lodes,
                                    key = "Variable", value = "Value",
                                    id = "Index"),
                    to_alluvia_form(titanic_lodes,
                                    key = Variable, value = Value, id = Index))
})

# diagnostic messages, warnings, and errors (issue #140)

test_that("format checkers and coercers warn on unrecognized `...` and validate inputs", {
  expect_warning(
    expect_true(is_alluvia_form(titanic_alluvia, axes = "Class", id = "Sex")),
    "Ignoring.*`axes`.*`id`"
  )
  expect_warning(
    expect_true(is_alluvia_form(titanic_alluvia, id = "Class", Sex)),
    "Unrecognized named arguments.*`id`"
  )
  expect_warning(
    to_lodes_form(titanic_alluvia, axes = 1:2, id_extra = "Class"),
    "Ignoring.*`axes`.*`id_extra`"
  )
  expect_warning(
    to_lodes_form(titanic_alluvia, Class, extra = Sex),
    "Unrecognized named arguments.*`extra`"
  )

  expect_message(
    expect_false(is_alluvia_form(titanic_alluvia, axes = integer(0))),
    "No axis variables specified"
  )
  expect_message(
    expect_false(is_alluvia_form(Titanic)),
    "Data is not a data frame"
  )
  expect_message(
    expect_false(is_lodes_form(Titanic, key = Class, value = Sex, id = Age)),
    "Data is not a data frame"
  )

  expect_error(
    to_lodes_form(titanic_alluvia, axes = character(0)),
    "Data is not in alluvia form"
  )
  expect_error(
    to_lodes_form(titanic_alluvia, axes = "NotAColumn"),
    "Unknown axis variable"
  )
  expect_error(
    to_lodes_form(Titanic),
    "Data is not a data frame"
  )
})

test_that("`is_lodes_form` and `to_alluvia_form` report site and duplication diagnostics", {
  issue_data <- data.frame(
    country = rep(c("Egypt", "Kenya"), each = 4),
    year = factor(rep(c("2000", "2001"), times = 4)),
    energy_type = factor(rep(c("non_pollutant", "pollutant"), times = 4)),
    demand = c(13.7, 60.77, 15.2, 64.17, 1.31, 2.04, 2.38, 1.53)
  )
  expect_message(
    expect_false(is_lodes_form(issue_data,
                               key = year, value = energy_type,
                               id = country, weight = demand)),
    "should `site` have been specified"
  )
  expect_message(
    expect_false(is_lodes_form(issue_data,
                               key = year, value = energy_type,
                               id = country, site = energy_type)),
    "^Duplicated id-axis pairings\\."
  )
  expect_error(
    to_alluvia_form(issue_data, key = year, value = energy_type, id = country),
    "Duplicated id-axis pairings"
  )

  # `distill = TRUE` resolves to `"first"` function
  lodes_varying <- data.frame(
    x = factor(c("A", "B", "A", "B")),
    stratum = factor(c("s1", "s2", "s1", "s2")),
    alluvium = c(1, 1, 2, 2),
    note = c("first", "second", "third", "fourth")
  )
  expect_message(
    res <- to_alluvia_form(lodes_varying,
                           key = x, value = stratum, id = alluvium,
                           distill = TRUE),
    "Distilled variables: note"
  )
  expect_equal(res$note, c("first", "third"))

  # stat layer surfaces underlying format failure reason
  expect_error(
    ggplot_build(
      ggplot(issue_data,
             aes(x = year, y = demand, stratum = energy_type,
                 alluvium = country, fill = energy_type)) +
        geom_flow(stat = "flow")
    ),
    "Duplicated id-axis pairings"
  )
  expect_error(
    ggplot_build(
      ggplot(issue_data, aes(y = demand)) + geom_flow()
    ),
    "No axis variables specified"
  )
})
