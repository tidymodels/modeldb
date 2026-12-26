test_that("Simple linear regression matches lm()", {
  expect_equal(
    lm(wt ~ mpg, data = mtcars) %>%
      coef() %>%
      as.numeric(),
    mtcars %>%
      select(wt, mpg) %>%
      linear_regression_db(wt) %>%
      as.numeric()
  )
})

test_that("Two variable linear regression matches lm()", {
  expect_equal(
    lm(wt ~ mpg + qsec, data = mtcars) %>%
      coef() %>%
      as.numeric(),
    mtcars %>%
      select(wt, mpg, qsec) %>%
      linear_regression_db(wt) %>%
      as.numeric()
  )
})

test_that("Multiple variable linear regression matches lm()", {
  expect_equal(
    lm(wt ~ mpg + qsec + hp, data = mtcars) %>%
      coef() %>%
      as.numeric(),
    mtcars %>%
      select(wt, mpg, qsec, hp) %>%
      linear_regression_db(wt, sample_size = 32) %>%
      as.numeric()
  )
})

test_that("MLR matches lm() with auto_count set to TRUE", {
  expect_equal(
    lm(wt ~ mpg + qsec + hp, data = mtcars) %>%
      coef() %>%
      as.numeric(),
    mtcars %>%
      select(wt, mpg, qsec, hp) %>%
      linear_regression_db(wt, auto_count = TRUE) %>%
      as.numeric()
  )
})

test_that("MLR failes when auto_count set to FALSE and no sample_size is passed", {
  expect_error(
    mtcars %>%
      select(wt, mpg, qsec, hp) %>%
      linear_regression_db(wt, auto_count = FALSE)
  )
  expect_error(
    mtcars %>%
      select(wt, mpg, qsec, hp) %>%
      linear_regression_db(wt)
  )
})

test_that("mlr with grouping matches lm()", {
  expect_equal(
    mtcars %>%
      select(wt, mpg, qsec, hp, am) %>%
      group_by(am) %>%
      linear_regression_db(wt, auto_count = TRUE) %>%
      transpose() %>%
      map(~ as.numeric(.x)),
    0:1 %>%
      map(~ {
        mtcars %>%
          filter(am == .x) %>%
          lm(wt ~ mpg + qsec + hp, data = .) %>%
          coef() %>%
          as.numeric() %>%
          c(.x, .)
      })
  )
})

test_that("mlr works when predictor names contain the response name", {
  df <- mtcars %>%
    arrange(mpg) %>%
    mutate(lag_mpg = lag(mpg)) %>%
    filter(!is.na(lag_mpg)) %>%
    group_by(am)

  expected <- 0:1 %>%
    map(~ {
      df %>%
        ungroup() %>%
        filter(am == .x) %>%
        select(-am) %>%
        lm(mpg ~ ., data = .) %>%
        coef() %>%
        as.numeric() %>%
        c(.x, .)
    })

  expect_equal(
    df %>%
      linear_regression_db(mpg, auto_count = TRUE) %>%
      transpose() %>%
      map(~ as.numeric(.x)),
    expected
  )
})

test_that("mlr handles more than two groups and rank-deficient groups like lm()", {
  expected <- c(4, 6, 8) %>%
    map(~ {
      mtcars %>%
        filter(cyl == .x) %>%
        select(-cyl) %>%
        lm(mpg ~ ., data = .) %>%
        coef() %>%
        as.numeric() %>%
        c(.x, .)
    })

  expect_equal(
    mtcars %>%
      group_by(cyl) %>%
      linear_regression_db(mpg, auto_count = TRUE) %>%
      transpose() %>%
      map(~ as.numeric(.x)),
    expected
  )
})

test_that("mlr handles multiple grouping variables", {
  df <- mtcars %>%
    select(mpg, am, vs, wt, disp, hp) %>%
    group_by(am, vs)

  expected <- mtcars[, c("am", "vs")] %>%
    unique() %>%
    arrange(am, vs) %>%
    transpose() %>%
    map(~ {
      g <- .x
      mtcars %>%
        filter(am == g$am, vs == g$vs) %>%
        lm(mpg ~ wt + disp + hp, data = .) %>%
        coef() %>%
        as.numeric() %>%
        c(g$am, g$vs, .)
    })

  expect_equal(
    suppressMessages(linear_regression_db(df, mpg, auto_count = TRUE)) %>%
      transpose() %>%
      map(~ as.numeric(.x)),
    expected
  )
})

test_that("mlr avoids shadowing predictors or responses matching internal summary names", {
  df_pred <- mtcars %>%
    mutate(mdb_s_1_1 = drat) %>%
    select(mpg, mdb_s_1_1, wt, qsec, hp)

  expect_equal(
    df_pred %>%
      linear_regression_db(mpg, auto_count = TRUE) %>%
      as.numeric(),
    lm(mpg ~ ., data = df_pred) %>%
      coef() %>%
      as.numeric()
  )

  df_resp <- mtcars %>%
    mutate(mdb_s_1_4 = mpg) %>%
    select(mdb_s_1_4, wt, disp, hp)

  expect_equal(
    df_resp %>%
      linear_regression_db(mdb_s_1_4, auto_count = TRUE) %>%
      as.numeric(),
    lm(mdb_s_1_4 ~ ., data = df_resp) %>%
      coef() %>%
      as.numeric()
  )
})
