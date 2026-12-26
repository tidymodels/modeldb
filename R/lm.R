#' Fits a Linear Regression model
#'
#' It uses 'tidyeval' and 'dplyr' to create a linear
#' regression model.
#'
#' @param df A Local or remote data frame
#' @param y_var Dependent variable
#' @param sample_size Prevents a table count. It is only used for models
#' with three or more independent variables
#' @param auto_count Serves as a safeguard in case sample_size is not
#' passed inadvertently.  Defaults to FALSE.  If it is ok for the
#' function to count how many records are in the sample, then set to
#' TRUE.  It is only used for models with three or more independent variables
#'
#' @details
#'
#' The linear_regression_db() function only calls one of three unexported functions.
#' The function used is determined by the number of independent variables.  This is
#' so any model of one or two variables can use a simpler formula, which in turn
#' will have less SQL overhead.
#'
#' @examples
#' library(dplyr)
#'
#' mtcars %>%
#'   select(mpg, wt, qsec) %>%
#'   linear_regression_db(mpg)
#'
#' @export
linear_regression_db <- function(df, y_var = NULL, sample_size = NULL, auto_count = FALSE) {
  y_var <- enexpr(y_var)

  col_names <- tbl_vars(df)
  grouped_count <- length(group_vars(df))
  n_cols <- length(col_names) - grouped_count

  x_vars <- col_names[col_names != as_label(y_var)]
  if (grouped_count > 0) x_vars <- setdiff(x_vars, group_vars(df))

  if (n_cols == 2) {
    m <- simple_linear_regression_db(
      df = df,
      x = !!sym(x_vars[1]),
      y = !!y_var
    )
  }
  if (n_cols == 3) {
    m <- two_variable_regression(
      df = df,
      y = !!y_var,
      x1 = !!sym(x_vars[1]),
      x2 = !!sym(x_vars[2])
    )
  }
  if (n_cols > 3) {
    m <- mlr(
      df = df,
      y_var = !!y_var,
      sample_size = sample_size,
      auto_count = auto_count
    )
  }
  class(m) <- c("modeldb_lm", class(m))
  m
}

two_variable_regression <- function(df, y, x1, x2) {
  y <- enquo(y)
  x1 <- enquo(x1)
  x2 <- enquo(x2)

  vars <- group_vars(df)

  m <- summarise(
    df,
    x1y = sum(!!x1 * !!y, na.rm = TRUE) - (sum(!!x1, na.rm = TRUE) * sum(!!y, na.rm = TRUE) / n()),
    x2y = sum(!!x2 * !!y, na.rm = TRUE) - (sum(!!x2, na.rm = TRUE) * sum(!!y, na.rm = TRUE) / n()),
    x2x = sum(!!x2 * !!x2, na.rm = TRUE) - (sum(!!x2, na.rm = TRUE) * sum(!!x2, na.rm = TRUE) / n()),
    x1x = sum(!!x1 * !!x1, na.rm = TRUE) - (sum(!!x1, na.rm = TRUE) * sum(!!x1, na.rm = TRUE) / n()),
    all = sum(!!x1 * !!x2, na.rm = TRUE) - (sum(!!x1, na.rm = TRUE) * sum(!!x2, na.rm = TRUE) / n()),
    my  = mean(!!y, na.rm = TRUE),
    mx1 = mean(!!x1, na.rm = TRUE),
    mx2 = mean(!!x2, na.rm = TRUE)
  )
  m <- mutate(
    m,
    !!x1 := ((x2x * x1y) - (all * x2y)) / ((x1x * x2x) - (all * all)),
    !!x2 := ((x1x * x2y) - (all * x1y)) / ((x1x * x2x) - (all * all))
  )
  m <- mutate(m, Intercept = my - (!!x1 * mx1) - (!!x2 * mx2))
  m <- select(m, !!vars, Intercept, !!x1, !!x2)
  m <- collect(m)
  m <- as_tibble(m)
  rename(m, "(Intercept)" = Intercept)
}

simple_linear_regression_db <- function(df, x, y) {
  x <- enquo(x)
  y <- enquo(y)

  vars <- group_vars(df)

  m <- summarise(
    df,
    sx = sum(!!x, na.rm = TRUE),
    sy = sum(!!y, na.rm = TRUE),
    sxx = sum(!!x * !!x, na.rm = TRUE),
    syy = sum(!!y * !!y, na.rm = TRUE),
    sxy = sum(!!x * !!y, na.rm = TRUE),
    n = n()
  )
  m <- mutate(m, !!x := ((n * sxy) - (sx * sy)) / ((n * sxx) - (sx * sx)))
  m <- mutate(m, Intercept = ((1 / n) * sy) - (!!x * (1 / n) * sx))
  m <- select(m, !!vars, Intercept, !!x)
  m <- collect(m)
  m <- as_tibble(m)
  rename(m, "(Intercept)" = Intercept)
}

mlr <- function(df, ..., y_var, sample_size = NULL, auto_count = FALSE) {
  if (is.null(sample_size) && !auto_count) {
    cli::cli_abort("No sample size provided, and auto_count is set to FALSE")
  }

  y_var <- enquo(y_var)
  y_text <- as_label(y_var)

  grouping_vars <- group_vars(df)
  col_names <- tbl_vars(df)

  x_names <- col_names[col_names != y_text]
  if (length(grouping_vars) > 0) {
    x_names <- setdiff(x_names, grouping_vars)
  }
  x_vars <- syms(x_names)
  k <- length(x_vars)

  all_vars <- c(x_vars, ensym(y_var))
  pop <- if (auto_count) expr(n()) else sample_size

  # Index summary columns by position and avoid all input column names so
  # sequential summarise() evaluation cannot shadow user columns.
  prefix <- "mdb_"
  while (any(startsWith(col_names, prefix))) {
    prefix <- paste0(prefix, "x_")
  }

  pair_exprs <- list()
  for (i in seq_len(k)) {
    for (j in i:(k + 1L)) {
      nm <- paste0(prefix, "s_", i, "_", j)
      xi <- all_vars[[i]]
      xj <- all_vars[[j]]
      pair_exprs[[nm]] <- expr(
        sum(!!xi * !!xj, na.rm = TRUE) - ((sum(!!xi, na.rm = TRUE) * sum(!!xj, na.rm = TRUE)) / !!pop)
      )
    }
  }

  all_means <- map(all_vars, ~ expr(mean(!!.x, na.rm = TRUE)))
  all_means <- set_names(all_means, paste0(prefix, "m_", seq_along(all_vars)))

  n_name <- paste0(prefix, "n")
  all_fm <- c(pair_exprs, all_means)
  if (auto_count) {
    all_fm <- c(all_fm, set_names(list(expr(n())), n_name))
  }

  # Send all operations to the DB simultaneously
  ests_df <- summarise(df, !!!all_fm)
  ests_df <- ungroup(collect(ests_df))

  ests_list <- as.list(ests_df)
  n_groups <- nrow(ests_df)

  if (n_groups == 0L) {
    res <- as_tibble(
      set_names(rep(list(numeric(0)), k + 1L), c("(Intercept)", x_names))
    )
    return(bind_cols(ests_df[, grouping_vars, drop = FALSE], res))
  }

  xm_names <- character(k * k)
  idx <- 1L
  for (j in seq_len(k)) {
    for (i in seq_len(k)) {
      lo <- min(i, j)
      hi <- max(i, j)
      xm_names[idx] <- paste0(prefix, "s_", lo, "_", hi)
      idx <- idx + 1L
    }
  }
  xm <- prepare_matrix(ests_list, xm_names, k)

  ym_names <- paste0(prefix, "s_", seq_len(k), "_", k + 1L)
  ym <- prepare_matrix(ests_list, ym_names, k)

  x_mean_names <- paste0(prefix, "m_", seq_len(k))
  y_mean_name <- paste0(prefix, "m_", k + 1L)

  rows <- map(seq_len(n_groups), function(g) {
    n_g <- if (auto_count) as.numeric(ests_list[[n_name]][g]) else sample_size
    x_means_g <- vapply(
      x_mean_names,
      function(nm) as.numeric(ests_list[[nm]][g]),
      numeric(1)
    )
    y_mean_g <- as.numeric(ests_list[[y_mean_name]][g])
    col_scale <- diag(xm[[g]]) + n_g * (x_means_g^2)
    beta <- solve_psd(xm[[g]], ym[[g]], col_scale = col_scale)
    kept <- !is.na(beta)
    int_g <- y_mean_g - sum(beta[kept] * x_means_g[kept])
    set_names(as.list(c(int_g, beta)), c("(Intercept)", x_names))
  })

  res <- map_df(rows, ~ .x)
  bind_cols(ests_df[, grouping_vars, drop = FALSE], res)
}

# Sequential LDL^T solver in predictor order that sets collinear or constant
# predictors to NA_real_ to match stats::lm().
solve_psd <- function(a, b, col_scale = diag(a), tol = 1e-7) {
  k <- nrow(a)
  l_mat <- matrix(0, k, k)
  d <- numeric(k)
  kept <- logical(k)

  for (j in seq_len(k)) {
    prev <- which(kept)
    s <- a[j, j]
    if (length(prev) > 0L) {
      s <- s - sum(l_mat[j, prev]^2 * d[prev])
    }
    scale_j <- col_scale[j]
    if (is.na(scale_j) || is.na(s) || scale_j <= 0 || s <= tol^2 * scale_j) {
      next
    }
    kept[j] <- TRUE
    d[j] <- s
    l_mat[j, j] <- 1
    if (j < k) {
      for (i in (j + 1L):k) {
        val <- a[i, j]
        if (length(prev) > 0L) {
          val <- val - sum(l_mat[i, prev] * l_mat[j, prev] * d[prev])
        }
        l_mat[i, j] <- val / s
      }
    }
  }

  beta <- rep(NA_real_, k)
  if (any(kept)) {
    lk <- l_mat[kept, kept, drop = FALSE]
    dk <- d[kept]
    u <- forwardsolve(lk, b[kept])
    beta[kept] <- backsolve(t(lk), u / dk)
  }
  beta
}

prepare_matrix <- function(estimates, field_names, matrix_size) {
  m <- transpose(estimates[field_names])
  map(m, ~ matrix(as.numeric(.x), nrow = matrix_size))
}
