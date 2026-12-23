test_that("add_random_effect() draws independently per cluster per replicate when sample_id is present", {
  set.seed(1234)

  design_df <- tibble::tribble(
    ~cohort, ~site, ~t1,   ~t2,    ~t3,    ~t4,
          1,   "A", "pre", "impl", "impl", "impl",
          2,   "B", "pre", "pre",  "impl", "impl",
          3,   "C", "pre", "pre",  "pre",  "impl"
  ) |>
    pivot_schedule_longer(time_cols = dplyr::starts_with("t")) |>
    add_parameter(sigma_c = 0.3) |>
    initialize_replicates(n = 100) |>
    add_random_effect(
      cohort_intercept = rnorm(1, mean = 0, sd = sigma_c),
      .nesting = "cohort"
    )

  counts <- design_df |>
    dplyr::distinct(cohort, .cohort_intercept) |>
    dplyr::count(cohort)

  expect_equal(counts$n, c(100L, 100L, 100L))

  # Within a single replicate and cohort, all timepoints share the same draw
  within_rep <- design_df |>
    dplyr::group_by(sample_id, cohort) |>
    dplyr::summarise(n_vals = dplyr::n_distinct(.cohort_intercept), .groups = "drop")

  expect_true(all(within_rep$n_vals == 1L))
})

test_that("add_random_effect() nests within sample_id even when .nesting = NULL", {
  set.seed(42)

  df <- tibble::tibble(site = c("A", "B")) |>
    initialize_replicates(n = 20) |>
    add_random_effect(u = rnorm(1, mean = 0, sd = 1))

  expect_equal(dplyr::n_distinct(df$.u), 20L)

  within_rep <- df |>
    dplyr::group_by(sample_id) |>
    dplyr::summarise(n_vals = dplyr::n_distinct(.u), .groups = "drop")

  expect_true(all(within_rep$n_vals == 1L))
})

test_that("add_random_effect() handles explicit sample_id in .nesting and preserves original grouping", {
  set.seed(99)

  df <- tibble::tibble(cohort = c(1, 2), site = c("A", "B")) |>
    initialize_replicates(n = 10) |>
    dplyr::group_by(site) |>
    add_random_effect(
      u = rnorm(1, mean = 0, sd = 1),
      .nesting = c("sample_id", "cohort")
    )

  expect_equal(dplyr::group_vars(df), "site")
  expect_equal(dplyr::n_distinct(df$.u), 20L)
})

test_that("add_random_effect() shares draws across replicates when .per_replicate = FALSE", {
  set.seed(7)

  df <- tibble::tibble(cohort = c(1, 2, 3), site = c("A", "B", "C")) |>
    initialize_replicates(n = 25) |>
    add_random_effect(
      cohort_intercept = rnorm(1, mean = 0, sd = 1),
      .nesting = "cohort",
      .per_replicate = FALSE
    )

  counts <- df |>
    dplyr::distinct(cohort, .cohort_intercept) |>
    dplyr::count(cohort)

  expect_equal(counts$n, c(1L, 1L, 1L))
})

test_that("add_random_effect() works without sample_id and validates .per_replicate", {
  set.seed(11)

  df <- tibble::tibble(cohort = rep(1:2, each = 3)) |>
    add_random_effect(u = rnorm(1, 0, 1), .nesting = "cohort")

  expect_equal(dplyr::n_distinct(df$.u), 2L)
  expect_equal(dplyr::group_vars(df), character(0))

  expect_error(
    add_random_effect(df, u = rnorm(1, 0, 1), .per_replicate = NA),
    ".per_replicate"
  )
  expect_error(
    add_random_effect(df, u = rnorm(1, 0, 1), .per_replicate = c(TRUE, FALSE)),
    ".per_replicate"
  )
})

test_that("add_random_effect() uses common random numbers across parameter scenarios", {
  set.seed(123)

  df <- tibble::tibble(cohort = c(1, 2)) |>
    add_parameter(beta = c(0, 0.5), sigma_c = 0.5) |>
    initialize_replicates(n = 15) |>
    add_random_effect(
      u = rnorm(1, mean = 0, sd = sigma_c),
      .nesting = "cohort"
    )

  wide <- df |>
    tidyr::pivot_wider(names_from = beta, values_from = .u, names_prefix = "b_")

  expect_equal(wide$b_0, wide$b_0.5)
  expect_equal(dplyr::n_distinct(wide$b_0), 30L)
})

test_that("add_error() draws independently across replicates", {
  set.seed(123)

  df <- tibble::tibble(site = c("A", "B")) |>
    initialize_replicates(n = 20) |>
    add_error(variance = 1)

  expect_equal(dplyr::n_distinct(df$.error), 40L)
})
