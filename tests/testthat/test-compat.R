# test-compat.R
# ::rtemis.core::
# 2026- EDG rtemis.org

test_that("released message and progress names behave as the current ones", {
  expect_identical(msgdone, msgend)
  expect_identical(compat_progress_status("done"), "completed")
  expect_identical(compat_progress_status("error"), "failed")
  expect_identical(compat_progress_status("aborted"), "aborted")
  for (status in c("done", "error")) {
    h <- progress_begin(1L, label = "Fit", output_type = "plain")
    expect_null(suppressMessages(progress_end(h, status = status)))
  }
  h <- progress_begin(1L, label = "Fit", output_type = "plain")
  expect_null(suppressMessages(progress_end(h)))
})

test_that("compat_theme_colors() reads both forms of a theme", {
  Text <- S7::new_class("Text", properties = list(color = S7::class_any))
  Old <- S7::new_class(
    "Old",
    properties = list(background_color = S7::class_any, text_style = Text)
  )
  New <- S7::new_class(
    "New",
    properties = list(bg_color = S7::class_any, fg_color = S7::class_any)
  )
  expected <- list(bg = "#fff", fg = "#000")
  expect_identical(
    compat_theme_colors(Old(
      background_color = "#fff",
      text_style = Text(color = "#000")
    )),
    expected
  )
  expect_identical(
    compat_theme_colors(New(bg_color = "#fff", fg_color = "#000")),
    expected
  )
  expect_error(
    compat_theme_colors(Old(text_style = Text(color = "#000"))),
    class = "rtemis_value_error"
  )
})

test_that("compat_export() returns an export or names the version to install", {
  expect_identical(compat_export("stats", "sd", "4.0.0"), stats::sd)
  expect_error(
    compat_export("stats", "absent_function", "99.0.0"),
    "99.0.0",
    class = "rtemis_dependency_error"
  )
})

test_that("compat_call() omits arguments the function lacks", {
  f <- function(a, b = 2) c(a, b)
  expect_identical(compat_call(f, list(a = 1, limit = 5)), c(1, 2))
  expect_identical(compat_call(f, list(a = 1, b = 3)), c(1, 3))
  expect_null(compat_call(function(a = 1) a, list(a = NULL)))
})

test_that("compat_a3() gives released annotations the current form", {
  Index <- S7::new_class("Index", properties = list(data = S7::class_integer))
  Variant <- S7::new_class(
    "Variant",
    properties = list(position = S7::class_integer, info = S7::class_list)
  )
  current <- list(
    site = list(index = c(2L, 5L), type = "site"),
    variant = list(list(position = 3L, from = "A"))
  )
  released <- list(
    site = list(index = Index(data = c(2L, 5L)), type = "site"),
    variant = list(Variant(position = 3L, info = list(from = "A")))
  )
  expect_identical(compat_a3(released), current)
  expect_identical(compat_a3(current), current)
  records <- data.frame(position = 1:2)
  expect_identical(compat_a3(records), records)
})
