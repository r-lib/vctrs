test_that("conditions inherit from `vctrs_error`", {
  expect_error(stop_incompatible(NULL, NULL), class = "vctrs_error")
  expect_error(
    stop_incompatible_type(NULL, NULL, x_arg = "x", y_arg = "y"),
    class = "vctrs_error"
  )
  expect_error(
    stop_incompatible_cast(NULL, NULL, x_arg = "x", to_arg = "to"),
    class = "vctrs_error"
  )
  expect_error(stop_incompatible_op("", NULL, NULL), class = "vctrs_error")
  expect_error(
    stop_incompatible_size(NULL, NULL, 0, 0, x_arg = "x", y_arg = "y"),
    class = "vctrs_error"
  )
  expect_error(
    maybe_lossy_cast(NULL, NULL, NULL, TRUE, x_arg = "x", to_arg = "to"),
    class = "vctrs_error"
  )
  expect_error(stop_unsupported("", ""), class = "vctrs_error")
  expect_error(stop_unimplemented("", ""), class = "vctrs_error")
  expect_error(stop_scalar_type(NULL), class = "vctrs_error")
  expect_error(stop_names(), class = "vctrs_error")
  expect_error(stop_names_cannot_be_empty(""), class = "vctrs_error")
  expect_error(stop_names_cannot_be_dot_dot("..1"), class = "vctrs_error")
  expect_error(stop_names_must_be_unique("x"), class = "vctrs_error")
})

test_that("incompatible cast throws an incompatible type error", {
  err <- expect_error(
    stop_incompatible_cast(1, 2, x_arg = "x", to_arg = "to"),
    class = "vctrs_error_incompatible_type"
  )

  expect_equal(err$x, 1)
  expect_equal(err$y, 2)
  expect_equal(err$x_arg, "x")
  expect_equal(err$y_arg, "to")

  # Convenience aliases
  expect_equal(err$to, err$y)
  expect_equal(err$to_arg, err$y_arg)
})

test_that("incompatible type error validates `action`", {
  expect_snapshot({
    (expect_error(stop_incompatible_type(
      1,
      1,
      x_arg = "",
      y_arg = "",
      action = "c"
    )))
    (expect_error(stop_incompatible_type(
      1,
      1,
      x_arg = "",
      y_arg = "",
      action = 1
    )))
  })
})

test_that("can override arg in OOB conditions", {
  expect_snapshot({
    (expect_error(
      with_subscript_data(
        vec_slice(set_names(letters), "foo"),
        NULL
      ),
      class = "vctrs_error_subscript_oob"
    ))
    (expect_error(
      with_subscript_data(
        vec_slice(set_names(letters), "foo"),
        quote(foo)
      ),
      class = "vctrs_error_subscript_oob"
    ))
    (expect_error(
      with_subscript_data(
        vec_slice(set_names(letters), "foo"),
        quote(foo(bar))
      ),
      class = "vctrs_error_subscript_oob"
    ))
  })
})

test_that("scalar type errors are informative", {
  expect_snapshot({
    (expect_error(
      vec_slice(foobar(list(1)), 1),
      class = "vctrs_error_scalar_type"
    ))
    (expect_error(
      stop_scalar_type(foobar(list(1)), arg = "foo"),
      class = "vctrs_error_scalar_type"
    ))
  })
})

test_that("empty names errors are informative", {
  expect_snapshot({
    (expect_error(
      vec_as_names(c("x", "", "y"), repair = "check_unique"),
      class = "vctrs_error_names_cannot_be_empty"
    ))
    (expect_error(
      vec_as_names(c("x", "", "y", ""), repair = "check_unique"),
      class = "vctrs_error_names_cannot_be_empty"
    ))
    (expect_error(
      vec_as_names(rep("", 10), repair = "check_unique"),
      class = "vctrs_error_names_cannot_be_empty"
    ))
  })
})

test_that("dot dot names errors are informative", {
  expect_snapshot({
    (expect_error(
      vec_as_names(c("..1", "..1", "..1", "...", "z"), repair = "check_unique"),
      class = "vctrs_error_names_cannot_be_dot_dot"
    ))
    (expect_error(
      vec_as_names(
        c(rep("..1", 20), rep(c("..2", "..3", "..4", "...", "..5"), 2)),
        repair = "check_unique"
      ),
      class = "vctrs_error_names_cannot_be_dot_dot"
    ))
  })
})

test_that("unique names errors are informative", {
  expect_snapshot({
    (expect_error(
      vec_as_names(c("x", "x", "x", "y", "y", "z"), repair = "check_unique"),
      class = "vctrs_error_names_must_be_unique"
    ))
    (expect_error(
      vec_as_names(
        c(rep("x", 20), rep(c("a", "b", "c", "d", "e"), 2)),
        repair = "check_unique"
      ),
      class = "vctrs_error_names_must_be_unique"
    ))
  })
})

test_that("can't supply both `message` and `details`", {
  expect_error(
    stop_incompatible_type(
      1,
      2,
      message = "my message",
      x_arg = "x",
      y_arg = "y"
    ),
    "my message",
    class = "vctrs_error_incompatible_type"
  )
  expect_error(
    stop_incompatible_type(
      1,
      2,
      message = "my message",
      details = "my details",
      x_arg = "x",
      y_arg = "y"
    ),
    "Can't supply both `message` and `details`."
  )
})

test_that("lossy cast errors are internal", {
  # Should not trigger testthat warnings about untested class
  expect_error(vec_cast(mtcars, mtcars[1:3]), "convert")
  expect_error(vec_cast(1.5, int()), "convert")
})

test_that("lossy cast errors use custom messages and details", {
  fail <- function(...) {
    maybe_lossy_cast(
      1L,
      1.5,
      integer(),
      lossy = TRUE,
      x_arg = "x",
      to_arg = "to",
      class = "fractional_cast_error",
      ...
    )
  }

  default <- catch_cnd(fail())
  message <- catch_cnd(fail(message = "Expected whole numbers."))
  details <- catch_cnd(fail(details = "Choose how to round fractional values."))

  expect_identical(cnd_header(message), "Expected whole numbers.")
  expect_identical(cnd_body(message), cnd_body(default))
  expect_identical(cnd_header(details), cnd_header(default))
  expect_identical(
    cnd_body(details),
    c(cnd_body(default), "Choose how to round fractional values.")
  )
  expect_identical(class(message), class(default))
  expect_identical(class(details), class(default))
  expect_identical(allow_lossy_cast(fail(message = "Expected whole numbers.")), 1L)

  expect_error(
    fail(message = "Expected whole numbers.", details = "Choose how to round."),
    "Can't supply both `message` and `details`."
  )

  subclass <- catch_cnd(fail(
    header = "Subclass-specific header.",
    message = "Expected whole numbers."
  ))
  expect_identical(cnd_header(subclass), "Subclass-specific header.")

  subclass <- catch_cnd(fail(header = NULL))
  expect_true(has_name(subclass, "header"))
  expect_null(subclass$header)
})

test_that("lossy cast from character to factor mentions loss of generality", {
  expect_snapshot({
    (expect_error(vec_cast("a", factor("b")), class = "vctrs_error_cast_lossy"))
  })
})

test_that("lossy cast `conditionMessage()` result matches `cnd_message()` (#1592)", {
  cnd <- catch_cnd(vec_cast(1.5, to = integer()))

  expect_identical(conditionMessage(cnd), cnd_message(cnd))

  expect_snapshot({
    cat(conditionMessage(cnd))
  })
})

test_that("ordered cast failures mention conversion", {
  expect_snapshot({
    (expect_error(
      vec_cast(ordered("x"), ordered("y")),
      class = "vctrs_error_incompatible_type"
    ))
  })
})

test_that("incompatible size errors", {
  expect_snapshot({
    (expect_error(stop_incompatible_size(
      1:2,
      3:5,
      2L,
      3L,
      x_arg = "",
      y_arg = ""
    )))
    (expect_error(stop_incompatible_size(
      1:2,
      3:5,
      2L,
      3L,
      x_arg = quote(foo),
      y_arg = ""
    )))
    (expect_error(stop_incompatible_size(
      1:2,
      3:5,
      2L,
      3L,
      x_arg = "",
      y_arg = "bar"
    )))
    (expect_error(stop_incompatible_size(
      1:2,
      3:5,
      2L,
      3L,
      x_arg = quote(foo),
      y_arg = quote(bar)
    )))
  })
})
