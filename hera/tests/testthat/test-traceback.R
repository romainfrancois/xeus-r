the <- hera:::the

test_that("tracebacks are trimmed by frame number from the outermost", {
  trim <- hera:::conditions_trim_traceback

  # .Traceback lists the innermost frame first: frame 5 is at 1.
  expect_identical(trim(5L), list(index = 1:5, offset = 0L))
  expect_identical(trim(5L, drop_outer = 2L), list(index = 1:3, offset = 2L))
  expect_identical(trim(5L, keep_through = 3L), list(index = 3:5, offset = 0L))
  expect_identical(
    trim(5L, drop_outer = 1L, keep_through = 3L),
    list(index = 3:4, offset = 1L)
  )

  # Never emptied.
  expect_identical(trim(3L, drop_outer = 3L), list(index = 1:3, offset = 0L))
  expect_identical(trim(0L, drop_outer = 1L), list(index = integer(), offset = 0L))
})

test_that("trimmed tracebacks keep traceback()'s frame numbers", {
  trace <- list("stop(\"x\")", "g()", "f()")

  expect_identical(
    hera:::conditions_format_traceback(trace[1:2], offset = 1L),
    c("3: stop(\"x\")", "2: g()")
  )
})

test_that("frames are attributed to the package of their function", {
  package <- hera:::conditions_frame_package

  expect_identical(package(base::lapply), "base")
  expect_identical(package(sum), "base")
  expect_identical(package(hera:::render_value), "hera")
  expect_identical(package(rlang::abort), "rlang")
  expect_identical(package(local(function() NULL, globalenv())), "")
})

test_that("rendering frames end at the first frame of user code", {
  rendering <- hera:::conditions_rendering_frames

  packages <- c("hera", "hera", "repr", "utils", "base", "", "base")

  expect_identical(rendering(hera:::render_value, packages), 5L)
  expect_identical(rendering(function() NULL, packages), 0L)
  expect_identical(rendering(hera:::render_value, c("hera", "base")), 0L)
})

test_that("rlang's frames start at the call that raised the error", {
  entry <- hera:::conditions_rlang_entry

  # f(), cli_abort(), abort(), signal_abort()
  expect_identical(entry(c("", "cli", "rlang", "rlang"), 4L), 2L)
  # abort(), signal_abort()
  expect_identical(entry(c("rlang", "rlang"), 2L), 1L)
})

test_that("the error handler records the frames of an rlang error", {
  old <- list(cell = the$cell, present_errors = the$present_errors)
  withr::defer({
    the$cell <- old$cell
    the$present_errors <- old$present_errors
  })

  the$present_errors <- FALSE
  the$cell <- new.env(parent = emptyenv())

  abort_frame <- NULL

  # hera's handler runs first, as signalCondition()'s handler; the
  # outer one finds abort()'s frame, then leaves.
  withRestarts(
    withCallingHandlers(
      withCallingHandlers(
        rlang::abort("aborted"),
        error = hera:::conditions_handle_error
      ),
      error = function(cnd) {
        for (i in seq_len(sys.nframe())) {
          if (identical(sys.function(i), rlang::abort)) {
            abort_frame <<- i
          }
        }

        invokeRestart("xeusr_leave")
      }
    ),
    xeusr_leave = function() NULL
  )

  trim <- the$cell$traceback_trim

  # testthat's frames are outermost: the frames kept end at
  # rlang::abort().
  expect_identical(trim$drop_outer, 0L)
  expect_identical(trim$keep_through, abort_frame)
})

test_that("error messages are plain text", {
  cnd <- simpleError(cli::col_red("red"))
  expect_identical(hera:::conditions_format_message(cnd), "red")
})
