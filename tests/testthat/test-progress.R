# test-progress.R

# Internal accessors (tests run against the installed namespace).
.state <- rtemis.core:::.rtemis_core_state
.format_hms <- rtemis.core:::.format_hms
.progress_render <- rtemis.core:::.progress_render
.progress_spinners <- rtemis.core:::.progress_spinners

# Reset shared progress state so tests are order-independent.
reset_progress_state <- function() {
  .state[["progress_stack"]] <- list()
  .state[["progress_visible"]] <- FALSE
  .state[["progress_last_width"]] <- 0L
  .state[["progress_last_draw"]] <- 0
  .state[["progress_spinner_frame"]] <- 0L
}

# Scope session detection to the renderer, including byte-compiled package code.
local_progress_context <- function(
  is_interactive = TRUE,
  .env = parent.frame()
) {
  draw <- rtemis.core:::.progress_draw
  context <- list2env(
    list(interactive = function() is_interactive),
    parent = environment(draw)
  )
  draw <- eval(call("function", formals(draw), body(draw)), envir = context)
  local_mocked_bindings(
    .progress_draw = draw,
    .package = "rtemis.core",
    .env = .env
  )
}

# Fake renderer input: `.progress_render()` only reads fields via `[[`.
fake_handle <- function(label, current, total, t_start = 0) {
  list(label = label, current = current, total = total, t_start = t_start)
}

glyph_dots1 <- "\u280B" # first braille frame
glyph_dot <- "\u25CF" # static dot
sep <- "\u203A"
ellipsis <- "\u2026"
times <- "\u00D7"


# .format_hms ----
test_that(".format_hms() formats seconds, minutes, hours", {
  expect_equal(.format_hms(0), "0:00")
  expect_equal(.format_hms(41), "0:41")
  expect_equal(.format_hms(61), "1:01")
  expect_equal(.format_hms(3761), "1:02:41")
  expect_equal(.format_hms(59.6), "1:00")
})

test_that(".format_hms() returns '?' for non-finite input", {
  expect_equal(.format_hms(Inf), "?")
  expect_equal(.format_hms(NA_real_), "?")
  expect_equal(.format_hms(NaN), "?")
})


# Spinner designs ----
test_that(".progress_spinners registry has frames and pulse colors", {
  expect_named(.progress_spinners, c("dots", "dot", "blocks"))
  for (design in .progress_spinners) {
    expect_true(length(design[["frames"]]) >= 1L)
    expect_length(design[["colors"]], 8L)
    # Ping-pong ramp: light_orange endpoint first, red endpoint mid-cycle.
    expect_equal(
      toupper(design[["colors"]][[1L]]),
      toupper(rtemis_colors[["light_orange"]])
    )
    expect_equal(
      toupper(design[["colors"]][[5L]]),
      toupper(rtemis_colors[["red"]])
    )
  }
  expect_length(.progress_spinners[["dots"]][["frames"]], 10L)
  expect_length(.progress_spinners[["dot"]][["frames"]], 1L)
})


# .progress_render ----
test_that(".progress_render() composes a nested breadcrumb with ETA", {
  stack <- list(
    fake_handle("Outer", 2L, 5L),
    fake_handle("Tuning", 7L, 30L, t_start = 0)
  )
  line <- .progress_render(
    stack,
    frame = 0L,
    width = 100L,
    output_type = "plain",
    now = 10
  )
  # Breadcrumb shows the step in flight (completed + 1); ETA uses the
  # completed count: elapsed 10s over 7/30 steps -> 10 / 7 * 23 = 32.86 -> 0:33
  expect_equal(
    line,
    paste0(glyph_dots1, " Outer 3/5 ", sep, " Tuning 8/30 ETA 0:33")
  )
})


test_that(".progress_render() clamps the in-flight step to total", {
  # Between the last tick (current = total) and progress_end() the line
  # must read n/n, not n+1/n.
  stack <- list(fake_handle("Outer", 5L, 5L))
  line <- .progress_render(
    stack,
    frame = 0L,
    width = 100L,
    output_type = "plain",
    now = 10
  )
  expect_equal(line, paste0(glyph_dots1, " Outer 5/5"))
})

test_that(".progress_render() renders indeterminate totals with elapsed time", {
  stack <- list(fake_handle("Scanning", 7L, NA_integer_, t_start = 0))
  line <- .progress_render(
    stack,
    frame = 0L,
    width = 100L,
    output_type = "plain",
    now = 12
  )
  expect_equal(line, paste0(glyph_dots1, " Scanning 7 0:12"))
  # total = 0 renders the same way
  stack0 <- list(fake_handle("Scanning", 0L, 0L, t_start = 0))
  line0 <- .progress_render(
    stack0,
    frame = 0L,
    width = 100L,
    output_type = "plain",
    now = 12
  )
  expect_false(grepl("/", line0, fixed = TRUE))
})

test_that(".progress_render() cycles spinner glyphs and pulse colors", {
  stack <- list(fake_handle("Work", 1L, 5L))
  render_at <- function(frame, output_type = "plain") {
    .progress_render(
      stack,
      frame = frame,
      width = 100L,
      output_type = output_type,
      now = 1
    )
  }
  # Glyphs cycle with period 10 (plain output isolates the glyph).
  expect_false(identical(render_at(0L), render_at(1L)))
  expect_identical(render_at(0L), render_at(10L))
  # Colors cycle with period 8: light_orange #FDB808 = rgb(253, 184, 8) at
  # frame 0, red #EA384A = rgb(234, 56, 74) at frame 4 (ansi carries color).
  expect_match(render_at(0L, "ansi"), "38;2;253;184;8", fixed = TRUE)
  expect_match(render_at(4L, "ansi"), "38;2;234;56;74", fixed = TRUE)
  expect_match(render_at(8L, "ansi"), "38;2;253;184;8", fixed = TRUE)
})

test_that("rtemis.progress_spinner option selects the design", {
  stack <- list(fake_handle("Work", 1L, 5L))
  op <- options(rtemis.progress_spinner = "dot")
  on.exit(options(op), add = TRUE)
  for (frame in 0:3) {
    line <- .progress_render(
      stack,
      frame = frame,
      width = 100L,
      output_type = "plain",
      now = 1
    )
    expect_equal(substr(line, 1L, 1L), glyph_dot)
  }
  options(rtemis.progress_spinner = "no_such_design")
  line <- .progress_render(
    stack,
    frame = 0L,
    width = 100L,
    output_type = "plain",
    now = 1
  )
  expect_equal(substr(line, 1L, 1L), glyph_dots1)
})

test_that(".progress_render() degrades under narrow widths", {
  stack <- list(
    fake_handle("Outer resamples", 2L, 5L),
    fake_handle("Tuning", 7L, 30L, t_start = 0)
  )
  full <- .progress_render(
    stack,
    frame = 0L,
    width = 100L,
    output_type = "plain",
    now = 10
  )
  expect_match(full, "ETA", fixed = TRUE)
  # Tier 1: ETA dropped.
  no_eta <- .progress_render(
    stack,
    frame = 0L,
    width = 40L,
    output_type = "plain",
    now = 10
  )
  expect_false(grepl("ETA", no_eta, fixed = TRUE))
  expect_match(no_eta, "Outer resamples", fixed = TRUE)
  # Tier 2: outer level dropped, ellipsis marker added.
  truncated <- .progress_render(
    stack,
    frame = 0L,
    width = 25L,
    output_type = "plain",
    now = 10
  )
  expect_false(grepl("Outer", truncated, fixed = TRUE))
  expect_match(truncated, ellipsis, fixed = TRUE)
  expect_match(truncated, "Tuning 8/30", fixed = TRUE)
  # Last resort: hard truncation to width.
  tiny <- .progress_render(
    stack,
    frame = 0L,
    width = 10L,
    output_type = "plain",
    now = 10
  )
  expect_lte(nchar(tiny), 10L)
})


# Console output: captured sessions ----
for (context in c("noninteractive", "knitr")) {
  test_that(paste(context, "retains results and summaries without redraws"), {
    is_interactive <- identical(context, "knitr")
    # testthat defers through withr, which calls knitr::knit_global() while
    # knitr.in.progress is TRUE.
    if (is_interactive) {
      skip_if_not_installed("knitr")
    }
    local_progress_context(is_interactive = is_interactive)
    op <- options(
      knitr.in.progress = is_interactive,
      rtemis.output_type = "ansi",
      rtemis.progress_throttle = 0
    )
    on.exit(options(op), add = TRUE)
    reset_progress_state()
    on.exit(reset_progress_state(), add = TRUE)
    msgs <- capture_messages({
      result <- progress_lapply(
        1:2,
        function(i) {
          progress_lapply(
            1:3,
            function(j) {
              if (i == 1L && j == 1L) {
                msg("Retained message", caller = NA_character_)
              }
              i * j
            },
            label = "Tuning"
          )
        },
        label = "Outer"
      )
    })
    expect_identical(result, list(list(1L, 2L, 3L), list(2L, 4L, 6L)))
    expect_equal(sum(grepl("completed in", msgs, fixed = TRUE)), 1L)
    raw <- paste(msgs, collapse = "")
    expect_false(grepl("\r", raw, fixed = TRUE))
    expect_match(raw, "\033[", fixed = TRUE)
    expect_match(strip_ansi(raw), "Retained message", fixed = TRUE)
    expect_match(
      strip_ansi(raw),
      paste0("Outer 2/2 ", times, " Tuning 3/3 completed in"),
      fixed = TRUE
    )
    expect_identical(.state[["progress_spinner_frame"]], 0L)
    expect_identical(.state[["progress_last_draw"]], 0)
    expect_false(.state[["progress_visible"]])
    expect_length(.state[["progress_stack"]], 0L)
  })
}

test_that("knitted noninteractive runs retain structured progress events", {
  skip_if_not_installed("knitr")
  local_progress_context(is_interactive = FALSE)
  op <- options(knitr.in.progress = TRUE, rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  reset_progress_state()
  on.exit(reset_progress_state(), add = TRUE)
  events <- list()
  with_msg_sink(function(event) events[[length(events) + 1L]] <<- event, {
    expect_silent({
      result <- progress_lapply(
        1:2,
        identity,
        label = "Work",
        output_type = "ansi"
      )
    })
  })
  expect_identical(result, list(1L, 2L))
  expect_identical(
    vapply(events, function(event) event[["phase"]], character(1L)),
    c("start", "update", "update", "end")
  )
  expect_identical(
    vapply(events, function(event) event[["status"]], character(1L)),
    c("running", "running", "running", "completed")
  )
  expect_equal(events[[4L]][["current"]], 2L)
  expect_equal(events[[4L]][["total"]], 2L)
  expect_length(.state[["progress_stack"]], 0L)
})


# Console output: ansi ----
test_that("ansi mode rewrites one status line and prints a completion line", {
  local_progress_context()
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages({
    h <- progress_begin(2L, label = "Work", output_type = "ansi")
    progress_update(h)
    progress_update(h)
    progress_end(h)
  })
  raw <- paste(msgs, collapse = "")
  stripped <- strip_ansi(raw)
  expect_match(raw, "\r", fixed = TRUE)
  expect_match(stripped, "Work 1/2", fixed = TRUE)
  expect_match(stripped, "Work 2/2", fixed = TRUE)
  expect_match(stripped, "completed in", fixed = TRUE)
  expect_length(.state[["progress_stack"]], 0L)
  expect_false(.state[["progress_visible"]])
})

test_that("inner progress_end() does not print a completion line in ansi mode", {
  local_progress_context()
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages({
    outer <- progress_begin(2L, label = "Outer", output_type = "ansi")
    inner <- progress_begin(2L, label = "Inner", output_type = "ansi")
    progress_update(inner)
    progress_end(inner)
    progress_update(outer)
    progress_update(outer)
    progress_end(outer)
  })
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  # Nested breadcrumb was drawn (in-flight steps: outer on 1/2, inner on 1/2).
  expect_match(
    stripped,
    paste0("Outer 1/2 ", sep, " Inner 1/2"),
    fixed = TRUE
  )
  # Only the outermost end prints "completed in".
  expect_length(gregexpr("completed in", stripped, fixed = TRUE)[[1L]], 1L)
  expect_match(stripped, "Outer 2/2 completed in", fixed = TRUE)
})


# Console output: plain ----
test_that("plain mode prints begin and completion lines, no line rewriting", {
  reset_progress_state()
  msgs <- capture_messages({
    h <- progress_begin(2L, label = "Work", output_type = "plain")
    progress_update(h)
    progress_update(h)
    progress_end(h)
  })
  raw <- paste(msgs, collapse = "")
  stripped <- strip_ansi(raw)
  expect_false(grepl("\r", raw, fixed = TRUE))
  expect_match(stripped, "Work started (total: 2)", fixed = TRUE)
  expect_match(stripped, "Work 2/2 completed in", fixed = TRUE)
})

test_that("plain mode reports error status", {
  reset_progress_state()
  msgs <- capture_messages({
    h <- progress_begin(2L, label = "Work", output_type = "plain")
    progress_update(h)
    progress_end(h, status = "failed")
  })
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(stripped, "Work 1/2 failed after", fixed = TRUE)
})

test_that("verbosity 0 silences console output", {
  reset_progress_state()
  expect_silent({
    h <- progress_begin(
      2L,
      label = "Quiet",
      verbosity = 0L,
      output_type = "ansi"
    )
    progress_update(h, force = TRUE)
    progress_end(h)
  })
})


# Verbosity inheritance ----
test_that("nested node inherits console visibility from a visible parent", {
  local_progress_context()
  # Callers routinely decrement verbosity for inner code paths (e.g.
  # per-fold train()); the nested node must still enrich the breadcrumb.
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages({
    outer <- progress_begin(
      2L,
      label = "Outer",
      verbosity = 1L,
      output_type = "ansi"
    )
    inner <- progress_begin(
      2L,
      label = "Inner",
      verbosity = 0L,
      output_type = "ansi"
    )
    progress_update(inner)
    progress_end(inner)
    progress_update(outer, current = 2L)
    progress_end(outer)
  })
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(
    stripped,
    paste0("Outer 1/2 ", sep, " Inner 1/2"),
    fixed = TRUE
  )
  expect_match(stripped, "Outer 2/2", fixed = TRUE)
})

test_that("nested node stays silent under a silenced root", {
  local_progress_context()
  # A silenced root never clears the status line nor prints a completion
  # line, so a nested node must not draw even if its own verbosity resolves
  # higher - otherwise it would resurrect silenced output and leave a stale
  # status line behind.
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  expect_silent({
    outer <- progress_begin(
      2L,
      label = "Outer",
      verbosity = 0L,
      output_type = "ansi"
    )
    inner <- progress_begin(
      2L,
      label = "Inner",
      verbosity = 1L,
      output_type = "ansi"
    )
    progress_update(inner, force = TRUE)
    progress_end(inner)
    progress_update(outer, force = TRUE)
    progress_end(outer)
  })
  reset_progress_state()
})


# Sink envelopes ----
test_that("progress events emit enriched sink envelopes with parent chaining", {
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  captured <- list()
  with_msg_sink(
    function(m) captured[[length(captured) + 1L]] <<- m,
    expect_silent({
      outer <- progress_begin(
        2L,
        label = "Outer",
        kind = "resample",
        output_type = "plain"
      )
      inner <- progress_begin(
        3L,
        label = "Inner",
        id = "node42",
        output_type = "plain"
      )
      progress_update(inner)
      progress_end(inner)
      progress_update(outer)
      progress_end(outer)
    })
  )
  expect_length(captured, 6L)
  phases <- vapply(captured, function(m) m[["phase"]], character(1L))
  expect_equal(phases, c("start", "start", "update", "end", "update", "end"))
  statuses <- vapply(captured, function(m) m[["status"]], character(1L))
  expect_equal(
    statuses,
    c("running", "running", "running", "completed", "running", "completed")
  )
  levels <- vapply(captured, function(m) m[["level"]], character(1L))
  expect_true(all(levels == "info"))
  # id override and parent chaining
  expect_equal(captured[[2L]][["node_id"]], "node42")
  expect_equal(captured[[2L]][["parent_id"]], captured[[1L]][["node_id"]])
  expect_true(is.na(captured[[1L]][["parent_id"]]))
  # counters and kind
  expect_equal(captured[[1L]][["kind"]], "resample")
  expect_equal(captured[[3L]][["current"]], 1L)
  expect_equal(captured[[3L]][["total"]], 3L)
  expect_equal(captured[[3L]][["text"]], "Inner 1/3")
  # `label` ships separately from `text`, which has the counts appended
  expect_equal(captured[[3L]][["label"]], "Inner")
})

test_that("`parent_id` fills the outermost slot and is ignored when nested", {
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  captured <- list()
  with_msg_sink(
    function(m) captured[[length(captured) + 1L]] <<- m,
    expect_silent({
      outer <- progress_begin(
        2L,
        label = "Outer",
        parent_id = "n7",
        output_type = "plain"
      )
      inner <- progress_begin(
        3L,
        label = "Inner",
        # An enclosing handle wins: this loop nests inside `outer`, whatever
        # graph node the caller names.
        parent_id = "n9",
        output_type = "plain"
      )
      progress_end(inner)
      progress_end(outer)
    })
  )
  expect_equal(captured[[1L]][["parent_id"]], "n7")
  expect_equal(captured[[2L]][["parent_id"]], captured[[1L]][["node_id"]])
  reset_progress_state()
})

test_that("progress_begin() rejects a malformed parent_id", {
  reset_progress_state()
  expect_error(
    progress_begin(2L, parent_id = c("a", "b"), output_type = "plain"),
    class = "rtemis_type_error"
  )
  reset_progress_state()
})

test_that("sink events fire regardless of verbosity", {
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  captured <- list()
  with_msg_sink(
    function(m) captured[[length(captured) + 1L]] <<- m,
    {
      h <- progress_begin(
        2L,
        label = "Quiet",
        verbosity = 0L,
        output_type = "plain"
      )
      progress_update(h)
      progress_end(h)
    }
  )
  expect_length(captured, 3L)
})

test_that("sink update events are throttled; begin/end/final always fire", {
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 60)
  on.exit(options(op), add = TRUE)
  captured <- list()
  with_msg_sink(
    function(m) captured[[length(captured) + 1L]] <<- m,
    {
      h <- progress_begin(10L, label = "Fast", output_type = "plain")
      for (i in 1:5) {
        progress_update(h)
      }
      progress_update(h, force = TRUE)
      progress_update(h, current = 10L)
      progress_end(h)
    }
  )
  phases <- vapply(captured, function(m) m[["phase"]], character(1L))
  # 5 throttled updates dropped; forced update, final-total update, and
  # begin/end all fire.
  expect_equal(phases, c("start", "update", "update", "end"))
  expect_equal(captured[[3L]][["current"]], 10L)
})


# Handle behavior and edge cases ----
test_that("progress_begin() validates inputs", {
  expect_error(progress_begin(-1L), class = "rtemis_range_error")
  expect_error(progress_begin(c(1L, 2L)), class = "rtemis_length_error")
  expect_error(
    progress_begin(2L, label = 1L),
    class = "rtemis_type_error"
  )
  expect_error(
    progress_begin(2L, id = 1L),
    class = "rtemis_type_error"
  )
  reset_progress_state()
})

test_that("progress_update() validates inputs", {
  reset_progress_state()
  h <- progress_begin(3L, label = "V", verbosity = 0L, output_type = "plain")
  expect_error(progress_update(h, label = 1L), class = "rtemis_type_error")
  expect_error(
    progress_update(h, label = c("a", "b")),
    class = "rtemis_type_error"
  )
  expect_error(progress_update(h, current = "x"), class = "rtemis_type_error")
  expect_error(
    progress_update(h, current = c(1L, 2L)),
    class = "rtemis_type_error"
  )
  expect_error(
    progress_update(h, current = NA_integer_),
    class = "rtemis_type_error"
  )
  expect_error(progress_update(h, add = NA), class = "rtemis_type_error")
  expect_error(progress_update(h, add = c(1L, 2L)), class = "rtemis_type_error")
  # Valid updates still work after rejected ones.
  progress_update(h, current = 2L)
  expect_equal(h[["current"]], 2L)
  progress_end(h)
  reset_progress_state()
})

test_that("plain completion line uses an unformatted glyph", {
  reset_progress_state()
  msgs <- capture_messages({
    h <- progress_begin(2L, label = "Plain", output_type = "plain")
    progress_update(h, current = 2L)
    progress_end(h)
  })
  raw <- paste(msgs, collapse = "")
  # The success glyph must carry no ANSI codes of its own: it must sit
  # directly against the label in the raw (unstripped) output.
  expect_match(raw, "✔ Plain 2/2 completed in", fixed = TRUE)
})

test_that("update clamps to [0, total] and no-ops on closed handles", {
  reset_progress_state()
  h <- progress_begin(
    3L,
    label = "Clamp",
    verbosity = 0L,
    output_type = "plain"
  )
  progress_update(h, current = 99L)
  expect_equal(h[["current"]], 3L)
  progress_update(h, current = -5L)
  expect_equal(h[["current"]], 0L)
  progress_end(h)
  expect_true(h[["closed"]])
  # No-ops after close:
  expect_silent(progress_update(h))
  expect_equal(h[["current"]], 0L)
  expect_null(progress_end(h))
})

test_that("update rejects a foreign handle", {
  expect_error(progress_update(list()), class = "rtemis_type_error")
  expect_error(progress_end(list()), class = "rtemis_type_error")
})

test_that("ending a non-top handle auto-closes nested handles as aborted", {
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  captured <- list()
  with_msg_sink(
    function(m) captured[[length(captured) + 1L]] <<- m,
    {
      outer <- progress_begin(2L, label = "Outer", output_type = "plain")
      inner <- progress_begin(2L, label = "Inner", output_type = "plain")
      progress_end(outer)
      expect_true(inner[["closed"]])
    }
  )
  statuses <- vapply(captured, function(m) m[["status"]], character(1L))
  labels <- vapply(
    captured,
    function(m) sub(" .*", "", m[["text"]]),
    character(1L)
  )
  # Inner aborts before outer completes.
  expect_equal(statuses, c("running", "running", "aborted", "completed"))
  expect_equal(labels, c("Outer", "Inner", "Inner", "Outer"))
  expect_length(.state[["progress_stack"]], 0L)
})


# progress_lapply ----
test_that("progress_lapply() returns exactly what lapply() returns", {
  reset_progress_state()
  x <- c(a = 1, b = 4, c = 9)
  expect_identical(
    progress_lapply(x, sqrt, verbosity = 0L, output_type = "plain"),
    lapply(x, sqrt)
  )
})

test_that("progress_lapply() forwards ... to fn", {
  reset_progress_state()
  expect_identical(
    progress_lapply(
      1:3,
      function(x, mult) x * mult,
      mult = 10L,
      verbosity = 0L,
      output_type = "plain"
    ),
    lapply(1:3, function(x, mult) x * mult, mult = 10L)
  )
})

test_that("progress_lapply() handles empty input", {
  reset_progress_state()
  expect_identical(
    progress_lapply(list(), sqrt, verbosity = 0L, output_type = "plain"),
    list()
  )
  expect_length(.state[["progress_stack"]], 0L)
})

test_that("progress_lapply() ends with error status when fn throws", {
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  captured <- list()
  with_msg_sink(
    function(m) captured[[length(captured) + 1L]] <<- m,
    expect_error(
      progress_lapply(
        1:3,
        function(x) if (x == 2L) stop("boom") else x,
        label = "Boom",
        verbosity = 0L,
        output_type = "plain"
      ),
      "boom"
    )
  )
  statuses <- vapply(captured, function(m) m[["status"]], character(1L))
  expect_equal(statuses[[length(statuses)]], "failed")
  expect_length(.state[["progress_stack"]], 0L)
})

test_that("nested progress_lapply() chains parent ids", {
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  captured <- list()
  with_msg_sink(
    function(m) captured[[length(captured) + 1L]] <<- m,
    progress_lapply(
      1:2,
      function(i) {
        progress_lapply(
          1:2,
          identity,
          label = "Inner",
          output_type = "plain"
        )
      },
      label = "Outer",
      output_type = "plain"
    )
  )
  starts <- Filter(function(m) m[["phase"]] == "start", captured)
  expect_length(starts, 3L)
  outer_id <- starts[[1L]][["node_id"]]
  expect_true(is.na(starts[[1L]][["parent_id"]]))
  expect_equal(starts[[2L]][["parent_id"]], outer_id)
  expect_equal(starts[[3L]][["parent_id"]], outer_id)
})


# Completed-children chain ----
test_that("completion line chains uniformly completed nested loops", {
  reset_progress_state()
  msgs <- capture_messages(
    progress_lapply(
      1:2,
      function(i) {
        progress_lapply(1:3, identity, label = "Inner", output_type = "plain")
      },
      label = "Outer",
      output_type = "plain"
    )
  )
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(
    stripped,
    paste0("Outer 2/2 ", times, " Inner 3/3 completed in"),
    fixed = TRUE
  )
})

test_that("completion chain extends recursively to deeper nesting", {
  reset_progress_state()
  msgs <- capture_messages(
    progress_lapply(
      1:2,
      function(i) {
        progress_lapply(
          1:2,
          function(j) {
            progress_lapply(
              1:3,
              identity,
              label = "C",
              output_type = "plain"
            )
          },
          label = "B",
          output_type = "plain"
        )
      },
      label = "A",
      output_type = "plain"
    )
  )
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(
    stripped,
    paste0("A 2/2 ", times, " B 2/2 ", times, " C 3/3 completed in"),
    fixed = TRUE
  )
})

test_that("completion chain is omitted when inner totals vary", {
  reset_progress_state()
  msgs <- capture_messages(
    progress_lapply(
      1:2,
      function(i) {
        progress_lapply(
          seq_len(2L + i),
          identity,
          label = "Inner",
          output_type = "plain"
        )
      },
      label = "Outer",
      output_type = "plain"
    )
  )
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(stripped, "Outer 2/2 completed in", fixed = TRUE)
  expect_false(grepl(
    paste0("Outer 2/2 ", times),
    stripped,
    fixed = TRUE
  ))
})

test_that("completion chain is omitted when a child does not complete", {
  reset_progress_state()
  msgs <- capture_messages({
    outer <- progress_begin(1L, label = "Outer", output_type = "plain")
    inner <- progress_begin(3L, label = "Inner", output_type = "plain")
    progress_update(inner)
    progress_end(inner) # done at 1/3 - not a full run
    progress_update(outer)
    progress_end(outer)
  })
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(stripped, "Outer 1/1 completed in", fixed = TRUE)
  expect_false(grepl(times, stripped, fixed = TRUE))
})

test_that("completion chain is omitted when a child errors or aborts", {
  reset_progress_state()
  msgs <- capture_messages({
    outer <- progress_begin(1L, label = "Outer", output_type = "plain")
    inner <- progress_begin(2L, label = "Inner", output_type = "plain")
    progress_update(inner)
    progress_update(inner)
    progress_end(inner, status = "failed")
    progress_update(outer)
    progress_end(outer)
  })
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(stripped, "Outer 1/1 completed in", fixed = TRUE)
  expect_false(grepl(times, stripped, fixed = TRUE))
})

test_that("completion chain is omitted for heterogeneous sibling labels", {
  reset_progress_state()
  msgs <- capture_messages({
    outer <- progress_begin(1L, label = "Outer", output_type = "plain")
    a <- progress_begin(2L, label = "Prep", output_type = "plain")
    progress_update(a, current = 2L)
    progress_end(a)
    b <- progress_begin(2L, label = "Tuning", output_type = "plain")
    progress_update(b, current = 2L)
    progress_end(b)
    progress_update(outer)
    progress_end(outer)
  })
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(stripped, "Outer 1/1 completed in", fixed = TRUE)
  expect_false(grepl(times, stripped, fixed = TRUE))
})


# Foreign output during progress_lapply ----
test_that("message() from fn clears the status line and prints intact", {
  local_progress_context()
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages(
    progress_lapply(
      1:2,
      function(i) {
        if (i == 2L) {
          message("foreign chatter")
        }
        i
      },
      label = "Work",
      output_type = "ansi"
    )
  )
  clear_idx <- which(grepl("^\r +\r$", msgs))
  note_idx <- which(grepl("foreign chatter", msgs, fixed = TRUE))
  expect_length(note_idx, 1L)
  # The foreign message is immediately preceded by a clear frame.
  expect_true((note_idx - 1L) %in% clear_idx)
  # Exactly two clears: one for the foreign message, one at progress_end -
  # the handler must not react to our own frame writes.
  expect_length(clear_idx, 2L)
  stripped <- strip_ansi(paste(msgs, collapse = ""))
  expect_match(stripped, "Work 2/2 completed in", fixed = TRUE)
})

test_that("warning() from fn clears the status line", {
  local_progress_context()
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages(suppressWarnings(
    progress_lapply(
      1:2,
      function(i) {
        if (i == 2L) {
          warning("careful")
        }
        i
      },
      label = "Work",
      output_type = "ansi"
    )
  ))
  expect_length(which(grepl("^\r +\r$", msgs)), 2L)
})

test_that("progress_clear() clears a visible line and no-ops otherwise", {
  local_progress_context()
  reset_progress_state()
  expect_silent(progress_clear())
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages({
    h <- progress_begin(2L, label = "Work", output_type = "ansi")
    progress_update(h)
    progress_clear()
    progress_end(h)
  })
  expect_true(any(grepl("^\r +\r$", msgs)))
  expect_false(.state[["progress_visible"]])
  reset_progress_state()
})


# Interplay with msg() ----
test_that("msg() during an active status line clears it first", {
  local_progress_context()
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages({
    h <- progress_begin(3L, label = "Work", output_type = "ansi")
    progress_update(h)
    msg("mid-loop note", caller = "tester")
    progress_end(h)
  })
  # A clear frame (\r + spaces + \r) precedes the msg output.
  expect_true(any(grepl("^\r +\r$", msgs)))
  clear_idx <- which(grepl("^\r +\r$", msgs))[[1L]]
  note_idx <- which(grepl("mid-loop note", msgs, fixed = TRUE))[[1L]]
  expect_lt(clear_idx, note_idx)
  expect_false(.state[["progress_visible"]])
  reset_progress_state()
})


# Errors during progress_lapply() ----
test_that("progress_lapply() clears the status line before an error prints", {
  local_progress_context()
  # R's default error printer writes at the point the condition is signaled,
  # before the stack unwinds, so the clear has to happen in a calling handler
  # rather than in progress_lapply()'s on.exit(). Otherwise the message lands
  # appended to the frame: "... 1/6Error: ...".
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  visible_at_signal <- NA
  visible_mid_run <- FALSE
  suppressMessages(
    tryCatch(
      withCallingHandlers(
        progress_lapply(
          1:3,
          function(i) {
            if (i == 2L) {
              visible_mid_run <<- isTRUE(.state[["progress_visible"]])
              stop("boom")
            }
            i
          },
          label = "Work",
          output_type = "ansi"
        ),
        # Established outside progress_lapply()'s own handler, so this runs
        # after it: by now the line must already be clear.
        error = function(e) {
          visible_at_signal <<- isTRUE(.state[["progress_visible"]])
        }
      ),
      error = function(e) NULL
    )
  )
  expect_true(visible_mid_run)
  expect_false(visible_at_signal)
  reset_progress_state()
})

test_that("progress_lapply() emits a clear frame before uncaught error text", {
  local_progress_context()
  reset_progress_state()
  op <- options(rtemis.progress_throttle = 0)
  on.exit(options(op), add = TRUE)
  msgs <- capture_messages(
    tryCatch(
      progress_lapply(
        1:3,
        function(i) if (i == 2L) stop("boom") else i,
        label = "Work",
        output_type = "ansi"
      ),
      error = function(e) NULL
    )
  )
  # A frame is drawn, then cleared, and nothing is left on screen after.
  expect_true(any(grepl("^\r +\r$", msgs)))
  expect_false(.state[["progress_visible"]])
  reset_progress_state()
})
