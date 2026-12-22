# 2026- EDG rtemis.org

# Nested progress for the rtemis ecosystem.
#
# Design:
#   * Explicit handle API (`progress_begin()` / `progress_update()` /
#     `progress_end()`) plus a `progress_lapply()` near-drop-in wrapper.
#     Pure R (no ALTREP), so there is no auto-ticking `for` iterator.
#   * Nesting via a stack of active handles in `.rtemis_core_state`;
#     the console shows ONE status line with a breadcrumb of all levels
#     (multi-line ANSI cursor movement is unreliable in RStudio/knitr).
#   * Sink integration: when a message sink is set (see `set_msg_sink()`),
#     every event is forwarded as a structured envelope with
#     `level = "progress"` and node fields, and console rendering is
#     skipped. Sink events fire regardless of verbosity - verbosity gates
#     only the console renderer.

# %% Glyphs and spinner designs --------------------------------------------------------------------
#
# Escaped (`\uXXXX`) so the source stays pure ASCII - see `R/log.R`.

glyph_progress_sep <- "\u203A" # single right-pointing angle quote
glyph_ellipsis <- "\u2026" # horizontal ellipsis
glyph_times <- "\u00D7" # multiplication sign (completed-children chain)

# Shared pulse: a light_orange -> red ping-pong ramp advanced one step per
# actual (post-throttle) draw. Ping-pong (not sawtooth) so it reads as
# pulsing, not blinking. `rtemis_colors` is available at collation time
# because the palette lives in `0_rtemis_color_system.R`, which sorts first.
.progress_pulse_colors <- local({
  ramp <- colorRampPalette(c(
    rtemis_colors[["light_orange"]],
    rtemis_colors[["red"]]
  ))(5L)
  c(ramp, rev(ramp)[-c(1L, 5L)])
})

# Each design is a list of `frames` (glyphs) and `colors` (hex ramp); the
# frame counter indexes both with independent recycling, so designs with
# co-prime lengths (10 frames x 8 colors) repeat only every 40 draws.
.progress_spinners <- list(
  # braille dots
  dots = list(
    frames = c(
      "\u280B",
      "\u2819",
      "\u2839",
      "\u2838",
      "\u283C",
      "\u2834",
      "\u2826",
      "\u2827",
      "\u2807",
      "\u280F"
    ),
    colors = .progress_pulse_colors
  ),
  # static dot (black circle) - color-only animation, no shape motion
  dot = list(
    frames = "\u25CF",
    colors = .progress_pulse_colors
  ),
  # quadrant blocks
  blocks = list(
    frames = c("\u2596", "\u2598", "\u259D", "\u2597"),
    colors = .progress_pulse_colors
  )
)

# Resolve the active spinner design; unknown names fall back to "dots".
.progress_get_spinner <- function() {
  name <- getOption("rtemis.progress_spinner", "dots")
  .progress_spinners[[name]] %||% .progress_spinners[["dots"]]
}


# Format the step counter for display: `current/total` when determinate,
# bare `current` when indeterminate (total NA or 0).
.progress_counts <- function(current, total) {
  if (!is.na(total) && total > 0L) {
    paste0(current, "/", total)
  } else {
    as.character(current)
  }
}


# The 1-based step a live handle is currently working on. `current` counts
# completed steps (that's what ETA and sink events use), so when `current`
# steps are done, the handle is working on step `current + 1`. This is capped
# at `total` so the display shows `n/n` (not `n+1/n`) between the last tick
# and `progress_end()`. For indeterminate handles, `current` is shown as-is.
.progress_in_flight <- function(current, total) {
  if (!is.na(total) && total > 0L) {
    min(current + 1L, total)
  } else {
    current
  }
}


# %% .format_hms() ----------------------------------------------------------------------------------

#' Format seconds as `M:SS` / `H:MM:SS`
#'
#' @param seconds Numeric: Duration in seconds.
#'
#' @return Character: `"0:41"`, `"1:02:41"`, or `"?"` for non-finite input.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.format_hms <- function(seconds) {
  if (!is.finite(seconds)) {
    return("?")
  }
  s <- as.integer(round(seconds))
  h <- s %/% 3600L
  m <- (s %% 3600L) %/% 60L
  sec <- s %% 60L
  if (h > 0L) {
    sprintf("%d:%02d:%02d", h, m, sec)
  } else {
    sprintf("%d:%02d", m, sec)
  }
}


# %% Sink path --------------------------------------------------------------------------------------

#' Forward a progress event to the message sink
#'
#' Builds the enriched envelope (`level = "progress"` plus node fields) and
#' hands it to `.msg_to_sink()`. Fires regardless of verbosity.
#'
#' @param handle `rtemis_progress` handle.
#' @param phase Character: `"start"`, `"update"`, or `"end"`.
#' @param status Character: `"running"`, or at the end `"completed"`,
#'   `"failed"`, or `"aborted"`.
#'
#' @return Logical: TRUE if a sink consumed the event, FALSE if no sink is
#'   registered.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.progress_to_sink <- function(handle, phase, status = "running") {
  counts <- .progress_counts(handle[["current"]], handle[["total"]])
  .msg_to_sink(
    text = paste0(handle[["label"]], " ", counts),
    caller = NA_character_,
    ts = datetime(),
    level = if (identical(status, "failed")) "error" else "info",
    fields = list(
      phase = phase,
      node_id = handle[["id"]],
      parent_id = handle[["parent_id"]],
      kind = handle[["kind"]],
      status = status,
      current = handle[["current"]],
      total = handle[["total"]],
      # `text` above has the counts appended for display; a consumer laying
      # out its own display (e.g. the rtemislive progress panel) wants the
      # label on its own rather than parsing them back apart.
      label = handle[["label"]]
    )
  )
}


# %% Console renderer -------------------------------------------------------------------------------

#' Render the progress status line
#'
#' Pure function (unit-testable): composes the single status line for the
#' given stack of handles - spinner glyph, breadcrumb of `label step/total`
#' per level (the step in flight, i.e. `current + 1` clamped to `total`, so
#' a fresh loop reads `1/n` and a finished one `n/n`), ETA for the innermost
#' level (computed from the completed count). Degrades under `width` in
#' tiers: drop ETA, then truncate the breadcrumb from the left with an
#' ellipsis.
#'
#' @param stack List of `rtemis_progress` handles, outermost first.
#' @param frame Integer: Spinner frame counter (indexes glyphs and colors
#'   with independent recycling).
#' @param width Integer: Maximum visible width of the line.
#' @param output_type Character: `"ansi"`, `"html"`, or `"plain"`.
#' @param now Numeric: Current elapsed wall-clock time, as
#'   `proc.time()[["elapsed"]]`.
#'
#' @return Character: The status line (no `\r`, no trailing padding).
#'
#' @author EDG
#' @keywords internal
#' @noRd
.progress_render <- function(stack, frame, width, output_type, now) {
  spinner <- .progress_get_spinner()
  glyph <- spinner[["frames"]][[(frame %% length(spinner[["frames"]])) + 1L]]
  col <- spinner[["colors"]][[(frame %% length(spinner[["colors"]])) + 1L]]
  dot <- fmt(glyph, col = col, output_type = output_type)
  sep <- gray(
    paste0(" ", glyph_progress_sep, " "),
    output_type = output_type
  )
  levels <- vapply(
    stack,
    function(h) {
      # The status line shows the step in flight (1-based), not the
      # completed count - see `.progress_in_flight()`.
      counts <- .progress_counts(
        .progress_in_flight(h[["current"]], h[["total"]]),
        h[["total"]]
      )
      paste0(
        h[["label"]],
        " ",
        fmt(counts, bold = TRUE, output_type = output_type)
      )
    },
    character(1L)
  )
  # Innermost level: ETA when determinate and in flight, elapsed time when
  # indeterminate (total NA or 0).
  inner <- stack[[length(stack)]]
  tail_info <- NULL
  if (is.na(inner[["total"]]) || inner[["total"]] == 0L) {
    tail_info <- gray(
      .format_hms(now - inner[["t_start"]]),
      output_type = output_type
    )
  } else if (inner[["current"]] > 0L && inner[["current"]] < inner[["total"]]) {
    eta <- (now - inner[["t_start"]]) /
      inner[["current"]] *
      (inner[["total"]] - inner[["current"]])
    tail_info <- gray(
      paste0("ETA ", .format_hms(eta)),
      output_type = output_type
    )
  }
  compose <- function(lvls, truncated, with_tail) {
    paste0(
      dot,
      " ",
      if (truncated) {
        gray(paste0(glyph_ellipsis, " "), output_type = output_type)
      },
      paste(lvls, collapse = sep),
      if (with_tail && !is.null(tail_info)) paste0(" ", tail_info)
    )
  }
  visible_width <- function(x) nchar(strip_ansi(x), type = "width")
  line <- compose(levels, truncated = FALSE, with_tail = TRUE)
  if (visible_width(line) <= width) {
    return(line)
  }
  # Tier 1: drop ETA / elapsed.
  line <- compose(levels, truncated = FALSE, with_tail = FALSE)
  if (visible_width(line) <= width) {
    return(line)
  }
  # Tier 2: drop outer levels from the left.
  for (k in seq_len(length(levels) - 1L)) {
    line <- compose(
      levels[(k + 1L):length(levels)],
      truncated = TRUE,
      with_tail = FALSE
    )
    if (visible_width(line) <= width) {
      return(line)
    }
  }
  # Last resort: hard-truncate the plain-text innermost line so no ANSI
  # escape is cut mid-sequence.
  plain_line <- strip_ansi(
    compose(
      levels[[length(levels)]],
      truncated = length(levels) > 1L,
      with_tail = FALSE
    )
  )
  substr(plain_line, 1L, width)
}


#' Draw the progress status line in an interactive console
#'
#' Returns without drawing in noninteractive sessions or during knitting.
#' Side-effecting wrapper around `.progress_render()`: closes any pending
#' `msgstart()` line, rewrites the status line in place with `\r`, and pads
#' with trailing spaces to the previous frame's visible width so leftover
#' characters are overprinted (`\033[K` is unreliable in the RStudio
#' console). Advances the spinner frame and updates draw state.
#'
#' @return NULL invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.progress_draw <- function() {
  if (!interactive() || isTRUE(getOption("knitr.in.progress"))) {
    return(invisible(NULL))
  }
  stack <- .rtemis_core_state[["progress_stack"]]
  if (length(stack) == 0L) {
    return(invisible(NULL))
  }
  .close_open_line()
  frame <- .rtemis_core_state[["progress_spinner_frame"]]
  now <- proc.time()[["elapsed"]]
  # Cap below the console width: a wrapped line breaks `\r` clearing.
  width <- max(20L, as.integer(getOption("width", 80L)) - 1L)
  line <- .progress_render(
    stack,
    frame = frame,
    width = width,
    output_type = stack[[length(stack)]][["output_type"]],
    now = now
  )
  new_width <- nchar(strip_ansi(line), type = "width")
  pad <- max(0L, .rtemis_core_state[["progress_last_width"]] - new_width)
  .progress_write(paste0("\r", line, strrep(" ", pad)))
  .rtemis_core_state[["progress_spinner_frame"]] <- frame + 1L
  .rtemis_core_state[["progress_visible"]] <- TRUE
  .rtemis_core_state[["progress_last_width"]] <- new_width
  .rtemis_core_state[["progress_last_draw"]] <- now
  invisible(NULL)
}


#' Summary segments a completed handle contributes to its parent
#'
#' The completion line of a parent can report fully completed nested loops as
#' a multiplication chain (`Outer 2/2 x Tuning 4/4`). A handle contributes its
#' own `label total/total` segment - but only when it is determinate and ran
#' to completion - followed by the (already validated) segments of its own
#' children, so deeper nesting chains recursively.
#'
#' @param handle `rtemis_progress` handle, ending with `status = "completed"`.
#'
#' @return List of `list(label, total)` segments, or NULL when the handle
#'   cannot be summarized honestly (indeterminate or incomplete).
#'
#' @author EDG
#' @keywords internal
#' @noRd
.progress_segments <- function(handle) {
  if (
    is.na(handle[["total"]]) ||
      handle[["total"]] <= 0L ||
      handle[["current"]] != handle[["total"]]
  ) {
    return(NULL)
  }
  segments <- list(list(label = handle[["label"]], total = handle[["total"]]))
  cs <- handle[["child_summary"]]
  if (is.list(cs) && isTRUE(cs[["valid"]])) {
    segments <- c(segments, cs[["segments"]])
  }
  segments
}


#' Record a completed child on its parent handle
#'
#' Called from `progress_end()` when the ending handle's parent is still on
#' the stack. The parent keeps a single `child_summary`: the segments of the
#' first completed child, kept only while every subsequent child run
#' reports identical segments (same label, same total, same nested chain).
#' Any inconsistency - varying totals, sibling labels, indeterminate or
#' partially completed children, non-`"completed"` ends - invalidates the summary,
#' so the parent's completion line never claims a multiplication that did not
#' happen.
#'
#' @param parent `rtemis_progress` handle still on the stack.
#' @param child `rtemis_progress` handle being ended.
#' @param status Character: The child's end status.
#'
#' @return NULL invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.progress_record_child <- function(parent, child, status) {
  segments <- if (status == "completed") .progress_segments(child) else NULL
  cs <- parent[["child_summary"]]
  if (is.null(segments)) {
    parent[["child_summary"]] <- list(valid = FALSE)
  } else if (is.null(cs)) {
    parent[["child_summary"]] <- list(valid = TRUE, segments = segments)
  } else if (isTRUE(cs[["valid"]]) && !identical(cs[["segments"]], segments)) {
    parent[["child_summary"]] <- list(valid = FALSE)
  }
  invisible(NULL)
}


#' Print the permanent completion line for a finished handle
#'
#' Appends the completed-children chain (`x Tuning 4/4`) when the handle's
#' `child_summary` is valid - see `.progress_record_child()`.
#'
#' @param handle `rtemis_progress` handle (already closed).
#' @param status Character: `"completed"`, `"failed"`, or `"aborted"`.
#'
#' @return NULL invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.progress_completion_line <- function(handle, status) {
  elapsed <- proc.time()[["elapsed"]] - handle[["t_start"]]
  counts <- .progress_counts(handle[["current"]], handle[["total"]])
  chain <- ""
  cs <- handle[["child_summary"]]
  if (status == "completed" && is.list(cs) && isTRUE(cs[["valid"]])) {
    chain <- paste(
      vapply(
        cs[["segments"]],
        function(s) {
          paste0(
            " ",
            glyph_times,
            " ",
            s[["label"]],
            " ",
            s[["total"]],
            "/",
            s[["total"]]
          )
        },
        character(1L)
      ),
      collapse = ""
    )
  }
  if (status == "completed") {
    # glyph <- glyph_success
    glyph <- checkmark(col = NULL, output_type = handle[["output_type"]])
    # col <- col_success
    col <- NULL
    verb <- "completed in"
  } else {
    glyph <- glyph_error
    col <- col_error
    verb <- paste(status, "after")
  }
  msg0(
    glyph,
    " ",
    handle[["label"]],
    " ",
    counts,
    chain,
    " ",
    verb,
    " ",
    .format_hms(elapsed),
    caller = NA_character_,
    format_fn = function(x) {
      fmt(x, col = col, output_type = handle[["output_type"]])
    },
    verbosity = 1L
  )
  invisible(NULL)
}


# %% progress_begin() -------------------------------------------------------------------------------

#' Begin a progress node
#'
#' Creates a progress handle, pushes it on the active-progress stack (nesting
#' under the current innermost handle, if any), emits a `status = "start"`
#' sink event when a message sink is set (see [set_msg_sink()]), and renders
#' the console status line otherwise.
#'
#' @details
#' The console renderer writes a single status line rewritten in place, with
#' a color-pulsing spinner and a breadcrumb of all active levels, e.g.
#' `Outer resamples 2/5 > Tuning 7/30 ETA 0:41`. Each level shows the step
#' currently in flight (1-based), so a loop counts `1/n` through `n/n`;
#' the ETA is computed from completed steps. Animation requires an interactive
#' session with `getOption("knitr.in.progress")` other than `TRUE`. With
#' `"ansi"` output, noninteractive and knitted runs retain the outermost
#' completion line. Non-`"ansi"` output gets one begin line and one completion
#' line per handle. Two options control rendering:
#'
#' - `rtemis.progress_throttle`: Minimum seconds between redraws and between
#'   sink `"update"` events (default `0.1`). Begin/end events always fire;
#'   set to `0` to emit every tick.
#' - `rtemis.progress_spinner`: Spinner design - one of `"dots"` (braille
#'   dots, default), `"dot"` (static dot, color-only animation), or
#'   `"blocks"` (quadrant blocks). All designs share the palette color pulse
#'   (`light_orange` to `red`).
#'
#' Sink events fire regardless of verbosity; verbosity gates only the
#' console renderer.
#'
#' **Known limitation**: output written directly to stdout by code running
#' inside a progress loop (`cat()`, `print()`, verbose third-party
#' routines) is not intercepted and will collide with the status line.
#' Output through `msg()` and the other rtemis writers clears the line
#' automatically, and [progress_lapply()] additionally clears it for any
#' `message()`/`warning()` condition raised by user code. For raw stdout
#' writes, call [progress_clear()] first or silence the routine
#' (`capture.output()`, `verbose = 0`).
#'
#' @param total Integer: Total number of steps, or `NA` for indeterminate
#'   progress. Must be non-negative.
#' @param label Character: Display label for this progress node.
#' @param kind Character: Node kind forwarded in the sink envelope (e.g.
#'   `"tune"`, `"grid_cell"`).
#' @param id Character or NULL: Node id for the sink envelope. Auto-generated
#'   (`"pb1"`, `"pb2"`, ...) when NULL; pass an execution-graph node id to
#'   correlate progress with other node events.
#' @param parent_id Character or NULL: Parent id reported in the sink envelope
#'   when this handle is the outermost one on the stack. Lets a caller graft
#'   its progress nodes onto an enclosing execution graph (e.g. rtemis passes
#'   the node its loop is running inside), so a consumer reading both streams
#'   reconstructs one tree. Ignored when the handle nests inside another
#'   handle, whose id is then the parent.
#' @param verbosity Integer or NULL: Overrides `get_verbosity()` when
#'   supplied. Gates only the console renderer, never sink events.
#' @param package Character or NULL: Package name for verbosity override
#'   lookup (e.g. `"rtemis"`).
#' @param output_type Character or NULL: `"ansi"`, `"html"`, or `"plain"`;
#'   resolved via [get_output_type()] when NULL (`"ansi"` in interactive
#'   sessions, `"plain"` otherwise). Animation requires `"ansi"` output in an
#'   interactive session outside knitting.
#'
#' @return An `rtemis_progress` handle (environment), invisibly. Pass it to
#'   [progress_update()] and [progress_end()].
#'
#' @author EDG
#' @family progress
#' @export
#'
#' @examples
#' h <- progress_begin(3L, label = "Fitting", output_type = "plain")
#' progress_update(h)
#' progress_end(h)
progress_begin <- function(
  total,
  label = "Progress",
  kind = "progress",
  id = NULL,
  parent_id = NULL,
  verbosity = NULL,
  package = NULL,
  output_type = NULL
) {
  if (length(total) != 1L) {
    abort(
      "`total` must be a single non-negative number or NA, not length ",
      length(total),
      ".",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  if (!is.na(total) && (!is.numeric(total) || total < 0)) {
    abort(
      "`total` must be a single non-negative number or NA.",
      class = c("rtemis_range_error", "rtemis_input_error")
    )
  }
  total <- as.integer(total)
  if (!is.character(label) || length(label) != 1L) {
    abort(
      "`label` must be a single character string.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (is.null(id)) {
    n <- .rtemis_core_state[["progress_id_counter"]] + 1L
    .rtemis_core_state[["progress_id_counter"]] <- n
    id <- paste0("pb", n)
  } else if (!is.character(id) || length(id) != 1L) {
    abort(
      "`id` must be a single character string or NULL.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (
    !is.null(parent_id) && (!is.character(parent_id) || length(parent_id) != 1L)
  ) {
    abort(
      "`parent_id` must be a single character string or NULL.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  stack <- .rtemis_core_state[["progress_stack"]]
  # An enclosing handle is the parent whatever the caller says: it is the loop
  # this one actually nests inside. `parent_id` only fills the outermost slot.
  parent_id <- if (length(stack) > 0L) {
    stack[[length(stack)]][["id"]]
  } else {
    parent_id %||% NA_character_
  }
  handle <- new.env(parent = emptyenv())
  handle[["id"]] <- id
  handle[["parent_id"]] <- parent_id
  handle[["label"]] <- label
  handle[["kind"]] <- kind
  handle[["total"]] <- total
  handle[["current"]] <- 0L
  handle[["t_start"]] <- proc.time()[["elapsed"]]
  handle[["t_last_sink"]] <- handle[["t_start"]]
  handle[["child_summary"]] <- NULL
  handle[["closed"]] <- FALSE
  handle[["v"]] <- verbosity %||% get_verbosity(package)
  # A nested node shares the parent's single status line rather than adding
  # output, so console visibility is decided by the node it nests under
  # (and thus, by the root of the stack): callers routinely decrement
  # verbosity for inner code paths (e.g. per-fold train()), and that must
  # not blank the breadcrumb of a visible display - while a node under a
  # silenced root must stay silent even if its own verbosity resolves
  # higher, so it never redraws a line the root will never clear.
  if (length(stack) > 0L) {
    handle[["v"]] <- stack[[length(stack)]][["v"]]
  }
  handle[["output_type"]] <- get_output_type(output_type)
  class(handle) <- "rtemis_progress"
  .rtemis_core_state[["progress_stack"]] <- c(stack, list(handle))

  # Sink path consumes the event and suppresses console rendering; fires
  # regardless of verbosity.
  if (.progress_to_sink(handle, "start")) {
    return(invisible(handle))
  }
  if (handle[["v"]] >= 1L) {
    if (handle[["output_type"]] == "ansi") {
      .progress_draw()
    } else {
      msg0(
        label,
        " started",
        if (!is.na(total)) paste0(" (total: ", total, ")"),
        caller = NA_character_,
        verbosity = 1L
      )
    }
  }
  invisible(handle)
}


# %% progress_update() ------------------------------------------------------------------------------

#' Update a progress node
#'
#' Advances (or sets) the step counter of an active handle. Emits a throttled
#' `status = "update"` sink event when a message sink is set, or redraws the
#' console status line otherwise. No-op on a closed handle.
#'
#' @param handle `rtemis_progress` handle from [progress_begin()].
#' @param current Integer or NULL: Set the counter to this value. When NULL,
#'   the counter advances by `add`. Clamped to `[0, total]` for determinate
#'   handles.
#' @param add Integer: Increment when `current` is NULL.
#' @param label Character or NULL: Update the display label.
#' @param force Logical: If TRUE, bypass the redraw/sink throttle
#'   (`getOption("rtemis.progress_throttle", 0.1)` seconds).
#'
#' @return The handle, invisibly.
#'
#' @author EDG
#' @family progress
#' @export
#'
#' @examples
#' h <- progress_begin(3L, label = "Fitting", output_type = "plain")
#' progress_update(h)
#' progress_update(h, current = 3L)
#' progress_end(h)
progress_update <- function(
  handle,
  current = NULL,
  add = 1L,
  label = NULL,
  force = FALSE
) {
  if (!inherits(handle, "rtemis_progress")) {
    abort(
      "`handle` must be an rtemis_progress handle from progress_begin().",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (isTRUE(handle[["closed"]])) {
    return(invisible(handle))
  }
  if (!is.null(label) && (!is.character(label) || length(label) != 1L)) {
    abort(
      "`label` must be a single character string or NULL.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (
    !is.null(current) &&
      (!is.numeric(current) || length(current) != 1L || is.na(current))
  ) {
    abort(
      "`current` must be a single non-missing number or NULL.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (!is.numeric(add) || length(add) != 1L || is.na(add)) {
    abort(
      "`add` must be a single non-missing number.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (!is.null(label)) {
    handle[["label"]] <- label
  }
  cur <- if (is.null(current)) {
    handle[["current"]] + as.integer(add)
  } else {
    as.integer(current)
  }
  cur <- max(0L, cur)
  if (!is.na(handle[["total"]])) {
    cur <- min(cur, handle[["total"]])
  }
  handle[["current"]] <- cur
  now <- proc.time()[["elapsed"]]
  throttle <- as.numeric(getOption("rtemis.progress_throttle", 0.1))
  at_end <- !is.na(handle[["total"]]) && cur >= handle[["total"]]
  if (!is.null(.rtemis_core_state[["msg_sink"]])) {
    # Throttle sink "update" events too, so tight loops don't flood the
    # consumer (e.g. a WebSocket); the final total always fires.
    if (force || at_end || now - handle[["t_last_sink"]] >= throttle) {
      .progress_to_sink(handle, "update")
      handle[["t_last_sink"]] <- now
    }
    return(invisible(handle))
  }
  if (handle[["v"]] >= 1L && handle[["output_type"]] == "ansi") {
    if (
      force ||
        at_end ||
        now - .rtemis_core_state[["progress_last_draw"]] >= throttle
    ) {
      .progress_draw()
    }
  }
  invisible(handle)
}


# %% progress_end() ---------------------------------------------------------------------------------

#' End a progress node
#'
#' Closes the handle, pops it off the active-progress stack, and emits a
#' final sink event or console output. Ending a handle that is not the
#' innermost auto-closes everything nested above it as `"aborted"` (their
#' sink events fire), so the stack stays consistent. No-op on an already
#' closed handle.
#'
#' In `"ansi"` mode, including noninteractive and knitted runs, only the
#' outermost end prints a permanent completion line (`label n/total completed in 0:41`).
#' Inner-level ends redraw the remaining breadcrumb in interactive sessions
#' outside knitting.
#' Non-`"ansi"` output prints a completion line per handle.
#'
#' When nested loops complete uniformly, the completion line reports them as
#' a multiplication chain, e.g. `Outer 2/2 x Tuning 24/24 completed in 0:41`. A
#' nested level is included only when every one of its runs completed with
#' `status = "completed"`, reached its total, and had the same label and total as
#' its sibling runs; otherwise the chain is omitted rather than reporting a
#' misleading count. Deeper nesting chains recursively.
#'
#' @param handle `rtemis_progress` handle from [progress_begin()].
#' @param status Character: `"completed"`, `"failed"`, or `"aborted"`.
#'
#' @return NULL invisibly.
#'
#' @author EDG
#' @family progress
#' @export
#'
#' @examples
#' h <- progress_begin(2L, label = "Fitting", output_type = "plain")
#' progress_update(h)
#' progress_end(h)
progress_end <- function(handle, status = c("completed", "failed", "aborted")) {
  status <- compat_progress_status(status)
  status <- match.arg(status)
  if (!inherits(handle, "rtemis_progress")) {
    abort(
      "`handle` must be an rtemis_progress handle from progress_begin().",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (isTRUE(handle[["closed"]])) {
    return(invisible(NULL))
  }
  stack <- .rtemis_core_state[["progress_stack"]]
  pos <- Position(function(h) identical(h, handle), stack)
  if (!is.na(pos) && pos < length(stack)) {
    for (above in rev(stack[(pos + 1L):length(stack)])) {
      dbg(
        "progress_end: auto-closing nested progress '",
        above[["label"]],
        "' as aborted."
      )
      progress_end(above, status = "aborted")
    }
  }
  handle[["closed"]] <- TRUE
  stack <- .rtemis_core_state[["progress_stack"]]
  pos <- Position(function(h) identical(h, handle), stack)
  if (!is.na(pos)) {
    .rtemis_core_state[["progress_stack"]] <- stack[-pos]
  }
  # Report this run to the parent for its completed-children chain.
  stack <- .rtemis_core_state[["progress_stack"]]
  if (length(stack) > 0L) {
    parent <- stack[[length(stack)]]
    if (identical(parent[["id"]], handle[["parent_id"]])) {
      .progress_record_child(parent, handle, status)
    }
  }
  if (.progress_to_sink(handle, "end", status)) {
    return(invisible(NULL))
  }
  if (handle[["v"]] >= 1L) {
    if (handle[["output_type"]] == "ansi") {
      .clear_progress_line()
      if (length(.rtemis_core_state[["progress_stack"]]) == 0L) {
        .progress_completion_line(handle, status)
      } else {
        .progress_draw()
      }
    } else {
      .progress_completion_line(handle, status)
    }
  }
  invisible(NULL)
}


# %% progress_lapply() ------------------------------------------------------------------------------

#' `lapply` with progress
#'
#' Drop-in replacement for [lapply()] that reports progress after each
#' element: begins a progress node, ticks once per element, and ends the
#' node. Nested calls produce a nested breadcrumb on the console (and
#' `parent_id`-chained sink events). If `fn` throws, the node is ended with
#' `status = "failed"` before the condition propagates, so nested wrappers
#' unwind cleanly.
#'
#' `message()` and `warning()` conditions signalled by `fn` (or anything it
#' calls) are intercepted by a calling handler that clears the status line
#' before the text is printed, then lets normal handling proceed - so
#' third-party verbose output lands on a clean line. Direct stdout writes
#' (`cat()`, `print()`) cannot be intercepted; see [progress_clear()].
#'
#' @param X Vector or list: Elements to iterate over, as in [lapply()].
#' @param FUN Function: Applied to each element of `X`. Named `X`/`FUN` to
#'   match [lapply()], so arguments forwarded through `...` (commonly `x`)
#'   never collide with the wrapper's own parameters.
#' @param ... Additional arguments passed to `FUN`.
#' @param label Character: Display label for the progress node.
#' @param kind Character: Node kind forwarded in the sink envelope.
#' @param parent_id Character or NULL: Parent id for the sink envelope when
#'   this is the outermost active handle - see [progress_begin()].
#' @param verbosity Integer or NULL: Overrides `get_verbosity()` when
#'   supplied. Gates only the console renderer, never sink events.
#' @param package Character or NULL: Package name for verbosity override
#'   lookup.
#' @param output_type Character or NULL: `"ansi"`, `"html"`, or `"plain"`;
#'   resolved via [get_output_type()] when NULL.
#'
#' @return List: Exactly what `lapply(X, FUN, ...)` returns.
#'
#' @author EDG
#' @family progress
#' @export
#'
#' @examples
#' sqrts <- progress_lapply(
#'   1:4,
#'   sqrt,
#'   label = "Computing",
#'   output_type = "plain"
#' )
progress_lapply <- function(
  X,
  FUN,
  ...,
  label = "Processing",
  kind = "progress",
  parent_id = NULL,
  verbosity = NULL,
  package = NULL,
  output_type = NULL
) {
  FUN <- match.fun(FUN)
  handle <- progress_begin(
    length(X),
    label = label,
    kind = kind,
    parent_id = parent_id,
    verbosity = verbosity,
    package = package,
    output_type = output_type
  )
  completed <- FALSE
  on.exit(
    if (!completed) {
      progress_end(handle, status = "failed")
    },
    add = TRUE
  )
  out <- lapply(
    X,
    function(el, ...) {
      # Foreign output guard: if `FUN` (or anything it calls) signals a
      # message, warning, error or interrupt, clear the status line first so
      # the text lands on a clean line instead of being appended to the frame.
      # Our own frame writes are marked via `progress_drawing` and skipped. The
      # handler does not touch the condition, so normal handling proceeds.
      #
      # `error` and `interrupt` are handled here rather than left to the
      # `progress_end(status = "failed")` in `on.exit()` above: R's default
      # error printer writes the message at the point the condition is
      # signaled, *before* the stack unwinds, so an on-exit clear runs too
      # late and the error text lands appended to the frame ("... 1/6Error:").
      # A calling handler runs before the default one and does not stop
      # propagation, so the line is clear by the time anything prints.
      res <- withCallingHandlers(
        FUN(el, ...),
        message = .progress_foreign_output,
        warning = .progress_foreign_output,
        error = .progress_foreign_output,
        interrupt = .progress_foreign_output
      )
      progress_update(handle)
      res
    },
    ...
  )
  completed <- TRUE
  progress_end(handle, status = "completed")
  out
}


#' Calling handler for foreign output during `progress_lapply()`
#'
#' Clears the visible status line when user code signals a message or
#' warning, unless the condition is one of our own frame/clear writes
#' (marked by the `progress_drawing` state flag). Never touches the
#' condition itself - default handling proceeds after the line is cleared.
#'
#' @param cond Condition object (ignored beyond its role as a signal).
#'
#' @return NULL invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
.progress_foreign_output <- function(cond) {
  if (!isTRUE(.rtemis_core_state[["progress_drawing"]])) {
    .clear_progress_line()
  }
  invisible(NULL)
}


# %% progress_clear() -------------------------------------------------------------------------------

#' Clear the visible progress status line
#'
#' Escape hatch for code that is about to write raw console output (e.g.
#' `cat()`, `print()`, or a verbose third-party routine) while a progress
#' status line is on screen: clears the line so the output starts clean.
#' The status line reappears on the next [progress_update()]. No-op when
#' nothing is displayed.
#'
#' Not needed for output that goes through `msg()` and the other rtemis
#' writers (they clear automatically), nor for `message()`/`warning()`
#' conditions raised inside [progress_lapply()] (a calling handler clears
#' for those). This exists for the one gap that cannot be intercepted:
#' direct writes to stdout.
#'
#' @return NULL invisibly.
#'
#' @author EDG
#' @family progress
#' @export
#'
#' @examples
#' progress_clear() # no-op when no status line is visible
progress_clear <- function() {
  .clear_progress_line()
}
