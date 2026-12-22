# compat.R
# ::rtemis.core::
# 2026- EDG rtemis.org

# TOC ----
#   rtemis.core-compat
#   prop_float / prop_bag / prop_const
#   optional / enum / optional_logical_scalar
#   check_optional_*
#   compat_progress_status
#   compat_theme_colors / compat_export / compat_call / compat_a3
#
# Names kept for package versions on CRAN that call them (rule: "Names kept for
# released dependents"). Each builds the declaration of its canonical form, or
# behaves as it, except where its documentation states otherwise. New and
# edited code uses the canonical forms.

# %% rtemis.core-compat ----
#' Compatibility forms
#'
#' Names kept for package versions on CRAN that call them. New code uses the
#' canonical forms:
#'
#' - `prop_float()`: [prop_number()].
#' - `prop_bag()`: `prop_map(prop_any())`, with `nullable = TRUE` as its
#'   default.
#' - `prop_const(value)`: the scalar factory of `value`'s type with
#'   `const = value`, and `min_length = 0L` for a string.
#' - `optional()`: [nullable()].
#' - `enum(values)`: `prop_string(enum = values)`. `enum()` builds a property
#'   without a declaration, so [prop_spec()] returns NULL for it, and it admits
#'   `""` when `values` lists it.
#' - `optional_logical_scalar`: `prop_boolean(nullable = TRUE)`, without a
#'   declaration.
#' - `check_optional_<x>()`: `check_nullable_<x>()`.
#' - `msgdone()`: [msgend()].
#'
#' @param default Default value, a quoted call, or NULL.
#' @param min,max Numeric or NULL: Inclusive bounds.
#' @param exclusive_min,exclusive_max Numeric or NULL: Exclusive bounds.
#' @param nullable Logical: If TRUE, NULL is a valid value.
#' @param vector Logical: If TRUE, the value is an array of numbers.
#' @param min_items Integer: Fewest elements of an array.
#' @param unique_items Logical: If TRUE, array elements must be distinct.
#' @param description Character: Human-readable description.
#' @param value Scalar: The constant of `prop_const()`.
#' @param type S7 base class or S7 class.
#' @param values Character: Allowed values of `enum()`.
#' @param x Value to check.
#' @param lower,upper Numeric: Inclusive bounds.
#' @param arg_name Character: Argument name to use in error messages.
#' @inheritParams msg
#'
#' @return `prop_float()`, `prop_bag()`, `prop_const()`, and `enum()`: S7
#'   property. `optional()`: S7 union. `optional_logical_scalar`: S7 property.
#'   `check_optional_*()`: called for side effects; throws an error if checks
#'   fail. `msgdone()`: NULL, invisibly.
#'
#' @name rtemis.core-compat
#' @keywords internal
#' @author EDG
NULL


# %% prop_float ----
#' @rdname rtemis.core-compat
#' @export
prop_float <- function(
  default = NULL,
  min = NULL,
  max = NULL,
  exclusive_min = NULL,
  exclusive_max = NULL,
  nullable = FALSE,
  vector = FALSE,
  min_items = 1L,
  unique_items = FALSE,
  description = ""
) {
  dots <- if (isTRUE(vector)) {
    list(vector = TRUE, min_items = min_items, unique_items = unique_items)
  } else {
    list(vector = vector)
  }
  scalar_prop(
    type = "number",
    default = default,
    dots = dots,
    keywords = list(
      minimum = min,
      maximum = max,
      exclusive_minimum = exclusive_min,
      exclusive_maximum = exclusive_max
    ),
    nullable = nullable,
    def_name = NULL,
    description = description,
    env = parent.frame()
  )
} # /rtemis.core::prop_float


# %% prop_bag ----
#' @rdname rtemis.core-compat
#' @export
prop_bag <- function(default = NULL, nullable = TRUE, description = "") {
  container_prop(
    container = "map",
    item = prop_spec(prop_any()),
    default = default,
    min_items = 1L,
    max_items = NULL,
    unique_items = FALSE,
    nullable = nullable,
    def_name = NULL,
    description = description,
    env = parent.frame()
  )
} # /rtemis.core::prop_bag


# %% prop_const ----
#' @rdname rtemis.core-compat
#' @export
prop_const <- function(value, description = "") {
  if (length(value) != 1L || is.na(value)) {
    abort(
      "`value` must be a single non-NA scalar.",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  type <- if (is.character(value)) {
    "string"
  } else if (is.logical(value)) {
    "boolean"
  } else if (is.integer(value)) {
    "integer"
  } else if (is.numeric(value)) {
    "number"
  } else {
    abort(
      "`value` must be logical, numeric or character.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  keywords <- list(const = value)
  if (type == "string") {
    keywords[["min_length"]] <- 0L
  }
  scalar_prop(
    type = type,
    default = NULL,
    dots = list(),
    keywords = keywords,
    nullable = FALSE,
    def_name = NULL,
    description = description,
    env = parent.frame()
  )
} # /rtemis.core::prop_const


# %% optional ----
#' @rdname rtemis.core-compat
#' @export
optional <- function(type) {
  nullable(type)
} # /rtemis.core::optional


# %% enum ----
#' @rdname rtemis.core-compat
#' @export
enum <- function(values, default = NULL, nullable = FALSE) {
  check_character(values)
  check_logical_scalar(nullable)
  cls <- if (nullable) new_union(NULL, class_character) else class_character
  new_property(
    class = cls,
    validator = function(value) {
      if (nullable && is.null(value)) {
        return(NULL)
      }
      if (length(value) != 1L || is.na(value)) {
        return("must be a single non-NA character scalar")
      }
      if (!value %in% values) {
        return(paste0(
          "must be one of ",
          paste(paste0('"', values, '"'), collapse = ", ")
        ))
      }
      NULL
    },
    default = default
  )
} # /rtemis.core::enum


# %% optional_logical_scalar ----
#' @rdname rtemis.core-compat
#' @format NULL
#' @export
optional_logical_scalar <- new_property(
  class = new_union(NULL, class_logical),
  validator = function(value) {
    if (!is.null(value) && (length(value) != 1L || is.na(value))) {
      return("must be NULL or a logical scalar (TRUE or FALSE)")
    }
    NULL
  }
) # /rtemis.core::optional_logical_scalar


# %% check_optional_* ----
#' @rdname rtemis.core-compat
#' @export
check_optional_character_scalar <- check_nullable_character_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_double_scalar <- check_nullable_double_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_integer_scalar <- check_nullable_integer_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_pos_integer_scalar <- check_nullable_pos_integer_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_bounded_integer_scalar <- check_nullable_bounded_integer_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_logical_scalar <- check_nullable_logical_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_prob_scalar <- check_nullable_prob_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_pos_double_scalar <- check_nullable_pos_double_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_nonneg_double_scalar <- check_nullable_nonneg_double_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_bounded_double_scalar <- check_nullable_bounded_double_scalar

#' @rdname rtemis.core-compat
#' @export
check_optional_prob_vector <- check_nullable_prob_vector

#' @rdname rtemis.core-compat
#' @export
check_optional_unit_open_vector <- check_nullable_unit_open_vector

#' @rdname rtemis.core-compat
#' @export
check_optional_pos_double_vector <- check_nullable_pos_double_vector

#' @rdname rtemis.core-compat
#' @export
check_optional_nonneg_double_vector <- check_nullable_nonneg_double_vector


# %% compat_progress_status ----
#' Status of `progress_end()` under its released names
#'
#' `"done"` is `"completed"` and `"error"` is `"failed"`: rtemis 1.4.3 calls
#' [progress_end()] with them.
#'
#' @param status Character: Status given to [progress_end()].
#'
#' @return Character: `status`, under its current name.
#'
#' @author EDG
#' @keywords internal
#' @noRd
compat_progress_status <- function(status) {
  if (identical(status, "done")) {
    return("completed")
  }
  if (identical(status, "error")) {
    return("failed")
  }
  status
} # /rtemis.core::compat_progress_status


# %% rtemis.core-bridge ----
#' Bridges between package versions
#'
#' Temporary functions that let a package run with both the released and the
#' next version of another package, so that each reaches CRAN without breaking
#' the other.
#'
#' - `compat_theme_colors()` reads the colors of an `rtemis.draw::Theme`:
#'   `bg_color` and `fg_color` from rtemis.draw 0.6.0, `background_color` and
#'   `text_style` in 0.5.4. Remove when rtemis requires rtemis.draw 0.6.0.
#' - `compat_export()` returns a function that a released version of `package`
#'   may lack, and aborts with the version to install when it is absent. Remove
#'   when rtemis requires rtemis.draw 0.6.0.
#' - `compat_call()` calls `fn` with the elements of `args` that name its
#'   arguments, and omits the others. Remove when rtemis requires rtemis.draw
#'   0.6.0.
#' - `compat_a3()` gives rtemis.a3 0.6.1 annotations the form of 0.7.0: an
#'   index is an integer vector or matrix, and a variant a list with `position`
#'   first. Remove when rtemis.draw requires rtemis.a3 0.7.0.
#'
#' @param theme `rtemis.draw::Theme` object.
#' @param package Character: Package name.
#' @param name Character: Name of an exported function.
#' @param version Character: First version of `package` that exports `name`.
#' @param fn Function without a `...` argument.
#' @param args Named list: Arguments for `fn`.
#' @param x Annotation index, variant, or list of annotations.
#'
#' @return `compat_theme_colors()`: Named list of the `bg` and `fg` colors.
#'   `compat_export()`: function. `compat_call()`: the value of `fn`.
#'   `compat_a3()`: `x` in the form of rtemis.a3 0.7.0.
#'
#' @name rtemis.core-bridge
#' @keywords internal
#' @author EDG
NULL


#' @rdname rtemis.core-bridge
#' @export
compat_theme_colors <- function(theme) {
  colors <- if (prop_exists(theme, "bg_color")) {
    list(bg = prop(theme, "bg_color"), fg = prop(theme, "fg_color"))
  } else {
    list(
      bg = prop(theme, "background_color"),
      fg = prop(prop(theme, "text_style"), "color")
    )
  }
  if (is.null(colors[["bg"]]) || is.null(colors[["fg"]])) {
    abort(
      "`theme` must set a background and a text color; ",
      "use rtemis.draw::theme_light() or rtemis.draw::theme_dark().",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  colors
} # /rtemis.core::compat_theme_colors


#' @rdname rtemis.core-bridge
#' @export
compat_export <- function(package, name, version) {
  if (!name %in% getNamespaceExports(package)) {
    abort(
      "`",
      package,
      "::",
      name,
      "()` requires ",
      package,
      " ",
      version,
      " or later; version ",
      as.character(getNamespaceVersion(package)),
      " is installed.",
      class = c("rtemis_dependency_error", "rtemis_input_error")
    )
  }
  getExportedValue(package, name)
} # /rtemis.core::compat_export


#' @rdname rtemis.core-bridge
#' @export
compat_call <- function(fn, args) {
  do.call(fn, args[names(args) %in% names(formals(fn))])
} # /rtemis.core::compat_call


#' @rdname rtemis.core-bridge
#' @export
compat_a3 <- function(x) {
  if (S7_inherits(x)) {
    if (prop_exists(x, "data")) {
      return(prop(x, "data"))
    }
    if (prop_exists(x, "position")) {
      return(c(list(position = prop(x, "position")), prop(x, "info")))
    }
    return(x)
  }
  if (is.list(x) && !is.data.frame(x)) {
    x[] <- lapply(x, compat_a3)
  }
  x
} # /rtemis.core::compat_a3
