#' Block class of a JS block of this package
#'
#' The blocks keep the JS classes they had as Shiny blocks. Each
#' `inst/js/<name>-block.js` wraps its class with `blockModule()` of
#' `inst/js/block-module.js`, which ties the class to the block's state and
#' to its requests, and ships the schema of its state beside it. This sets
#' what most blocks of the package share: the module, a data frame input,
#' the request `columns` and the table output.
#'
#' @param id The class's id, such as `"arrange_block"`.
#' @param name Kebab-case block name, which names the module file.
#' @param expr Builds the block expression from the state args.
#' @param inputs,requests Forwarded to [blockr.core::new_block_class()].
#' @noRd
new_js_block_class <- function(id,
                               name,
                               expr,
                               inputs = data_frame_input,
                               requests = list(columns = column_request)) {
  blockr.core::new_block_class(
    id,
    inputs = inputs,
    expr = expr,
    ui = blockr.core::js_module(paste0("js/", name, "-block.js")),
    requests = requests,
    output = blockr.core::table_output
  )
}

data_frame_input <- function(data) {
  if (!is.data.frame(data)) {
    blockr.core::blockr_abort(
      "The block takes a data frame, not an object of class ",
      "{class(data)[1L]}.",
      class = "dplyr_block_input_invalid"
    )
  }
}

# The columns of the input with their labels, for the column pickers.
column_request <- function(data) build_column_picker_meta(data)

#' Canonicalise a record-list state field
#'
#' A record-list field (`summaries`, `mutations`, `conditions`, `columns`) is a
#' list OF records. Written flat -- `list(name = "m", func = "mean")` rather
#' than `list(list(name = "m", func = "mean"))` -- it is accepted by every
#' constructor and then fails twice over: `expr_fn` throws "$ operator is
#' invalid for atomic vectors", and it serialises to a JSON object that the
#' block's own `setState` cannot iterate (`summaries is not iterable`). The
#' block renders nothing and reports no error a caller can see, because
#' `get_block_result()` returns the block's pass-through input.
#'
#' A human copying a worked example gets the nesting right. A block built from
#' a schema -- blockr.assistant -- does not, reliably. See
#' `_inbox/2026-08-24-dplyr-js-blocks-unguarded-list-state.md`.
#'
#' Two malformed shapes, one canonical result. Both are JSON objects where the
#' JS contract needs an array:
#'
#' * a single flat record (`names()` set, not every element a list) -> wrap it
#' * a NAMED list of records (every element a list) -> drop the names
#'
#' Anything that is not a record at all -- an atomic vector, or a stray string
#' among the records -- is dropped rather than passed on, so a malformed tool
#' call degrades to an empty block instead of aborting the session.
#'
#' @param x A state field value.
#' @return `x` as an unnamed list of records; unchanged if it already is one.
#' @noRd
as_record_list <- function(x) {
  if (!length(x)) {
    return(x)
  }

  # An atomic vector is never a record list. It arrives when a tool call sends
  # `summaries: ["eggs"]` where the schema asks for an array of objects and
  # `simplifyVector` collapses it to a character vector. Passing it through
  # reaches `r$name` in the expression builder and aborts with "$ operator is
  # invalid for atomic vectors" -- which kills the session, not just the block.
  if (!is.list(x)) {
    return(list())
  }

  if (is.null(names(x))) {
    return(Filter(is.list, x))
  }

  if (all(vapply(x, is.list, logical(1L)))) {
    return(unname(x))
  }

  list(x)
}
