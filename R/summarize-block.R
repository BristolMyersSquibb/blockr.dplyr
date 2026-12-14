#' @include js-block.R expr-builders.R
#' @rdname new_summarize_block
#' @format NULL
#' @export
summarize_block <- new_js_block_class(
  "summarize_block",
  "summarize",
  expr = function(summaries = list(), by = list()) {
    make_summarize_expr(summaries, unlist(by))
  },
  requests = list(
    columns = column_request,
    functions = function() {
      funcs <- get_summary_functions()
      lapply(names(funcs), function(label) {
        list(value = unname(funcs[[label]]), label = label)
      })
    }
  )
)

#' Get available summary functions for the summarize block
#'
#' Merges built-in defaults with any custom functions registered via the
#' `blockr.dplyr.summary_functions` option.
#'
#' @return A named character vector where names are short function names
#'   (for display) and values are fully qualified function calls.
#' @noRd
get_summary_functions <- function() {
  default_funcs <- c(
    "mean" = "mean",
    "median" = "stats::median",
    "sd" = "stats::sd",
    "min" = "min",
    "max" = "max",
    "sum" = "sum",
    "n" = "dplyr::n",
    "n_distinct" = "dplyr::n_distinct",
    "first" = "dplyr::first",
    "last" = "dplyr::last"
  )

  custom_funcs <- blockr_option("dplyr.summary_functions", NULL)

  if (is.null(custom_funcs) || !is.character(custom_funcs)) {
    return(default_funcs)
  }

  # Short names from namespaced values ("blockr.topline::paren_num" ->
  # "paren_num"), unless the user gave labels.
  short_names <- sub(".*::", "", custom_funcs)
  if (!is.null(names(custom_funcs))) {
    labels <- ifelse(
      names(custom_funcs) == "" | is.na(names(custom_funcs)),
      short_names,
      names(custom_funcs)
    )
  } else {
    labels <- short_names
  }

  custom <- stats::setNames(custom_funcs, labels)

  c(default_funcs, custom[!custom %in% default_funcs])
}

#' Summarize block
#'
#' Computes summaries, optionally by group, as [dplyr::summarize()] does. A
#' summary is a function applied to a column or an R expression.
#'
#' @section Extending available functions:
#' The list of available summary functions can be extended using the
#' \code{blockr.dplyr.summary_functions} option, a named character vector
#' where names are display labels and values are namespaced function calls:
#' \preformatted{
#' options(
#'   blockr.dplyr.summary_functions = c(
#'     "extract parentheses (paren_num)" = "blockr.topline::paren_num"
#'   )
#' )
#' }
#'
#' @param summaries List of summary objects. Summary types:
#'   - `simple`: name, func (e.g. "mean"), col (column name)
#'   - `expr`: name, expr (R expression string)
#' @param by Grouping columns for grouped summaries.
#'
#' @examples
#' new_summarize_block(
#'   summaries = list(list(type = "simple", name = "avg", func = "mean",
#'                         col = "mpg")),
#'   by = "cyl"
#' )
#'
#' @block Summarize
#' @blockDescr Calculate totals, averages, counts, and other statistics, optionally by group. (dplyr: summarize)
#' @blockCategory transform
#' @blockIcon sliders
#' @blockKeywords summarize, aggregate, group, mean, count
#' @export
new_summarize_block <- blockr.core::block_constructor(summarize_block)
