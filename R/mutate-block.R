#' @include js-block.R expr-builders.R
#' @rdname new_mutate_block
#' @format NULL
#' @export
mutate_block <- new_js_block_class(
  "mutate_block",
  "mutate",
  expr = function(mutations = list(list(name = "", expr = "")),
                  by = list()) {
    make_mutate_expr(mutations, unlist(by))
  }
)

#' Mutate block
#'
#' Adds or changes columns with R expressions, as [dplyr::mutate()] does.
#'
#' @param mutations List of objects with `name` and `expr` strings. Each
#'   mutation becomes a `dplyr::mutate()` argument creating or modifying a
#'   column.
#' @param by Optional grouping column names for grouped mutation.
#'
#' @examples
#' new_mutate_block(mutations = list(list(name = "mpg2", expr = "mpg^2")))
#'
#' @block Mutate Columns
#' @blockDescr Add new columns or transform existing ones using R expressions. (dplyr: mutate)
#' @blockCategory transform
#' @blockIcon pencil-square
#' @blockKeywords mutate, compute, new column, transform
#' @export
new_mutate_block <- blockr.core::block_constructor(mutate_block)
