#' @include js-block.R expr-builders.R
#' @rdname new_arrange_block
#' @format NULL
#' @export
arrange_block <- new_js_block_class(
  "arrange_block",
  "arrange",
  expr = function(columns = list()) {
    make_arrange_expr(columns)
  }
)

#' Arrange block
#'
#' Sorts rows by one or more columns, as [dplyr::arrange()] does.
#'
#' @param columns List of objects with `column` and `direction` fields, where
#'   direction is "asc" or "desc". Each entry sorts by one column.
#'
#' @examples
#' new_arrange_block(columns = list(list(column = "mpg", direction = "desc")))
#'
#' @block Arrange Rows
#' @blockDescr Sort rows by one or more columns, ascending or descending. (dplyr: arrange)
#' @blockCategory transform
#' @blockIcon sort-down-alt
#' @blockKeywords arrange, sort, order
#' @export
new_arrange_block <- blockr.core::block_constructor(arrange_block)
