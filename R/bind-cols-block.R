#' @include js-block.R expr-builders.R
#' @rdname new_bind_cols_block
#' @format NULL
#' @export
bind_cols_block <- new_js_block_class(
  "bind_cols_block",
  "bind-cols",
  inputs = "...",
  expr = function() bbquote(dplyr::bind_cols(...)),
  requests = list()
)

#' Bind columns block
#'
#' Places any number of data frames side by side, as [dplyr::bind_cols()]
#' does. All inputs must have the same number of rows.
#'
#' @examples
#' new_bind_cols_block()
#'
#' @block Bind Columns
#' @blockDescr Place tables side-by-side horizontally. Both must have the same number of rows. (dplyr: bind_cols)
#' @blockCategory transform
#' @blockIcon arrows-collapse-vertical
#' @blockKeywords bind, columns, side by side
#' @export
new_bind_cols_block <- blockr.core::block_constructor(bind_cols_block)
