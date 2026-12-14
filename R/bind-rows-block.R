#' @include js-block.R expr-builders.R
#' @rdname new_bind_rows_block
#' @format NULL
#' @export
bind_rows_block <- new_js_block_class(
  "bind_rows_block",
  "bind-rows",
  inputs = "...",
  expr = function(id_name = "") {
    if (nzchar(id_name)) {
      bbquote(dplyr::bind_rows(..., .id = .(id_name)))
    } else {
      bbquote(dplyr::bind_rows(...))
    }
  },
  requests = list()
)

#' Bind rows block
#'
#' Stacks any number of data frames, as [dplyr::bind_rows()] does.
#'
#' @param id_name Optional name for the `.id` column identifying the source
#'   data frame of each row (empty string = no id column).
#'
#' @examples
#' new_bind_rows_block(id_name = "source")
#'
#' @block Bind Rows
#' @blockDescr Stack tables vertically by matching column names. (dplyr: bind_rows)
#' @blockCategory transform
#' @blockIcon arrows-collapse
#' @blockKeywords bind, rows, stack, append, union
#' @export
new_bind_rows_block <- blockr.core::block_constructor(bind_rows_block)
