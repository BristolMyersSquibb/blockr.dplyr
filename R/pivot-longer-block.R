#' @include js-block.R expr-builders.R
#' @rdname new_pivot_longer_block
#' @format NULL
#' @export
pivot_longer_block <- new_js_block_class(
  "pivot_longer_block",
  "pivot-longer",
  expr = function(cols = list(), names_to = "name", values_to = "value",
                  values_drop_na = FALSE, names_prefix = "") {
    make_pivot_longer_expr(cols, names_to, values_to, values_drop_na,
                           names_prefix)
  }
)

#' Pivot longer block
#'
#' Reshapes data from wide to long, as [tidyr::pivot_longer()] does.
#'
#' @param cols Columns to pivot into longer format.
#' @param names_to Name of the new column holding the pivoted column names.
#' @param values_to Name of the new column holding the pivoted values.
#' @param values_drop_na If `TRUE`, drop rows with `NA` values.
#' @param names_prefix Regular expression prefix stripped from column names.
#'
#' @examples
#' new_pivot_longer_block(cols = c("x", "y"))
#'
#' @block Pivot Longer
#' @blockDescr Reshape wide data to long, gathering columns into rows. (tidyr: pivot_longer)
#' @blockCategory transform
#' @blockIcon arrow-down-up
#' @blockKeywords pivot, longer, gather, reshape, melt
#' @export
new_pivot_longer_block <- blockr.core::block_constructor(pivot_longer_block)
