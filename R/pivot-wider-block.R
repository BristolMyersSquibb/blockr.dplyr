#' @include js-block.R expr-builders.R
#' @rdname new_pivot_wider_block
#' @format NULL
#' @export
pivot_wider_block <- new_js_block_class(
  "pivot_wider_block",
  "pivot-wider",
  expr = function(names_from = list(), values_from = list(), id_cols = list(),
                  values_fill = NULL, names_sep = "_", names_prefix = "",
                  values_fn = "") {
    make_pivot_wider_expr(names_from, values_from, id_cols, values_fill,
                          names_sep, names_prefix, values_fn)
  }
)

#' Pivot wider block
#'
#' Reshapes data from long to wide, as [tidyr::pivot_wider()] does.
#'
#' @param names_from Columns whose values become the new column names.
#' @param values_from Columns whose values fill the new cells.
#' @param id_cols Identifier columns (optional); when empty, inferred from the
#'   remaining columns.
#' @param values_fill Value used to fill missing cells (value or `NULL`).
#' @param names_sep Separator string joining `names_from` columns into the new
#'   column names.
#' @param names_prefix String prefix prepended to the new column names.
#' @param values_fn Aggregation function applied to duplicate cells, as a
#'   string (e.g. `"sum"`); `""` means none.
#'
#' @examples
#' new_pivot_wider_block(names_from = "key", values_from = "value")
#'
#' @block Pivot Wider
#' @blockDescr Reshape long data to wide, spreading rows into columns. (tidyr: pivot_wider)
#' @blockCategory transform
#' @blockIcon arrow-left-right
#' @blockKeywords pivot, wider, spread, reshape, cast
#' @export
new_pivot_wider_block <- blockr.core::block_constructor(pivot_wider_block)
