#' @include js-block.R expr-builders.R
#' @rdname new_filter_block
#' @format NULL
#' @export
filter_block <- new_js_block_class(
  "filter_block",
  "filter",
  expr = function(conditions = list(), operator = "&", preserve_order = FALSE) {
    make_filter_expr(conditions, operator, isTRUE(preserve_order))
  },
  requests = list(
    # Names and types only: the values of a column load when a user picks it.
    columns = function(data) build_column_summary(data),
    # The values of one column, at most `blockr.dplyr.max_filter_values` of
    # them, that contain `query`. A column with more values switches the
    # dropdown to searching in R.
    values = function(data, column = "", query = "") {
      if (!column %in% colnames(data)) {
        return(NULL)
      }
      build_column_values(
        data, column,
        limit = blockr_option("dplyr.max_filter_values", 1000),
        query = query
      )
    }
  )
)

#' Filter block
#'
#' Keeps rows by values, comparisons or R expressions, as [dplyr::filter()]
#' does.
#'
#' @param conditions List of condition objects combined by `operator`.
#'   Condition types:
#'   - `values`: column, values (character vector), mode ("include"/"exclude")
#'   - `numeric`: column, op (">", ">=", "<", "<="), value
#'   - `expr`: expr (R expression as string)
#' @param operator How conditions are combined: `"&"` (all) or `"|"` (any).
#' @param preserve_order If `TRUE`, rows are returned in the order matched by
#'   the conditions rather than the original data order.
#'
#' @examples
#' new_filter_block(
#'   conditions = list(
#'     list(type = "values", column = "Species", values = list("setosa"),
#'          mode = "include")
#'   )
#' )
#'
#' @block Filter Rows
#' @blockDescr Keep or remove rows by values, comparisons, or expressions. (dplyr: filter)
#' @blockCategory transform
#' @blockIcon filter
#' @blockKeywords filter, rows, subset, where
#' @export
new_filter_block <- blockr.core::block_constructor(filter_block)
