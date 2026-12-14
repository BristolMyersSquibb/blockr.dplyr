#' @rdname new_select_block
#' @format NULL
#' @export
select_block <- blockr.core::new_block_class(
  "select_block",
  inputs = function(data) {
    if (!is.data.frame(data)) {
      blockr.core::blockr_abort(
        "The select block takes a data frame, not an object of class ",
        "{class(data)[1L]}.",
        class = "select_block_inputs_invalid"
      )
    }
  },
  expr = function(columns = character(), exclude = FALSE, distinct = FALSE) {
    columns <- as.character(unlist(columns))
    if (!length(columns)) {
      base <- blockr.core::bbquote(dplyr::select(.(data), dplyr::everything()))
    } else if (isTRUE(exclude)) {
      cols <- as.call(c(quote(c), lapply(columns, as.name)))
      base <- blockr.core::bbquote(dplyr::select(.(data), -.(cols)))
    } else {
      cols <- lapply(columns, as.name)
      base <- blockr.core::bbquote(dplyr::select(.(data), ..(cols)),
                                   splice = TRUE)
    }
    if (isTRUE(distinct)) {
      blockr.core::bbquote(dplyr::distinct(.(base)))
    } else {
      base
    }
  },
  ui = blockr.core::js_module("js/select-block.js"),
  requests = list(columns = function(data) column_meta(data)),
  output = blockr.core::table_output
)

#' Select block
#'
#' Keeps, reorders or drops columns, as [dplyr::select()] does, optionally
#' followed by [dplyr::distinct()].
#'
#' @param columns Columns to keep, in this order, or to drop with `exclude`.
#' @param exclude If `TRUE`, the listed `columns` are dropped.
#' @param distinct If `TRUE`, only distinct rows of the selection are kept.
#'
#' @block select block
#' @blockDescr Select, reorder or drop columns
#' @blockCategory transform
#' @blockIcon layout-three-columns
#' @blockKeywords select, columns, drop, reorder, distinct
#' @export
new_select_block <- blockr.core::block_constructor(select_block)

# The columns of a data frame with their labels, for the column pickers.
column_meta <- function(df) {
  lapply(colnames(df), function(col) {
    lbl <- attr(df[[col]], "label")
    list(
      name = col,
      label = if (is.character(lbl) && length(lbl) == 1L && !is.na(lbl)) lbl else ""
    )
  })
}
