# Every blockr.dplyr block on js-state blockr. Run with the js-state library:
#   PORT=4117 _worktrees/js-state-run/run.sh dev/js-state-demo.R
library(blockr.core)
library(blockr.dplyr)
options(shiny.port = as.integer(Sys.getenv("PORT", "4101")),
        shiny.launch.browser = FALSE, shiny.host = "127.0.0.1")
board <- new_board(
  blocks = c(
    iris = new_dataset_block("iris"),
    mtcars = new_dataset_block("mtcars"),
    select = new_select_block(columns = c("Species", "Sepal.Length")),
    arrange = new_arrange_block(
      columns = list(list(column = "Sepal.Length", direction = "desc"))
    ),
    filter = new_filter_block(
      conditions = list(
        list(type = "values", column = "Species", values = list("setosa"),
             mode = "include"),
        list(type = "numeric", column = "Sepal.Width", op = ">", value = 3)
      )
    ),
    mutate = new_mutate_block(
      mutations = list(list(name = "ratio", expr = "Sepal.Length / Sepal.Width"))
    ),
    summarize = new_summarize_block(
      summaries = list(
        list(type = "simple", name = "mean_len", func = "mean",
             col = "Sepal.Length"),
        list(type = "simple", name = "n", func = "dplyr::n", col = "")
      ),
      by = "Species"
    ),
    slice = new_slice_block(type = "max", n = 3L, order_by = "mpg"),
    rename = new_rename_block(renames = list(miles = "mpg")),
    longer = new_pivot_longer_block(cols = c("Sepal.Length", "Sepal.Width")),
    wider = new_pivot_wider_block(names_from = "name", values_from = "value",
                                  values_fn = "mean"),
    unite = new_unite_block(col = "cyl_gear", cols = c("cyl", "gear")),
    separate = new_separate_block(col = "cyl_gear", into = c("c", "g"),
                                  sep = "_"),
    join = new_join_block(keys = list(list(xCol = "Species", op = "==",
                                           yCol = "Species"))),
    rows = new_bind_rows_block(id_name = "source"),
    cols = new_bind_cols_block()
  ),
  links = c(
    new_link("iris", "select", "data"),
    new_link("select", "arrange", "data"),
    new_link("iris", "filter", "data"),
    new_link("iris", "mutate", "data"),
    new_link("iris", "summarize", "data"),
    new_link("mtcars", "slice", "data"),
    new_link("mtcars", "rename", "data"),
    new_link("iris", "longer", "data"),
    new_link("longer", "wider", "data"),
    new_link("mtcars", "unite", "data"),
    new_link("unite", "separate", "data"),
    new_link("iris", "join", "x"),
    new_link("summarize", "join", "y"),
    new_link("filter", "rows", "1"),
    new_link("iris", "rows", "2"),
    new_link("select", "cols", "1"),
    new_link("mutate", "cols", "2")
  ),
  id = "dplyr-demo"
)
shiny::runApp(serve(board))
