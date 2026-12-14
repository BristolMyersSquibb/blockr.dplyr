# The select block on js-state blockr. Run with the js-state library:
#   _worktrees/js-state-run/run.sh dev/js-state-demo.R
library(blockr.core)
options(shiny.port = as.integer(Sys.getenv("PORT", "4101")),
        shiny.launch.browser = FALSE, shiny.host = "127.0.0.1")
board <- new_board(
  blocks = c(
    a = new_dataset_block("iris"),
    b = blockr.dplyr::new_select_block(columns = c("Species", "Sepal.Length"))
  ),
  links = c(ab = new_link("a", "b", "data")),
  id = "select-demo"
)
shiny::runApp(serve(board))
