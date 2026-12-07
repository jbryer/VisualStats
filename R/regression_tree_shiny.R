#' Run the Shiny server for visualizing regression trees
#'
#'
#' @param ... other parameters passed to [shiny::runApp()]
#' @return results of [shiny::runApp()]
#' @export
#' @rdname trees_vis
regression_tree_shiny <- function(...) {
	shiny::runApp(appDir = file.path(find.package('VisualStats'), 'shiny/trees/'), ...)
}
