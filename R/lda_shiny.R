#' Run the Shiny server for visualizing Latent Discriminant Analysis
#'
#' @param ... other parameters passed to [shiny::runApp()]
#' @return results of [shiny::runApp()]
#' @export
#' @rdname lda_vis
lda_shiny <- function(...) {
	shiny::runApp(appDir = file.path(find.package('VisualStats'), 'lda/'), ...)
}
