#' Run the Shiny server for visualizing Bayes Billiards
#'
#' Consider a pool table of length one. An 8-ball is thrown such that the likelihood of its stopping point is
#' uniform across the entire table (i.e. the table is perfectly level). The location of the 8-ball is recorded,
#'  but not known to the observer. Subsequent balls are thrown one at a time and all that is reported is whether
#'  the ball stopped to the left or right of the 8-ball. Given only this information, what is the position of the
#'  8-ball? How does the estimate change as more balls are thrown and recorded?
#'
#' @param ... other parameters passed to [shiny::runApp()]
#' @return results of [shiny::runApp()]
#' @export
#' @rdname lda_vis
#' @references Bayes, T. (1763). [An essay towards solving a problem in the doctrine of chances](https://bayes.wustl.edu/Manual/an.essay.pdf). *Philosophical Transactions of the Royal Society of London, 53*, 370–418.
bayes_billiards_shiny <- function(...) {
	shiny::runApp(appDir = file.path(find.package('VisualStats'), 'shiny/bayes_billiards/'), ...)
}
