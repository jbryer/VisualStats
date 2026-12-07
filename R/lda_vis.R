#' Latent Discriminant Analysis (LDA) visualization.
#'
#' Latent Discriminant Analysis (LDA) is a supervised learning method when
#' trying to predict a dependent variable with two or more classes. The general
#' approach is to find a line that, when points are projected onto a line
#' perpendicular, maximizes the group mean differences while
#' simultaneously minimizing the variance (standard deviation).
#'
#' This function generates a plot that exposes the features LDA is exploring.
#' It is meant primarily as a teaching tool but may be useful in other contexts.
#'
#' @param df data.frame containing the data.
#' @param formu the formula to estimate the LDA model.
#' @param boundary_slope,boundary_intercept the slope and intercept of the line
#'        for the boundary. If not specified
#'        the slope(s) will be calculated from the LDA fit. For teaching
#'        purposes it is useful to specify bad lines before getting to the final
#'        solution.
#' @param plot_data whether to plot the raw data.
#' @param plot_group_centers whether to plot the group centers.
#' @param plot_boundary whether to plot the line that separates predicted classes.
#' @param plot_projections whether to plot lines from the original data to
#'        to the line perpendicular to the boundary separating line.
#' @param plot_distributions whether to plot density distributions along the
#'        projected points.
#' @param plot_partitions whether to highlight the background for the plot
#'        range for predicted classes.
#' @param highlight_errors whether to draw a black circle around the points
#'        where the predicted class does not match the observed class.
#' @param theme a ggplot2 theme to use for the plot.
#' @return a `ggplot2` expression
#' @export
#' @rdname lda_vis
#' @import ggplot2
lda_vis <- function(
	df,
	formu,
	theme = theme_vs(),
	boundary_slope = NULL,
	boundary_intercept = NULL,
	plot_data = TRUE,
	plot_group_centers = TRUE,
	plot_boundary = TRUE,
	plot_projections = FALSE,
	plot_distributions = FALSE,
	plot_partitions = TRUE,
	highlight_errors = TRUE
) {
	if(plot_data) {
		data_points <- ggplot2::geom_point(alpha = 0.5, size = 2)
	} else {
		data_points <- NULL
	}

	group_var <- all.vars(formu)[1]
	ind_vars <- all.vars(formu)[-1]

	# Standardize all independent variables
	df <- df |> dplyr::mutate(
		dplyr::across(all.vars(formu)[-1], function(x) { c(scale(x)) }))

	groups <- unique(df[,group_var])
	if(length(groups) > 3) {
		stop('This function only supports two or three groups in the dependent variable.')
	}

	fit <- MASS::lda(formu, data = df)
	df$predicted <- predict(fit, df)$class

	if(length(all.vars(formu)) > 3) {
		message('More than two indepedent variable specied. Plot will use linear discriminants.')
		x_var <- 'LD1'
		y_var <- 'LD2'
		df$LD1 <- predict(fit)$x[,'LD1']
		df$LD2 <- predict(fit)$x[,'LD2']
	} else {
		x_var <- all.vars(formu)[2]
		y_var <- all.vars(formu)[3]
	}

	centers <- fit$means |> as.data.frame()
	middle <- colMeans(centers)
	centers[,group_var] <- row.names(centers)
	# middle <- c(min(centers[,1]) + diff(centers[,1]) / 2, min(centers[,2]) + diff(centers[,2] / 2))
	# names(middle) <- c(x_var, y_var)
	boundaries <- get_boundaries(fit)

	if(missing(boundary_slope) | is.null(boundary_slope)) {
		boundary_slope <- boundaries$Slope
	}
	if(missing(boundary_intercept) | is.null(boundary_intercept)) {
		center <- colMeans(fit$means)
		boundary_intercept <- unname(center[2] - center[1] * boundary_slope)
	}

	perp_slope <- -1 / boundary_slope
	perp_intercept <- unname(middle[y_var] - perp_slope * middle[x_var])

	# Initialize the plot
	p <- ggplot(df, aes(x = .data[[x_var]], y = .data[[y_var]], color = .data[[group_var]])) +
		coord_equal()

	# TODO: This currently only works with two groups
	# Calculate the points projected on the line perpindicular to the boundary line
	if(length(groups) == 2) {
		df_projected <- project_onto_line(
			x = df[,x_var,drop=TRUE],
			y = df[,y_var,drop=TRUE],
			slope = perp_slope,
			intercept = perp_intercept
		)

		df_projected <- cbind(df_projected, df[,c(group_var, x_var, y_var)])
		df_projected1 <- df_projected[df_projected[,group_var] == boundaries[1,]$Var1,]
		df_projected2 <- df_projected[df_projected[,group_var] == boundaries[1,]$Var2,]

		density_curve1 <- rotated_density(
			x = df_projected1$x_projected,
			y = df_projected1$y_projected)
		density_curve1[,group_var] <- boundaries[1,]$Var1
		density_curve2 <- rotated_density(
			x = df_projected2$x_projected,
			y = df_projected2$y_projected)
		density_curve2[,group_var] <- boundaries[1,]$Var2
	}

	# Plot shaded background for prediction partitions
	if(plot_partitions) {
		resolution <- 300 / length(ind_vars)
		ind_vars <- all.vars(formu)[-1]
		nd <- data.frame(row.names = 1:resolution)
		for(i in ind_vars) {
			nd[,i] <- seq(-3.5, 3.5, length.out = nrow(nd))
		}
		nd <- expand.grid(nd)
		nd[,group_var] <- predict(fit, newdata = nd)$class
		if(length(ind_vars) > 2) {
			for(i in seq_len(ncol(fit$scaling))) {
				ld_sum <- rep(0, nrow(nd))
				for(j in row.names(fit$scaling)) {
					ld_sum <- ld_sum + nd[,j] * fit$scaling[j,i]
				}
				nd[,paste0('LD', i)] <- ld_sum
			}
		}

		p <- p + geom_point(data = nd, size = 3, shape = 15, alpha = 0.05)
	}

	p <- p + data_points
	df_error_rows <- which(df[,group_var] != df$predicted)
	if(length(df_error_rows) > 0 & highlight_errors) {
		p <- p + geom_point(data = df[df_error_rows,], color = 'black', size = 2, shape = 1)
	}
	if(plot_group_centers) {
		p <- p + geom_point(data = centers, size = 5) +
			geom_point(data = centers, size = 5, color = 'black', shape = 1) +
			geom_point(x = middle[x_var], y = middle[y_var], color = 'black', size = 3)

	}

	if(plot_boundary) {
		# TODO: it would be better to use geom_segment
		# p <- p + geom_point(x = middle[x_var], y = middle[y_var], color = 'black')
		p <- p + geom_abline(intercept = boundary_intercept, slope = boundary_slope,
							 color = 'blue', linewidth = 1.2)
	}

	if(length(groups) == 2 & plot_projections) {
		p <- p + geom_segment(data = df_projected, aes(xend = x_projected, yend = y_projected), linetype = 2)
		p <- p + geom_abline(intercept = perp_intercept, slope = perp_slope)
		p <- p + geom_point(data = df_projected, aes(x = x_projected, y = y_projected), alpha = 0.5, shape = 16, size = 2)
	} else if(plot_projections) {
		warning('plotting projections is not supported when there are more than 2 groups')
	}

	if(length(groups) == 2 & plot_distributions) {
		p <- p +
			geom_path(data = density_curve1,
					  aes(x = projected_x, y = projected_y, color = .data[[group_var]]),
					  linewidth = 1.2) +
			geom_path(data = density_curve2,
					  aes(x = projected_x, y = projected_y, color = .data[[group_var]]),
					  linewidth = 1.2)
		p <- p + geom_abline(intercept = perp_intercept, slope = perp_slope)
	} else if(plot_distributions) {
		warning('plotting distributions is not supported when there are more than 2 groups')
	}

	p <- p + theme
	return(p)
}

#' Create the density distributions on a two dimensional plot.
#'
#' This presumes that all the points, x and y, fall on a line. See the
#' [project_onto_line()] function.
#'
#' @param x, y the variable to calculate the density for.
#' @param scale_factor scale factor to expand the height of the density curves.
#'        A value of 1 works well for standardized values. A negative scale
#'        factor will put the curve on the other side of the line.
#' @param the slope of the line. This function assumes all points fall exactly
#'        on a line. The default is to cacluate the slope from the first and
#'        last values in `x` and `y`.
#' @param n the number of equally spaced points at which the density is to be
#'        estimated. See [stats::density()] for more information.
#' @return a data.frame with two columns, `x` and `y`. Note that the data.frame
#'        will be sorted which means the values will not be in the same order
#'        as the `x` and `y` parameters.
#' @export
rotated_density <- function(
		x, y,
		slope = (y[1] - y[length(y)]) / (x[1] - x[length(y)]),
		scale_factor = -1,
		n = 512
) {
	dens <- stats::density(x, n = n)
	density_val <- stats::approx(dens$x, dens$y, xout = x)$y
	result <- data.frame(
		density_val = density_val,
		projected_x = x + (density_val * scale_factor) * slope / sqrt(1 + slope^2),
		projected_y = y - (density_val * scale_factor) * (1 / sqrt(1 + slope^2)),
		x = x,
		y = y
	)
	result <- result[order(x),]
	return(result)
}

#' Calculate the mean and standard deviation for points a non-horizontal line.
#' @rdname lda_vis
rotated_descriptives <- function(
		x, y,
		slope = (y[1] - y[length(y)]) / (x[1] - x[length(y)])
) {
	theta <- atan(slope)
	# Rotate coordinates to make the line horizontal
	x_flat <- x * cos(theta) + y * sin(theta)
	# y_flat <- -x * sin(theta) + y * cos(theta) # In case I want this later
	return(c(mean = mean(x_flat), sd = sd(x_flat)))
}

#' Project points perpendicularly onto a line.
#'
#' This function will take coordinates in 2-dimensional space and project them
#' perpendicularly onto a line.
#'
#' @param x vector of x-cooridinates.
#' @param y vector of y-coordinates.
#' @param slope the slope of the line to project to.
#' @param intercept the intercept of the line to project to.
#' @return a data.frame with four columns:
#' \describe{
#'   \item{x}{the original x-coordinates}
#'   \item{y}{the original y-coordinates}
#'   \item{x_projected}{the x-coordinates projected on the line.}
#'   \item{y_projected}{the y-coordinates projected on the line.}
#' }
#' The slope and intercept are saved as attributes on the returned data.frame.
#' @export
project_onto_line <- function(x, y, slope, intercept) {
	m <- slope
	c <- intercept
	# Orthogonal projection formulas derived by intersecting the target line
	# with a perpendicular line passing through each individual point (x, y)
	proj_x <- (x + m * (y - c)) / (1 + m^2)
	proj_y <- m * proj_x + c
	result <- data.frame(
		x = x,
		y = y,
		x_projected = proj_x,
		y_projected = proj_y,
		row.names = 1:length(proj_x)
	)
	attr(result, 'slope') <- slope
	attr(result, 'intercept') <- intercept
	return(result)
}

#' Get the slope and intercept of the boundary lines between each group.
#'
#'
#' @param fit result from [MASS::lda()].
#' @export
#' @rdname lda_vis
get_boundaries <- function(fit) {
	boundaries <- data.frame()
	groups <- row.names(fit$means)
	for(i in seq(1, length(groups) - 1)) {
		for(j in seq(i + 1, length(groups))) {
			boundaries <- rbind(boundaries, get_boundary(sp1 = groups[i], sp2 = groups[j], fit = fit))
		}
	}
	return(boundaries)
}

#' Helper function to compute the decision boundary between two categories.
#'
#' @param sp1 value for group 1.
#' @param sp2 value for group 2.
#' @param fit result from [MASS::lda()].
#' @return a data.frame with the slope and interecept as columns.
#' @rdname lda_vis
get_boundary <- function(sp1, sp2, fit) {
	inv_cov <- fit$scaling %*% t(fit$scaling)

	# Calculate classification coefficients (W) and intercepts (b) for each species
	W <- fit$means %*% inv_cov
	b <- -0.5 * rowSums(fit$means * W) + log(fit$prior)

	vars = dimnames(W)[[2]]

	# Boundary equation: (W[sp1,] - W[sp2,]) %*% X + (b[sp1] - b[sp2]) = 0
	# bill_length is on x-axis (index 1), flipper_length is on y-axis (index 2)
	w_diff <- W[sp1, vars] - W[sp2, vars]
	b_diff <- b[sp1] - b[sp2]
	slope <- -w_diff[1] / w_diff[2]
	intercept <- -b_diff / w_diff[2]
	data.frame(
		Pair = paste(sp1, "vs", sp2),
		Var1 = sp1,
		Var2 = sp2,
		Slope = slope,
		Intercept = intercept,
		row.names = NULL
	)
}

if(FALSE) { # Testing
	library(ggplot2)
	library(VisualStats)
	ggplot2::theme_set(VisualStats::theme_vs())

	data(penguins, package = 'datasets')
	df3 <- penguins |>
		tidyr::drop_na() |>
		dplyr::mutate(species = as.factor(as.character(species))) |>
		dplyr::mutate(dplyr::across(c('bill_len', 'bill_dep', 'flipper_len', 'body_mass'),
									function(x) { c(scale(x)) }))
	fit3 <- MASS::lda(species ~ bill_len + flipper_len, data = df3)
	boundaries3 <- get_boundaries(fit3)
	boundaries3

	df2 <- df3 |>
		dplyr::filter(species %in% c('Adelie', 'Gentoo')) |>
		dplyr::mutate(species = as.factor(as.character(species)))

	fit2 <- MASS::lda(species ~ bill_len + flipper_len, data = df2)
	boundaries2 <- get_boundaries(fit2)
	boundaries2

	# Plot just the one projected points
	middle <- colMeans(fit2$means)
	boundaries2$perp_slope <- -1 / boundaries2$Slope
	boundaries2$perp_intercept <- unname(middle[2] - boundaries2$perp_slope * middle[1])
	projected <- project_onto_line(
		x = df2$bill_len,
		y = df2$flipper_len,
		slope = boundaries2$Slope,
		intercept = boundaries2$Intercept
	)
	projected$species <- df2$species
	head(projected)
	theta <- atan(boundaries2$Slope)
	# Rotate coordinates to make the line horizontal
	df2$x_flat <- projected$x_projected * cos(theta) + projected$y_projected * sin(theta)
	ggplot(df2, aes(x = x_flat, color = species)) + geom_density() + geom_point(y = 0, alpha = 0.5)

	# Example of a bad one
	slope <- 2
	center <- colMeans(fit2$means)
	# intercept <- unname(center[2] - center[1] * slope)
	lda_vis(
		df2,
		formu = species ~ bill_len + flipper_len,
		boundary_slope = slope,
		# boundary_intercept = intercept,
		plot_data = TRUE,
		plot_group_centers = TRUE,
		plot_boundary = TRUE,
		plot_projections = TRUE,
		plot_distributions = TRUE,
		plot_partitions = FALSE
	)

	lda_vis(
		df2,
		formu = species ~ bill_len + flipper_len,
		plot_data = TRUE,
		plot_group_centers = TRUE,
		plot_boundary = TRUE,
		plot_projections = TRUE,
		plot_distributions = TRUE,
		plot_partitions = FALSE
	)

	lda_vis(
		df3,
		formu = species ~ bill_len + flipper_len + bill_dep,
		plot_data = TRUE,
		plot_group_centers = TRUE,
		plot_boundary = TRUE,
		plot_projections = TRUE,
		plot_distributions = TRUE,
		plot_partitions = TRUE
	)

	lda_vis(
		df3,
		formu = species ~ bill_len + flipper_len,
		plot_data = TRUE,
		plot_group_centers = TRUE,
		plot_boundary = TRUE,
		plot_projections = FALSE,
		plot_distributions = FALSE,
		plot_partitions = TRUE
	)

}


