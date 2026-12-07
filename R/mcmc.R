#' Zellner’s g-Prior
#'
#' @param y numeric vector of observations.
#' @param mu mean value for `stats::dnorm()`.
#' @param sigma standard deviation fro `stats::dnomr()`.
#' @param log whether to return the log likelihoods (`TRUE`) or the
#'        densities (`FALSE`).
#' @references Zellner, A. (1986). On assessing prior distributions and Bayesian
#' regression analysis with g prior distributions. In Goel, P.; Zellner, A.
#' (eds.). *Bayesian Inference and Decision Techniques: Essays in Honor of Bruno
#' de Finetti. Studies in Bayesian Econometrics and Statistics.* Vol. 6.
#' New York: Elsevier. pp. 233–243. ISBN 978-0-444-87712-3.
#' @rdname metropolis
#' @export
g_prior <- function(y, mu, sigma, log = TRUE) {
	if(sigma <= 0) { warning('Negative sigma encountered'); return(-Inf) }
	# normal log-likelihood (for efficiency we will use the dnorm function)
	# n <- length(y)
	# ll <- -(n / 2) * log(2 * pi) - n * log(sigma) - sum((y - mu)^2) / (2 * sigma^2)
	sum(stats::dnorm(y, mean = mu, sd = sigma, log = log))
}

#' Metropolis-Hastings Algorithm
#'
#' @param y vector of measurements.
#' @param n_iter number of iterations. The default is 1,000, however for actual
#'        use it is recommended to increase this by at least an order of
#'        magnitude.
#' @param mu_init starting value for mu (mean).
#' @param sigma_init starting value for sigma (standard deviation).
#' @param cand_sd the standard deviation of the normal distribution when drawing
#'        drawing candidate values. The specific standard deviation mu and
#'        sigma can be set separate using the `cand_sd_mu` and `cand_sd_sigma`
#'        parameters, respectively. It is advisable to adjust this value until
#'        a reasonable acceptance rate is established.
#' @param cand_sd_mu the standard deviation of the distribution when drawing
#'        candidate values for mu.
#' @param cand_sd_sigma the standard deviation of the distribution when drawing
#'        candidate values for sigma.
#' @param log whether to use log normal.
#' @return a data.frame object with the following columns:
#' \describe{
#'     \item{mu}{Posterior distribution for mu.}
#'     \item{sigma}{Posterior distribution for sigma.}
#'     \item{mu_cand}{candidate estimate for mu.}
#'     \item{sigma_cand}{candidate estimate for sigma.}
#'     \item{g_now}{The value from the prior distribution for the current
#'           position.}
#'     \item{g_cand}{The value from the prior distirbution for the candidate
#'           position.}
#'     \item{alpha}{The acceptance probability.}
#'     \item{rand_num}{The random number generated from a uniform distribution
#'           used to decide whether to accept or reject the candidate mu and
#'           sigma.}
#'     \item{accept}{Whether the candidate distribution was accepted for the
#'           given iteration.}
#' }
#' @rdname metropolis
#' @references Metropolis, N., Rosenbluth, A. W., Rosenbluth, M. N.,
#' Teller, A. H., & Teller, E. (1953). Equation of state calculations by fast
#' computing machines. *The Journal of Chemical Physics, 21*(6),
#' 1087–1092. doi:10.1063/1.1699114
#' @export
metropolis <- function(
		y,
		n_iter,
		mu_init,
		sigma_init,
		cand_sd = 1,
		cand_sd_mu = cand_sd,
		cand_sd_sigma = cand_sd,
		log = TRUE
) {
	post <- data.frame(
		iter = 1:n_iter,
		mu = numeric(n_iter),
		sigma = numeric(n_iter),
		mu_cand = numeric(n_iter),
		sigma_cand = numeric(n_iter),
		g_now = numeric(n_iter),
		g_cand = numeric(n_iter),
		rand_num = numeric(n_iter),
		accept = logical(n_iter)
	)

	mu_now <- mu_init
	sigma_now <- sigma_init
	g_now <- g_prior(y = y, mu = mu_now, sigma = sigma_now, log = log)

	for(i in 1:n_iter) {
		mu_cand <- rnorm(1, mean = mu_now, sd = cand_sd_mu)
		sigma_cand <- rnorm(1, mean = sigma_now, sd = cand_sd_sigma)

		g_cand <- g_prior(y = y, mu = mu_cand, sigma = sigma_cand)
		alpha <- ifelse(log, g_cand - g_now, g_cand / g_now)
		rand_num <- ifelse(log, log(runif(1)), runif(1))

		if(rand_num < alpha) {
			mu_now <- mu_cand
			sigma_now <- sigma_cand
			g_now <- g_cand
		}

		post[i,]$mu <- mu_now
		post[i,]$sigma <- sigma_now
		post[i,]$mu_cand <- mu_cand
		post[i,]$sigma_cand <- sigma_cand
		post[i,]$g_now <- g_now
		post[i,]$g_cand <- g_cand
		post[i,]$rand_num <- rand_num
		post[i,]$accept <- rand_num < alpha
	}

	class(post) <- c('metropolis', 'data.frame')
	return(post)
}

#' Summary for Metropolis-Hastings Algorithm
#'
#' Summarized the results of a [metropolis()] including: acceptance rate,
#' autocorrelation, mean, median, and credible interval.
#'
#' @param object results from [metropolis()].
#' @param ci credible interval
#' @param burn_in burn-in. Default to first 10% of iterations.
#' @param lag number of iterations we run the sampler for between successive
#'        samples.
#' @return `object` with two additional logical columns `burnin` and `lag`.
#'        If `lag == TRUE` it is sample between successive samples and if
#'        `burnin == TRUE` it a burn-in sample.
#'        To get the samples used to calculate the summary statistics use
#'        `!object$lag & !object$burnin`.
#' @method summary metropolis
#' @rdname metropolis
#' @export
summary.metropolis <- function(
		object,
		ci = 0.95,
		burnin = .1 * nrow(object),
		lag = 0,
		digits = 2,
		...
) {
	if(burnin > nrow(object) | burnin < 0) {
		stop(paste0('burnin must be a value between 0 and ', nrow(object), '.'))
	}

	probs <- c((1 - ci) / 2, ci + ((1 - ci) / 2))

	object$burnin <- object$iter <= burnin
	if(lag == 0) {
		object$lag <- FALSE
	} else {
		object$lag <- (object$iter %% lag) != 0
	}

	rows <- !object$burnin & !object$lag
	samples <- object[rows,]
	autocor <- round(cor(samples[1:(nrow(samples)-1),]$mu,
						 samples[2:nrow(samples),]$mu), digits = digits)

	cat(paste0(
		'Metropolis-Hastings Algorithm results:\n',
		'  ', prettyNum(nrow(object), big.mark = ','),
		' iterations were run with ',
		prettyNum(nrow(samples), big.mark = ','),
		' samples used given the specified burn-in and lag.\n',
		'  Acceptance rate: ', round(mean(object$accept) * 100, digits = digits), '\n',
		'  Burn-in rate: ', (burnin / nrow(object)) * 100, '%\n',
		'  Lag: ', lag, '\n',
		'  Autocorrelation: ', autocor, '\n',
		'  Mean: ', round(mean(samples$mu), digits = digits), '\n',
		'  Median: ', round(median(samples$mu), digits = digits), '\n',
		'  ', ci * 100, '% credible interval: ',
		paste0(round(quantile(samples$mu, probs = probs), digits = digits), collapse = ', ')
	))
	invisible(object)
}

#' Plot for Metropolis-Hastings Algorithm
#'
#' The plot will have two panels. The top panel is the posterior distribution
#' using only the in-samples (i.e. burn-in and lag samples are excluded). The
#' bottom panel shows each step in the MCMC algorithm where the y-axis
#' corresponds to the iteration and the x-axis to the estimate. Burn-in
#' samples are light grey and non-lag, non-burn-in sample points are blue.
#' Therefore, the posterior distribution in the top panel is created from the
#' blue points in the lower panel.
#'
#' @param x results from [metropolis()].
#' @param ci credible interval
#' @param burn_in burn-in. Default to first 10% of iterations.
#' @param lag number of iterations we run the sampler for between successive
#'        samples.
#' @param x_lab label for the x-axis.
#' @return the results of [cowplot::plot_grid()].
#' @method plot metropolis
#' @rdname metropolis
#' @export
plot.metropolis <- function(
		x,
		ci = 0.95,
		burnin = .1 * nrow(x),
		lag = 0,
		x_lab = 'Estimate',
		...
) {
	x$burnin <- x$iter <= burnin
	if(lag == 0) {
		x$lag <- FALSE
	} else {
		x$lag <- (x$iter %% lag) != 0
	}

	rows <- !x$burnin & !x$lag
	samples <- x[rows,]

	probs <- c((1 - ci) / 2, ci + ((1 - ci) / 2))
	shade_range <- quantile(samples$mu, probs = probs)

	p_post <- ggplot(x[rows,], aes(x = mu)) +
		geom_density() +
		geom_area(aes(x = stage(mu, after_stat = scales::oob_censor(x, shade_range))),
				  stat = "density", fill = "grey80", alpha = 0.4) +
		geom_segment(x = shade_range[1], xend = shade_range[2], y = 0, yend = 0) +
		annotate(geom = 'point', x = shade_range, y = rep(0, length(shade_range)), size = 2) +
		xlab('') +
		ylab('Density')

	p_post_range <- layer_scales(p_post)$x$range$range

	p_mcmc <- ggplot(x, aes(x = mu, y = iter, color = burnin)) +
		geom_path(linewidth = 0.25, alpha = 0.5) +
		geom_point(size = 1) +
		geom_point(data = x[rows,], color = 'blue', size = 1) +
		scale_color_manual('Burn-in', values = c('grey50', 'grey90')) +
		ylab('Iteration') +
		xlab(x_lab) +
		theme(legend.position = 'none')

	p_mcmc_range <- layer_scales(p_mcmc)$x$range$range

	plot_range <- c(min(p_post_range[1], p_mcmc_range[1]),
					max(p_post_range[2], p_mcmc_range[2]))

	# TODO: Why does the geom_area print warnings?
	suppressWarnings(
		cowplot::plot_grid(
			p_post + xlim(plot_range),
			p_mcmc + xlim(plot_range),
			ncol = 1,
			rel_heights = c(1,2),
			align = 'v'
		)
	)
}
