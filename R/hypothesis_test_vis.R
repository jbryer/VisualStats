#' Visualization showing the null and alternative distributions.
#'
#' @param mu_0 the mean of the null distribution.
#' @param mu_1 the mean of the alternative distributions.
#' @param se the standard error.
#' @param p_val the Type I error rate.
#' @export
hypothesis_test_vis <- function(
		mu_0 = 0,
		mu_1 = 2.5,
		se = 1,
		p_val = 0.05,
		false_negative = TRUE,
		false_positive = TRUE,
		true_negative = FALSE,
		true_positive = FALSE
) {
	crit_val <- qnorm(1 - p_val, mean = mu_0, sd = se)

	x <- seq(min(mu_0, mu_1) - 3 * se,
			 max(mu_0, mu_1) + 3 * se,
			 length.out = 1000)
	df <- data.frame(
		x = x,
		y0 = dnorm(x, mean = mu_0, sd = se),
		y1 = dnorm(x, mean = mu_1, sd = se)
	)

	p <- ggplot(df, aes(x = x))
	if(true_negative) {
		p <- p + geom_area(data = subset(df, x <= crit_val),
						   aes(y = y0, fill = "True Negative (1 - α)"), alpha = 0.35)

	}
	if(false_positive) {
		p <- p + geom_area(data = subset(df, x >= crit_val),
						   aes(y = y0, fill = "False Positive / Type I Error (α)"), alpha = 0.6)
	}
	if(false_negative) {
		p <- p + geom_area(data = subset(df, x <= crit_val),
						   aes(y = y1, fill = "False Negative / Type II Error (β)"), alpha = 0.45)
	}
	if(true_positive) {
		p <- p + geom_area(data = subset(df, x >= crit_val),
						   aes(y = y1, fill = "True Positive / Power (1 - β)"), alpha = 0.45)
	}
	p <- p +
		geom_line(aes(y = y0), color = "#1f77b4", linewidth = 1) +
		geom_line(aes(y = y1), color = "#2ca02c", linewidth = 1) +
		geom_vline(xintercept = crit_val, linetype = "dashed", linewidth = 0.9) +
		scale_fill_manual(
			name = "Decision Region",
			values = c(
				"True Negative (1 - α)" = "#a6cee3",
				"False Positive / Type I Error (α)" = "#e31a1c",
				"False Negative / Type II Error (β)" = "#ff7f00",
				"True Positive / Power (1 - β)" = "#33a02c"
			)
		) +
		labs(
			title = expression("Null (" ~ H[0] ~ ") vs. Alternative (" ~ H[1] ~ ") Distributions"),
			subtitle = paste0("One-tailed test with critical value = ", round(crit_val, 2),
							  " (p = ", round(p_val, 2), ")"),
			x = "Test Statistic",
			y = "Probability Density"
		) +
		theme_minimal()
	return(p)
}
