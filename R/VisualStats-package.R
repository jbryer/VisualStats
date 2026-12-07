utils::globalVariables(c('df', 'hand_washing', 'anorexia', 'npk', 'iris', 'penguins',
					   'Vlaue', 'Group', 'square', 'contrast', 'MS', 'boxplot',
					   'lower_hinge', 'upper_hinge', 'median' ,'lower_whisker', 'upper_whisker',
					   'xmin', 'ymin', 'xmax', 'ymax', 'sd', 'Mean.Square',
					   'dbeta', 'dchisq', 'V1', 'V2', 'x', 'y',
					   'x_deviation', 'y_deviation', 'sd', 'cross_product',
					   'x1', 'x2', 'y1', 'y2', 'height', 'predicted', 'residual',
						'Value', 'item', 'faithful', 'weight', 'mtcars', 'xend', 'yend',
						'Iteration', 'value', 'variable', 'd', 'x_pos', 'color', 'boxTidwell_digits',
						'boxTidwell_position_x', 'boxTidwell_position_y',
						'anorexia.sub', 'blood_lead', 'distributions',
						'group', 'group1', 'Theoretical', 'Sample', 'fill'))


#' Color palette used for visualizations (qualitative)
#' @export
vs_palette_qual <- c('#e41a1c','#377eb8','#4daf4a','#984ea3','#ff7f00','#ffff33','#a65628','#f781bf','#999999')

#' Color palette used for visualizations (sequential and blue)
#' @export
vs_palette_seq_blues <- c('#f0f9e8','#bae4bc','#7bccc4','#43a2ca','#0868ac')

#' Color palette used for visualizations (sequential and purples)
#' @export
vs_palette_seq_purples <- c('#feebe2','#fbb4b9','#f768a1','#c51b8a','#7a0177')

#' Color palette used for visualizations (sequential and greens)
#' @export
vs_palette_seq_greens <- c('#ffffcc','#c2e699','#78c679','#31a354','#006837')

#' ggplot2 theme for the VisualStats package
#' @export
#' @return a ggplot2 theme
theme_vs <- function() {
	theme_minimal() +
	theme(panel.grid.major = element_line(color = 'grey90', linewidth = 0.3),
		  panel.grid.minor = element_blank(),
		  legend.position = 'bottom')
}

#' Visualizations for Statistical Analysis
#'
#' @name VisualStats-package
#' @docType package
#' @title Visualizations for Statistical Analysis
#' @author \email{jason@@bryer.org}
#' @keywords statistics visualizations shiny
#' @import magrittr
#' @import ggplot2
#' @import reshape2
#' @import knitr
#' @import markdown
#' @import gganimate
#' @import cowplot
#' @import egg
#' @import shiny
#' @importFrom tibble tibble
#' @importFrom dplyr rename mutate filter summarize summarise n group_by ungroup relocate across all_of
#' @importFrom ggbeeswarm geom_beeswarm
#' @importFrom psych describe describeBy
#' @importFrom utils data
#' @importFrom grDevices boxplot.stats
#' @importFrom stats median sd var mad IQR lm resid predict anova as.formula anova rnorm optim
#'             binomial complete.cases dist dnorm dt fitted glm loess pf quantile runif setNames
#'             t.test qt qnorm
"_PACKAGE"

#' Distributions
#'
#' This data frame provides information for all of the distribution functions in R. It is
#' primarily used by the [plot_distributions()] function and corresponding Shiny application.
#' Specifically it provides the default parameters for the Shiny application.
#'
#' @name distributions
#' @docType data
#' @format a data frame with 18 observations of 7 variables.
#' \describe{
#'   \item{label}{Distribution label.}
#'   \item{function_name}{The name of the distribution function in R, excluding the first letter
#'                        (i.e. the `d`, `r`, `p`, or `q`)}
#'   \item{xmin}{The minimal x-value for the plotting range.}
#'   \item{xmax}{The maximum x-value for the plotting range.}
#'   \item{xvals}{The `xvals` parameter for the [plot_distributions()] function. This can be
#'                a comma separated list.}
#'   \item{arguments}{Any other arguments for the distribution function.}
#'   \item{Wikepedia}{Link the the Wikipedia article for the given distribution.}
#' }
#' @keywords datasets
NA

#' Bacteria counts after various hand washing techniques.
#'
#' From chapter 28 of De Veaux, Velleman, and Bock (2009):
#'
#' "A student decided to investigate just how effective washing with soap is in
#' eliminating bacteria. To do this she tested four different methods -- washing
#' with water only, washing with regular soap, washing with antibacterial soap (ABS),
#' and spraying hands with antibacterial spray (AS) (containing 65% ethanol as
#' an active ingredient). Her experiement consisted of one experimental factor,
#' the washing *Method*, and four levels."
#'
#' @name hand_washing
#' @docType data
#' @format a data frame with 32 observations of 2 variables.
#' \describe{
#'   \item{Bacterial_Counts}{the bacterial count after washing hands}
#'   \item{Method}{the method of handwashing used}
#' }
#' @keywords datasets
#' @references De Veaux, R.D., Velleman, P.F., & Bock, D.E. (2009). *Intro Stats* (4th ed). Pearson.
NA

#' Depression, anxiety and affect
#'
#' The data set used in this set of visualizations has been provided by Professor
#' [James Boswell](https://www.albany.edu/psychology/faculty/james-boswell),
#' and is from a psychological treatment study. Baseline indices of Depression severity, Anxiety
#' Severity, and Positive Affect were acquired on a sample of clients prior to treatment. These
#' simple measurements permit investigation of the relative and interactive importance of Anxiety
#' and Positivity in their relationship to Depression scores. It is not surprising that Anxiety
#' Scores and Depression scores are positively related.
#'
#' The interesting question is whether Positive Affect moderates this relationship. The analysis
#' presented in these visualizations is superficial and is only intended for instructional purposes
#' in seeing interaction and Simple Slopes. Any strong scientific conclusions based on these
#' depictions would be premature.
#'
#' See https://bcdudek.net/shinyapps.html for more information.
#'
#' @name depression
#' @docType data
#' @format a data frame with 200 observations of 3 variables.
#' \describe{
#'     \item{depression}{Depression severity}
#'     \item{anxiety}{Anxiety severity}
#'     \item{affect}{Positive affect}
#' }
#' @keywords datasets
NA


#' Product strength predicted from processing time, temperature, and pressure
#'
#' This data set is designed to explore the interactions effects. The independent variables
#' (processing time, temperature, and pressure) affect the dependent variable (product strength).
#' There is an interaction between `Temperature` and `Pressure`.
#'
#' @name manufacturing
#' @docType data
#' @format a data frame with 29 observations of 4 variables
#' \describe{
#'     \item{Strength}{}
#'     \item{Temperature}{}
#'     \item{Pressure}{}
#'     \item{Time}{}
#' }
#' @references Frost, J. (2020). *Regression Analysis: An Intuitive Guide for Using and Interpreting
#' Linear Models* Statistics By Jim Publishing.
#' https://statisticsbyjim.com/regression/interaction-effects/
NA

#' Various characteristics of States (and District of Columbia) including poverty
#'
#' This dataset was originally used by Gelman and Hill (2007) to demonstrate multiple regression.
#' In particular multicollinearity predicting `poverty` from `female_house` and `white`.
#'
#' @name poverty
#' @docType data
#' @format a data frame with 51 observations of 6 variables
#' \describe{
#'     \item{state}{The state.}
#'     \item{metro_res}{Percent of people in the state living in a metropolitan area.}
#'     \item{white}{Percent of the state population that is white.}
#'     \item{hs_grad}{Percent of the state population that has a high school diploma.}
#'     \item{poverty}{Percent of the state population living in poverty.}
#'     \item{female_house}{Percent of the state where the female is head of household.}
#' }
#' @references Gelman, H. & Hill, J. (2007). *Data Analysis using Regression and Multilevel/Hierarchical Models.*
#' Cambridge University Press.
NA

#' California Housing Prices
#'
#' Median house prices for California districts derived from the 1990 census.
#'
#' This is the dataset used in the second chapter of Aurélien Géron's recent book 'Hands-On Machine learning with
#' Scikit-Learn and TensorFlow'. It serves as an excellent introduction to implementing machine learning algorithms
#' because it requires rudimentary data cleaning, has an easily understandable list of variables and sits at an optimal
#' size between being to toyish and too cumbersome.
#'
#' The data contains information from the 1990 California census. So although it may not help you with predicting
#' current housing prices like the Zillow Zestimate dataset, it does provide an accessible introductory dataset for
#' teaching people about the basics of machine learning.
#'
#' @source https://www.kaggle.com/datasets/camnugent/california-housing-prices?resource=download
#' @name housing
#' @docType data
#' @format a data frame with 10,640 observations of 10 variables
#' \describe{
#'     \item{lognitude}{A measure of how far west a house is; a higher value is farther west}
#'     \item{latitude}{A measure of how far north a house is; a higher value is farther north}
#'     \item{housing_median_age}{Median age of a house within a block; a lower number is a newer building}
#'     \item{total_rooms}{Total number of rooms within a block}
#'     \item{total_bedrooms}{Total number of bedrooms within a block}
#'     \item{population}{Total number of people residing within a block}
#'     \item{households}{Total number of households, a group of people residing within a home unit, for a block}
#'     \item{median_income}{Median income for households within a block of houses (measured in tens of thousands of US Dollars)}
#'     \item{median_house_value}{Median house value for households within a block (measured in US Dollars)}
#'     \item{ocean_proximity}{Location of the house w.r.t ocean/sea}
#' }
#' @references Pace, R.K, & Barry, R. (1997). Sparse spatial autoregressions. *Statistics & Probability Letters 33*(3) 291-297.
NA
