# Regression tree demonstration
#
# Grows a regression tree one split at a time, predicting median_house_value
# from longitude and latitude (VisualStats::housing). The tree is grown
# best-first on a 70% training sample: each step splits the leaf where the
# split most reduces the sum of squared error. 30% is held out to compare
# training and test R-squared.
#
# Panels: the tree (hover for details, click to trace a node), the split plot
# (data and candidate splits for the newest or selected node), and a map of
# the partitions of longitude/latitude.

library(shiny)
library(bslib)
library(ggplot2)
library(cowplot)

housing <- VisualStats::housing

response <- "median_house_value"
predictors <- c("longitude", "latitude")
max_splits <- 150

# Find the split of a node that maximizes the reduction in sum of squares.
# Returns NULL if no valid split exists.
best_split <- function(df, idx, minbucket) {
	y <- df[[response]][idx]
	n <- length(y)
	if(n < 2 * minbucket) return(NULL)
	sse_parent <- sum((y - mean(y))^2)
	best <- NULL
	curves <- list()
	for(v in predictors) {
		x <- df[[v]][idx]
		o <- order(x)
		xs <- x[o]; ys <- y[o]
		i <- seq(minbucket, n - minbucket)
		cs <- cumsum(ys); cs2 <- cumsum(ys^2)
		nl <- i; nr <- n - i
		sse_l <- cs2[i] - cs[i]^2 / nl
		sse_r <- (cs2[n] - cs2[i]) - (cs[n] - cs[i])^2 / nr
		ok <- xs[i] != xs[i + 1]
		if(!any(ok)) next
		gain <- ifelse(ok, sse_parent - sse_l - sse_r, -Inf)
		curve <- data.frame(variable = v,
							value = (xs[i] + xs[i + 1]) / 2,
							gain = gain)[ok, ]
		curves[[v]] <- curve
		j <- which.max(curve$gain)
		if(is.null(best) || curve$gain[j] > best$gain) {
			best <- list(variable = v, value = curve$value[j],
						 gain = curve$gain[j])
		}
	}
	if(!is.null(best)) best$curve <- do.call(rbind, curves)
	best
}

# Grow the tree best-first: at each step split the leaf with the largest
# reduction in sum of squares. Nodes are stored in a list.
grow_tree <- function(df, n_splits, minbucket) {
	nodes <- list(list(id = 1, parent = NA, depth = 0, idx = seq_len(nrow(df)),
					   created = 0, step = NA, left = NA, right = NA))
	nodes[[1]]$cand <- best_split(df, nodes[[1]]$idx, minbucket)
	for(s in seq_len(n_splits)) {
		leaves <- which(sapply(nodes, function(n) is.na(n$step) && !is.null(n$cand)))
		if(length(leaves) == 0) break
		k <- leaves[which.max(sapply(leaves, function(i) nodes[[i]]$cand$gain))]
		cand <- nodes[[k]]$cand
		go_left <- df[[cand$variable]][nodes[[k]]$idx] <= cand$value
		kids <- list(nodes[[k]]$idx[go_left], nodes[[k]]$idx[!go_left])
		nodes[[k]]$step <- s
		for(j in 1:2) {
			id <- length(nodes) + 1
			nodes[[k]][[c("left", "right")[j]]] <- id
			nodes[[id]] <- list(id = id, parent = k, depth = nodes[[k]]$depth + 1,
								idx = kids[[j]], created = s, step = NA,
								left = NA, right = NA)
			nodes[[id]]$cand <- best_split(df, kids[[j]], minbucket)
		}
	}
	nodes
}

# R-squared of the tree as of step k, with leaf means estimated on `df` and
# evaluated on `newdata` (the training data itself or a held-out set)
r2_at <- function(nodes, df, newdata, k) {
	pred <- rep(NA_real_, nrow(newdata))
	route <- function(id, rows) {
		n <- nodes[[id]]
		if(!is.na(n$step) && n$step <= k) {
			go <- newdata[[n$cand$variable]][rows] <= n$cand$value
			route(n$left, rows[go])
			route(n$right, rows[!go])
		} else {
			pred[rows] <<- mean(df[[response]][n$idx])
		}
	}
	route(1, seq_len(nrow(newdata)))
	y <- newdata[[response]]
	1 - sum((y - pred)^2) / sum((y - mean(y))^2)
}

plot_r2 <- function(nodes, df, test, k) {
	n_steps <- max(sapply(nodes, function(n) if(is.na(n$step)) 0 else n$step))
	# Step 0 (no splits) can't be shown on a log axis
	steps <- 1:n_steps
	d <- rbind(
		data.frame(splits = steps, set = "Training",
				   r2 = sapply(steps, function(i) r2_at(nodes, df, df, i))),
		data.frame(splits = steps, set = "Test (held out)",
				   r2 = sapply(steps, function(i) r2_at(nodes, df, test, i))))
	ggplot(d, aes(x = splits, y = r2, color = set)) +
		geom_line() +
		geom_point() +
		geom_vline(xintercept = k, linetype = "dashed") +
		scale_x_continuous(transform = "log10",
						   breaks = c(1, 2, 5, 10, 20, 50, 100, 150)) +
		labs(x = "Number of splits (log scale)", y = "R-squared", color = NULL,
			 title = "Training vs. test R-squared") +
		theme_minimal(base_size = 11) +
		theme(legend.position = "bottom")
}

# Layout and plot of the tree as of a given step
plot_tree <- function(nodes, df, k, label_mode = "auto", selected = NULL) {
	vis <- Filter(function(n) n$created <= k, nodes)
	info <- do.call(rbind, lapply(vis, function(n) {
		internal <- !is.na(n$step) && n$step <= k
		data.frame(id = n$id, parent = n$parent, depth = n$depth,
				   n = length(n$idx),
				   mean = mean(df[[response]][n$idx]),
				   sd = sd(df[[response]][n$idx]),
				   min = min(df[[response]][n$idx]),
				   max = max(df[[response]][n$idx]),
				   gain = if(internal) n$cand$gain else NA,
				   step = if(internal) n$step else NA,
				   internal = internal,
				   left = if(internal) n$left else NA,
				   right = if(internal) n$right else NA,
				   split_var = if(internal) n$cand$variable else NA,
				   split_val = if(internal) n$cand$value else NA,
				   newest = !is.na(n$step) && n$step == k)
	}))
	info$x <- NA_real_
	counter <- 0
	place <- function(id) {
		r <- info[info$id == id, ]
		if(!r$internal) {
			counter <<- counter + 1
			info$x[info$id == id] <<- counter
		} else {
			place(r$left); place(r$right)
			info$x[info$id == id] <<- mean(info$x[info$id %in% c(r$left, r$right)])
		}
	}
	place(1)
	info$y <- -info$depth
	info$label <- paste0(ifelse(info$internal,
								paste0(info$split_var, "\n<= ", round(info$split_val, 2), "\n"),
								"Leaf\n"),
						 "n = ", format(info$n, big.mark = ","),
						 "\n$", format(round(info$mean), big.mark = ","))
	edges <- merge(info[!is.na(info$parent), c("id", "parent", "x", "y")],
				   info[, c("id", "x", "y")], by.x = "parent", by.y = "id",
				   suffixes = c("", "_p"))
	if(label_mode == "auto") {
		n_leaves <- sum(!info$internal)
		label_mode <- if(n_leaves <= 10) "full" else if(n_leaves <= 25) "small" else
			if(n_leaves <= 60) "tiny" else "none"
	}
	# Shorter labels for the tiny mode
	info$short <- ifelse(info$internal,
						 paste0(substr(info$split_var, 1, 3), "<=", round(info$split_val, 1)),
						 paste0("$", round(info$mean / 1000), "k"))
	p <- ggplot() +
		geom_segment(data = edges, aes(x = x_p, y = y_p, xend = x, yend = y),
					 color = "grey50")
	p <- if(label_mode == "none") {
		p + geom_point(data = info, aes(x = x, y = y, fill = internal, stroke = newest),
					   shape = 21, size = 3, show.legend = FALSE) +
			scale_discrete_manual("stroke", values = c("TRUE" = 2.5, "FALSE" = 0.4))
	} else {
		p + geom_label(data = info,
					   aes(x = x, y = y, label = if(label_mode == "tiny") short else label,
					   	fill = internal, linewidth = newest),
					   size = c(full = 3, small = 2.2, tiny = 1.8)[[label_mode]],
					   lineheight = 0.9, show.legend = FALSE) +
			scale_linewidth_manual(values = if(label_mode == "full") {
				c("TRUE" = 1.2, "FALSE" = 0.25)
			} else c("TRUE" = 0.5, "FALSE" = 0.15))
	}
	# Redraw the selected node in red on top
	sel <- if(is.null(selected)) info[0, ] else info[info$id == selected, ]
	if(nrow(sel) == 1) {
		p <- if(label_mode == "none") {
			p + geom_point(data = sel, aes(x = x, y = y), shape = 21, size = 5,
						   fill = NA, color = "#E41A1C", stroke = 1.5)
		} else {
			p + geom_label(data = sel,
						   aes(x = x, y = y, label = if(label_mode == "tiny") short else label),
						   size = c(full = 3, small = 2.2, tiny = 1.8)[[label_mode]],
						   lineheight = 0.9, color = "#E41A1C", fill = "#FDE8E8",
						   linewidth = 0.8)
		}
	}
	out <- p +
		scale_fill_manual(values = c("TRUE" = "#DCE9F7", "FALSE" = "#E8F3E0")) +
		scale_y_continuous(expand = expansion(add = 0.5)) +
		scale_x_continuous(expand = expansion(add = 0.7)) +
		theme_void() +
		labs(title = "Regression tree",
			 subtitle = "Left branch: condition true (<=). Right branch: false (>). Thick border: split just added. Hover for details; click a node to trace it (red) and show its split.")
	# Node details are kept for the hover tooltip
	attr(out, "info") <- info
	out
}

# Map of the partitions as of step k, rectangles colored by leaf mean
plot_map <- function(nodes, df, k, selected = NULL) {
	rects <- list()
	newest <- NULL
	sel_rect <- NULL
	walk <- function(id, b) {
		n <- nodes[[id]]
		if(!is.null(selected) && id == selected) {
			sel_rect <<- data.frame(xmin = b[["xmin"]], xmax = b[["xmax"]],
									ymin = b[["ymin"]], ymax = b[["ymax"]])
		}
		if(!is.na(n$step) && n$step <= k) {
			v <- n$cand$variable; val <- n$cand$value
			if(n$step == k) {
				newest <<- if(v == "longitude") {
					data.frame(x = val, xend = val, y = b[["ymin"]], yend = b[["ymax"]])
				} else {
					data.frame(x = b[["xmin"]], xend = b[["xmax"]], y = val, yend = val)
				}
			}
			bl <- b; br <- b
			if(v == "longitude") { bl["xmax"] <- val; br["xmin"] <- val
			} else { bl["ymax"] <- val; br["ymin"] <- val }
			walk(n$left, bl); walk(n$right, br)
		} else {
			rects[[length(rects) + 1]] <<- data.frame(
				xmin = b[["xmin"]], xmax = b[["xmax"]], ymin = b[["ymin"]], ymax = b[["ymax"]],
				mean = mean(df[[response]][n$idx]))
		}
	}
	walk(1, c(xmin = min(df$longitude), xmax = max(df$longitude),
			  ymin = min(df$latitude), ymax = max(df$latitude)))
	rects <- do.call(rbind, rects)
	cur <- Filter(function(n) !is.na(n$step) && n$step == k, nodes)[[1]]$cand
	set.seed(2)
	ds <- df[sample(nrow(df), min(nrow(df), 3000)), ]
	ggplot() +
		geom_rect(data = rects, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
									fill = mean), color = "white", alpha = 0.85) +
		geom_point(data = ds, aes(x = longitude, y = latitude), size = 0.2, alpha = 0.3) +
		geom_segment(data = newest, aes(x = x, xend = xend, y = y, yend = yend),
					 linewidth = 1.5, color = "black", lineend = "round") +
		(if(!is.null(sel_rect)) geom_rect(data = sel_rect,
				aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
				fill = NA, color = "#E41A1C", linewidth = 1.5)) +
		scale_fill_viridis_c(labels = scales::label_dollar(), name = "Leaf mean") +
		coord_quickmap(expand = FALSE) +
		labs(title = "Partitions of longitude and latitude",
			 subtitle = paste0("Black line: most recent split (", cur$variable, " at ", round(cur$value, 3), ")",
							  if(!is.null(sel_rect)) "; red box: selected node")) +
		theme_minimal()
}

# Plot of the node being split at step k
plot_split <- function(nodes, df, k, selected = NULL) {
	# Follow the selected node if it has been split by step k, else the latest split
	sel_split <- !is.null(selected) && !is.na(nodes[[selected]]$step) &&
		nodes[[selected]]$step <= k
	node <- if(sel_split) nodes[[selected]] else
		Filter(function(n) !is.na(n$step) && n$step == k, nodes)[[1]]
	cand <- node$cand
	d <- df[node$idx, ]
	v <- cand$variable
	d$side <- ifelse(d[[v]] <= cand$value, "left", "right")
	means <- aggregate(d[[response]], list(side = d$side), mean)
	names(means)[2] <- "mean"
	rng <- range(d[[v]])
	segs <- data.frame(x = c(rng[1], cand$value), xend = c(cand$value, rng[2]),
					   mean = means$mean[match(c("left", "right"), means$side)])
	sse_before <- sum((d[[response]] - mean(d[[response]]))^2)

	set.seed(2)
	ds <- if(nrow(d) > 4000) d[sample(nrow(d), 4000), ] else d

	note <- if(sel_split) "" else if(!is.null(selected)) {
		"\nSelected node is a leaf (no split); showing the latest split"
	} else ""

	p1 <- ggplot(ds, aes(x = .data[[v]], y = .data[[response]], color = side)) +
		geom_point(alpha = 0.3, size = 0.8) +
		geom_segment(data = segs, aes(x = x, xend = xend, y = mean, yend = mean),
					 inherit.aes = FALSE, linewidth = 1.2) +
		geom_vline(xintercept = cand$value, linetype = "dashed") +
		scale_y_continuous(labels = scales::label_dollar()) +
		scale_color_manual(values = c(left = "#1B9E77", right = "#D95F02")) +
		labs(title = paste0("Node ", node$id, " (step ", node$step, "): split on ", v,
							" at ", round(cand$value, 3)),
			 subtitle = paste0("Node with n = ", format(nrow(d), big.mark = ","),
			 				  "; horizontal lines are the mean of each side", note),
			 y = response, color = "Side of split") +
		theme_minimal() + theme(legend.position = "bottom")

	cv <- cand$curve
	cv$variable <- factor(cv$variable, levels = predictors)
	p2 <- ggplot(cv, aes(x = value, y = gain)) +
		geom_line() +
		geom_point(data = data.frame(variable = factor(v, levels = predictors),
									 value = cand$value, gain = cand$gain),
				   color = "red", size = 3) +
		facet_wrap(~variable, scales = "free_x") +
		scale_y_continuous(labels = function(x) paste0(round(x / sse_before * 100), "%")) +
		labs(title = "Every candidate split in this node",
			 subtitle = "Reduction in sum of squared error; the best split across both variables is in red",
			 x = "Candidate split value", y = "SSE reduction") +
		theme_minimal()

	plot_grid(p1, p2, ncol = 1, rel_heights = c(2, 1))
}

ui <- page_sidebar(
	title = "Regression Trees: Predicting Median House Value",
	sidebar = sidebar(
		width = 300,
		accordion(
			open = FALSE,
			accordion_panel(
				"How to use",
				tags$ul(
					style = "padding-left: 1.1em; margin-bottom: 0; font-size: 0.9em;",
					tags$li(strong("Number of splits:"), "step through tree growth. 1 shows only the",
							"root split; each step splits the leaf with the largest error reduction."),
					tags$li(strong("Hover"), "over a tree node to see its size, mean, spread and split."),
					tags$li(strong("Click"), "a node to trace it: it turns red on the tree, its region is",
							"outlined on the map, and the split plot shows that node's own split",
							"and candidate splits. Leaves have no split, so the plot keeps showing",
							"the latest split."),
					tags$li(strong("Reset selection"), "(or moving the slider) clears the selection and",
							"returns the split plot to the newest split."),
					tags$li("Use the other controls to change leaf size, node labels, and to show",
							"training vs. test R-squared.")
				)
			)
		),
		sliderInput("k", "Number of splits", min = 1, max = max_splits,
					value = 1, step = 1, animate = animationOptions(interval = 1500)),
		helpText("1 shows only the root split. Each step splits the leaf where the",
				 "split most reduces the sum of squared error."),
		sliderInput("minbucket", "Minimum observations per leaf",
					min = 5, max = 1000, value = 100, step = 5),
		actionButton("reset_sel", "Reset selection", class = "btn-sm"),
		selectInput("label_mode", "Tree node labels",
					choices = c("Auto (shrink as tree grows)" = "auto", "Full" = "full",
								"Small" = "small", "Tiny (abbreviated)" = "tiny",
								"None (dots only)" = "none")),
		checkboxInput("show_r2", "Show training and test R-squared by split", value = FALSE),
		conditionalPanel("input.show_r2", plotOutput("r2_plot", height = "260px")),
		hr(),
		uiOutput("summary")
	),
	layout_columns(
		col_widths = c(12, 6, 6), row_heights = c(1, 1.4),
		card(full_screen = TRUE,
			 div(style = "position: relative; height: 100%;",
			 	plotOutput("tree_plot", height = "100%",
			 			   hover = hoverOpts("tree_hover", delay = 100, delayType = "debounce"),
			 			   click = "tree_click"),
			 	uiOutput("tree_tip"))),
		card(full_screen = TRUE, plotOutput("split_plot")),
		card(full_screen = TRUE, plotOutput("map_plot"))
	)
)

server <- function(input, output, session) {
	all_data <- housing[complete.cases(housing[, c(response, predictors)]), ]
	# 70/30 split; the tree is grown on the training portion only
	set.seed(6271)
	in_train <- sample(nrow(all_data), round(0.7 * nrow(all_data)))
	df <- all_data[in_train, ]
	test <- all_data[-in_train, ]

	nodes <- reactive(grow_tree(df, max_splits, input$minbucket))
	k <- reactive(min(input$k, max(0, sapply(nodes(), function(n) if(is.na(n$step)) 0 else n$step))))

	# Node chosen by clicking the tree; cleared by clicking empty space
	selected <- reactiveVal(NULL)
	observeEvent(input$minbucket, selected(NULL))
	# Moving the slider (including the animation) or the button clears the selection
	observeEvent(input$k, selected(NULL))
	observeEvent(input$reset_sel, selected(NULL))
	observeEvent(input$tree_click, {
		info <- attr(tree_obj(), "info")
		node <- nearPoints(info, input$tree_click, xvar = "x", yvar = "y",
						   threshold = 20, maxpoints = 1)
		selected(if(nrow(node) == 1) node$id else NULL)
	})
	# Ignore the selection if the slider has moved back before the node existed
	sel <- reactive({
		s <- selected()
		if(!is.null(s) && nodes()[[s]]$created <= k()) s else NULL
	})

	tree_obj <- reactive(plot_tree(nodes(), df, k(), input$label_mode, sel()))
	output$tree_plot <- renderPlot(tree_obj())

	output$tree_tip <- renderUI({
		hover <- input$tree_hover
		if(is.null(hover)) return(NULL)
		info <- attr(tree_obj(), "info")
		node <- nearPoints(info, hover, xvar = "x", yvar = "y",
						   threshold = 20, maxpoints = 1)
		if(nrow(node) == 0) return(NULL)
		money <- function(x) paste0("$", format(round(x), big.mark = ","))
		sum_sq_total <- sum((df[[response]] - mean(df[[response]]))^2)
		rule <- if(node$internal) {
			tagList(strong("Split: "), node$split_var, " <= ", round(node$split_val, 3),
					br(), strong("Added at step: "), node$step,
					br(), strong("SSE reduction: "),
					paste0(round(node$gain / sum_sq_total * 100, 1), "% of total"))
		} else strong("Leaf (prediction = mean)")
		# Position the tooltip just right of and below the cursor
		style <- paste0("position:absolute; z-index:100; pointer-events:none; ",
						"background-color: rgba(255,255,255,0.95); border: 1px solid #888; ",
						"border-radius: 4px; padding: 5px 8px; font-size: 12px; ",
						"left:", hover$coords_css$x + 12, "px; top:", hover$coords_css$y + 12, "px;")
		div(style = style,
			strong(paste("Node", node$id)), br(), rule, br(),
			strong("n: "), format(node$n, big.mark = ","),
			paste0(" (", round(node$n / nrow(df) * 100, 1), "% of training)"), br(),
			strong("Mean: "), money(node$mean), br(),
			strong("SD: "), money(node$sd), br(),
			strong("Range: "), money(node$min), " to ", money(node$max))
	})
	output$split_plot <- renderPlot(plot_split(nodes(), df, k(), sel()))

	output$map_plot <- renderPlot(plot_map(nodes(), df, k(), sel()))

	output$r2_plot <- renderPlot(plot_r2(nodes(), df, test, k()))

	output$summary <- renderUI({
		nd <- nodes()
		vis <- Filter(function(n) n$created <= k(), nd)
		leaves <- Filter(function(n) is.na(n$step) || n$step > k(), vis)
		r2_train <- r2_at(nd, df, df, k())
		r2_test <- r2_at(nd, df, test, k())
		tagList(
			p(strong("Leaves: "), length(leaves)),
			p(strong("Training R-squared: "), round(r2_train, 3)),
			p(strong("Test R-squared: "), round(r2_test, 3)),
			helpText("Tree is grown on a random 70% of the data; 30% is held out.")
		)
	})
}

shinyApp(ui, server)
