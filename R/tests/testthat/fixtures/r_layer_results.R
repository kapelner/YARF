#What the parts of YARF around the trees give for fixed inputs. make_r_layer.R stores it, test-r-layer.R compares.
#Everything random is drawn first, so that the inputs do not depend on the random numbers that YARF uses.
r_layer_results = function(with_compiler){
	quiet = function(expr){
		utils::capture.output(result <- expr)
		result
	}
	set.seed(20261224)
	n = 60
	letters_of = function(k) sample(letters[1 : k], n, TRUE)
	X = data.frame(
		num = round(rnorm(n), 3), int = sample(1 : 5, n, TRUE), log = runif(n) > 0.5,
		fac = factor(letters_of(3), levels = c("c", "a", "b", "unused")), one = factor(rep("only", n)), 
		ord = factor(letters_of(3), levels = c("b", "a", "c"), ordered = TRUE), chr = letters_of(2), stringsAsFactors = FALSE
	)
	X[["with space_1"]] = factor(letters_of(2), labels = c("l x", "\u00e9"))
	X_na = X
	for (j in c("num", "int", "log", "fac", "ord", "chr")) X_na[sample(n, 8), j] = NA
	y = round(X$num + X$int / 2 + (X$fac == "a") + rnorm(n, sd = 0.3), 3)
	y2 = factor(ifelse(y > 2, "yes", "no"))
	y3 = factor(ifelse(y > 2.5, "high", ifelse(y > 1.2, "mid", "low")))
	bootstrap = lapply(1 : 12, function(t) sample(n, n, TRUE))
	indices = sample(n, 40)
	new_data = X_na[sample(n, 20), ]
	curves = list(
		smooth = data.frame(fpr = (0 : 10) / 10, tpr = sqrt((0 : 10) / 10)),
		ties = data.frame(fpr = c(0, 0.2, 0.2, 0.5, 1), tpr = c(0, 0.3, 0.5, 0.9, 1)),
		noisy = data.frame(fpr = sort(runif(300)), tpr = sort(runif(300)))
	)
	result = list()
	
	#preprocessing
	features_of = function(X){
		levels_of = vapply(X, function(x) if (is.ordered(x) || !(is.factor(x) || is.character(x))) 0L else nlevels(factor(x)), integer(1), USE.NAMES = FALSE)
		list(data = quiet(YARF(X, seq_len(nrow(X)) + 0, num_trees = 1, nodesize = 1, verbose = FALSE))$model_matrix_training_data, factor_lengths = levels_of[levels_of > 0])
	}
	imputed = function(X) quiet(YARF(X, seq_len(nrow(X)) + 0, num_trees = 1, nodesize = 1, verbose = FALSE, replace_missing_data_with_x_j_bar = TRUE))$X
	result$matrix = features_of(X)
	result$matrix_na = features_of(X_na)
	fit = function(X, y, num_trees = 12, ...) quiet(YARF(X, y, num_trees = num_trees, seed = 3, bootstrap_indices = bootstrap[1 : num_trees], verbose = FALSE, ...))
	reg = fit(X_na, y)
	result$features = reg$training_data_features
	result$training_matrix = reg$model_matrix_training_data
	new_matrix = function(new_data){
		warnings = character()
		data = withCallingHandlers(pre_process_new_data(new_data, reg), warning = function(w){
			warnings <<- c(warnings, conditionMessage(w))
			invokeRestart("muffleWarning")
		})
		attr(data, "table") = NULL
		list(data = unname(data), names = colnames(data), warnings = warnings)
	}
	result$new_all = new_matrix(new_data)
	result$new_one_row = new_matrix(new_data[3, ])
	result$new_order = new_matrix(new_data[, rev(names(new_data))])
	unseen = new_data
	unseen$fac = factor(ifelse(is.na(unseen$fac) | unseen$fac == "a", "new", as.character(unseen$fac)))
	result$new_unseen = new_matrix(unseen)
	result$predict = suppressWarnings(list(predict(reg, new_data), predict(reg, unseen), predict(reg, new_data[3, ])))
	
	#imputation
	ties = data.frame(a = c(1, NA, 4, NA), f = factor(c("u", "v", NA, "v")), none = NA_real_, g = factor(c("q", "p", NA, NA), levels = c("q", "p")))
	result$impute = imputed(ties)
	result$impute_X = imputed(X_na[, 1 : 6])
	
	#out-of-bag results
	summary_of = function(mod) unclass(mod)[intersect(names(mod), c("num_trees_completed", "num_oob_obs_missing", "y_oob", "residuals", "L1_err_oob",
		"L2_err_oob", "pseudo_rsq_oob", "rmse_oob", "mae_oob", "misclassification_error", "classification_accuracy", "confusion_matrix", 
		"y_oob_costs", "y_oob_total_cost", "y_oob_average_cost", "y_oob_median_cost"))]
	two = fit(X_na, y2)
	three = fit(X_na, y3)
	result$oob = list(reg = summary_of(reg), two = summary_of(two), three = summary_of(three), 
		few = summary_of(fit(X, y, num_trees = 2)), few_classes = summary_of(fit(X, y3, num_trees = 2)),
		indices = summary_of(quiet(YARF_update_with_oob_results(reg, indices = indices))))
	if (with_compiler){
		cost = "double oobCost(double y_hat, double y){ return y_hat > y ? 2 * (y_hat - y) : y - y_hat; }"
		result$oob_custom = summary_of(fit(X, y, num_trees = 2, oob_cost_calculation_script = cost))
	}
	
	#queries
	result$interactions = first_order_interaction_investigator(reg, plot = FALSE, num_var_plot = 30)
	result$interactions_non_self = first_order_interaction_investigator(reg, plot = FALSE, only_non_self_interactions = TRUE, num_var_plot = Inf)
	plain = function(x){
		if (inherits(x, "YARFNode")){
			attributes(x) = list(names = names(x))
			return(x)
		}
		if (is.list(x)) lapply(x, plain) else x
	}
	result$nodes_oob = plain(prediction_nodes(reg)[1 : 5])
	result$nodes_new = plain(prediction_nodes(reg, new_data[1 : 5, ]))
	small = quiet(YARF(X[1 : 12, 1 : 3], y[1 : 12], num_trees = 5, seed = 3, bootstrap_indices = lapply(bootstrap[1 : 5], function(b) (b - 1) %% 12 + 1), verbose = FALSE, nodesize = 2))
	result$pairs = plain(compute_raw_proximity_info(small, verbose = FALSE))
	result$auc = suppressWarnings(sapply(curves, calcAUC, plot = FALSE))
	
	#the source of custom functions
	specs = YARF:::custom_function_specs()
	source_of = function(scripts, ...) YARF:::engine_function("compile_custom_functions", c(stats::setNames(scripts, vapply(specs[names(scripts)], `[[`, character(1), "arg")), list(...), compile = FALSE))$source
	scripts = lapply(specs, function(spec) paste0("#include <cmath>\nint helper(){\n\treturn 1;\n}\nauto ", spec$fun, "(){ return helper(); }"))
	result$source_all = source_of(scripts, shared_scripts = "#include <map>\ndouble shared(){ return 2; }")
	result$source_one = source_of(scripts["oob_cost"])
	result
}
