#' Forests for clustered data, with random effects
#'
#' For observations that belong together, such as the visits of a patient, the pupils of a school or the sales of an agent. The response is what a forest predicts plus what is special about the cluster:
#' \deqn{y = f(x) + z'b + error}
#' The forest estimates f, which all clusters have in common. Each cluster has its own random effects b: always an intercept, and slopes for the features in \code{random}, so z is 1 and the values of these features.
#' The effects are normal with mean 0 and any covariance matrix, the errors are independent and normal with the same variance. This is the mixed-effects random forest (MERF) of Hajjem, Bellavance and Larocque (2014).
#'
#' \bold{When to use it.} If new observations come from clusters that the training data have, as here a cluster's own level is known, and clusters differ. For new clusters nothing is known but f, and then the gain is small or none.
#' It takes several forests (see below), so it is slower than \code{\link{YARF}}. How much it helps and where it does not: see \code{benchmarking/mixed}.
#'
#' @section The algorithm:
#' Every iteration fits a forest to the responses minus the random effects that are known so far. Its \bold{out-of-bag predictions} are taken for f, as in the paper, since those of trees that have seen an observation would follow it too closely. The rest,
#' y - f, gives the random effects and the variances by steps of an EM algorithm: steps 1 and 2 of section 3.3 of the thesis (see the references). For new data, all trees of the last forest predict f. There are three differences to the paper:
#' \itemize{
#'   \item The paper takes one EM step for each forest, and 300 forests. Here there are up to \code{em_steps} for each, which take next to no time, so that few forests are needed. If the algorithm converges, it is to a point of the same kind. \code{em_steps = 1} is the algorithm of the paper.
#'   \item It begins with half of the variance of y - f for the errors and half for the effects, where the paper has 1 for each. So the unit of the response does not matter.
#'   \item The trees have the same samples and random numbers in all iterations. So the forests change only because the responses do.
#' }
#' All forests have the settings in \code{...}.
#'
#' @section When it ends:
#' The paper watches the generalized log-likelihood (GLL, equation 3.2). It has no lower limit if a variance goes to 0, as it does if the clusters do not differ. So here it is -2 times the log-likelihood of the responses, the \code{deviance}, given f. It never
#' stands still, as forests jump a little when their responses change. So the mean of the deviance over the last three iterations is compared with that over the three before. The algorithm has converged if they differ by at most \code{em_tolerance} for each observation, or by no
#' more than twice the standard error of this difference, which means that nothing can be told from chance any more. The same must be true for each variance, with 1\% of its sum with the variance of the errors instead of \code{em_tolerance}. So there are at least 6 iterations, and mostly not many more. After
#' \code{max_iterations} it ends with a warning. The variances of slopes can still move a little when nothing else does. If you want to know them well, give a larger \code{min_iterations}, as the authors advise, and look at the component \code{history}, which has both criteria and all variances.
#' With \code{em_steps = 1}, variances that go to 0 do so slowly, and this rule may end too early for them. The result does not depend on the number of cores.
#'
#' @section Clusters and the samples of the trees:
#' The \code{clusters} of \code{\link{YARF}} say something else: that the observations of a cluster are in or out of the sample of a tree together, so that out-of-bag errors are those for new clusters. No effect of a cluster is estimated there. Here the trees draw
#' \bold{single observations}, as in the paper, whose reason is that observations are independent once the random effects are gone.
#'
#' With \code{sample_clusters = TRUE}, whole clusters are drawn, as with the \code{clusters} of \code{YARF}, so that no tree predicts out of bag for a cluster that it has seen. In \code{benchmarking/mixed}, this made next to no difference, but it was \bold{worse} where features have
#' one value for each cluster.
#'
#' @section When it does not help:
#' If features that matter have one value for each cluster, such as the size of a school, the effect of the feature and that of the cluster are hard to tell apart. Then the random effects take a part of f, and their variance is too large. In the benchmark, the predictions for
#' known clusters were still better than those of a plain forest if clusters had effects, but those for \bold{new clusters were 7 to 9\% worse}. For new clusters, there is little to gain at all: 2 to 3\% if clusters differ very much, and with random slopes it was 2\% worse.
#'
#' @section The error for new observations:
#' It is not the same for known and for new clusters, so there are two numbers, for models \bold{that have not seen the observation in any step}. The out-of-bag errors of the forest are not such: the random effects that were subtracted from its responses come from the
#' same responses. Instead, the data are divided into \code{num_folds} folds. In each, a fifth of the clusters (with 5 folds) is left out as a whole, and of the others a fifth of all observations. The whole algorithm runs for the rest,
#' and predicts both. So each observation is predicted twice:
#' \itemize{
#'   \item \code{known_cluster}: by a model that saw others of its cluster. \code{NA} for the only observation of a cluster.
#'   \item \code{new_cluster}: by a model that saw none of them.
#' }
#' With 5 folds, a model has about 60\% of the data, nearly as many as a tree sees different ones. So the errors are a little too large, above all with few observations in a cluster. In \code{benchmarking/mixed} it was up to 12\%, so do not compare them with the out-of-bag error of another forest. More folds make them more precise and take longer: with 10, a model has about 80\%.
#' \code{num_folds = 0} leaves them out, which is about four times as fast.
#'
#' @section Custom functions:
#' All custom functions of \code{\link{YARF}} work, in C++ and JavaScript, and in every forest (see \code{\link{YARF_custom_functions}}). \bold{The responses that they see are those without the random effects}, which can be negative even if y cannot. \code{oob_cost_calculation_script} is
#' the exception: besides its usual role in the forest, its average for the response itself is in \code{cost_oob}. In the forests of the folds, observations have the numbers that they have there, and there are as many trees as in the last forest for all data, so a
#' \code{convergence_script} is not asked again. The predictions of leaves and forests must be one number.
#'
#' @section What is not possible:
#' Classifications, \code{weights}, \code{max_seconds}, \code{wait = FALSE} and \code{split_rule = "poisson"}, which needs responses that are not negative. There are no standard errors, intervals or quantiles for these models. Functions for forests, such as \code{\link{YARF_importance}}, take the
#' component \code{forest}, and then are about f only. Its own out-of-bag error is that for the responses without random effects, and is \bold{too good} for new data.
#'
#' To save a model with \code{saveRDS()}, set \code{serialize = TRUE}, as for \code{YARF}, or call \code{YARF_serialize(model$forest)} before. \code{\link{YARF_export}} does not write these models.
#'
#' @param X					The data frame of the features. Missing values are treated as in \code{\link{YARF}}, but there may be none in features with a random slope.
#' @param y					The response: numbers. Observations where it is missing are left out.
#' @param clusters			The cluster of each observation: a vector or factor without missing values. There must be at least two, and one with several observations.
#' @param random			The names of the columns of \code{X} that have a random slope, or \code{NULL} (the default) for random intercepts only. They must be numbers, and vary within some clusters. The forest has these features too.
#' @param sample_clusters	Whether the trees draw whole clusters instead of observations (see below). The default is \code{FALSE}, as in the paper.
#' @param min_iterations	The smallest number of forests. The default is \code{6}, and less has no effect.
#' @param max_iterations	The largest number of forests for the model, and for each fold. The default is \code{50}.
#' @param em_tolerance		The change of the deviance for each observation at which the algorithm has converged (see below). The default is \code{0.001}. (\code{tolerance} is that of \code{YARF}, for the number of trees.)
#' @param em_steps			The largest number of EM steps for each forest. The default is \code{1000}. They end before if the deviance falls by at most a hundredth of \code{em_tolerance} for each observation.
#' @param num_folds			The number of folds for the errors for new observations, at least 3, or \code{0} for none. The default is \code{5}.
#' @param ...				Arguments for the forests, as in \code{\link{YARF}}, such as \code{num_trees}, \code{mtry} or \code{seed}. They must have names.
#' @return 					An object of class \code{YARF_mixed}: a list with, among others,
#' 							\item{forest}{the last forest, a YARF model for the responses without the random effects}
#' 							\item{random_effects}{a matrix with a row for each cluster and a column for each effect}
#' 							\item{covariance}{the covariance matrix of the effects}
#' 							\item{residual_variance}{the variance of the errors. The errors of the forest are in it, so it is too large as an estimate of the noise.}
#' 							\item{y_oob}{a data frame with the predictions \code{known_cluster} and \code{new_cluster} by models that did not see the observation}
#' 							\item{rmse_oob}{the root mean squared errors of both}
#' 							\item{cost_oob}{the averages of your \code{oob_cost_calculation_script} for both, if there is one}
#' 							\item{converged, num_iterations}{did the algorithm converge, and after how many forests?}
#' 							\item{history}{for each iteration the deviance, the GLL, the variances and the number of EM steps. The GLL is \code{NA} if a variance is 0.}
#'
#' @seealso \code{\link{predict.YARF_mixed}}; the \code{clusters} of \code{\link{YARF}}
#' @references Hajjem, A., Bellavance, F. and Larocque, D. (2014). Mixed-effects random forest for clustered data. Journal of Statistical Computation and Simulation 84, 1313-1328, \doi{10.1080/00949655.2012.741599}.
#'
#'   Hajjem, A. (2010). Mixed effects trees and forests for clustered data. Thesis, HEC Montreal, \url{http://biblos.hec.ca/biblio/theses/003002.PDF}. Its chapter 3 is this paper, and what was read for YARF.
#' @examples
#' # 30 clusters with 10 observations, each with its own level
#' set.seed(1)
#' cluster = rep(1:30, each = 10)
#' X = data.frame(a = runif(300), b = runif(300))
#' y = 5 * X$a^2 + rnorm(30, sd = 2)[cluster] + rnorm(300)
#' \donttest{
#' fit = YARF_mixed(X, y, cluster, num_trees = 100, seed = 1, verbose = FALSE)
#' fit
#'
#' # two observations of cluster 7 and one of a new cluster
#' predict(fit, X[1:3, ], clusters = c(7, 7, NA))
#'
#' # each cluster has its own slope of a, too
#' YARF_mixed(X, y, cluster, random = "a", num_trees = 100, seed = 1, num_folds = 0,
#'   verbose = FALSE)$covariance
#' }
#'
#' @author Adam Kapelner
#' @export
YARF_mixed = function(X, y, clusters, random = NULL, sample_clusters = FALSE, min_iterations = 6, max_iterations = 50, em_tolerance = 0.001, em_steps = 1000, num_folds = 5, ...){
	arguments = list(...)
	check_mixed_arguments(arguments)
	assertDataFrame(X, min.rows = 1, min.cols = 1)
	if (!is.numeric(y)){
		stop("'y' must be numeric: YARF_mixed() is for regressions only, as its random effects are added to the predictions of the forest.")
	}
	n = nrow(X)
	if (length(y) != n){
		stop("The number of responses must be equal to the number of observations in the training data.")
	}
	assertFlag(sample_clusters)
	assertCount(max_iterations, positive = TRUE)
	assertCount(min_iterations, positive = TRUE)
	if (!missing(min_iterations) && min_iterations > max_iterations){
		stop("'min_iterations' must be at most 'max_iterations'.")
	}
	assertNumber(em_tolerance, lower = .Machine$double.xmin, finite = TRUE)
	assertCount(em_steps, positive = TRUE)
	assertCount(num_folds)
	if (num_folds %in% 1 : 2){
		stop("'num_folds' must be 0 or at least 3.")
	}
	if (!is.atomic(clusters) || length(clusters) != n || anyNA(clusters)){
		stop("'clusters' must be a vector or factor with a value for each of the ", n, " observations, none of them missing.")
	}
	y = as.numeric(y)
	kept = !is.na(y)
	if (any(is.infinite(y))){
		stop("The responses must be finite.")
	}
	if (!all(kept)){
		by_row = intersect(c("bootstrap_indices", "other_indices"), names(Filter(Negate(is.null), arguments)))
		if (length(by_row) > 0){
			stop("Observations without a response are left out, so '", by_row[1], "' would have the numbers of other rows. Please leave them out yourself.")
		}
		if (length(arguments$strata) == n){
			arguments$strata = arguments$strata[kept]
		}
		if (is.data.frame(arguments$Xother)){
			arguments$Xother = arguments$Xother[kept, , drop = FALSE]
		}
	}
	groups = factor(clusters[kept])
	slopes = random_slopes(X[kept, , drop = FALSE], random)
	if (nlevels(groups) < 2){
		stop("There must be at least two 'clusters' with known responses, or nothing is known about how much clusters differ.")
	}
	if (num_folds > 0 && (!is.null(arguments$bootstrap_indices) || !is.null(arguments$other_indices))){
		stop("With 'bootstrap_indices' or 'other_indices', no forests can be fitted to a part of the observations, as the errors need. Set num_folds = 0 to do without them.")
	}

	arguments$X = X[kept, , drop = FALSE]
	arguments$y = y[kept]
	arguments["clusters"] = list(if (sample_clusters) groups)
	verbose = !isFALSE(arguments$verbose)
	forest = do.call(prepare_YARF, arguments)
	fold = 0
	fit = cpp_fit_mixed(forest_pointer(forest), as.integer(groups), slopes, as.integer(min(min_iterations, .Machine$integer.max)), as.integer(min(max_iterations, .Machine$integer.max)), as.integer(min(em_steps, .Machine$integer.max)), em_tolerance, as.integer(num_folds),
		forest$forest$settings$seed, if (verbose) function(of_fold, deviance, residual_variance){
			if (of_fold != fold){
				cat("Without fold", of_fold, "of", num_folds, "...\n")
				fold <<- of_fold
			}
			cat("  -2 log-likelihood:", format(deviance), " residual variance:", format(residual_variance), "\n")
		}, as.integer(get("YARF_NUM_CORES", YARF_globals)))
	forest$forest$pointer = fit$forest
	forest$y = fit$y
	forest$wait = TRUE
	if (!isFALSE(arguments$calculate_oob_error)){
		forest = YARF_update_with_oob_results(forest, forest$oob_cost_calculation_script)
	} else if (forest$serialize){
		YARF_serialize(forest)
	}

	effects = c("(Intercept)", colnames(slopes))
	na = function(x) replace(x, is.nan(x), NA)
	mixed = list(
		forest = forest,
		random_effects = structure(fit$effects, dimnames = list(levels(groups), effects)),
		covariance = structure(fit$covariance, dimnames = list(effects, effects)),
		residual_variance = fit$residual_variance,
		random = random,
		y = y,
		clusters = factor(clusters),
		sample_clusters = sample_clusters,
		num_folds = num_folds,
		converged = fit$converged,
		num_iterations = length(fit$deviance),
		history = data.frame(deviance = na(fit$deviance), gll = na(fit$gll), residual_variance = fit$residual_variances, structure(fit$variances, dimnames = list(NULL, effects)), em_steps = fit$em_steps, check.names = FALSE)
	)
	if (num_folds > 0){
		mixed$y_oob = data.frame(known_cluster = rep(NA_real_, n), new_cluster = NA_real_)
		mixed$y_oob[kept, ] = lapply(fit[c("known_cluster", "new_cluster")], na)
		mixed$rmse_oob = vapply(mixed$y_oob, function(y_hat) if (all(is.na(y_hat))) NA_real_ else sqrt(mean((y - y_hat)^2, na.rm = TRUE)), numeric(1))
		if (length(fit$costs) > 0){
			mixed$cost_oob = stats::setNames(na(fit$costs), names(mixed$rmse_oob))
		}
	}
	if (!fit$converged){
		warning("The algorithm did not converge within ", max_iterations, " iterations: the log-likelihood or a variance still changed by more than allowed, and by more than by chance. See the component 'history', and give a larger 'max_iterations' or 'em_tolerance', or more trees.", call. = FALSE)
	} else if (fit$num_folds_converged < num_folds){
		warning("The algorithm did not converge for ", num_folds - fit$num_folds_converged, " of the ", num_folds, " folds, whose predictions the errors come from. A larger 'max_iterations' can help.", call. = FALSE)
	}
	if (fit$num_without_prediction > 0){
		warning(fit$num_without_prediction, " observations are in the samples of all trees, so they have no out-of-bag prediction and do not count for the random effects. More trees help.", call. = FALSE)
	}
	class(mixed) = "YARF_mixed"
	mixed
}

##private: arguments for YARF() that YARF_mixed() cannot use
check_mixed_arguments = function(arguments){
	if (length(arguments) == 0){
		return(invisible(NULL))
	}
	if (is.null(names(arguments)) || any(names(arguments) == "")){
		stop("The arguments for YARF() in '...' must have names.", call. = FALSE)
	}
	unknown = setdiff(names(arguments), names(formals(YARF)))
	if (length(unknown) > 0){
		stop("Neither YARF_mixed() nor YARF() has the argument(s) ", paste0("'", unknown, "'", collapse = ", "), ".", call. = FALSE)
	}
	reasons = c(
		Xy = "give 'X' and 'y'",
		data = "there is no formula: give 'X' and 'y'",
		weights = "the likelihood of the random effects is that of observations which all count the same",
		class_weights = "there are no classes, as this is a regression",
		allow_missingness_in_y = "observations without a response are always left out",
		max_seconds = "each iteration needs a forest with the same number of trees",
		wait = "every iteration waits for its forest"
	)
	given = intersect(names(reasons), names(Filter(function(value) !is.null(value) && !identical(value, formals(YARF)$wait), arguments)))
	if (length(given) > 0){
		stop("YARF_mixed() does not take '", given[1], "': ", reasons[[given[1]]], ".", call. = FALSE)
	}
	if (length(dependent <- time_arguments(arguments)) > 0){
		stop("YARF_mixed() does not take '", dependent[1], "': its errors come from fits without a random part of the observations, whose neighbors in time would stay.", call. = FALSE)
	}
	if (identical(arguments$split_rule, "poisson")){
		stop("split_rule = \"poisson\" is for responses that are not negative. The forest is fitted to the responses without the random effects, which can be negative.", call. = FALSE)
	}
	if (!is.null(arguments$output_names)){
		stop("'output_names' is for predictions with several numbers, but random effects are added to one.", call. = FALSE)
	}
}

##private: a matrix with the columns of X that have a random slope
random_slopes = function(X, random){
	if (is.null(random)){
		return(matrix(0, nrow(X), 0))
	}
	assertCharacter(random, any.missing = FALSE, unique = TRUE)
	unknown = setdiff(random, names(X))
	if (length(unknown) > 0){
		stop("'random' has what is no column of X: ", paste(unknown, collapse = ", "), ". The intercept is always random.", call. = FALSE)
	}
	for (name in random){
		if (!is.numeric(X[[name]])){
			stop("A random slope needs numbers, and '", name, "' has none. For a factor, add a column of X with 0 and 1.", call. = FALSE)
		}
		if (!all(is.finite(X[[name]]))){
			stop("'", name, "' has missing or infinite values, so it cannot have a random slope.", call. = FALSE)
		}
	}
	slopes = as.matrix(X[random])
	storage.mode(slopes) = "double"
	dimnames(slopes) = list(NULL, random)
	slopes
}

#' Predict with a mixed-effects forest
#'
#' The prediction of the forest, plus the random effects of the cluster if the training data had it. For a new cluster nothing is known about its effects, whose mean is 0, so it gets the prediction of the forest alone, as in the paper.
#'
#' @param object			A model of \code{\link{YARF_mixed}}
#' @param new_data			A data frame with the features of the training data. Those with a random slope must not be missing in rows of known clusters.
#' @param clusters			The cluster of each row of \code{new_data}, or one for all, by the values that the training data had. A value that they did not have, and \code{NA}, is a new cluster. They must be given, unless \code{random_effects = FALSE}, so that nobody forgets them.
#' @param random_effects	\code{FALSE} leaves the random effects out for all rows: the prediction for a typical cluster
#' @param ...				Nothing else is possible: anything here is an error. So there are no intervals or standard errors.
#' @return 					A number for each row
#'
#' @seealso \code{\link{YARF_mixed}}, which has an example
#' @author Adam Kapelner
#' @export
predict.YARF_mixed = function(object, new_data, clusters, random_effects = TRUE, ...){
	others = match.call(expand.dots = FALSE)$...
	if (length(others) > 0){
		stop("predict() for a YARF_mixed model knows only 'new_data', 'clusters' and 'random_effects'. Intervals, quantiles and the like are not known for it: those of its component 'forest' leave the random effects out.", call. = FALSE)
	}
	assertDataFrame(new_data)
	assertFlag(random_effects)
	if (missing(clusters)){
		if (random_effects){
			stop("Please give the 'clusters' of the new observations, NA for new clusters. For predictions without random effects, set random_effects = FALSE.", call. = FALSE)
		}
	} else {
		if (!random_effects){
			stop("'clusters' have no effect with random_effects = FALSE.", call. = FALSE)
		}
		if (!(is.atomic(clusters) && length(clusters) %in% c(1, nrow(new_data)))){
			stop("'clusters' must have one value, or one for each of the ", nrow(new_data), " rows of 'new_data'.", call. = FALSE)
		}
	}
	fixed = stats::predict(object$forest, new_data)
	if (length(fixed) != nrow(new_data)){
		stop("Rows with missing values have no prediction, as the forest was built with use_missing_data = FALSE. Please leave them out.", call. = FALSE)
	}
	if (!random_effects){
		return(fixed)
	}
	clusters = rep_len(as.character(clusters), nrow(new_data))
	numbers = match(clusters, rownames(object$random_effects), nomatch = 0L)
	if (all(numbers == 0) && !all(is.na(clusters))){
		warning("None of the 'clusters' is in the training data, so the predictions have no random effects.", call. = FALSE)
	}
	slopes = matrix(0, nrow(new_data), length(object$random))
	known = numbers > 0
	if (any(known)){
		slopes[known, ] = random_slopes(as.data.frame(new_data)[known, , drop = FALSE], object$random)
	}
	fixed + cpp_random_part(object$random_effects, numbers, slopes)
}

#' Print a mixed-effects forest
#'
#' Prints the variances, whether the algorithm converged, and the errors for new observations of known and of new clusters
#'
#' @param x		A model of \code{\link{YARF_mixed}}
#' @param ...	Not used
#' @return 		The model, invisibly
#' @author Adam Kapelner
#' @export
print.YARF_mixed = function(x, ...){
	forest = x$forest
	cat("YARF v", format(packageVersion("YARF")), ", mixed-effects forest for regression\n", sep = "")
	cat(forest$num_trees, " trees, training data n = ", forest$n, " and p = ", forest$p, " in ", nrow(x$random_effects), " clusters", if (forest$n < length(x$y)) paste0(" (", length(x$y) - forest$n, " observations without a response left out)"), "\n", sep = "")
	cat(if (x$converged) "Converged after " else "Did NOT converge in ", x$num_iterations, " iterations.\n", sep = "")
	cat("Variances:\n")
	print(c(diag(x$covariance), residual = x$residual_variance), digits = 4)
	if (ncol(x$covariance) > 1){
		sds = sqrt(diag(x$covariance))
		cat("Correlations of the random effects:\n")
		print(x$covariance / ifelse(sds > 0, sds, NA) / rep(ifelse(sds > 0, sds, NA), each = length(sds)), digits = 3)
	}
	if (is.null(x$rmse_oob)){
		cat("The errors for new data are unknown, as 'num_folds' is 0.\n")
	} else {
		cat("RMSE for observations that the model did not see (", x$num_folds, " folds):\n", sep = "")
		cat("  of known clusters:", format(x$rmse_oob[["known_cluster"]], digits = 4), "\n")
		cat("  of new clusters:  ", format(x$rmse_oob[["new_cluster"]], digits = 4), "\n")
		if (!is.null(x$cost_oob)){
			cat("Average of your custom cost: ", format(x$cost_oob[["known_cluster"]], digits = 4), " and ", format(x$cost_oob[["new_cluster"]], digits = 4), "\n", sep = "")
		}
	}
	invisible(x)
}
