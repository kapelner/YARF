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
YARF_mixed = function(X, y, clusters, random = NULL, sample_clusters = FALSE, min_iterations = 6, max_iterations = 50, em_tolerance = 0.001, em_steps = 1000, num_folds = 5, ...) as_combined(engine_function("mixed", given()), given(), "YARF_mixed")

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
	no_others(...)
	of_combined("predict_mixed", object, given("object"))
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
	cat(of_combined("summary_mixed", x))
	invisible(x)
}
