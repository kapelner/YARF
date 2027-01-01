#' Predict new observations
#'
#' The predictions of the trees are aggregated: by default, to their average for a regression, and to the class that most of them predict for a classification.
#' After \code{\link{YARF_calibrate}}, those of a regression are corrected by a straight line, as a forest predicts too close to the middle.
#' If classes are rare, \code{\link{YARF_threshold}} makes a model predict them more often.
#' An \code{aggregation_script} (see \code{\link{YARF}} and \code{\link{YARF_set_aggregation_method}}) can do something else.
#'
#' For the training data, this uses all trees, also those that were built with an observation, so the errors look too small. Use the out-of-bag
#' predictions \code{y_oob} instead: see \code{\link{YARF_update_with_oob_results}}.
#'
#' @section Class probabilities:
#' With \code{type = "prob"}, a classification gives the probability of each class: the share of the class among the training observations in the leaf of a new observation, averaged over
#' the trees (Malley et al., 2012). If the model has \code{weights}, they count in these shares. The class with the highest probability is not always the prediction of \code{type = "response"}, for which each
#' tree has one vote.
#' After \code{\link{YARF_calibrate}}, these are the corrected probabilities.
#'
#' The probabilities are often better if the leaves are not too small: with \code{nodesize = 1}, the default for a classification, most leaves have one class only, and the probabilities are then little more
#' than the shares of the votes. Try a \code{nodesize} of 10 or more, and compare the log scores or Brier scores of \code{\link{YARF_update_with_oob_results}} with \code{probabilities = TRUE}, which also gives the
#' out-of-bag probabilities.
#'
#' They depend on the trees, their observations and responses only. So a \code{node_assign_script}, a \code{leaf_predict_script} and a custom aggregation, which replace the predictions of
#' the leaves or of the forest, play no role, and there is a warning if the model has one. Such a function can give probabilities of its own with \code{type = "response"}. Observations in \code{other_indices} do not count, unless \code{honest = TRUE}: then only
#' those count that estimate the leaves.
#' With \code{\link{predict_if}}, only the trees that pass its test are averaged.
#'
#' @section SHAP values:
#' With \code{type = "shap"}, each prediction is divided up among the columns of the data: the SHAP value of a column tells by how much it has moved the prediction away from the baseline, the average prediction for
#' the samples of the trees (Lundberg et al., 2020). They are the exact Shapley values of a game whose players are the columns. If only some columns are known, a tree goes both ways at a split on another one, and
#' both predictions count by their shares of the sample of the tree (the "path-dependent" version). For each row, the values and the baseline add up to the prediction.
#'
#' For a classification, they explain the probabilities of the classes, the average over the trees of the shares of the classes in the leaf, and not the class with most votes. So there is a value for each class, and those of
#' all classes add up to 0. A factor has one value, not one for each level. With \code{weights}, the shares are those of the weights.
#'
#' Models with several columns in a custom split, or a custom function for the aggregation, for predictions in a leaf, for several numbers or for the leaves of a classification have no SHAP values: this is an error.
#'
#' Be careful with their mean size as a measure of importance: if the signal is weak, independent noise can have larger SHAP values than correlated columns that matter, as they explain the trees and not the
#' data. See the section on this in \code{\link{YARF_importance}}, whose types \code{"impurity_oob"} and \code{"permutation"} are better for that.
#'
#' @section Local MDI+:
#' With \code{type = "mdi_plus"}, each column gets what it adds by the regressions of MDI+ (Liang et al., 2026), the same as those of \code{\link{YARF_importance}} with \code{type = "mdi_plus"}. For each tree, there is a ridge regression of the response on
#' its splits and on the columns that it splits on. A column gets the sum of its coefficients times the values of its splits, and of the column itself, in this row, each less the mean in the training data. A tree that does not split on
#' it gives 0. The values are averaged over the trees. To rank the columns for a row, take the absolute values. A factor has one value, and a classification has one for each class.
#'
#' \bold{The values and the baseline do not add up to the prediction of the forest}, as SHAP values do, but to that of these regressions, which had a correlation of 0.89 to 0.97 with it in our simulations. The baseline is the average response. SHAP values explain what the forest
#' predicts, and Local MDI+ a smoother model of the response made from the same splits. So what the leaves predict and custom aggregations play no role, and \code{\link{YARF_shrink}} changes nothing. As the columns have linear effects,
#' the values go on beyond the range of the training data, where the predictions of a forest are constant. A missing value has the average linear effect.
#'
#' The regressions have all observations of the training data, as in the paper. So for a row of the training data, its own response has an effect on its values. The penalty is the one with which observations, or clusters, are predicted best by the regressions without them.
#' The paper has an elastic net and a logistic regression for classes. Here it is a ridge regression, with squared errors for each class.
#'
#' In our simulations, regressions with 250 observations and 20 columns, 5 of them useful, Local MDI+ and SHAP values ranked the columns of a row \bold{equally well}: a useful one was above a useless one in 82\% of the pairs for both. Local MDI+ was better where effects were
#' linear, columns correlated and there was little noise (86\% against 81\%), and otherwise neither was clearly better. The paper finds a larger advantage, on other data and with other regressions. The time is that of the regressions, which grows with about the third power of the number of leaves, and hardly
#' depends on the number of rows of \code{new_data}; that of SHAP values grows with it. So for few rows SHAP values are faster, and for many rows Local MDI+ is, unless there are thousands of training observations in small leaves.
#'
#' Models with several columns in a custom split have no Local MDI+: this is an error, and so are infinite values in a column that a tree splits on.
#'
#' @section Which intervals for new responses:
#' There are four kinds. On seven data sets with 20 repetitions each, for the level 0.9 and with the same forests (\code{benchmarking/local_errors} in the repository):
#' \tabular{lrrr}{
#'   \tab responses inside \tab least and most of a data set \tab width \cr
#'   \code{interval = "oob"} \tab 90\% \tab 87 to 90\% \tab 1 \cr
#'   \code{interval = "local"} \tab 90\% \tab 86 to 93\% \tab 0.95 \cr
#'   \code{interval = "conformal"} \tab 90\% \tab 90 to 91\% \tab 1.01 \cr
#'   \code{type = "quantiles"} for 0.05 and 0.95 \tab 92\% \tab 83 to 98\% \tab 1.09
#' }
#' \itemize{
#'   \item \code{interval = "local"} was the best on average: by the interval score, which counts width and misses, 5\% better than \code{"oob"}. The widths follow the errors of similar observations. Take it if the errors differ between rows. It was 1 to 2\% worse where there was little to learn.
#'   \item \code{interval = "oob"} is the simplest, with the same width for all rows, and as good if there is much noise that is the same everywhere.
#'   \item \code{interval = "conformal"} is for few observations, for \code{clusters}, if a guarantee is needed, and for sets of classes.
#'   \item \code{type = "quantiles"} is if the whole distribution matters. By the interval score, it was 12 to 16\% better than \code{"local"} on two data sets, red wine and triazine, and 3 to 37\% worse on the other five.
#' }
#' The standard errors below are for none of this: they are about the prediction, not about a new response.
#'
#' @section Quantiles:
#' With \code{type = "quantiles"}, a regression gives quantiles of the response for each row, by quantile regression forests (Meinshausen, 2006). The forest is the usual one: its prediction is an average of the
#' training responses, in which those that share many leaves with the row have a large weight. The same weights give a whole distribution of the response, not only its average. The quantile for 0.9 is the smallest
#' training response for which it and all smaller ones have at least 0.9 of the weight. So quantiles are always responses of the training data, never lie beyond them, and never cross.
#'
#' \bold{Two quantiles make a prediction interval}: \code{quantiles = c(0.05, 0.95)} is meant to hold 90\% of new responses, which the standard errors below are not for. It is wide where the responses vary much, and
#' narrower where they do not. \bold{There is no guarantee for its coverage.} On nine data sets (\code{benchmarking/quantile_forests} in the repository) such intervals held 92\% of new responses on average, between 82 and 98\%. Most were too wide,
#' as the leaves also have observations with another mean than the row.
#'
#' When to use them: if the spread or the shape of the distribution differs between observations. Where the noise depended on a feature, these intervals held 88 and 91\% of the responses in the noisiest third, and
#' the intervals of \code{interval = "oob"}, which have the same width everywhere, only 78 and 80\%. But \bold{if the noise is the same everywhere, the out-of-bag errors are better}: their
#' intervals were 9 to 35\% narrower, and held 90\%.
#'
#' Between a \code{nodesize} of 1, the default 5 and 10, no difference was seen, and larger ones were worse. With fewer than 200 observations, 10 or 20 came closer to 90\%, as the forest then has few responses for a row.
#' Extreme quantiles need much data for the same reason:
#' those for 0.01 and 0.99 are often little more than the smallest and largest response near the row. See \code{type = "extreme"} below.
#' \code{mtry} matters more if there are few features: with five of them, 2 instead of the default 1 lowered the pinball loss by 5 to 10\%.
#'
#' \emph{The weights.} They are those that make the prediction of the forest, as in the paper: the average over the trees of the shares of the observations in the leaf. In the paper the leaf is written
#' as one of all training observations, though its trees, too, are grown from bootstrap samples, and an average of all of them would not be the prediction. YARF takes the sample of the tree, where an
#' observation that was drawn twice counts twice. So the average of the distribution is the prediction, and the weights are \code{query.weights()} of \code{\link{YARF_custom_functions}}. The packages quantregForest and ranger instead keep
#' one observation of each leaf, drawn at random, and interpolate between those of the trees. With \code{weights}, the shares are those of the weights, as in the predictions.
#'
#' \emph{Rows of the training data} are in the leaves of the trees that have seen them, so \bold{their quantiles include their own response}, and intervals for them hold it too often. Judge them with new data. This also holds
#' with \code{clusters}, for new rows of a cluster that is in the training data.
#'
#' They depend on the trees, their observations and the responses only. So a \code{node_assign_script}, a \code{leaf_predict_script}, a custom aggregation, \code{\link{YARF_shrink}}, the line of \code{\link{YARF_calibrate}} and the bounds of \code{monotone}, which change the predictions of
#' the leaves or of the forest, play no role, and there is a warning if the model has one. The average of the distribution is then not the prediction. Neither is it with \code{split_rule = "absolute"}, whose leaves predict medians. Quantiles are of the
#' responses \code{y}, also if a \code{prepare_tree_script} gives the trees others. Observations in \code{other_indices} do not count, but with \code{honest = TRUE} the weights are those of the observations that estimate the leaves. Missing responses do not count either, and a leaf without a known one is left out: \code{NA} if all are.
#'
#' @section Extreme quantiles:
#' With \code{type = "extreme"}, a regression gives quantiles so far out that few or no training responses are beyond them, by extremal random forests (Gnecco, Terefe and Engelke, 2024). What is above a high quantile of nearly every distribution looks like a generalized Pareto distribution, and
#' this has two numbers only, a scale and a shape. They are fitted for each row, with the weights of the forest that \code{type = "quantiles"} has, and then tell how the tail goes on:
#' \enumerate{
#'   \item The \emph{threshold} of a row is its quantile for \code{extreme_from}, 0.8 by default, as from \code{type = "quantiles"}. Those of the training data come only from the trees for which an observation is out of bag, as its own response would pull its threshold up. \code{clusters} stay together.
#'   \item The \emph{excesses} are the training responses minus their thresholds, if above 0. For each new row, the scale and shape are those with the highest likelihood of the excesses, where each has the weight of its observation.
#'   \item The \code{quantiles} are the threshold plus \eqn{scale / shape (((1 - quantile) / (1 - extreme\_from))^{-shape} - 1)}{scale / shape * (((1 - quantile) / (1 - extreme_from))^(-shape) - 1)}, equation 2.5 of the paper.
#' }
#' The shape says how heavy the tail is: 0 for a normal or exponential distribution, above 0 for a heavy tail (from 0.5 on, there is no variance), and below 0 for one that ends. It is hard to estimate from few excesses, so \code{extreme_penalty} (\eqn{\lambda}{lambda} in equation 3.9) times its squared distance from the shape of
#' all excesses together is added to minus the mean log-likelihood. 0 is no penalty, and \code{Inf} gives all rows the same shape, with scales of their own. Shapes are kept between -0.9 and 3, as the likelihood has no maximum below -1.
#'
#' The attribute \code{"tail"} of the result is a matrix with the \code{threshold}, \code{scale} and \code{shape} of each row, and \code{excesses}: about how many excesses its tail was fitted from, the square of the sum of their weights divided by the sum of their squares.
#' \bold{Look at it}: with fewer than about 30, the shape is little more than noise. A row without any is \code{NA}, with a warning.
#'
#' \bold{When to use it.} In 12 simulations with known quantiles (\code{benchmarking/extreme_quantiles}, mostly 2000 observations), those for 0.99, 0.995 and 0.999 were closer to the truth than those of \code{type = "quantiles"} on 11, 9 and 7, and worse on 0, 0 and 1. But compare with something simpler, one tail
#' for all rows, fitted to the out-of-bag errors: \bold{it was better where the noise does not depend on the features}. There, extreme quantiles from the leaves were up to 3.4 times as far from the truth. Where the noise does depend on them, they were 11 to 63\% closer for 0.99 with \code{nodesize = 40}, except for the heaviest tail.
#' \itemize{
#'   \item \bold{Take a larger \code{nodesize}}, such as 40: 7\% closer than with the default 5, and all rows have a tail.
#'   \item \bold{Try a forest of its own with \code{honest = TRUE, mtry = ncol(X), nodesize = 40}}. In these data, with 10 features of which none to five matter, its extreme quantiles were another 22 to 29\% closer on average, but still worse than one tail for all where the noise does not depend on the features. Neither \code{honest} nor \code{mtry} did this alone.
#'   \item \bold{Leave \code{extreme_penalty} at 1.} With 0.01 or less, as in the paper, a few rows with few excesses had enormous quantiles: the error for 0.999 was 1.5 times as large with \code{nodesize = 40}, and 2.5 times with 5. A shape for each row is hardly worth it at all: \code{Inf} was 5 to 8\% worse.
#'   \item \bold{Distrust it for very heavy tails}, whose quantiles for 0.999 were worse than with one tail for all, and for 0.999 of light tails, which came out too high. Nothing in the data tells you whether an extrapolation is right.
#'   \item If the features change the spread but not the mean, the splits see little of it, and the forests of the package grf, whose splits look for differences of quantiles, were better. A custom cost can do the same.
#' }
#'
#' \emph{What is different from the paper.} The forest is yours: its trees look for differences of the mean, while those of the paper look for differences of quantiles, are honest, and have settings chosen by cross-validation of the likelihood. YARF does not choose them for you. The penalty is 1, and not at most 0.01. The likelihood is searched for its highest point by a method that does not depend on a start.
#'
#' For very low quantiles, fit a forest to \code{-y} and change the signs. What is written above on rows of the training data, \code{honest = TRUE}, \code{weights}, missing responses and on what plays no role is also true for extreme quantiles. All custom functions that decide how trees grow count, by the weights. A \code{prepare_tree_script} is an error, as trees could then
#' know responses that are out of bag for them, and so is a model without out-of-bag data, as from \code{\link{YARFCART}}. The thresholds of the training data are computed in each call, which takes about as long as quantiles for all of them. So give all rows at once.
#'
#' @section Standard errors:
#' With \code{se = TRUE}, there is a standard error for each prediction: about how much the prediction of the forest would vary if it was built again from other training data of the same size.
#' They are \bold{not} for an interval that a new response falls into, which also varies around its mean and so is much wider: see \code{interval} for that. They also leave out the bias, and that
#' of a forest is often larger than its standard error, above all if many features have an effect and \code{mtry} is small. So \bold{the prediction plus and minus two standard errors is no 95\% confidence interval for the true mean}:
#' in our simulations it had the mean prediction of such forests in it in 80 to 95\% of the cases, but the true mean in only 15 to 70\%.
#' \code{honest = TRUE} (see \code{\link{YARF}}) takes away the bias from choosing splits and predicting with the same responses, but not that from wide leaves: the true mean was in 89\% of such intervals for a smooth function of two among five features with 2,400 observations, and in 35 to 40\% for one of five among ten.
#'
#' They come from the forest itself, from how the predictions of its trees vary with the observations in their samples, so nothing is fitted again:
#' \itemize{
#'   \item \code{"infjack"}, the infinitesimal jackknife (Wager et al., 2014), with a correction for the finite number of trees and, for samples without replacement, one for their size;
#'   \item \code{"jack"}, the jackknife after bootstrap (Efron, 1992), from the trees for which an observation is out of bag. For regressions only.
#' }
#' The package ranger has both methods. For the same trees and samples, \code{"infjack"} without calibration gives the same numbers, and so does \code{"jack"} if the samples are drawn with replacement and have as many
#' observations as the data. For all other samples \code{"jack"} differs on purpose: ranger always takes out the noise of the trees as for such full samples, and YARF as for the samples that there are.
#'
#' In our simulations with bootstrap samples and five trees for each observation, \code{"infjack"} was about 20\% too small and \code{"jack"} about right on average, but noisier. \bold{For samples without replacement}
#' (\code{replace = FALSE}, say with \code{sample_fraction = 0.5}) \bold{both were about right}, and the theory is for these samples too (Wager and Athey, 2018). So take them if the standard errors matter.
#'
#' \bold{They need many more trees than predictions do}: at least about as many as there are observations, better five times as many. With fewer there is a warning, as most of what one sees is then the noise of the
#' trees. The correction can even make a variance negative. Its standard error is \code{NA} for \code{"infjack"} and 0 for \code{"jack"}, with a warning in both cases. See \code{\link{YARF_add_trees}}.
#'
#' With \code{se_calibrate = TRUE}, this noise is estimated from a random half of the trees, and taken out of all variances together (empirical Bayes; Efron, 2016): each moves towards those that are common among the
#' rows of \code{new_data}, and none is negative. Rows for which all trees predict the same are left out, as they have no noise: their standard error is 0. So \bold{the standard error of a row then depends on the other rows}, and with 20 rows or fewer there is no calibration, but a warning. The half is always the same for a
#' model. This helps if there are few trees for the observations. It does not replace more trees, and with many of them it changes little.
#'
#' With \code{clusters}, whole clusters are what would be drawn again. Forests without a known formula are errors: those with an \code{aggregation_script} (for a regression), a \code{prepare_tree_script}, a \code{feature_penalty},
#' \code{strata} or \code{sample_sizes}, trees pruned by a \code{prune_if_script}, several numbers for each observation, predictions or probabilities corrected by \code{\link{YARF_calibrate}}, one tree, and trees that all have the
#' same observations, as from \code{\link{YARFCART}}. With \code{bootstrap_indices}, it is up to you that each sample was drawn at random and independently of the others, with the same probability for each observation. If none of
#' the samples has an observation twice, they are taken to be drawn without replacement. With \code{other_indices} and a custom function, they and the sample of a tree must have nothing in common and nothing twice,
#' as for honest trees (Wager and Athey, 2018).
#'
#' With \code{honest = TRUE}, an observation counts as in the sample of a tree if it is in either half of it (footnote 3 of Wager and Athey, 2018): which half it is in is a part of the randomness of the tree.
#'
#' @section Prediction intervals from out-of-bag errors:
#' With \code{interval = "oob"}, a regression gives an interval that a new response falls into with a probability of about \code{level} (Zhang et al., 2020). The out-of-bag predictions tell how far the forest is off for
#' observations that it has not seen: the errors are the responses minus these predictions, with their signs. The interval is the prediction plus the quantiles of these errors at
#' \code{(1 - level) / 2} and \code{(1 + level) / 2}. So it need not be symmetric around the prediction, but \bold{it has the same width for every row}. It takes one more pass over the training data and no new forest. Unlike standard errors, it includes the noise of the
#' new response. The quantiles are those of the empirical distribution, \code{quantile(errors, type = 1)}: the smallest error such that at least this share of the errors is not larger.
#'
#' \bold{The level holds on average over all new rows, not for each of them.} Where the noise is larger than elsewhere, or the forest is worse, the interval has the response in it less often than \code{level}, and more often in quiet places. In our simulations
#' with a noise that differs, intervals of level 0.9 had 80 to 82\% of the responses in them where there is much noise, and 98 to 100\% where there is little. If the errors of your forest are not of the same size everywhere, do not read the interval of a row as its own.
#' To see it, plot the absolute \code{residuals} of the model against its predictions \code{y_oob}.
#'
#' The theory: for independent observations from one distribution, a continuous noise that does not depend on the features, and a forest that comes close to the true mean, the share of new responses in the intervals tends to
#' \code{level} as the number of observations grows (Zhang et al., 2020, theorem 1). Wang et al. (2023) need neither the same noise everywhere nor the true mean, but that one observation changes the forest little, which they show for responses without heavy tails. Their theorems are for the absolute errors,
#' so for the interval \code{fit} plus and minus one quantile, which Zhang et al. prefer if the errors are symmetric: \code{quantile(abs(model$residuals), level, type = 1)} is this quantile, for a model without weights. Nothing is guaranteed for a given number of observations. New rows
#' that are unlike the training data, as in the future or at another place, are not covered at all.
#'
#' What to keep in mind:
#' \itemize{
#'   \item \bold{Rows of the training data}: \code{fit} comes from all trees, also those that saw the row, so it is too close to its response. The interval is then for a new response at the same place, and says nothing about the one that the
#'     forest has seen, which is in it too often. For this one, add \code{y_oob} and the two distances \code{lwr - fit} and \code{upr - fit}.
#'   \item \bold{Few observations}: at least \code{2 / (1 - level) - 1} errors are needed, 39 for 0.95 and 199 for 0.99. With fewer the interval goes from the smallest to the largest error, or nearly so, which is too narrow, and there is a warning.
#'   \item \bold{Few trees}: only about 37\% of the trees have an observation out of bag, so its error is a little too large, and with few trees the intervals are too wide. An observation that is in the samples of all trees has no error and is
#'     left out, with a warning.
#'   \item \bold{\code{weights}}: the errors count by their weights in the quantiles, as in \code{rmse_oob}, and observations with weight 0 do not count. So \code{level} is for new rows that are as common as the weights say.
#'   \item \bold{\code{clusters}}: an error comes from trees that saw nothing of the whole cluster, so the interval is for a row of a new cluster, and too wide for one of a cluster that the forest knows. Each observation counts, so large clusters count more. The warning for few observations then counts clusters. If your
#'     observations are alike in groups and the model does not know it, the intervals are too narrow.
#'   \item \bold{Custom functions}: a custom aggregation works, as it makes the out-of-bag predictions too, if it gives one number that does not depend on the number of trees, as a sum does: an out-of-bag prediction has fewer of them.
#'   \item \bold{Choices by the out-of-bag error}, as by \code{\link{YARF_tune}}, \code{\link{YARF_select}} or a \code{feature_penalty}, make the errors a little too small.
#' }
#'
#' There is an error for a classification, for predictions of several numbers, and for a \code{prepare_tree_script}, whose trees can depend on each other. So there is if no observation is out of bag, as with \code{\link{YARFCART}} or \code{sample_fraction = 1} and \code{replace = FALSE}.
#'
#' @section Errors of similar observations:
#' The out-of-bag errors also tell where a forest is good and where it is bad. For each row, Lu and Hardin (2021) weight the error of each training observation by the number of trees in which this observation is out of bag and in the same leaf as the
#' row, divided by the sum of these numbers over all observations. So the errors are those of observations that are similar to the row, as the trees see it. From this distribution come
#' \itemize{
#'   \item \code{interval = "local"}: prediction intervals, \code{fit} plus the quantiles of the errors at \code{(1 - level) / 2} and \code{(1 + level) / 2}. Unlike those of \code{interval = "oob"}, they have another width for each row, and they need not have \code{fit} in them if the forest is mostly
#'     too high or too low there;
#'   \item \code{type = "local_error"}: the \code{bias}, by how much the predictions of similar observations are too high on average, and \code{mse}, the mean of their squared errors. \code{fit - bias} is the corrected prediction of the paper, and \code{sqrt(mse)} the usual size of an error.
#' }
#'
#' \emph{The intervals.} In 20 repetitions (\code{benchmarking/local_errors} in the repository), those of level 0.9 held 90\% of new responses on average, between 86 and 93\% for 15 data sets. By the interval score, which counts width and misses, they were better than those of
#' \code{interval = "oob"} on 10 of these, by 1 to 15\%, and worse on two, by 1 and 2\%: a noisy Friedman function and pure noise. They also helped somewhat where the noise was the same everywhere, probably as they move with the bias. \bold{They are more even, but not even}: where the noise depended on a
#' feature that also moves the mean, they held 86\% of the responses where there is much noise, and those of \code{interval = "oob"} 80\%. Where it depended on a feature that does not, it was 82\% against 81\%.
#'
#' \emph{The bias.} \code{fit - bias} had a lower mean squared error than \code{fit} on 13 of the 15 data sets, by 2 to 35\%, most where there is little noise. It was 2\% higher for pure noise, and for one small data set perhaps 4\%. \code{\link{YARF_boost_once}} takes out more where there is little noise, but raises
#' the error more, by 7\%, if there is nothing to learn, and needs a second forest.
#'
#' \emph{The mean squared errors} told more than the one of the whole forest where the errors differ, and a little less where the noise is the same everywhere.
#'
#' \bold{There is no guarantee}: the proof of the paper, for many observations, is for another version, in which separate parts of the data grow the forest that predicts and the one that gives the weights. The splits look for differences of the mean. So if the noise depends on a feature that the mean does not depend on, the trees do not
#' see it, and similar observations are similar in the mean only.
#'
#' What is said on rows of the training data, \code{weights}, \code{clusters}, few trees, custom functions and choices by the out-of-bag error for \code{interval = "oob"} holds here too: an error comes from trees that have not seen the observation or anything of its cluster, or with
#' \code{honest = TRUE} neither half of the sample. The weights of the paper are multiplied by \code{weights}. Besides:
#' \itemize{
#'   \item \bold{Rows of the training data} are similar to themselves, so their own errors count much. Judge \code{fit - bias} with new data, not with these rows.
#'   \item \bold{Few similar observations}: each interval needs \code{2 / (1 - level) - 1} errors, 39 for 0.95. There is a warning if some rows have fewer. A row without any, as with very few trees, has \code{NA}, with a warning.
#'   \item \bold{A custom aggregation} makes the predictions and so the errors, but the weights are always those above.
#' }
#' They are errors where \code{interval = "oob"} is one. The leaves of all training observations are looked up first, for which 4 bytes for each observation and tree are needed: 100 MB for 50,000 observations and 500 trees. Each row then takes about as long as with \code{type = "quantiles"}.
#'
#' @section Conformal intervals and sets of classes:
#' With \code{interval = "conformal"}, a regression gives an interval for the response of each new observation, not only for its mean, and a classification gives a set of classes. They come from the
#' forest itself, by the jackknife+-after-bootstrap (Kim, Xu and Barber, 2020). For each training observation \eqn{i}{i}, there is the prediction of the trees without it, for its own row with the error
#' \eqn{R_i}{R_i}, and for the new row, \eqn{m_i}{m_i}. The interval goes from a low quantile of all \eqn{m_i - R_i}{m_i - R_i} to a high quantile of all \eqn{m_i + R_i}{m_i + R_i}.
#'
#' \bold{What is guaranteed}: write the level as \eqn{1 - \alpha}{1 - alpha}. If the training data and the new observation are exchangeable, such as independent draws from the same distribution, the new response is in its interval or
#' set with a probability of at least \eqn{1 - 2\alpha}{1 - 2 alpha}, so 90\% for the level 0.95, whatever this distribution is and however bad the forest. In practice it is mostly about the level itself.
#' Three limits matter:
#' \itemize{
#'   \item This is \bold{an average} over training data and new observations. For some values of the features the coverage can be lower and for others higher. The width of an interval hardly
#'     depends on the features, so it is too small where there is much noise and too large where there is little. In the same way, a rare class can be in the sets of its observations less often than the level says.
#'   \item The proof is for a number of trees that is \bold{drawn at random}, from a binomial distribution: \code{num_trees = rbinom(1, 800, (1 - 1 / (n + 1))^n)} for \code{n} observations and the default samples, about 294 trees, or with the probability
#'     \code{1 - m / (n + 1)} for samples of \code{m} observations without replacement. For a fixed number, as usual, the paper proves something weaker, for averages of many trees: slightly wider intervals have nearly this guarantee. In its experiments and ours
#'     there was no difference to be seen. It proves nothing for a number of trees that was chosen by the results, as with \code{fit_until_convergence}, or for settings that were tuned with the same data.
#'   \item It is for \bold{new observations}. For rows of the training data, many trees know the response, so the intervals and sets have it in them too often. They then say what would be predicted for a new observation with the same features.
#' }
#'
#' \bold{Sets of classes} (Gupta, Kuchibhotla and Ramdas, 2022) are made the same way. The score of a class is the total probability of all classes that are more probable, which is that of adaptive prediction sets (Romano, Sesia and Candes, 2020) without its
#' random part. A class is left out if its score is larger than that of the training observations for their own classes, for as many of them as the level says. The most probable class has the score 0, sets are larger where the forest is
#' less sure, and nothing is random. A set is never empty: in the rare case that all classes are left out, the one with the fewest observations against it is taken. The price is that sets of one class can cover more often than the level says: if 98\% of the predictions are right, 98\% is what sets for the level 0.9 have. The sets use the probabilities of \code{type = "prob"}, and before
#' \code{\link{YARF_calibrate}}, with a warning, since the correction knows the responses of all observations. \code{\link{YARF_threshold}} plays no role for them, also with a warning. The class with the most votes, which \code{predict} gives without \code{interval}, may not be in the set.
#' For the same reason, a regression that was corrected by \code{YARF_calibrate()} has no conformal intervals: this is an error. \code{interval = "oob"} and \code{"local"} use the errors after the correction.
#'
#' \bold{If the limits are infinite} or all classes are in the set, there are too few observations for the level, fewer than \eqn{(1 - \alpha) / \alpha}{(1 - alpha) / alpha}, which is 19 for 0.95, or too few trees: an observation that is in the samples of all trees counts as if its error could have any size.
#' There is a warning in both cases. With 100 trees or more and the default samples, the second does not happen.
#'
#' With \code{clusters}, a new observation is one of a \bold{new cluster}. An observation is predicted by the trees without its whole cluster, and all clusters count the same, also if some have more observations (Lee, Barber and Willett, 2025). It takes 19 clusters for the
#' level 0.95. \code{weights} count in the trees only: each training observation counts once in the quantiles, so the coverage is for new observations that are drawn as those of the training data were, not in proportion to the weights. \code{strata} and \code{sample_sizes} are possible, and the sets correct
#' the probabilities of balanced samples. The proof covers them only for sizes that do not depend on the data.
#'
#' With an \code{aggregation_script}, a regression asks it once for each training observation and each new one, which takes long. It must treat all trees the same, and it and all other custom functions must not look at observations
#' that are not in the sample of the tree. A \code{prepare_tree_script} and a \code{feature_penalty} are errors, as trees then depend on those before them, and so are several numbers for each observation, and trees that all have the same observations, as from \code{\link{YARFCART}}.
#'
#' The time grows with the number of training observations times that of new ones times that of trees: 2 to 4 seconds for a regression with 10,000 training observations, 1,000 new ones and 500 trees on one core, and about twice as long for three classes. It needs little memory.
#'
#' @param object 		The YARF model object
#' @param new_data 	A data frame with a row for each observation, and the columns of the training data. A matrix is not accepted. Columns in another order, or more of them, give a
#'   warning, and those of the training data are taken. Values may be missing if the model was built with \code{use_missing_data = TRUE}, the
#'   default; otherwise, rows with missing values are left out, with a message.
#' @param type 		\code{"response"} for the predictions, \code{"prob"} for the probabilities of the classes of a classification, \code{"shap"} for how much each column has moved the predictions,
#'   \code{"mdi_plus"} for what each column adds by the regressions of Local MDI+, \code{"quantiles"} for quantiles of the response of a regression,
#'   \code{"extreme"} for those far out in the upper tail, or \code{"local_error"} for the bias and the mean squared error of the predictions of a regression (see below)
#' @param se 			If \code{TRUE}, standard errors too (see below): of the predictions of a regression, or of the probabilities of a classification with \code{type = "prob"}. The default is \code{FALSE}.
#' @param se_method 	How they are computed: \code{"infjack"} (the default) or \code{"jack"}
#' @param se_calibrate 	If \code{TRUE}, the noise that is due to the number of trees is taken out of the standard errors of all rows together. Only for \code{"infjack"}. The default is \code{FALSE}.
#' @param interval 	\code{"oob"} for prediction intervals from the out-of-bag errors of a regression, \code{"local"} for those of similar observations only, or \code{"conformal"} for conformal intervals of a regression or sets of classes of a classification (see below). Only for \code{type = "response"}, and not together with
#'   \code{se = TRUE}. The default is \code{"none"}.
#' @param level 		How often new responses should be in their intervals or sets, above 0 and below 1, and at least 0.5 for \code{"conformal"}. The default is 0.95. Only with an \code{interval}.
#' @param quantiles 	Which quantiles, for \code{type = "quantiles"} and \code{"extreme"} only: numbers between 0 and 1, in any order. The default is \code{c(0.1, 0.5, 0.9)}, and \code{c(0.99, 0.995, 0.999)} for \code{"extreme"}, where they must be from \code{extreme_from} to below 1.
#' @param extreme_from 	For \code{type = "extreme"} only: the quantile where the tail begins, above 0 and below 1. The default is 0.8. A higher one leaves fewer responses to learn from, and a lower one more that do not belong to the tail.
#' @param extreme_penalty 	For \code{type = "extreme"} only: how much the shapes of the tails are drawn to that of all together, from 0 to \code{Inf}. The default is 1.
#' @param ... 			Not used. Any other argument is an error, so that a misspelled one is noticed.
#' @method predict YARF
#' @return 			With \code{type = "prob"}, a matrix with a row for each observation and a column for each class, in the order of the levels of the response. Its rows add up to 1. With \code{type = "shap"} or \code{"mdi_plus"}, for a regression a matrix with a row for each
#'   observation and a column for each column of the training data, and for a classification an array with the classes as the third dimension. The attribute \code{baseline} has the average prediction, or that of each class; for \code{"mdi_plus"} the average response, or the share of each class. With \code{type = "quantiles"} or \code{"extreme"}, a matrix with a row for each
#'   observation and a column for each of the \code{quantiles}, named as by \code{\link[stats]{quantile}}: \code{"10\%"}; for \code{"extreme"} with an attribute \code{"tail"} (see above). With \code{type = "local_error"}, a matrix with the columns \code{fit}, \code{bias} and \code{mse}. Otherwise the predictions: a numeric vector for a regression, and a factor with the levels of the response for a classification. If the forest predicts several numbers for each observation
#'   (see \code{\link{YARF_custom_functions}}), a matrix with a column for each of them.
#'
#'   With an \code{interval}, for a regression a matrix with a row for each observation and the columns \code{fit}, the usual prediction, \code{lwr} and \code{upr}, the limits, as from \code{\link[stats]{predict.lm}}. For a classification with
#'   \code{interval = "conformal"}, a logical matrix with a column for each class: is it in the set?
#'
#'   With \code{se = TRUE}, a list with these predictions as \code{fit}, and \code{se.fit}: a number for each of them, so a vector for a regression and a matrix for probabilities.
#'
#' @seealso \code{\link{YARF_predict_all_trees}}, \code{\link{predict_if}}, \code{\link{prediction_nodes}}
#' @references Breiman, L. (2001). Random forests. Machine Learning 45(1), 5-32, \doi{10.1023/A:1010933404324}.
#'
#'   Efron, B. (1992). Jackknife-after-bootstrap standard errors and influence functions. Journal of the Royal Statistical Society: Series B 54(1), 83-111,
#'   \doi{10.1111/j.2517-6161.1992.tb01866.x}.
#'
#'   Efron, B. (2016). Empirical Bayes deconvolution estimates. Biometrika 103(1), 1-20, \doi{10.1093/biomet/asv068}.
#'
#'   Gnecco, N., Terefe, E. M. and Engelke, S. (2024). Extremal random forests. Journal of the American Statistical Association 119(548), 3059-3072, \doi{10.1080/01621459.2023.2300522}. \href{https://arxiv.org/abs/2201.12865}{arXiv:2201.12865}.
#'
#'   Gupta, C., Kuchibhotla, A. K. and Ramdas, A. (2022). Nested conformal prediction and quantile out-of-bag ensemble methods. Pattern Recognition 127, 108496,
#'   \doi{10.1016/j.patcog.2021.108496}.
#'
#'   Kim, B., Xu, C. and Barber, R. F. (2020). Predictive inference is free with the jackknife+-after-bootstrap. Advances in Neural Information Processing Systems 33, \href{https://arxiv.org/abs/2002.09025}{arXiv:2002.09025}.
#'
#'   Lee, Y., Barber, R. F. and Willett, R. (2025). Distribution-free inference with hierarchical data. \href{https://arxiv.org/abs/2306.06342}{arXiv:2306.06342}.
#'
#'   Liang, Z., Rewolinski, Z. T., Agarwal, A., Tang, T. M. and Yu, B. (2026). Local MDI+: local feature importances for tree-based models. Transactions on Machine Learning Research, \href{https://arxiv.org/abs/2506.08928}{arXiv:2506.08928}.
#'
#'   Lu, B. and Hardin, J. (2021). A unified framework for random forest prediction error estimation. Journal of Machine Learning Research 22(8), 1-41, \href{https://arxiv.org/abs/1912.07435}{arXiv:1912.07435}.
#'
#'   Lundberg, S. M., Erion, G., Chen, H., DeGrave, A., Prutkin, J. M., Nair, B., Katz, R., Himmelfarb, J., Bansal, N. and Lee, S.-I. (2020). From local
#'   explanations to global understanding with explainable AI for trees. Nature Machine Intelligence 2, 56-67, \doi{10.1038/s42256-019-0138-9}.
#'
#'   Malley, J. D., Kruppa, J., Dasgupta, A., Malley, K. G. and Ziegler, A. (2012). Probability machines: consistent probability estimation using
#'   nonparametric learning machines. Methods of Information in Medicine 51(1), 74-81, \doi{10.3414/ME00-01-0052}.
#'
#'   Meinshausen, N. (2006). Quantile regression forests. Journal of Machine Learning Research 7(35), 983-999,
#'   \url{https://www.jmlr.org/papers/v7/meinshausen06a.html}.
#'
#'   Romano, Y., Sesia, M. and Candes, E. J. (2020). Classification with valid and adaptive coverage. Advances in Neural Information Processing Systems 33, \href{https://arxiv.org/abs/2006.02544}{arXiv:2006.02544}.
#'
#'   Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. Journal of the American Statistical Association 113(523),
#'   1228-1242, \doi{10.1080/01621459.2017.1319839}.
#'
#'   Wager, S., Hastie, T. and Efron, B. (2014). Confidence intervals for random forests: the jackknife and the infinitesimal jackknife. Journal of Machine Learning Research 15,
#'   1625-1651, \url{https://www.jmlr.org/papers/v15/wager14a.html}.
#'
#'   Wang, Y., Wu, H. and Nettleton, D. (2023). Stability of random forests and coverage of random-forest prediction intervals. Advances in Neural Information Processing Systems 36,
#'   \href{https://arxiv.org/abs/2310.18814}{arXiv:2310.18814}.
#'
#'   Zhang, H., Zimmerman, J., Nettleton, D. and Nordman, D. J. (2020). Random forest prediction intervals. The American Statistician 74(4), 392-406, \doi{10.1080/00031305.2019.1585288}.
#'
#' @examples
#' train = c(1:40, 51:90, 101:140)
#' fit = YARF(iris[train, 1:4], iris$Species[train], num_trees = 50, seed = 1, verbose = FALSE)
#' predicted = predict(fit, iris[-train, 1:4])
#' table(predicted, actual = iris$Species[-train])
#'
#' # missing values are fine
#' new = iris[c(1, 51), 1:4]
#' new$Petal.Length = NA
#' predict(fit, new)
#'
#' # the probabilities of the classes, from larger leaves
#' fit = YARF(iris[train, 1:4], iris$Species[train], num_trees = 50, nodesize = 10, seed = 1,
#'   verbose = FALSE)
#' predict(fit, iris[c(71, 107, 120), 1:4], type = "prob")
#'
#' # how much each column has moved the predictions
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' shap = predict(fit, iris[c(1, 51), 2:5], type = "shap")
#' shap
#' attr(shap, "baseline") + rowSums(shap)
#' predict(fit, iris[c(1, 51), 2:5])
#'
#' # what each column adds by the regressions of Local MDI+
#' predict(fit, iris[c(1, 51), 2:5], type = "mdi_plus")
#'
#' # quantiles of the response: the median, and an interval that is meant to hold 80\% of new ones
#' fit = YARF(iris[train, 2:5], iris$Sepal.Length[train], num_trees = 200, nodesize = 10, seed = 1,
#'   verbose = FALSE)
#' predict(fit, iris[c(41, 91, 141), 2:5], type = "quantiles", quantiles = c(0.1, 0.5, 0.9))
#'
#' # quantiles beyond the data, from larger leaves: the response that one of 100 or of 1000 new ones
#' # exceeds. For b = 1 the truth is 9.2 and 13.8, and for b = 2 twice as much
#' set.seed(1)
#' x = data.frame(a = runif(1000), b = runif(1000, 1, 3))
#' fit = YARF(x, 2 * x$b * rexp(1000), num_trees = 200, nodesize = 40, seed = 1, verbose = FALSE)
#' predict(fit, data.frame(a = 0.5, b = c(1, 2)), type = "extreme", quantiles = c(0.99, 0.999))
#'
#' # standard errors, which need more trees
#' fit = YARF(iris[, 2:5], iris$Sepal.Length, num_trees = 1000, seed = 1, verbose = FALSE)
#' predict(fit, iris[c(1, 51, 101), 2:5], se = TRUE)
#'
#' # intervals that 90% of new responses fall into, on average over the flowers
#' predict(fit, iris[c(1, 51, 101), 2:5], interval = "oob", level = 0.9)
#'
#' # intervals, biases and mean squared errors from the errors of similar flowers only
#' predict(fit, iris[c(1, 51, 101), 2:5], interval = "local", level = 0.9)
#' predict(fit, iris[c(1, 51, 101), 2:5], type = "local_error")
#'
#' # an interval that a new response falls into, and sets of classes
#' fit = YARF(iris[train, 2:5], iris$Sepal.Length[train], num_trees = 200, seed = 1,
#'   verbose = FALSE)
#' predict(fit, iris[c(41, 91, 141), 2:5], interval = "conformal", level = 0.9)
#' fit = YARF(iris[train, 1:4], iris$Species[train], num_trees = 200, seed = 1, verbose = FALSE)
#' predict(fit, iris[c(41, 91, 147), 1:4], interval = "conformal", level = 0.98)
#'
#' @author Adam Kapelner
#' @export
predict.YARF = function(object, new_data, type = "response", se = FALSE, se_method = "infjack", se_calibrate = FALSE, interval = "none", level = 0.95, quantiles = c(0.1, 0.5, 0.9), extreme_from = 0.8, extreme_penalty = 1, ...){
	no_others(...)
	arguments = given("object")
	arguments$new_data = features_from_formula(new_data, object)
	y_hats = engine("predict", object, arguments)
	if (type == "extreme") structure(y_hats$values, tail = y_hats$tail) else if (type %in% c("shap", "mdi_plus")) structure(y_hats$values, baseline = y_hats$baseline) else y_hats
}

#' Predicts with only the trees that pass a test
#' 
#' Like \code{\link{predict.YARF}}, but the prediction for each row is aggregated only from the trees that pass a test of your own,
#' for example those where the row lands in a leaf with many observations, or those that never split on a certain feature.
#' 
#' The test is asked about the leaf where the row lands, and through \code{leaf.tree} about the whole tree. As its answer can only depend on
#' these, it is run once for each leaf, however many rows land there. See \code{\link{YARF_custom_functions}} for what a node offers. Note that
#' \itemize{
#'   \item \code{leaf.nodeSize()} counts the observations of the bootstrap sample, so one that was drawn twice counts twice;
#'   \item \code{leaf.tree->splits_on(j)} is about feature \code{j} counted from 0 in \code{yarf_mod$training_data_features}, where a factor has one
#'     feature for each level.
#' }
#' The trees that pass are aggregated as in \code{predict}: by the average, the modal class, or the method given to 
#' \code{\link{YARF_set_aggregation_method}}. The model itself does not change.
#' 
#' @param yarf_mod 				The YARF model object
#' @param new_data 				A data frame where each row is an observation you wish to predict for, as in \code{\link{predict.YARF}}.
#' @param predict_if_script		A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) which decides whether a tree
#' 								takes part in the prediction of the rows that land in this leaf:
#' 
#' 								bool predictIf(Node& leaf)\{
#' 
#' 									...
#' 
#' 									return boolean //true if this tree is to be used
#' 								\}
#' 
#' @param type 					\code{"response"} for the predictions, or \code{"prob"} for the probabilities of the classes, as in \code{\link{predict.YARF}}
#' @return 						The predictions for the \code{new_data} record(s). They are \code{NA}, with a warning, for rows without any tree that passes.
#' 								If the forest predicts several numbers for each record, a matrix as from \code{\link{predict.YARF}}.
#' 
#' @seealso \code{\link{predict.YARF}}, \code{\link{YARF_predict_all_trees}}
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#'
#' # only trees where the row lands in a leaf with at least 10 observations. JavaScript needs no
#' # compiler
#' predict_if(fit, iris[1:5, 2:4],
#'   js("function predictIf(leaf) { return leaf.nodeSize() >= 10; }"))
#'
#' # only trees that never split on the first feature. There may be none
#' small = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, max_leaves = 4, seed = 1,
#'   verbose = FALSE)
#' predict_if(small, iris[1:5, 2:4],
#'   js("function predictIf(leaf) { return !leaf.tree.splits_on(0); }"))
#'
#' \dontrun{
#' # the same in C++, which needs a compiler
#' predict_if(fit, iris[1:5, 2:4], "bool predictIf(Node& leaf) { return leaf.nodeSize() >= 10; }")
#' predict_if(small, iris[1:5, 2:4], "bool predictIf(Node& leaf) { return !leaf.tree->splits_on(0); }")
#' }
#' 
#' @author Adam Kapelner
#' @export
predict_if = function(yarf_mod, new_data, predict_if_script, type = "response"){
	arguments = given()
	arguments$new_data = features_from_formula(new_data, yarf_mod)
	engine("predict_if", yarf_mod, arguments)
}

#' Predictions of every tree
#'
#' The predictions of the single trees for new observations, before they are aggregated.
#'
#' @param yarf_mod 	The YARF model object
#' @param new_data 	A data frame with a row for each observation, and the columns of the training data, as in \code{\link{predict.YARF}}. A matrix is not accepted.
#' @return 			A matrix with a row for each observation and a column for each tree, \code{NA} for trees that are not completed. For a classification, it is a factor with the
#'   dimensions of a matrix and the levels of the response. \code{apply()} and \code{votes[i, ]} work with it, but \code{votes == "a"} loses the dimensions, as
#'   for any factor: use \code{matrix(as.character(votes), nrow(votes)) == "a"}. If each tree predicts K > 1 numbers, an array (number of observations x num_trees x K).
#'
#' @seealso \code{\link{predict.YARF}}, and \code{\link{YARF_all_oob_results_matrix}} for the training data
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' new = iris[c(1, 51, 101), 2:4]
#' trees = YARF_predict_all_trees(fit, new)
#' dim(trees)
#' all.equal(rowMeans(trees), predict(fit, new))
#'
#' # classification: the proportions of the trees that predict each class
#' fit = YARF(iris[, 1:4], iris$Species, num_trees = 50, seed = 1, verbose = FALSE)
#' new = iris[c(1, 71, 120), 1:4]
#' votes = YARF_predict_all_trees(fit, new)
#' t(apply(votes, 1, function(row) table(factor(row, levels(votes))) / length(row)))
#'
#' @author Adam Kapelner
#' @export
YARF_predict_all_trees = function(yarf_mod, new_data){
	engine("predict_all_trees", yarf_mod, list(new_data = features_from_formula(new_data, yarf_mod)))
}

#' Set how the predictions of the trees are aggregated
#'
#' Replaces the average (regression) or the modal class (classification) by a function of your own, for \code{predict()} and for the out-of-bag results. It stays with the model until you
#' set another. Renew the out-of-bag results after it with \code{\link{YARF_update_with_oob_results}}.
#'
#' @param yarf_mod 			The YARF model object. It is changed itself, and so are all copies of it, since they share their forest.
#' @param aggregation_script	A custom C++ function (code or a file, see \code{\link{YARF_custom_functions}}) that makes one prediction, or several numbers, from those of the trees for one observation.
#'   \code{NULL} is for the default again.
#'
#'   \preformatted{
#'   double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { // y_hats has the predictions of the trees
#'     ...
#'     return double; // the prediction of the forest
#'   }
#'   }
#'
#'   With the arguments \code{(MatrixXd& y_hats, const Query& query, Forest& yarf)}, it can also use the observation, its leaves and the weights of the training
#'   observations for it, as in quantile regression forests (Meinshausen, 2006) and generalized random forests (Athey et al., 2019): see \code{\link{YARF_custom_functions}}.
#' @return 					The model (invisibly)
#'
#' @seealso \code{\link{predict.YARF}}, and the argument \code{aggregation_script} of \code{\link{YARF}}
#' @references Athey, S., Tibshirani, J. and Wager, S. (2019). Generalized random forests. The Annals of Statistics 47(2), 1148-1178,
#'   \doi{10.1214/18-AOS1709}.
#'
#'   Meinshausen, N. (2006). Quantile regression forests. Journal of Machine Learning Research 7(35), 983-999,
#'   \url{https://www.jmlr.org/papers/v7/meinshausen06a.html}.
#'
#' @examples
#' fit = YARF(iris[, 2:4], iris$Sepal.Length, num_trees = 50, seed = 1, verbose = FALSE)
#' predict(fit, iris[1:3, 2:4])
#'
#' # the median of the trees. JavaScript needs no compiler
#' YARF_set_aggregation_method(fit,
#'   js("function aggregateYhatsIntoOneYhat(y_hats, yarf) { return median(y_hats); }"))
#' predict(fit, iris[1:3, 2:4])
#'
#' # the average again
#' YARF_set_aggregation_method(fit, NULL)
#'
#' \dontrun{
#' # the same in C++, which needs a compiler
#' YARF_set_aggregation_method(fit,
#'   "double aggregateYhatsIntoOneYhat(VectorXd& y_hats, Forest& yarf) { return median(y_hats); }")
#' }
#'
#' @author Adam Kapelner
#' @export
YARF_set_aggregation_method = function(yarf_mod, aggregation_script){
	set_custom_functions(yarf_mod, list(aggregation_script = aggregation_script))
	yarf_mod["aggregation_script"] = list(aggregation_script)
	invisible(yarf_mod)
}

