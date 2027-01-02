<!-- only r -->
---
title: "Custom Functions"
output:
  rmarkdown::html_vignette:
    toc: true
    toc_depth: 2
vignette: >
  %\VignetteIndexEntry{Custom Functions}
  %\VignetteEngine{knitr::rmarkdown}
  %\VignetteEncoding{UTF-8}
---
<!-- end only -->

Nearly every step of YARF can be replaced by a function of your own. When is that worth it? This vignette takes the steps one at a time. For each there is a situation in which somebody knows something that the usual forest cannot know, a small data set from that situation, the function that says it, and a comparison of the default with the custom function: which one is better, by how much, and why.

{{r: The main vignette, `vignette("YARF", package = "YARF")`,}} explains the algorithm, how custom functions are given and compiled, and has examples that combine several of them, in JavaScript too. {{r: `?YARF_custom_functions` lists everything that a function can reach.}} Here all functions are in C++, which needs a compiler.

# How the comparisons work

The data are simulated, so that predictions can be compared with the truth. Three rules keep the comparisons fair:

- **Only one thing differs.** Both forests get the same data and the same random numbers.
- **The default gets its best settings.** Many weaknesses of a forest can be mended with another `min_leaf_size` or `mtry`, and then no custom function is needed. So wherever it says `tuned()`, *both* sides try six combinations of the two and keep the one with the lowest out-of-bag error. Where it does not, the text says which settings are used.
- **Twenty data sets, not one.** The table has the mean error of both, the mean change in percent with two standard errors, and in how many of the 20 the custom function was better.

But every situation was chosen because the custom function fits it. The results say what a function gains *if its assumption is true*. The last lines of each section say when it is not.

<!-- part setup -->

<!-- only r -->
```{r setup}
library(YARF)
set_YARF_num_cores(4)

forest = function(X, y, seed, ...) YARF(X, y, num_trees = 100, seed = seed, verbose = FALSE, ...)

# the best of six forests by the out-of-bag error
tuned = function(X, y, seed, ..., mtry = list(NULL, "all"), min_leaf_size = c(1, 5, 20)) {
  fits = list()
  for (m in mtry) for (size in min_leaf_size)
    fits[[length(fits) + 1]] = forest(X, y, seed, mtry = m, min_leaf_size = size, ...)
  fits[[which.min(sapply(fits, function(fit) fit$rmse_oob))]]
}

# one tree instead of a forest
tree = function(X, y, seed, ...) YARFCART(X, y, seed = seed, verbose = FALSE, calculate_oob_error = FALSE, ...)

# n observations of features between 0 and 1
features = function(n, names) {
  X = as.data.frame(matrix(runif(n * length(names)), n))
  names(X) = names
  X
}
rmse = function(a, b) sqrt(mean((a - b)^2))

# run(seed) gives c(default = , custom = ) for one data set, and maybe more numbers to report
scoreboard = NULL
compare = function(step, measure, run, higher_is_better = FALSE) {
  results = t(sapply(1:20, function(seed) { set.seed(seed); run(seed) }))
  change = 100 * (results[, "custom"] / results[, "default"] - 1)
  better = if (higher_is_better) change > 0 else change < 0
  row = data.frame(t(signif(colMeans(results), 3)), change = sprintf("%+.0f%% ± %.0f", mean(change), 2 * sd(change) / sqrt(20)),
    custom_better = paste(sum(better), "of 20"))
  scoreboard <<- rbind(scoreboard, data.frame(step, measure, row[c("default", "custom", "change", "custom_better")]))
  print(row, row.names = FALSE)
}
```
<!-- end only -->

# Before a tree is grown

<!-- part boosted -->
## `prepareTree`: heating bills

*`prepare_tree_script`*

**The situation.** An energy company predicts the heating bills of homes. Physics says that a bill is a *sum*: so much for the area, so much for the age of the building, for the cold, for the people who live there, and less with insulation. A tree has to rebuild this sum as a staircase in five dimensions, and runs out of homes long before that. The trees of a forest are grown without knowing of each other, so all of them make the same mistakes, and their average does too.

**The function.** `prepareTree` is called before each tree is grown, when those before it are complete, and may change its responses. Here, each tree is grown on what the others have left over. This is gradient boosting (Friedman, 2001), and for a sum it is the natural way: each small tree adds one more part. The forest still predicts the mean of its trees, so the only other change is that the trees are small, with `max_leaves = 8`.

<!-- script boosted -->

<!-- only r -->
```{r boosted-run}
home = c("area", "age", "cold", "people", "insulation")
bill = function(h) 40 + 30 * h$area + 20 * h$age + 20 * h$cold + 15 * h$people - 15 * h$insulation

compare("prepareTree", "RMSE of the bill", function(seed) {
  X = features(300, home)
  y = bill(X) + rnorm(300, sd = 4)
  new = features(1000, home)
  default = tuned(X, y, seed)
  custom = forest(X, y, seed, max_leaves = 8, prepare_tree_script = boosted, calculate_oob_error = FALSE)
  c(default = rmse(predict(default, new), bill(new)), custom = rmse(predict(custom, new), bill(new)))
})
```
<!-- end only -->

**The custom function wins, because it lowers the bias.** Averaging makes a forest steady but cannot remove an error that all trees share. Trees that correct each other can. The price: there is no out-of-bag error any more, as each tree depends on all data through those before it. With much noise, or too many trees, boosting starts to fit the noise, which a forest does not.

# How a node is split

<!-- part variant_first -->
## `tryVars`: a drug that works in reverse

*`mtry_script`*

**The situation.** A trial has 200 patients. Biochemists know that the drug is broken down by an enzyme that comes in two variants: with one, a higher dose raises the response, and with the other, it lowers it by as much. The laboratory also measured 18 markers that have nothing to do with it. A tree looks only one split ahead. Splitting on the variant alone changes nothing, as the mean response is the same for both, and nor does splitting on the dose alone. So the first splits are made by luck, on any feature, and use up the data. Only below them does a split on the dose or the variant begin to pay.

**The function.** `tryVars` gets the node, so what is tried can depend on who is in it. As long as a node has patients with both variants, only the variant is tried. After that, all other features are.

<!-- script variant_first -->

There are arguments for simpler wishes: `feature_weights` makes some features more likely to be tried, and `always_try` names some that are tried in every node. To give the default its best chance, it always tries the variant and the dose.

<!-- only r -->
```{r variant_first-run}
measured = c("variant", "dose", paste0("marker", 1:18))
volunteers = function(n) {
  X = features(n, measured)
  X$variant = rbinom(n, 1, 0.5)
  X
}
response = function(p) 10 + ifelse(p$variant == 1, 6, -6) * (p$dose - 0.5)

compare("tryVars", "RMSE of the response", function(seed) {
  X = volunteers(200)
  y = response(X) + rnorm(200)
  new = volunteers(1000)
  default = tuned(X, y, seed, always_try = c("variant", "dose"))
  custom = tuned(X, y, seed, mtry = list(NULL), mtry_script = variant_first)
  c(default = rmse(predict(default, new), response(new)), custom = rmse(predict(custom, new), response(new)))
})
```
<!-- end only -->

**The custom function wins clearly, because it makes a split that pays only later.** To try the variant is not enough: the default does so at every node, but does not choose it, since it cannot see what comes after. If the variants differed only in the level of the response, the default would find that by itself. And a wrong belief is expensive here: the first split would halve the data for nothing.

<!-- part legal_ages -->
## `tryVals`: charges that change by law

*`split_vals_script`*

**The situation.** What a clinic is paid for a visit depends on the age of the patient, but only through the law: one rate for children under 18, one for adults, one from 65. In addition, more severe cases cost more. The usual forest tries a cutoff between any two ages, up to 89 of them, and with noisy charges the best one in the sample is often a few years off.

**The function.** Only 18 and 65 are possible cutoffs for the age. All other features keep the usual midpoints.

<!-- script legal_ages -->

<!-- only r -->
```{r legal_ages-run}
visits = function(n) data.frame(age = sample(1:90, n, replace = TRUE), severity = runif(n))
charge = function(v) ifelse(v$age < 18, 10, ifelse(v$age < 65, 20, 13)) + 4 * v$severity

compare("tryVals", "RMSE of the charge", function(seed) {
  X = visits(200)
  y = charge(X) + rnorm(200, sd = 3)
  new = visits(1000)
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, split_vals_script = legal_ages)
  c(default = rmse(predict(default, new), charge(new)), custom = rmse(predict(custom, new), charge(new)))
})
```
<!-- end only -->

**The custom function wins on average, because it need not estimate where the steps are.** The patients close to 18 and 65 get the right rate, and nobody else is split by an age that means nothing. The gain varies between the data sets: where the noise happens to leave the cutoffs in place, the default finds them too. If charges also changed at 40, this forest could never show it.

<!-- part groups_of_shops -->
## `trySplits` and `goesRight`: a chain of shops

*`split_candidates_script`, `split_direction_script`*

**The situation.** A chain has 30 shops. Half of them are at busy stations, where people buy more and advertisements work better, but nobody has written down which. A factor has one column of 0 and 1 for each level, so the usual split can only take *one* shop away from the others. With 10 days from each shop, it needs many such splits to separate the two kinds, and each leaves less data for the rest.

**The function.** Order the shops of a node by their mean sales, and cut this list in two. For squared errors, the best of all possible groupings is among these cuts (Fisher, 1958; Breiman et al., 1984), so 29 candidates stand for half a billion. `trySplits` proposes the groups, and `goesRight` says on which side an observation belongs. They compete with the usual splits.

<!-- script groups_of_shops -->

<!-- only r -->
```{r groups_of_shops-run}
days = function(n) data.frame(shop = factor(sample(30, n, replace = TRUE), 1:30), features(n, c("ads", "price")))

compare("trySplits, goesRight", "RMSE of the sales", function(seed) {
  busy = sample(rep(0:1, 15))
  sales = function(d) 20 + 5 * busy[d$shop] * (1 + d$ads) - 5 * d$price
  X = days(300)
  y = sales(X) + rnorm(300, sd = 2)
  new = days(1000)
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, split_candidates_script = groups_of_shops, split_direction_script = groups_of_shops)
  c(default = rmse(predict(default, new), sales(new)), custom = rmse(predict(custom, new), sales(new)))
})
```
<!-- end only -->

**The custom function wins clearly, because one split now does the work of fifteen.** After it, both halves still have about 150 days to learn what advertisements and prices do. The danger is that some grouping always fits well by luck. If the shops did not differ, or each had only a day or two, these splits would fit noise, and the default would be the better choice.

<!-- part below_detection -->
## `missingDirection`: below the detection limit

*`missing_direction_script`*

**The situation.** A blood test for lead was developed in a hospital with an excellent instrument, which measures every concentration. The clinics that will use the forest have a simpler one: it reports nothing below 0.2. So values are missing in the *new* data only, and always because they were low. The training data cannot teach this, as nothing is missing there, and by default YARF then sends missing values to a random side.

**The function.** Missing lead goes left, with the low values.

<!-- script below_detection -->

<!-- only r -->
```{r below_detection-run}
blood = c("lead", "age", "income")
symptoms = function(p) 10 * p$lead + 3 * p$age

compare("missingDirection", "RMSE of the symptoms", function(seed) {
  X = features(200, blood)
  y = symptoms(X) + rnorm(200)
  new = features(1000, blood)
  truth = symptoms(new)
  new$lead[new$lead < 0.2] = NA
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, missing_direction_script = below_detection)
  c(default = rmse(predict(default, new), truth), custom = rmse(predict(custom, new), truth))
})
```
<!-- end only -->

**The custom function wins, because the reason for the gaps is known but is not in the data.** One word from the laboratory replaces a coin toss at each split on the lead. If the training data have missing values for the same reason, the default needs no help: it tries both sides at each split and learns the direction.

<!-- part proportional -->
## `nodeCost`: from scratches to total losses

*`cost_single_node_calc_script`*

**The situation.** An insurer predicts the repair costs of accidents from the speed, the kind of vehicle and three other features. A scratch costs a few hundred, a crash on the motorway thousands, and the spread grows with the cost: a typical bill is off by the same *percentage* everywhere. The squared error counts in money. It sees large differences among the crashes, most of which are luck, and spends its splits there. That a truck costs three times as much as a car at low speed is real, but small in money, and is found late or not at all.

**The function.** If costs spread in proportion to their mean, as in a gamma distribution, the log-likelihood of a node is, up to terms that no split changes, minus its size times the logarithm of its mean. The cost of a node should be a total like this, not a mean over its observations, as the costs of the two daughters are added up. The predictions are judged by the gamma deviance from the true means, which is about percentages too.

<!-- script proportional -->

<!-- only r -->
```{r proportional-run}
accident = c("speed", "truck", "old", "hour", "color")
repair = function(a) exp(5 + 3 * a$speed + 1.2 * (a$truck > 0.5 & a$speed < 0.5))
deviance_from = function(truth, predicted) 2 * mean(truth / predicted - 1 - log(truth / predicted))

compare("nodeCost", "gamma deviance", function(seed) {
  X = features(400, accident)
  y = repair(X) * rgamma(400, shape = 2, rate = 2)
  new = features(1000, accident)
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, cost_single_node_calc_script = proportional)
  c(default = deviance_from(repair(new), predict(default, new)), custom = deviance_from(repair(new), predict(custom, new)))
})
```
<!-- end only -->

**The custom function wins, because it weighs a difference by how certain it is.** The gain is modest, and not there in every data set, as the leaves predict the same mean in both forests: only the places of the splits change. This is typical of cost functions for the same mean. When we tried a Poisson cost for the *number* of claims, the gain was too small to tell from chance. Where the spread is the same everywhere, the squared error is the right cost.

<!-- part price_of_a_split -->
## `totalChildrenCost`: a rare group in a hospital

*`cost_both_children_calc_script`*

**The situation.** A hospital predicts how many days its patients will stay. Most stay for about a week, those of the older half three days longer. But one patient in 25, both very old and very frail, stays two weeks more than that. Large leaves would mix this small group with others. Small leaves find it, but then all other patients are divided into small groups too, whose differences are luck. No `min_leaf_size` is right for both.

**The function.** Put a price on each split. `totalChildrenCost` gives the cost after the split, and a split is made only if that is lower than the cost of the node. With 60 added, a split must explain at least 60 squared days. With an error of 2 days for one patient, the best of hundreds of random splits rarely explains more than 15 times 2 squared, which is 60. (In `rpart`, the parameter `cp` has this role.)

<!-- script price_of_a_split -->

<!-- only r -->
```{r price_of_a_split-run}
admission = c("age", "frail", "distance", "weekday", "income", "height")
stay = function(p) 5 + 3 * (p$age > 0.5) + 15 * (p$age > 0.8 & p$frail > 0.8)

compare("totalChildrenCost", "RMSE of the days", function(seed) {
  X = features(400, admission)
  y = stay(X) + rnorm(400, sd = 2)
  new = features(1000, admission)
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, cost_both_children_calc_script = price_of_a_split)
  c(default = rmse(predict(default, new), stay(new)), custom = rmse(predict(custom, new), stay(new)))
})
```
<!-- end only -->

**The custom function wins, because it asks what a split is worth and not how large its sides are.** A split that finds the rare group is worth thousands and is made, however small the group. One among similar patients is not. This suits steps like these. Where the response rises smoothly and slowly, each single split explains little, and a price that is too high would forbid the many small ones that are needed.

<!-- part never_falls -->
## `chooseSplit`: risk factors only raise the risk

*`choose_split_script`*

**The situation.** A health study with 150 people scores their risk of a heart disease. The doctors are sure of one thing: more smoking, a higher blood pressure, more blood sugar and more weight never *lower* it. Of the height and the income they know nothing. The noise is large, so in some groups those who smoke more will do better by chance, and the usual forest believes it.

**The function.** `chooseSplit` sees all candidates of a node with their costs, and the observations on each side. This one takes the split with the lowest cost, but skips splits on a risk factor where the higher values have the lower mean.

<!-- script never_falls -->

<!-- only r -->
```{r never_falls-run}
person = c("smoking", "pressure", "sugar", "weight", "height", "income")
score = function(p) 10 + 2 * p$smoking + 2 * p$pressure + 2 * p$sugar + 2 * p$weight

compare("chooseSplit", "RMSE of the score", function(seed) {
  X = features(150, person)
  y = score(X) + rnorm(150, sd = 4)
  new = features(1000, person)
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, choose_split_script = never_falls)
  c(default = rmse(predict(default, new), score(new)), custom = rmse(predict(custom, new), score(new)))
})
```
<!-- end only -->

**The custom function wins, because it refuses splits that can only be noise.** What is known to be impossible need not be averaged away. The less data, the more noise and the more such factors, the more this helps. With a single one, the dose of a drug, a forest with large leaves did as well in our trials. And if a little of something is healthier than none, the assumption is false, and the forest would hide exactly what matters. Note that each split respects the order, which makes the forest nearly monotone but does not guarantee it.

# How a tree grows

<!-- part only_error -->
## `makeNodeIntoLeaf`: a sensor with a data sheet

*`make_node_to_leaf_script`*

**The situation.** Sensors measure the air pollution at 400 places. Away from the main road, there is only the constant background. Close to it, the traffic and the wind make large differences. The data sheet of the sensor says that its error has a standard deviation of 3. Small leaves are right close to the road, and large ones far from it, but `min_leaf_size` is one number for the whole map.

**The function.** Stop when the values of a node vary hardly more than the sensor's error: then there is nothing left to explain. Otherwise go on, down to 5 observations.

<!-- script only_error -->

<!-- only r -->
```{r only_error-run}
place = c("distance", "traffic", "wind", "temperature", "height")
pollution = function(p) 10 + (p$distance < 0.2) * (15 + 15 * (p$traffic > 0.5) + 10 * (p$wind < 0.3))

compare("makeNodeIntoLeaf", "RMSE of the pollution", function(seed) {
  X = features(400, place)
  y = pollution(X) + rnorm(400, sd = 3)
  new = features(1000, place)
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, min_leaf_size = 1, make_node_to_leaf_script = only_error)
  c(default = rmse(predict(default, new), pollution(new)), custom = rmse(predict(custom, new), pollution(new)))
})
```
<!-- end only -->

**The custom function wins, because the size of its leaves fits the place.** The background is one large mean, and the road still gets its details. This needs a noise that is known and the same everywhere. If the 3 were an underestimate, nodes would hardly ever stop; if it were too high, real differences would be lost.

<!-- part elderly_first -->
## `splitPriority`: a card with eight rules

*`split_priority_script`*

**The situation.** An emergency room wants short rules for how urgent a case is: `max_leaves = 8`, as more will not be remembered. The rules will be used on the ward for the elderly, but the records are of patients of all ages, two in three under 65. By default, the split that saves most is made next. The young are many, and how bad their injury is makes a large difference, so most of the eight leaves go to them.

**The function.** What a split saves counts only by the share of patients of 65 and more in its node. The splits themselves are found as usual; only their order changes. Both forests try all features at each node, so that the same splits are on offer.

<!-- script elderly_first -->

<!-- only r -->
```{r elderly_first-run}
patients = function(n) data.frame(age = sample(18:90, n, replace = TRUE), features(n, c("pulse", "pressure", "fever", "injury")))
urgency = function(p) ifelse(p$age >= 65, 50 + 8 * (p$pulse > 0.5) + 8 * (p$pressure > 0.5) + 8 * (p$fever > 0.5), 5 + 30 * p$injury)

compare("splitPriority", "RMSE for the elderly", function(seed) {
  X = patients(500)
  y = urgency(X) + rnorm(500, sd = 3)
  new = subset(patients(4000), age >= 65)
  default = forest(X, y, seed, mtry = "all", max_leaves = 8)
  custom = forest(X, y, seed, mtry = "all", max_leaves = 8, split_priority_script = elderly_first)
  c(default = rmse(predict(default, new), urgency(new)), custom = rmse(predict(custom, new), urgency(new)))
})
```
<!-- end only -->

**The custom function wins, because the budget is spent where the rules are used.** For the young it is of course worse, which nobody on this ward will notice. Without a limit on the leaves, every useful split is made sooner or later, and the order does not matter.

<!-- part kept_median -->
## `nodeAfterNodeBirth`: a small study with wild readings

*`after_node_birth_function_script`, together with `node_assign_script`*

**The situation.** A study of 150 patients has to be published as *one* tree that doctors can follow by hand, so there is no forest to average the noise away. Small leaves have means of a handful of patients, which are mostly luck. A small group can borrow from the larger one that it came from: `YARF_shrink()` starts from the mean of all and moves towards the mean of the leaf step by step, by less where the groups are small (Agarwal et al., 2022). But here, the device sometimes gives a wild reading, far too high or too low. One of them pulls the mean of a group far away, and shrinking a bad number does not make it a good one.

**The function.** Do the same with medians, which hardly notice a wild reading. `nodeAfterNodeBirth` is called for each new node, parents before their daughters, and can keep numbers with it. Here each node keeps its median and a value, which starts from the value of its parent and moves only part of the way. The leaf then predicts this value. So a daughter can build on what was found out about its parent, without going up the whole tree again.

<!-- script kept_median -->

Both trees have the same splits and the same pull towards the parent, 50. `best_lambda` is the default with the best of six pulls, chosen after the fact by the true error.

<!-- only r -->
```{r kept_median-run}
signs = paste0("x", 1:6)
outcome = function(p) 3 * (p$x1 + p$x2 + p$x3 + p$x4)

compare("nodeAfterNodeBirth", "RMSE of one tree", function(seed) {
  X = features(150, signs)
  y = outcome(X) + 1.5 * rt(150, df = 2)
  new = features(1000, signs)
  grow = function(...) tree(X, y, seed, min_leaf_size = 5, ...)
  shrunk = function(lambda) rmse(predict(YARF_shrink(grow(), lambda = lambda), new), outcome(new))
  custom = grow(after_node_birth_function_script = kept_median, node_assign_script = kept_median)
  c(default = shrunk(50), custom = rmse(predict(custom, new), outcome(new)),
    not_shrunk = shrunk(0), best_lambda = min(sapply(c(0, 10, 50, 100, 200, 500), shrunk)))
})
```
<!-- end only -->

**The custom function wins, because it borrows from numbers that can be trusted.** `YARF_shrink()` already repairs much of the damage (compare `not_shrunk`), and with a stronger pull it comes close to the custom tree, but only somebody who knows the truth can choose that pull. Without wild readings, means are more precise than medians, and `YARF_shrink()` is the better choice and needs no code. In a forest there is less to gain from either, as averaging already does this work.

# What is predicted

<!-- part cheapest_answer -->
## `assignYhatToNode`: triage in three colors

*`node_assign_script`*

**The situation.** A nurse sorts patients into green (can wait), yellow (soon) and red (now). A mistake costs something, but how much depends on both the truth and the answer. Red patients who are sent to wait cost 20, but only 4 if they were at least given yellow. Green ones who are called red cost 4. The usual leaf predicts its most frequent class, which treats all mistakes alike.

**The function.** Each leaf adds up what each of the three answers would have cost for its patients, and gives the cheapest. Leaves must be large enough to have shares of the classes, so all forests here use `nodesize = 30`.

<!-- script cheapest_answer -->

The argument `class_weights` can say that red patients count more, but not that the *answer* yellow is nearly right for them. To give the default its best chance, it is built with four sets of weights, and the one with the lowest cost out of bag is taken.

<!-- only r -->
```{r cheapest_answer-run}
colors = c("green", "yellow", "red")
costs = rbind(green = c(0, 1, 4), yellow = c(2, 0, 1), red = c(20, 4, 0))      # row: the truth, column: the answer
arrivals = c("pulse", "pressure", "x3", "x4")
chances = function(p) {
  badly = 4 * p$pulse + 4 * p$pressure
  cbind(1 - plogis(badly - 4), plogis(badly - 4) - plogis(badly - 6.5), plogis(badly - 6.5))
}
draw_color = function(p) {
  chance = chances(p)
  u = runif(nrow(p))
  1 + (u > chance[, 1]) + (u > chance[, 1] + chance[, 2])
}
cost_of = function(answer, truth) mean(costs[cbind(truth, match(as.character(answer), colors))])

compare("assignYhatToNode", "cost per patient", function(seed) {
  X = features(800, arrivals)
  truth = draw_color(X)
  y = factor(colors[truth], colors)
  new = features(4000, arrivals)
  new_truth = draw_color(new)
  grow = function(...) forest(X, y, seed, nodesize = 30, mtry = "all", ...)
  weighted = lapply(list(NULL, "balanced", c(yellow = 2, red = 10), c(yellow = 3, red = 6)), function(w) grow(class_weights = w))
  default = weighted[[which.min(sapply(weighted, function(fit) cost_of(fit$y_oob, truth)))]]
  custom = grow(node_assign_script = cheapest_answer)
  c(default = cost_of(predict(default, new), new_truth), custom = cost_of(predict(custom, new), new_truth),
    unweighted = cost_of(predict(weighted[[1]], new), new_truth),
    knows_the_chances = cost_of(colors[max.col(-chances(new) %*% costs)], new_truth))
})
```
<!-- end only -->

**The custom function wins, because it answers the question that was asked.** Most of the way from `unweighted` can be gone with good class weights, but they have to be searched for. The function needs no search: the table of costs is all that it knows. `knows_the_chances` is the least that anybody could reach. If all mistakes cost the same, the default is right, and with only two classes, `class_weights` say the same as a table of costs.

<!-- part trend -->
## `predictAtLeaf`: next year's sales

*`leaf_predict_script`*

**The situation.** A product has been sold for three years, a little more each month, and more with a promotion. The company needs the numbers of the *fourth* year. A leaf predicts a mean of what it has seen, so no forest can predict more than the best months so far. All of next year is to the right of every cutoff, and gets the same answer: the end of last year.

**The function.** `predictAtLeaf` gets the leaf and the observation. It draws the line through the sales of the leaf over the months, and reads it off at the month that is asked for.

<!-- script trend -->

<!-- only r -->
```{r trend-run}
sold = function(m) 100 + 2 * m$month + 10 * m$promotion
records = function(month) data.frame(month, promotion = rbinom(length(month), 1, 0.5))

compare("predictAtLeaf", "RMSE for next year", function(seed) {
  X = records(rep(1:36, 4))             # four regions
  y = sold(X) + rnorm(nrow(X), sd = 4)
  new = records(rep(37:48, 20))
  default = tuned(X, y, seed)
  custom = tuned(X, y, seed, leaf_predict_script = trend)
  c(default = rmse(predict(default, new), sold(new)), custom = rmse(predict(custom, new), sold(new)))
})
```
<!-- end only -->

**The custom function wins by far, because it can go on where the data end.** But a line goes on forever: if the market is saturated next year, the flat forest is wrong by less. And the splits are still those for means; [the main vignette](YARF.html#lines-in-the-leaves-the-price-of-a-square-meter) has a split function that looks for lines.

<!-- part bakery -->
## `aggregateYhatsIntoOneYhat`: how many loaves to bake

*`aggregation_script`*

**The situation.** A bakery predicts how many loaves it will sell. A loaf that is left over costs 1. A customer who finds the shelf empty costs 4. So the mean demand is the wrong number to bake: it is too low on half of the days. The best number is the 80% quantile, as 4 / (4 + 1) = 0.8 (the "newsvendor" problem). A fixed supplement does not do it, as warm days are much harder to foresee than cold ones.

**The function.** With a `Query`, the aggregation can ask how much each *training day* counts for the new one: how often they share a leaf. The quantile of the demand with these weights is a quantile regression forest (Meinshausen, 2006). The trees are the same in both forests, with `nodesize = 20`.

<!-- script enough_loaves -->

<!-- only r -->
```{r enough_loaves-run}
mean_demand = function(d) 100 + 60 * d$weekend
sd_demand = function(d) 5 + 20 * d$warm
cost_of_baking = function(baked, demand) mean(ifelse(demand > baked, 4 * (demand - baked), baked - demand))

compare("aggregateYhatsIntoOneYhat", "cost per day", function(seed) {
  X = features(400, c("warm", "weekend"))
  y = mean_demand(X) + rnorm(400) * sd_demand(X)
  new = features(1000, c("warm", "weekend"))
  demand = mean_demand(new) + rnorm(1000) * sd_demand(new)
  default = forest(X, y, seed, nodesize = 20)
  custom = forest(X, y, seed, nodesize = 20, aggregation_script = enough_loaves)
  c(default = cost_of_baking(predict(default, new), demand), custom = cost_of_baking(predict(custom, new), demand),
    knows_the_demand = cost_of_baking(mean_demand(new) + qnorm(0.8) * sd_demand(new), demand))
})
```
<!-- end only -->

**The custom function wins, because it predicts what should be done and not what is expected.** It bakes more, and most of all on the days that are hard to foresee, and comes close to a baker who knows the whole distribution. For the squared error the mean is the best answer, and there the default would win.

# How a forest is judged and used

## `oobCost`: choosing between forests

*`oob_cost_calculation_script`, `shared_scripts`*

**The situation.** The same bakery has another idea: let the leaves themselves predict a quantile. But which? The mean of 100 trees is not the 80% quantile if each tree predicts one, so it is better to try. The out-of-bag results can choose, if they count what the bakery pays. The usual out-of-bag error is squared, and treats a missing loaf like one that is left over.

**The function.** `oobCost` is what one wrong prediction costs. It does not change the trees, only how they are judged.

<!-- script cost_of_a_day safety -->

`safety` needs a number, `SAFETY`, that differs between the forests. It comes from `shared_scripts`: code that all functions of a model can use. Four forests are built, for the quantiles 50, 65, 80 and 95. The default takes the one with the lowest squared error out of bag, and the custom one that with the lowest cost.

<!-- only r -->
```{r cost_of_a_day-run}
quantiles = c(50, 65, 80, 95)

compare("oobCost", "cost per day of the chosen", function(seed) {
  X = features(400, c("warm", "weekend"))
  y = mean_demand(X) + rnorm(400) * sd_demand(X)
  new = features(1000, c("warm", "weekend"))
  demand = mean_demand(new) + rnorm(1000) * sd_demand(new)
  fits = lapply(quantiles, function(q) forest(X, y, seed, nodesize = 20, node_assign_script = safety,
    shared_scripts = sprintf("const double SAFETY = %d;", q), oob_cost_calculation_script = cost_of_a_day))
  by_error = which.min(sapply(fits, function(fit) rmse(fit$y_oob, y)))
  by_cost = which.min(sapply(fits, function(fit) fit$y_oob_average_cost))
  costs = sapply(fits, function(fit) cost_of_baking(predict(fit, new), demand))
  c(default = costs[by_error], custom = costs[by_cost], best_of_four = min(costs),
    quantile_by_error = quantiles[by_error], quantile_by_cost = quantiles[by_cost])
})
```
<!-- end only -->

**The custom function wins, because a choice is only as good as its criterion.** All four forests were there in both cases. The squared error takes the forest that is closest to the mean, and the cost takes one that bakes enough. `best_of_four` is what one would choose after the fact. If the cost really is squared, or nothing is chosen by it, `oobCost` changes nothing but the number that is reported.

<!-- part flat_enough -->
## `hasConverged`: a model for every night

*`convergence_script`, with `fit_until_convergence = TRUE`*

**The situation.** A web shop fits thousands of forests every night, one for each product, and each has to be ready by morning. By default, YARF builds trees until the forest is estimated to be within 0.001 (in $R^2$) of one with infinitely many. That is a strict standard. The shop would give up a little accuracy for time. (If there is a fixed time for each model, `max_seconds` is enough. But some products need more trees than others.)

**The function.** `hasConverged` is asked after each tree and gets the out-of-bag costs so far. This one stops when the last 50 trees have lowered the cost by less than 1% of itself. The data are the function of Friedman (1991).

<!-- script flat_enough -->

<!-- only r -->
```{r flat_enough-run}
signals = paste0("x", 1:5)
demand_of = function(p) 10 * sin(pi * p$x1 * p$x2) + 20 * (p$x3 - 0.5)^2 + 10 * p$x4 + 5 * p$x5

compare("hasConverged", "trees that are built", function(seed) {
  X = features(500, signals)
  y = demand_of(X) + rnorm(500)
  new = features(1000, signals)
  fit = function(...) YARF_wait(YARF(X, y, fit_until_convergence = TRUE, seed = seed, verbose = FALSE, ...))
  default = fit()
  custom = fit(convergence_script = flat_enough)
  trees = function(model) YARF_progress(model, console_message = FALSE)$num_trees_completed
  c(default = trees(default), custom = trees(custom),
    rmse_default = rmse(predict(default, new), demand_of(new)), rmse_custom = rmse(predict(custom, new), demand_of(new)))
})
```
<!-- end only -->

**The custom function wins on time, and the default on accuracy, though by very little.** Which one is better depends on what a tree costs you. The first hundred trees do most of the work, and the shop can use the rest of the night for other products. For one important model that is fitted once a year, there is no reason to stop early. The number of trees also varies more with the custom rule, as the out-of-bag cost is itself noisy.

<!-- part plausible -->
## `predictIf`: typing errors that are found too late

*`predict_if_script`*

**The situation.** An estate agency has fitted a forest to the prices of homes. Then somebody notices that one price in twenty has a zero too many. The training data are no longer at hand, so the forest cannot be fitted again. But homes of this kind never cost more than 40.

**The function.** `predict_if()` uses, for each new home, only those trees where `predictIf` accepts the leaf. A leaf with an impossible price is not accepted. The forest itself does not change: both columns are about the same one, with the usual settings.

<!-- script plausible -->

<!-- only r -->
```{r plausible-run}
listed = c("size", "garden", "age", "photos", "distance")
price = function(h) 10 + 10 * h$size + 5 * h$garden

compare("predictIf", "RMSE of the price", function(seed) {
  X = features(300, listed)
  y = price(X) + rnorm(300)
  typo = runif(300) < 0.05
  y[typo] = 10 * y[typo]
  new = features(1000, listed)
  fit = forest(X, y, seed)
  clean = forest(X[!typo, ], y[!typo], seed)
  c(default = rmse(predict(fit, new), price(new)), custom = rmse(predict_if(fit, new, plausible), price(new)),
    fitted_without_typos = rmse(predict(clean, new), price(new)))
})
```
<!-- end only -->

**The custom function wins by far, because it leaves out the damaged leaves.** Leaves are small, so an error spoils only a few of them, and for every home there are many trees left. The result is nearly as good as a forest that never saw the typing errors, which is what one should fit if the data are still there. In a forest without such errors, leaving out leaves only makes the average less steady.

<!-- part earns_its_place -->
## `pruneIf`: one tree on paper

*`prune_if_script`*

**The situation.** A bank must print the rule by which it grants a loan, so it needs a single tree. Those with a high income and not too much debt mostly get one, and the others mostly do not; the other three features do not matter. A tree that is grown to the end has about 70 leaves, nearly all of them about chance decisions of the past, and no customer could read it.

**The function.** `prune_YARF_model()` turns every split node for which `pruneIf` says so into a leaf. This one asks whether the split explains more about the *classes* than a penalty for its complexity, in the spirit of the BIC. For a regression no function is needed, as `prune = "alpha"` does this with squared errors. For a classification there is no such argument.

<!-- script earns_its_place -->

`best_leaf_size` is the default with the best of six values of `min_leaf_size`, chosen after the fact by the error for the new customers.

<!-- only r -->
```{r earns_its_place-run}
customer = c("income", "debt", "age", "x4", "x5")
chance = function(p) ifelse(p$income > 0.5 & p$debt < 0.6, 0.85, 0.15)
decide = function(p) factor(ifelse(runif(nrow(p)) < chance(p), "yes", "no"))

compare("pruneIf", "errors of one tree", function(seed) {
  X = features(400, customer)
  y = decide(X)
  new = features(4000, customer)
  truth = decide(new)
  wrong = function(model) mean(predict(model, new) != truth)
  leaves = function(model) get_tree_num_nodes_leaves_max_depths(model)$num_leaves
  sizes = lapply(c(1, 5, 10, 20, 40, 80), function(size) tree(X, y, seed, min_leaf_size = size))
  best = sizes[[which.min(sapply(sizes, wrong))]]
  pruned = tree(X, y, seed)
  prune_YARF_model(pruned, earns_its_place)       # changes the model itself
  c(default = wrong(sizes[[1]]), custom = wrong(pruned), best_leaf_size = wrong(best),
    leaves_default = leaves(sizes[[1]]), leaves_custom = leaves(pruned), leaves_best = leaves(best))
})
```
<!-- end only -->

**The custom function wins twice: the tree is better and it can be read.** A tree that is grown to the end repeats the noise of its few customers per leaf. A good `min_leaf_size` mends the errors just as well, if somebody knows it, but not the length: it divides large groups for no reason, only because it may, while the pruned tree stops where there is nothing more to say. In a forest this is different. There the noise is averaged away and detail is useful, so pruning by hand often harms it, as in [the main vignette](YARF.html#after-the-fit).

<!-- part spread -->
## `proxNodeCost`: which deliveries are hard to predict?

*`prox_single_node_calc_script`*

**The situation.** A delivery service tells its customers when a parcel will arrive, and wants to say "about 30 minutes" for some and "20 to 60" for others. In the rush hour, long ways are unpredictable. So it needs, for each delivery, not only the time but how much such times vary.

**The function.** `proximity_info()` follows an observation down each tree and gives a value for each node on the way. By default this is the cost of the node, which is a *sum* of squared errors and so also grows with the number of deliveries in it. The custom function gives the standard deviation instead. We take the mean over the trees of the value in the last node, and ask how well it ranks 300 new deliveries by their true spread. Here **higher is better**: 1 is a perfect ranking.

<!-- script spread -->

<!-- only r -->
```{r spread-run}
delivery = c("distance", "rush", "weight")
true_spread = function(d) 1 + 8 * d$distance * (d$rush > 0.5)

compare("proxNodeCost", "rank correlation (higher is better)", higher_is_better = TRUE, function(seed) {
  X = features(500, delivery)
  y = 20 + 30 * X$distance + rnorm(500) * true_spread(X)
  new = features(300, delivery)
  fit = forest(X, y, seed, nodesize = 20)
  in_last_node = function(...) sapply(proximity_info(fit, new, ...)$vals, function(ways) mean(sapply(ways, tail, 1)))
  c(default = cor(in_last_node(), true_spread(new), method = "spearman"),
    custom = cor(in_last_node(spread), true_spread(new), method = "spearman"))
})
```
<!-- end only -->

**The custom function wins by a little, but reliably, because it takes out what has nothing to do with the question:** how many deliveries a leaf happens to have. The gain is small as all leaves have similar sizes here. The predictions of the forest do not depend on this function at all.

<!-- part for_the_reader -->
## `printAtSplitNode` and `printAtLeaf`: a tree for its readers

*`print_at_split_node_script`, `print_at_leaf_script`*

**The situation.** A school district wants to show its board what goes with good scores, in one drawing of a small tree. The board will ask two things that the usual drawing does not answer: how much does this split matter, and how sure are you of this number?

**The functions.** `printAtSplitNode` adds how much of the variation in the node its split explains, and `printAtLeaf` the mean with twice its standard error.

<!-- script for_the_reader -->

<!-- only r -->
```{r for_the_reader-run}
set.seed(1)
pupil = c("hours", "tutor", "age", "distance", "siblings", "class")
ability = function(p) 50 + 20 * p$hours + 10 * (p$tutor > 0.5)
X = features(400, pupil)
y = ability(X) + rnorm(400, sd = 8)
small = tree(X, y, seed = 1, max_leaves = 5)
draw = function(title, ...) illustrate_trees(small, trees = 1, title = title, font_family = "sans", length_in_px_per_half_split = 45, ...)
draw("scores_default")
draw("scores_custom", print_at_split_node_script = for_the_reader, print_at_leaf_script = for_the_reader)
```
<!-- end only -->

The default:

<!-- figure scores_default A regression tree for test scores with five leaves, as it is drawn by default: rules, sizes and predictions. -->

With the custom functions:

<!-- figure scores_custom The same tree. Each split also says how much of the variation it explains, and each leaf its mean with twice the standard error. -->

**Neither predicts better: it is the same tree.** What the custom drawing adds is judgment. A split that explains 2% can be ignored, and two leaves whose means differ by less than their errors should not be told apart. (The errors do not know that the tree has searched for these splits, so they are too small rather than too large.)

# The same functions in other forests

All comparisons here are with the usual forest, but the functions also work in the other forests of the [main vignette](YARF.html): give them as the same arguments. What changes is the responses that they see. In [honest trees](YARF.html#honest-trees) (`honest = TRUE`), the functions for splits see the half of the sample that chooses the splits, and those for leaves the half that estimates them, so a function for leaves becomes honest without a change.{{r:  In `YARF_boost_once()`, the second forest sees the residuals of the first, and `second` can give it functions of its own. In `YARF_offset()`, the forest sees the residuals of the regression, in `YARF_mixed()` the responses without the random effects, and in `YARF_ordinal()` the scores of the classes.}} Residuals and responses without random effects can be negative even if yours cannot, so a function that takes a logarithm, or knows the legal range of a price, does not fit there. These four also add the prediction of the forest to something else, or cut it into classes, so it must be a single number, not a curve or a range.

<!-- only r -->
Some forests make their own predictions, so not every function has a place there. `YARF_local_linear()` and the third forest of `YARF_causal()` take the functions that decide how the trees grow, but not those for what a leaf or the forest predicts. So does `YARF_isolation()`, whose functions see random numbers instead of responses. `YARF_counts()` takes the functions for each of its two forests apart, in `zero` and `counts`. The help page of each has a section on custom functions.
<!-- end only -->

<!-- part together -->
# All comparisons together

<!-- only r -->
```{r scoreboard, results="asis"}
knitr::kable(scoreboard, row.names = FALSE, align = "llrrrr", col.names = c("Function", "Measure", "Default", "Custom", "Change", "Custom better"))
```
<!-- end only -->

What they have in common:

- **A custom function wins if it knows something that the data do not show, or do not show clearly enough**: a law, a detection limit, the error of an instrument, an enzyme that turns an effect around. The less data and the more noise, the more such knowledge is worth.
- **Or if the question is not about the mean.** For costs that are not symmetric, the default gives a good answer to another question. No amount of data mends that, and no setting either.
- **Otherwise, tune first.** {{tune}} is less work than a custom function. In drafts of this vignette, some functions beat the usual forest with its default settings and then lost against one with a better `min_leaf_size` or `mtry`, or did the same as `always_try`. This is why the comparisons above use tuned forests.
- **And check it on your data.** These worlds were built to have the property that the function assumes. The function `compare()` above is all that it takes: put in your own data, split them into two parts instead of simulating new ones, and let both forests predict the second.

# References

- Agarwal, A., Tan, Y. S., Ronen, O., Singh, C. and Yu, B. (2022). Hierarchical shrinkage: improving the accuracy and interpretability of tree-based models. *Proceedings of the 39th International Conference on Machine Learning*, PMLR 162, 111-135. [proceedings.mlr.press](https://proceedings.mlr.press/v162/agarwal22b.html)
- Breiman, L., Friedman, J. H., Olshen, R. A. and Stone, C. J. (1984). *Classification and Regression Trees*. Wadsworth. [doi:10.1201/9781315139470](https://doi.org/10.1201/9781315139470)
- Fisher, W. D. (1958). On grouping for maximum homogeneity. *Journal of the American Statistical Association* 53(284), 789-798. [doi:10.1080/01621459.1958.10501479](https://doi.org/10.1080/01621459.1958.10501479)
- Friedman, J. H. (1991). Multivariate adaptive regression splines. *The Annals of Statistics* 19(1), 1-67. [doi:10.1214/aos/1176347963](https://doi.org/10.1214/aos/1176347963)
- Friedman, J. H. (2001). Greedy function approximation: a gradient boosting machine. *The Annals of Statistics* 29(5), 1189-1232. [doi:10.1214/aos/1013203451](https://doi.org/10.1214/aos/1013203451)
- Meinshausen, N. (2006). Quantile regression forests. *Journal of Machine Learning Research* 7(35), 983-999. [jmlr.org](https://www.jmlr.org/papers/v7/meinshausen06a.html)
