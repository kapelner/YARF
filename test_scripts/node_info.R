library(YARF)

library(MASS)
data(Boston)

X = Boston[, 1 : 13]
y = Boston[, 14]

# yarf_mod = YARF(X, y, num_trees = 10, wait = TRUE)
# raw = compute_raw_proximity_info(yarf_mod, X[1:5, ], X[6 : 10, ])
# tree_average_proximity_info(raw)

# return info that can be used to build proximity values later
yarf_mod = YARF(X, y)
out = proximity_info(yarf_mod, rbind(X,X,X))
shared_initial_substring(out$path[1,1], out$path[2,1])

## JUNKME ##
set.seed(123)
source('../../ProbabilityEstimation/Code/models.R')
train = oned_model(5e2, 10)
test = oned_model(1e2, 10)

X = as.data.frame(train$X)
y = as.factor(train$y)

shared_scripts = "../demos/cpp/shared_functions.cpp" #sample_avg(); relative to the test_scripts folder
prox_script = "double proxNodeCost(Node& node){
  VectorXd ys = node.node_ys();
  return (ys.array() - sample_avg(ys)).square().sum();
}"

boot_ind = lapply(1:100, function(x) 1:500)

yarf_mod = YARF(X, y, num_trees = 100, mtry=1, shared_scripts=shared_scripts, nodesize=1,
    bootstrap_indices=boot_ind, calculate_oob_error = FALSE)

out = proximity_info(yarf_mod, X, prox_single_node_calc_script=prox_script)

out$path[3,5]
out$vals[[3]][[5]]
library(dplyr)
matt = data.frame(path=as.character(out$path[,1]), sign=as.character(y))
matt %>% arrange(path)

get_tree_num_nodes_leaves_max_depths(yarf_mod)
apply(out$path, 2, function(x) max(nchar(x)))
apply(out$path, 2, function(x) length(unique(x)))
