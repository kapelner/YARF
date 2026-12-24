
library(YARF); library(MASS); data(Boston)
X = Boston[, 1 : 13]; y = Boston[, 14]

#vanilla RF
yarf_mod_vanilla = YARF(X, y, num_trees = 500)
YARF_update_with_oob_results(yarf_mod_vanilla)
mean(get_tree_num_nodes_leaves_max_depths(yarf_mod_vanilla)$max_depths)

#load the node assign as the median value
#(custom functions are C++ files; the paths are relative to this script's folder)
node_assign_script = "../../demos/cpp/median_assignment.cpp"
shared_scripts = "../../demos/cpp/shared_functions.cpp"

yarf_mod = YARF(X, y, num_trees = 500, 
                node_assign_script = node_assign_script,
                shared_scripts = shared_scripts)
YARF_update_with_oob_results(yarf_mod)

#note same results


#predict(yarf_mod, X)

#now let's go even crazier... let's make the cost function sum of absolute errors (instead of squared errors)
cost_single_node_calc_script = "../../demos/cpp/absolute_error_cost.cpp"


yarf_mod = YARF(X, y, num_trees = 500,
                # node_assign_script = node_assign_script,
                cost_single_node_calc_script = cost_single_node_calc_script,
                shared_scripts = shared_scripts)
yarf_mod
YARF_update_with_oob_results(yarf_mod)
mean(get_tree_num_nodes_leaves_max_depths(yarf_mod)$max_depths)


#now let's go even crazier... let's aggregate across the tree predictions by median
aggregation_script = gsub("quantile_from_R", 0.5, readr::read_file("quantile_aggregation.cpp"))


yarf_mod = YARF(X, y, num_trees = 500, 
                node_assign_script = node_assign_script,
                cost_single_node_calc_script = cost_single_node_calc_script,
                shared_scripts = shared_scripts)
YARF_set_aggregation_method(yarf_mod, aggregation_script)
yarf_mod
YARF_update_with_oob_results(yarf_mod)

###INTERESTING!!!!
yarf_mod = YARF(X, y, num_trees = 500,
                shared_scripts = shared_scripts)
YARF_set_aggregation_method(yarf_mod, aggregation_script)
yarf_mod
YARF_update_with_oob_results(yarf_mod)

