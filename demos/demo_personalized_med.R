library(YARF)
set_YARF_num_cores(1)

library(PTE)
data(continuous_example)
X = data.frame(continuous_example$X)
y = continuous_example$y
tx = data.frame(tx = X$treatment)
X$treatment = NULL

#the custom functions are C++ files; the paths are relative to the demos folder
yarf_mod_personalized = YARF(X, y, num_trees = 500, nodesize = 100, Xother = tx,
                             node_assign_script = "cpp/null_assignment.cpp",
                             cost_single_node_calc_script = "cpp/personalized_medicine_cost.cpp")
#still working on this...


