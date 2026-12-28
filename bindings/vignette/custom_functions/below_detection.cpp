// a missing concentration (feature 0) was too low to be measured: it goes left, with the low ones
int missingDirection(Node& node, int j, double split_value) { return j == 0 ? -1 : 0; }
