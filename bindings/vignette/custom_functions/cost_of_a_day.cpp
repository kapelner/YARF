// 4 for each loaf that was missing, 1 for each that was left over
double oobCost(double baked, double demand) { return demand > baked ? 4 * (demand - baked) : baked - demand; }
