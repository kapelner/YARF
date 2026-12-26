// what a day costs per loaf: 3 for a customer sent away, 1 for a loaf thrown away
double loaf_cost(double baked, double demand) {
  return demand > baked ? 3 * (demand - baked) : baked - demand;
}
