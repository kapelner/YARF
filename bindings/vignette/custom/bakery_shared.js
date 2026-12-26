// what a day costs per loaf: 3 for a customer sent away, 1 for a loaf thrown away
function loaf_cost(baked, demand) {
  return demand > baked ? 3 * (demand - baked) : baked - demand;
}
