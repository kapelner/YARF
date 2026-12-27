// what a wrong offer costs: 3 for each unit above the price, 1 for each unit below it
double offer_cost(double offer, double price) {
  return offer > price ? 3 * (offer - price) : price - offer;
}
