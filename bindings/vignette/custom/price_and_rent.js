// y is the price, Xother the monthly rent. Each is measured in units of its spread, so that both count the same.
const PRICE_SD = 170, RENT_SD = 400;

const rents_of = node => node.node_X_others().map(row => row[0]);

function mean_of(v) {
  let mean = 0;
  for (const x of v) mean += x / v.length;
  return mean;
}

function sum_of_squares(v) {
  const mean = mean_of(v);
  let sum = 0;
  for (const x of v) sum += (x - mean) * (x - mean);
  return sum;
}

function nodeCost(node) {
  return sum_of_squares(node.node_ys()) / (PRICE_SD * PRICE_SD) + sum_of_squares(rents_of(node)) / (RENT_SD * RENT_SD);
}

function assignYhatToNode(node) { return [node.y_mean(), mean_of(rents_of(node))]; }

// with the row and the data, the cost can look up the second outcome
function oobCost(y_hat, row, data) {
  const off_price = (y_hat[0] - data.y_at(row)) / PRICE_SD, off_rent = (y_hat[1] - data.Xother_at(row, 0)) / RENT_SD;
  return off_price * off_price + off_rent * off_rent;
}
