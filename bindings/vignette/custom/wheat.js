// y is the yield (t/ha), Xother the protein (%). Each is measured in units of its spread, so that both count the same.
const YIELD_SD = 1.5, PROTEIN_SD = 1.2;

const mean = v => v.reduce((a, b) => a + b, 0) / v.length;
const sum_of_squares = v => { const m = mean(v); return v.reduce((sum, x) => sum + (x - m) ** 2, 0); };
const protein_of = node => node.node_X_others().map(row => row[0]);

function nodeCost(node) {
  return sum_of_squares(node.node_ys()) / YIELD_SD ** 2 + sum_of_squares(protein_of(node)) / PROTEIN_SD ** 2;
}

function assignYhatToNode(node) { return [node.y_mean(), mean(protein_of(node))]; }

// with the row and the data, the cost can look up the second outcome
function oobCost(y_hat, row, data) {
  return ((y_hat[0] - data.y_at(row)) / YIELD_SD) ** 2 + ((y_hat[1] - data.Xother_at(row, 0)) / PROTEIN_SD) ** 2;
}
