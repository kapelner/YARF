# The first look at approach A, before anything was built: a weighted honest forest for y~ / w~ with the weights w~^2, from functions that YARF had already, against grf.
#
#   Rscript prototype.R --reps 10 --cores 3 --out prototype.csv
#
# Its seeds are not those of compare.R. Linux or macOS.
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
reps = as.integer(arg("reps", 10))
cores = as.integer(arg("cores", 3))
sizes = as.integer(strsplit(arg("sizes", "500;2000"), ";")[[1]])
chosen = strsplit(arg("data", "none;smooth;step;confounding;rare"), ";")[[1]]
stopifnot(sizes %in% c(500, 2000, 8000)) # the seeds depend on them
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "simulations.R"))

# Each leaf gives the means of w~y~, w~^2, w~ and y~ over its estimating observations. The means of these over the trees are the sums with the weights of the forest
moments = "std::vector<double> assignYhatToNode(Node& node) {
  const MatrixXd o = node.node_X_others();
  double wy = 0, ww = 0, w = 0, y = 0;
  const double n = o.rows();
  for (int i = 0; i < o.rows(); i++) { wy += o(i, 0) * o(i, 1); ww += o(i, 0) * o(i, 0); w += o(i, 0); y += o(i, 1); }
  return {wy / n, ww / n, w / n, y / n};
}"
effects = function(d, y_hat, w_hat, ..., seed){
	y = d$y - y_hat
	w = d$treatment - w_hat
	w_safe = ifelse(abs(w) < 1e-6, 1e-6, w)
	p = ncol(d$X)
	forest = YARF(d$X, y / w_safe, weights = w_safe^2, Xother = data.frame(w = w, y = y), honest = TRUE, mtry = min(p, ceiling(sqrt(p) + 20)), num_trees = 1000, node_assign_script = moments, seed = seed,
		verbose = FALSE, calculate_oob_error = FALSE, ...)
	m = predict(forest, d$X_test)
	list(origin = m[, 1] / m[, 2], intercept = (m[, 1] - m[, 3] * m[, 4]) / (m[, 2] - m[, 3]^2))
}
one = function(name, n, rep){
	set.seed(9e6 + 1000 * rep + 10 * match(name, names(effect_simulations)) + match(n, c(500, 2000, 8000)))
	d = draw_effects(name, n)
	rows = list()
	add = function(method, tau, seconds) rows[[length(rows) + 1]] <<- data.frame(data = name, n = n, repetition = rep, method = method, rmse = sqrt(mean((tau - d$effect_test)^2)), bad = sum(!is.finite(tau)), seconds = seconds)
	seconds = system.time(g <- grf::causal_forest(as.matrix(d$X), d$y, d$treatment, num.trees = 1000, num.threads = 1, seed = rep))[["elapsed"]]
	add("grf", predict(g, as.matrix(d$X_test))$predictions, seconds)
	quiet = function(y, ...) YARF(d$X, y, seed = rep, verbose = FALSE, ...)$y_oob
	first = list(ordinary = function(y) quiet(y), honest = function(y) quiet(y, honest = TRUE, nodesize = 6, mtry = min(ncol(d$X), ceiling(sqrt(ncol(d$X)) + 20))), grf = NULL)
	settings = list(size6 = list(nodesize = 6), leaf5 = list(nodesize = 6, min_leaf_size = 5), leaf10 = list(nodesize = 20, min_leaf_size = 10))
	for (f in names(first)){
		hats = if (f == "grf") list(y = g$Y.hat, w = g$W.hat) else list(y = first[[f]](d$y), w = first[[f]](d$treatment))
		rows[[length(rows) + 1]] = data.frame(data = name, n = n, repetition = rep, method = paste(f, "propensity"), rmse = min(hats$w), bad = 0, seconds = max(hats$w)) # the range of the propensities
		for (s in names(settings)){
			seconds = system.time(tau <- do.call(effects, c(list(d, hats$y, hats$w, seed = rep), settings[[s]])))[["elapsed"]]
			for (k in names(tau)) add(paste(f, s, k), tau[[k]], seconds)
		}
	}
	do.call(rbind, rows)
}
invisible(utils::capture.output(set_YARF_num_cores(1)))
jobs = expand.grid(name = chosen, n = sizes, rep = seq_len(reps), stringsAsFactors = FALSE)
out = arg("out", "prototype.csv")
parts = paste0(out, ".parts") # each job is kept, so that a run that was stopped can go on
dir.create(parts, showWarnings = FALSE)
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) with(jobs[i, ], {
	file = file.path(parts, paste0(name, "-", n, "-", rep, ".rds"))
	if (!file.exists(file)) saveRDS(one(name, n, rep), file)
	readRDS(file)
}), mc.cores = cores, mc.preschedule = FALSE)
failed = !vapply(results, is.data.frame, NA)
if (any(failed)) stop(results[[which(failed)[1]]])
results = do.call(rbind, results)
of_propensity = grepl("propensity", results$method)
propensities = results[of_propensity, ]
results = results[!of_propensity, ]
cat("The lowest and highest propensity of any repetition:\n")
print(cbind(aggregate(cbind(lowest = rmse) ~ method + data + n, propensities, min), highest = aggregate(seconds ~ method + data + n, propensities, max)$seconds), digits = 2)
utils::write.csv(results, out, row.names = FALSE)
of_grf = results[results$method == "grf", ]
results$percent = 100 * log(results$rmse / of_grf$rmse[match(with(results, paste(data, n, repetition)), with(of_grf, paste(data, n, repetition)))])
cat("RMSE of grf:\n")
print(round(tapply(of_grf$rmse, list(of_grf$data, of_grf$n), mean), 3))
cat("100 log(RMSE / that of grf), means:\n")
print(round(tapply(results$percent, list(results$method, paste(results$data, results$n)), mean), 1))
cat("standard errors:\n")
print(round(tapply(results$percent, list(results$method, paste(results$data, results$n)), function(x) sd(x) / sqrt(length(x))), 1))
cat("seconds:\n")
print(round(tapply(results$seconds, list(results$method, results$n), mean), 1))
print(sum(results$bad))
