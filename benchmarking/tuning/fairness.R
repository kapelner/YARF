# Which out-of-bag error compares forests with samples of different sizes fairly? For the forests of 500 trees with sample fractions from 0.2 to 2, on the simulated data of simulations.R:
#   truth   the error on 20,000 new observations
#   equal   the out-of-bag error with equally many trees
#   fair    the out-of-bag error with as many trees as make the out-of-bag forests equally large, the rule of YARF_tune()
#   ratio   for regressions: the estimate for infinitely many trees, from the products of the residuals of different out-of-bag trees
#
#   Rscript fairness.R --reps 20 --cores 8 --out fairness.csv
suppressPackageStartupMessages(library(YARF))
args = commandArgs(trailingOnly = TRUE)
arg = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) default else args[at + 1]
}
here = dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
source(file.path(here, "simulations.R"))
invisible(utils::capture.output(set_YARF_num_cores(1)))
fractions = c(0.2, 0.3, 0.5, 0.7, 1, 1.5, 2)
NUM_TREES = 500

most_votes = function(votes) names(which.max(table(votes))) #of equally many, the first
one = function(name, rep){
	set.seed(1000 * rep + match(name, names(others)))
	train = others[[name]](300)
	test = others[[name]](20000)
	regression = is.numeric(train$y)
	y = as.numeric(train$y)
	do.call(rbind, lapply(fractions, function(fraction){
		mod = YARF(train$X, train$y, num_trees = NUM_TREES, n_max_per_tree = round(fraction * 300), seed = rep, verbose = FALSE)
		y_hat = predict(mod, test$X)
		oob = YARF_predict_all_trees(mod, train$X) #n x trees
		for (t in seq_len(NUM_TREES)) oob[unique(mod$bootstrap_indices[[t]]), t] = NA
		if (!regression) oob[] = match(oob, levels(train$y))
		error = function(trees){ #out of bag, of the first trees
			mean(vapply(seq_along(y), function(i){
				votes = oob[i, seq_len(trees)]
				votes = votes[!is.na(votes)]
				if (length(votes) == 0) return(NA_real_)
				if (regression) return((mean(votes) - y[i])^2)
				counts = tabulate(as.integer(votes), nlevels(train$y))
				as.numeric(counts[y[i]] < max(counts)) + (counts[y[i]] == max(counts)) * (1 - 1 / sum(counts == max(counts))) #ties: in expectation
			}, 1), na.rm = TRUE)
		}
		products = function(trees){
			r = matrix(as.numeric(oob[, seq_len(trees)]), length(y)) - y
			k = rowSums(!is.na(r))
			mean(((rowSums(r, na.rm = TRUE)^2 - rowSums(r^2, na.rm = TRUE)) / (k * (k - 1)))[k > 1])
		}
		do.call(rbind, lapply(c(25, 50, 100, 183), function(trees) data.frame(data = name, rep = rep, fraction = fraction, trees = trees,
			truth = if (regression) mean((y_hat - test$y)^2) else mean(y_hat != test$y), equal = error(trees), fair = error(min(NUM_TREES, max(1, round(trees * exp(fraction - 1))))),
			ratio = if (regression) products(trees) else NA)))
	}))
}
jobs = expand.grid(name = names(others), rep = seq_len(as.integer(arg("reps", 20))), stringsAsFactors = FALSE)
results = parallel::mclapply(seq_len(nrow(jobs)), function(i) one(jobs$name[i], jobs$rep[i]), mc.cores = as.integer(arg("cores", 8)), mc.preschedule = FALSE)
failed = !vapply(results, is.data.frame, logical(1))
if (any(failed)) stop(results[[which(failed)[1]]])
results = do.call(rbind, results)
utils::write.csv(results, arg("out", "fairness.csv"), row.names = FALSE)

#The bias of a rule: how the error of a fraction, relative to that of fraction 1, differs from the truth (%). Regret: how much higher the true error of its choice is than the lowest (%).
summary_of = function(rows, rule){
	by = split(rows, paste(rows$data, rows$rep))
	bias = vapply(by, function(d) 100 * (log(d[[rule]] / d[[rule]][d$fraction == 1]) - log(d$truth / d$truth[d$fraction == 1])), numeric(length(fractions)))
	regret = vapply(by, function(d) 100 * (d$truth[which.min(d[[rule]])] / min(d$truth) - 1), 1)
	at = rowMeans(bias)
	names(at) = paste0("bias_", fractions)
	c(round(at, 1), regret = round(mean(regret), 2), chosen = round(mean(vapply(by, function(d) d$fraction[which.min(d[[rule]])], 1)), 2),
		best = round(mean(vapply(by, function(d) d$fraction[which.min(d$truth)], 1)), 2))
}
regression = !is.na(results$ratio)
for (kind in c("regression", "classification")) for (trees in c(25, 50, 100, 183)) for (rule in if (kind == "regression") c("equal", "fair", "ratio") else c("equal", "fair")){
	cat(sprintf("%-15s %4d %-6s", kind, trees, rule), paste(names(s <- summary_of(results[regression == (kind == "regression") & results$trees == trees, ], rule)), s, sep = " ", collapse = "  "), "\n")
}
