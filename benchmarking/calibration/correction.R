#Does YARF_calibrate() help? The log score and the Brier score on 5,000 new observations, the mean over 20 data sets: before the correction, with a logistic and with a monotone curve.
#In brackets the differences from the first and their standard errors, and behind the line the scores that the models tell out of bag.
#Rscript benchmarking/calibration/correction.R
library(YARF)
set_YARF_num_cores(4)
score = function(p, y){
	actual = cbind(seq_along(y), as.integer(y))
	c(log = mean(-log(pmax(p[actual], 2^-52))), brier = mean(rowSums((p - outer(as.integer(y), 1 : ncol(p), "=="))^2)))
}
normal = function(n, p) as.data.frame(matrix(rnorm(n * p), n))
simulations = list(
	friedman = function(n){
		X = as.data.frame(matrix(runif(n * 10), n))
		s = 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
		list(X = X, y = factor(runif(n) < plogis((s - 14) / 1.5)))
	},
	rare = function(n){
		X = normal(n, 10)
		list(X = X, y = factor(runif(n) < plogis(-3 + 1.5 * X[, 1] - X[, 2])))
	},
	noise = function(n){
		X = normal(n, 20)
		list(X = X, y = factor(runif(n) < plogis(0.5 * X[, 1])))
	},
	clear = function(n){
		X = normal(n, 5)
		list(X = X, y = factor(X[, 1] + X[, 2] > rnorm(n, sd = 0.1)))
	},
	three = function(n){
		X = normal(n, 10)
		scores = cbind(2 * X[, 1], 2 * X[, 2], 1 - X[, 3]^2)
		list(X = X, y = factor(max.col(scores - log(-log(matrix(runif(n * 3), n))))))
	}
)
num_repeats = 20
for (name in names(simulations)) for (n in c(300, 2000)){
	new = out_of_bag = array(0, c(num_repeats, 3, 2))
	for (r in 1 : num_repeats){
		set.seed(r)
		train = simulations[[name]](n)
		test = simulations[[name]](5000)
		while (nlevels(train$y) < nlevels(test$y)) train = simulations[[name]](n)
		plain = YARF(train$X, train$y, num_trees = 300, seed = r, verbose = FALSE, calculate_oob_error = FALSE)
		logistic = suppressWarnings(YARF_calibrate(plain))
		isotonic = suppressWarnings(YARF_calibrate(plain, "isotonic"))
		models = list(plain, logistic, isotonic)
		for (m in 1 : 3) new[r, m, ] = score(predict(models[[m]], test$X, type = "prob"), test$y)
		out_of_bag[r, 1, ] = unlist(logistic$calibration$scores["before", ])
		out_of_bag[r, 2, ] = unlist(logistic$calibration$scores["after", ])
		out_of_bag[r, 3, ] = unlist(isotonic$calibration$scores["after", ])
	}
	means = function(scores) paste(sprintf("%.4f", colMeans(scores)), collapse = " ")
	difference = function(scores, m) sprintf("%+.4f(%.4f)", mean(scores[, m] - scores[, 1]), sd(scores[, m] - scores[, 1]) / sqrt(num_repeats))
	cat(sprintf("%-9s n=%4d log: %s [logi %s] brier: %s [logi %s iso %s] | oob log %s brier %s\n", name, n, means(new[, , 1]), difference(new[, , 1], 2), means(new[, , 2]),
		difference(new[, , 2], 2), difference(new[, , 2], 3), means(out_of_bag[, , 1]), means(out_of_bag[, , 2])))
}

#friedman  n= 300 log: 0.4599 0.4404 0.6122 [logi -0.0195(0.0016)] brier: 0.2958 0.2846 0.2922 [logi -0.0112(0.0011) iso -0.0036(0.0015)] | oob log 0.4511 0.4322 0.6709 brier 0.2884 0.2781 0.2851
#friedman  n=2000 log: 0.4054 0.3936 0.4183 [logi -0.0118(0.0008)] brier: 0.2564 0.2502 0.2512 [logi -0.0062(0.0005) iso -0.0051(0.0004)] | oob log 0.4060 0.3965 0.4298 brier 0.2572 0.2523 0.2531
#rare      n= 300 log: 0.3127 0.3006 0.4188 [logi -0.0122(0.0073)] brier: 0.1724 0.1732 0.1767 [logi +0.0009(0.0013) iso +0.0043(0.0010)] | oob log 0.3190 0.3135 0.5137 brier 0.1800 0.1830 0.1883
#rare      n=2000 log: 0.2859 0.2829 0.2881 [logi -0.0030(0.0017)] brier: 0.1631 0.1639 0.1639 [logi +0.0008(0.0003) iso +0.0008(0.0002)] | oob log 0.3188 0.2885 0.3049 brier 0.1662 0.1675 0.1678
#noise     n= 300 log: 0.6928 0.6911 0.7840 [logi -0.0017(0.0011)] brier: 0.4989 0.4977 0.5027 [logi -0.0012(0.0010) iso +0.0038(0.0013)] | oob log 0.6887 0.6858 0.8241 brier 0.4950 0.4926 0.5003
#noise     n=2000 log: 0.6781 0.6774 0.6857 [logi -0.0007(0.0002)] brier: 0.4849 0.4844 0.4855 [logi -0.0005(0.0002) iso +0.0006(0.0003)] | oob log 0.6793 0.6784 0.7052 brier 0.4859 0.4853 0.4877
#clear     n= 300 log: 0.1858 0.1333 0.3110 [logi -0.0525(0.0033)] brier: 0.0965 0.0787 0.0834 [logi -0.0178(0.0016) iso -0.0131(0.0020)] | oob log 0.1852 0.1365 0.3347 brier 0.0964 0.0803 0.0850
#clear     n=2000 log: 0.0981 0.0769 0.0967 [logi -0.0212(0.0009)] brier: 0.0488 0.0433 0.0432 [logi -0.0054(0.0004) iso -0.0056(0.0003)] | oob log 0.1002 0.0823 0.1127 brier 0.0509 0.0470 0.0475
#three     n= 300 log: 0.7922 0.7894 0.9868 [logi -0.0029(0.0011)] brier: 0.4620 0.4588 0.4647 [logi -0.0032(0.0006) iso +0.0027(0.0014)] | oob log 0.8030 0.7971 1.1475 brier 0.4629 0.4639 0.4718
#three     n=2000 log: 0.7351 0.7363 0.7505 [logi +0.0012(0.0007)] brier: 0.4272 0.4265 0.4269 [logi -0.0007(0.0003) iso -0.0003(0.0003)] | oob log 0.7439 0.7406 0.7927 brier 0.4290 0.4289 0.4293
