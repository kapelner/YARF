source(test_path("fixtures", "r_layer_results.R"), local = TRUE)

test_that("results around the trees are those of commit 2ae9c1f, when they were computed in R", {
	expected = readRDS(test_path("fixtures", "r_layer.rds"))
	#a correction: this median counted rows that are never out of bag as rows without a cost
	custom = expected$oob_custom
	expected$oob_custom$y_oob_median_cost = median(custom$y_oob_costs[!is.na(custom$y_oob)])
	#the source now names the version of YARF.h, and includes Rcpp.h only after the hooks
	comparable = function(source){
		lines = strsplit(source, "\n", fixed = TRUE)[[1]]
		lines[!grepl("^// YARF.h ", lines) & lines != "#include <Rcpp.h>"]
	}
	for (name in c("source_all", "source_one")) expected[[name]] = comparable(expected[[name]])
	now = r_layer_results(with_compiler = has_compiler() && identical(Sys.getenv("NOT_CRAN"), "true"))
	for (name in c("source_all", "source_one")) now[[name]] = comparable(now[[name]])
	for (name in names(now)){
		if (name == "auc"){
			expect_equal(now$auc, expected$auc, tolerance = 1e-12)
		} else {
			expect_identical(now[[name]], expected[[name]], info = name)
		}
	}
	expect_setequal(setdiff(names(expected), names(now)), if (is.null(now$oob_custom)) "oob_custom" else character())
})
