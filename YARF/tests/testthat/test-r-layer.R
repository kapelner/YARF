source(test_path("fixtures", "r_layer_results.R"), local = TRUE)

test_that("results around the trees are those of commit 2ae9c1f, when they were computed in R", {
	expected = readRDS(test_path("fixtures", "r_layer.rds"))
	now = r_layer_results(with_compiler = has_compiler() && identical(Sys.getenv("NOT_CRAN"), "true"))
	for (name in names(now)){
		if (name == "auc"){
			expect_equal(now$auc, expected$auc, tolerance = 1e-12)
		} else {
			expect_identical(now[[name]], expected[[name]], info = name)
		}
	}
	expect_setequal(setdiff(names(expected), names(now)), if (is.null(now$oob_custom)) "oob_custom" else character())
})
