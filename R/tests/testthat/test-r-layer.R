source(test_path("fixtures", "r_layer_results.R"), local = TRUE)

test_that("results around the trees are those of commit 2ae9c1f, when they were computed in R", {
	expected = readRDS(test_path("fixtures", "r_layer.rds"))
	#a correction: this median counted rows that are never out of bag as rows without a cost
	custom = expected$oob_custom
	expected$oob_custom$y_oob_median_cost = median(custom$y_oob_costs[!is.na(custom$y_oob)])
	#a correction: the pseudo R^2 compared the errors of the rows with a prediction with the total sum of squares of all rows
	for (part in names(expected$oob)){
		old = expected$oob[[part]]
		if (is.null(old$pseudo_rsq_oob)) next
		known = !is.na(old$y_oob)
		y = (old$residuals + old$y_oob)[known]
		expected$oob[[part]]$pseudo_rsq_oob = 1 - old$L2_err_oob / sum((y - mean(y))^2)
	}
	#the source now names the version of YARF.h, and includes Rcpp.h only after the hooks
	comparable = function(source){
		lines = strsplit(source, "\n", fixed = TRUE)[[1]]
		lines = lines[cumsum(grepl("^// \\[\\[Rcpp::export", lines)) == 0 & !grepl("^// \\[\\[Rcpp::", lines)] #R wrote these then; now the engine makes the pointers
		lines = lines[!grepl("^// YARF.h ", lines) & lines != "#include <Rcpp.h>" & !grepl("^using yarf::Candidate;", lines)]
		#custom functions that were added since then: their code, their adapter and their pointer. All else must be the same text.
		for (hook in setdiff(names(YARF:::custom_function_specs()), hooks_then)){
			begin = which(lines == paste0("namespace yarf_", hook, " {"))
			if (length(begin) == 1) lines = lines[-(begin : (begin - 1 + grep("^namespace yarf_|^#line 1 \"YARF\"", lines[-(1 : begin)])[1]))]
			lines = without_adapter(lines, hook)
			lines = lines[!grepl(paste0("pointers[\"", hook, "\"]"), lines, fixed = TRUE)]
		}
		#functions that may have several signatures now, and so have other adapters
		for (hook in c("node_assign", "aggregation", "oob_cost")) lines = without_adapter(lines, hook)
		lines
	}
	without_adapter = function(lines, hook){
		begin = grep(paste0("^static void yarf_hook_", hook, "\\("), lines)
		if (length(begin) == 0) lines else lines[-(begin : (begin - 1 + match("}", lines[begin : length(lines)])))]
	}
	hooks_then = c("mtry", "split_vals", "make_node_to_leaf", "cost_single_node", "cost_both_children", "node_assign", "after_node_birth", "aggregation",
		"oob_cost", "prune_if", "prox_single_node", "print_at_split_node", "print_at_leaf")
	for (name in c("source_all", "source_one")) expected[[name]] = comparable(expected[[name]])
	#models leave out levels without observations, which the function that prepared the data then did not do by itself
	for (name in c("matrix", "matrix_na")){
		expected[[name]]$data = expected[[name]]$data[, colnames(expected[[name]]$data) != "fac_unused"]
		expected[[name]]$factor_lengths[1] = 3L
	}
	expected$impute_X$fac = factor(expected$impute_X$fac)
	now = r_layer_results(with_compiler = has_compiler() && identical(Sys.getenv("NOT_CRAN"), "true"))
	#what comes before the first include is newer: the same numbers whatever the flags of the compiler
	for (name in c("source_all", "source_one")) now[[name]] = comparable(sub("(?s)#if defined\\(__clang__\\).*?(?=#include <YARF.h>)", "", now[[name]], perl = TRUE))
	#means and sums, which R computed then: their last digits depend on whether the processor has long doubles, as Apple's do not
	up_to_rounding = c("auc", "impute", "impute_X", "oob", "oob_custom")
	for (name in names(now)){
		if (name %in% up_to_rounding){
			expect_equal(now[[name]], expected[[name]], tolerance = 1e-12, info = name)
		} else {
			expect_identical(now[[name]], expected[[name]], info = name)
		}
	}
	expect_setequal(setdiff(names(expected), names(now)), if (is.null(now$oob_custom)) "oob_custom" else character())
})
