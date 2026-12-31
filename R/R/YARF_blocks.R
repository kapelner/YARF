##private: checks the arguments for observations in the order of time
check_blocks = function(blocks, circular_blocks, oob_gap, times, n){
	assertCount(blocks, positive = TRUE, null.ok = TRUE)
	assertFlag(circular_blocks)
	assertCount(oob_gap)
	if (circular_blocks && is.null(blocks)){
		stop("'circular_blocks' has no effect without 'blocks'.", call. = FALSE)
	}
	if (max(1, blocks) + oob_gap >= n && (!is.null(blocks) || oob_gap > 0)){
		stop("With 'blocks' of ", max(1, blocks), " and an 'oob_gap' of ", oob_gap, ", none of the ", n, " observations could be out of bag. They must be less than ", n, " together.", call. = FALSE)
	}
	if (is.null(times)){
		return(invisible())
	}
	if (is.null(blocks) && oob_gap == 0){
		stop("'times' only checks the order of the observations for 'blocks' and 'oob_gap', so it has no effect without them.", call. = FALSE)
	}
	if (inherits(times, "POSIXlt")){
		times = as.POSIXct(times)
	}
	if (!(is.numeric(times) || inherits(times, c("Date", "POSIXct", "difftime"))) || length(times) != n || anyNA(times)){
		stop("'times' must be numbers, dates or times, one for each of the ", n, " observations, none of them missing.", call. = FALSE)
	}
	steps = diff(as.numeric(times))
	if (any(steps < 0)){
		stop("The observations are not in the order of 'times', as 'blocks' and 'oob_gap' need. Sort them: o = order(times); YARF(X[o, ], y[o], times = times[o], ...).", call. = FALSE)
	}
	if (any(steps == 0)){
		stop("Some 'times' are the same, as if there were several series. 'blocks' and 'oob_gap' are for one. For several, use 'clusters' made of blocks of each: see the section on time series in ?YARF.", call. = FALSE)
	}
}

##private: stops if there are blocks and another way to draw samples. given: a list of the arguments for these, NULL if not used
check_ways_with_blocks = function(blocks, given){
	given = names(Filter(Negate(is.null), given))
	if (is.null(blocks) || length(given) == 0){
		return(invisible())
	}
	why = switch(given[1],
		bootstrap_indices = "'bootstrap_indices' gives the samples. 'oob_gap' alone can be used with them.",
		honest = "the two halves of the sample of an honest tree would have neighbors in time. Use 'clusters' made of blocks: whole blocks are then in one half.",
		replace = "blocks are drawn with replacement, and even different ones can have observations in common. For samples in which none comes twice, use 'clusters' made of blocks.",
		poisson_bootstrap = "a Poisson bootstrap draws each observation independently of the others.",
		strata = , sample_sizes = "blocks can have observations of several strata. For several series, use 'clusters' made of blocks of each.",
		clusters = "'clusters' says already which observations are drawn together. 'oob_gap' alone can be used with them."
	)
	stop("'blocks' cannot be used together with '", if (given[1] == "honest") "honest = TRUE" else if (given[1] == "replace") "replace = FALSE" else given[1], "': ", why, " See the section on time series in ?YARF.", call. = FALSE)
}

##private: the blocks of a model for the engine. Models of older versions have none
blocks_of = function(yarf_mod) list(length = as.integer(or_zero(yarf_mod[["blocks"]])), circular = isTRUE(yarf_mod[["circular_blocks"]]), gap = as.integer(or_zero(yarf_mod[["oob_gap"]])))

##private: the group (1, 2, ...) of each observation that must stay together when the data are divided at random: clusters or pieces of the series. integer() if there are none
dependent_groups = function(yarf_mod) cpp_dependent_groups(yarf_mod[["n"]], as.integer(yarf_mod[["clusters"]]), blocks_of(yarf_mod))

##private: which of the arguments for the order of time are used in this list of arguments
time_arguments = function(arguments){
	given = arguments[names(arguments) %in% c("blocks", "circular_blocks", "oob_gap", "times")]
	unique(names(Filter(function(x) !is.null(x) && !identical(x, FALSE) && !(is.numeric(x) && identical(as.numeric(x), 0)), given)))
}

##private: stops for what builds forests on a part of the observations
stop_if_in_time = function(yarf_mod, what){
	blocks = blocks_of(yarf_mod)
	if (blocks$length > 0 || blocks$gap > 0){
		stop(what, " need forests on parts of the observations, but 'blocks' and 'oob_gap' are for observations that follow each other. Use a model with 'clusters' made of blocks and without 'oob_gap': see the section on time series in ?YARF.", call. = FALSE)
	}
}
