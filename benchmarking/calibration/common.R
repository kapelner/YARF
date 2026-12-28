# What the scripts of this folder share: arguments, repetitions on several processes, and tables

args = commandArgs(trailingOnly = TRUE)
option = function(name, default){
	at = match(paste0("--", name), args)
	if (is.na(at)) return(default)
	value = args[at + 1]
	args <<- args[-c(at, at + 1)]
	value
}

# Calls fit_once(name, rep) for all names and the repetitions of this shard, and writes each table of its result to <out>-<name of the table>.csv
run_study = function(fit_once, all_names, default_reps){
	reps = as.integer(option("reps", default_reps))
	cores = as.integer(option("cores", 4))
	out = option("out", "fits")
	chosen = option("data", NA)
	chosen = if (is.na(chosen)) all_names else strsplit(chosen, ";", fixed = TRUE)[[1]]
	stopifnot(chosen %in% all_names)
	shard = as.integer(strsplit(option("shard", "1/1"), "/", fixed = TRUE)[[1]]) #of the repetitions
	invisible(utils::capture.output(set_YARF_num_cores(1)))
	jobs = expand.grid(name = chosen, rep = Filter(function(rep) rep %% shard[2] == shard[1] %% shard[2], seq_len(reps)), stringsAsFactors = FALSE)
	results = parallel::mclapply(seq_len(nrow(jobs)), function(i) fit_once(jobs$name[i], jobs$rep[i]), mc.cores = cores, mc.preschedule = FALSE)
	failed = !vapply(results, is.list, logical(1)) #an error, or a process that was killed
	if (any(failed)){
		stop(sum(failed), " of ", length(failed), " repetitions failed, first ", jobs$name[which(failed)[1]], ": ", results[[which(failed)[1]]])
	}
	for (table in names(results[[1]])){
		utils::write.csv(do.call(rbind, lapply(results, `[[`, table)), paste0(out, "-", table, ".csv"), row.names = FALSE)
	}
}

# the mean and its interval; `level` is that of a two-sided interval
interval = function(x, level = 0.95){
	half = if (length(x) > 1) stats::qt((1 + level) / 2, length(x) - 1) * stats::sd(x) / sqrt(length(x)) else Inf
	c(mean = mean(x), low = mean(x) - half, high = mean(x) + half)
}

# a table in Markdown
table_of = function(header, rows) c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", strrep("---|", length(header))), paste0("| ", apply(rows, 1, paste, collapse = " | "), " |"))
