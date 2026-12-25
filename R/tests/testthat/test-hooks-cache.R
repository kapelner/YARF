constant_leaf = function(value) list(node_assign = sprintf("double assignYhatToNode(Node& node) { return %s; }", value))
messages_of = function(expr) paste(capture.output(invisible(expr), type = "message"), collapse = "\n")
forget_session = function() YARF:::cpp_forget_custom_functions()
key = function(scripts, shared = "", depends = YARF:::custom_functions_depends()) YARF:::cpp_custom_functions_key(names(scripts), as.character(scripts), shared,
	depends, system.file("include", package = "YARF"))
new_cache = function(env = parent.frame()){
	dir = tempfile("yarf-cache")
	old = options(YARF.cache.dir = dir)
	forget_session()
	do.call(on.exit, list(bquote({options(.(old)); unlink(.(dir), recursive = TRUE)}), add = TRUE), envir = env)
	dir
}
files_in = function(dir) list.files(dir, pattern = paste0("^[0-9a-f]{64}\\", .Platform$dynlib.ext, "$"))

test_that("the key of compiled functions depends on their code", {
	expect_match(key(constant_leaf(1)), "^[0-9a-f]{64}$")
	expect_identical(key(constant_leaf(1)), key(constant_leaf(1)))
	expect_false(key(constant_leaf(1)) == key(constant_leaf(2)))
	expect_false(key(constant_leaf(1)) == key(constant_leaf(1), "double shared() { return 1; }"))
	expect_false(key(constant_leaf(1)) == key(constant_leaf(1), depends = "another compiler"))
})

test_that("custom functions are compiled once, also for other sessions", {
	skip_if_no_compiler()
	dir = new_cache()
	compile = function(value) YARF:::compile_custom_functions(constant_leaf(value))
	expect_match(messages_of(compile(3)), "compiling node_assign_script.*compiled in [0-9]+\\.[0-9]s")
	expect_length(files_in(dir), 1)
	expect_identical(list.files(dir), files_in(dir)) #nothing else is left there
	expect_silent(compile(3))
	forget_session() #as in a new session
	expect_silent(compile(3))
	mod = quiet(fit(X_reg, y_reg, num_trees = 2, node_assign_script = constant_leaf(3)[[1]]))
	expect_equal(unique(as.numeric(predict(mod, X_reg))), 3)
	expect_match(messages_of(compile(4)), "compiled in")
	expect_length(files_in(dir), 2)
	other = system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(paste0(
		".libPaths(", paste(deparse(.libPaths()), collapse = ""), "); options(YARF.cache.dir = ", deparse(dir), ");",
		"p = YARF:::compile_custom_functions(list(node_assign = ", deparse(constant_leaf(3)[[1]]), ")); cat(typeof(p))"))),
		stdout = TRUE, stderr = TRUE)
	expect_identical(other, "externalptr")
})

test_that("a damaged file is compiled again, and old ones are deleted", {
	skip_if_no_compiler()
	dir = new_cache()
	dir.create(dir)
	writeLines("damaged", file.path(dir, paste0(key(constant_leaf(5)), .Platform$dynlib.ext)))
	old = file.path(dir, paste0(strrep("0", 64), .Platform$dynlib.ext))
	mine = file.path(dir, "notes.txt")
	for (file in c(old, mine)){
		writeLines("old", file)
		Sys.setFileTime(file, Sys.time() - 400 * 24 * 3600)
	}
	expect_match(messages_of(YARF:::compile_custom_functions(constant_leaf(5))), "compiled in")
	expect_false(file.exists(old))
	expect_true(file.exists(mine))
	forget_session()
	expect_silent(YARF:::compile_custom_functions(constant_leaf(5)))
})

test_that("something turns while the compiler works", {
	skip_if_no_compiler()
	dir = new_cache()
	old = options(YARF.spinner = TRUE)
	on.exit(options(old), add = TRUE)
	shown = messages_of(pointers <- YARF:::compile_custom_functions(constant_leaf(6)))
	for (sign in c("/", "-", "\\", "|")) expect_match(shown, paste0("compiling node_assign_script ", sign), fixed = TRUE)
	expect_match(shown, "compiled in [0-9]+\\.[0-9]s")
	expect_type(pointers, "externalptr")
	expect_length(files_in(dir), 1)
	#errors of the compiler are shown, and nothing is kept
	shown = messages_of(expect_error(YARF:::compile_custom_functions(constant_leaf("no_such_name")), "node_assign_script could not be compiled"))
	expect_match(shown, "failed.*no_such_name")
	expect_length(files_in(dir), 1)
})

test_that("custom functions work without a directory to keep them", {
	skip_if_no_compiler()
	new_cache()
	file = tempfile()
	writeLines("", file)
	options(YARF.cache.dir = file.path(file, "sub")) #new_cache() sets it back
	expect_match(messages_of(pointers <- YARF:::compile_custom_functions(constant_leaf(7))), "compiled in .*not kept")
	expect_type(pointers, "externalptr")
})
