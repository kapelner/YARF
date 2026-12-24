.onLoad = function(libname, pkgname) {
	assign("YARF_globals", new.env(), envir = parent.env(environment()))
	assign("YARF_NUM_CORES", 1, YARF_globals) #default for users
	assign("MAX_TREES", 10000, YARF_globals)
	assign("COMPILED_FUNCTIONS", list(), YARF_globals) #custom functions of this session
}

.onAttach = function(libname, pkgname){
  #as a default, assign all cores save 1 or tell the user it cannot be detected
  num_cores = as.numeric(Sys.getenv('NUMBER_OF_PROCESSORS'))
  num_cores_message = "Parallelization is by default and YARF uses all available CPU cores save one.\nYou can change this via \"set_YARF_num_cores()\".\n"
  if (is.na(num_cores)){
	  num_cores_message = "YARF was unable to detect the number of CPU cores.\nYou can specify the number of cores available via \"set_YARF_num_cores()\" if you want parallelization.\n"
  } 
  
  packageStartupMessage(
	paste("Welcome to YARF v", packageVersion("YARF"), 
			"!\n",
			num_cores_message,
			sep = "")
  )
  if (!is.na(num_cores)){
	  set_YARF_num_cores(max(num_cores - 1, 1))
  }
  
}