.onLoad = function(libname, pkgname) {
	assign("YARF_globals", new.env(), envir = parent.env(environment()))
	assign("YARF_NUM_CORES", 1, YARF_globals) #default for users
}

.onAttach = function(libname, pkgname){
  #as a default, assign all cores save 1 or tell the user it cannot be detected
  num_cores = as.numeric(Sys.getenv('NUMBER_OF_PROCESSORS'))
  if (!is.na(num_cores)){
	  num_cores = max(num_cores - 1, 1)
	  assign("YARF_NUM_CORES", num_cores, YARF_globals) #not by set_YARF_num_cores(), whose message cannot be suppressed
	  num_cores_message = paste0("Parallelization is by default and YARF uses all available CPU cores save one: ", num_cores, ".\nYou can change this via \"set_YARF_num_cores()\".\n")
  }
  if (is.na(num_cores)){
	  num_cores_message = "YARF was unable to detect the number of CPU cores.\nYou can specify the number of cores available via \"set_YARF_num_cores()\" if you want parallelization.\n"
  } 
  
  packageStartupMessage(
	paste("Welcome to YARF v", packageVersion("YARF"), 
			"!\n",
			num_cores_message,
			sep = "")
  )
}
