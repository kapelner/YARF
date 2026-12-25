#Writes r_layer.rds: Rscript make_r_layer.R, in this directory. It was made with commit 2ae9c1f, when all of this was still in R.
#Make it again only for a change of results that NEWS describes.
suppressMessages(library(YARF))
source("r_layer_results.R")
saveRDS(r_layer_results(with_compiler = TRUE), "r_layer.rds", version = 2)
