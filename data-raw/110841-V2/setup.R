####################################
# global libraries used everywhere #
####################################
mran.date <- "2019-09-01"
options(repos = paste0("https://cran.microsoft.com/snapshot/", mran.date, "/"))
local.lib <- here::here("lib")
.libPaths(c(local.lib, .libPaths()))
pkgTest <- function(x) {
  if (!require(x, character.only = TRUE)) {
    install.packages(x, lib = local.lib, dep = TRUE)
    if (!require(x, character.only = TRUE)) stop("Package not found")
  }
  return("OK")
}

global.libraries <- c(
  "Rfast",
  "igraph",
  "R.matlab",
  "expm",
  "readstata13",
  "movMF",
  "edfun",
  "MASS"
)
results <- sapply(as.list(global.libraries), pkgTest)
sessionInfo()
