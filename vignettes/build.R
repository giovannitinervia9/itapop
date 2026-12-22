# Rebuilds vignettes/itapop.Rmd from itapop.Rmd.orig, with its results and figures.
# The vignette uses downloaded data, so it is computed here and not during R CMD
# build. To run from the package root, with the current version of itapop installed.
old <- setwd("vignettes")
knitr::knit("itapop.Rmd.orig", output = "itapop.Rmd", envir = new.env())
setwd(old)
