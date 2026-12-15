# *********************************************************
# Pre-compile and render vignettes
#
# * Tip: source helper routines first
#
# *********************************************************

source("./vignettes/src/helpers.R")

.precompile_vignette("storr-tiledb", render = TRUE)
.precompile_vignette("api", render = TRUE)
.precompile_vignette("data-model", render = TRUE)
.precompile_vignette("time-travel", render = TRUE)
.precompile_vignette("faq", render = TRUE)
.precompile_vignette("custom_schemas", render = TRUE)

# Pre-compile all vignettes
.precompile_all(render = TRUE)

# *********************************************************

# Build pkgdown articles (optional)
pkgdown::build_articles(lazy = TRUE)
