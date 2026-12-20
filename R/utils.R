# write_chart() comes from the charta package (lib/charta/r, a git submodule; docs in lib/charta/README.md).
# Install or update it with remotes::install_local("lib/charta/r") after git submodule update.
library(tidyverse)
library(jsonlite)
library(charta)

# Czech names of countries by ISO code (from Unicode CLDR, a few adjusted): the comparison charts hold every country the
# source has, and options$select_default sets the ones shown at first (the reader adds others in the "Výběr" menu)
zeme_cs <- read_csv("./R/zeme.csv", na = "", show_col_types = FALSE) # na = "": "NA" is Namibia
nazvy_iso2 <- deframe(select(zeme_cs, iso2, nazev))
nazvy_iso3 <- deframe(select(zeme_cs, iso3, nazev))
