# Refresh all data: Rscript run_all.R (from the project root)
c("R/czso.R", "R/eurostat.R", "R/world.R", "R/uzis.R", "R/mmr.R", "R/monitor.R", "R/mf.R", "R/deloitte.R") |>
  purrr::walk(source)
