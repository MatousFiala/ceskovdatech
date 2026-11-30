# Deloitte Property Index 2026 (15. vydání, říjen 2026; údaje za rok 2025) -> data/deloitte_property_index.csv
# Údaje opsané ručně z PDF (grafy na tištěných stranách 22–25, 33 a 36–37), protože Deloitte data v jiném formátu nezveřejňuje:
# https://www.deloitte.com/content/dam/assets-zone2/at/de/docs/studien/2026/deloitte-property-index-2026.pdf
#   cena:  průměrná nabídková cena nového bytu, €/m² ("Average Bid Price of a New Dwelling in Selected Cities")
#   mzdy:  počet průměrných hrubých ročních mezd na nový byt 70 m² ("Equivalent of Gross Annual Salaries")
#   najem: průměrné měsíční nájemné, €/m² ("Average Monthly Rent per sqm in EUR")
# Všechna česká města z indexu a deset srovnávacích: sousedé, velké metropole a krajní hodnoty (nejdražší
# nájmy v Dublinu a Amsterdamu, nejdostupnější vlastní bydlení v Turíně). Vídeň v indexu nemá počet mezd.
# eu_hlavni: hlavní města EU se všemi třemi údaji (průměr hlavních měst EU); vyber: město zobrazené v grafu.
library(tidyverse)

dir.create("data", showWarnings = FALSE)

tribble(
  ~mesto,       ~zeme,        ~cena,  ~mzdy, ~najem, ~eu_hlavni, ~vyber,
  "Praha",      "Česko",       7352,  16.88,  19.2,  TRUE,  TRUE,
  "Brno",       "Česko",       6238,  15.00,  15.5,  FALSE, TRUE,
  "Ostrava",    "Česko",       4619,  14.08,   9.5,  FALSE, TRUE,
  "Bratislava", "Slovensko",   4582,  13.71,  17.3,  TRUE,  TRUE,
  "Varšava",    "Polsko",      4087,   9.38,  18.4,  TRUE,  TRUE,
  "Budapešť",   "Maďarsko",    4291,  11.70,  14.1,  TRUE,  TRUE,
  "Berlín",     "Německo",     7500,   9.81,  18.9,  TRUE,  TRUE,
  "Mnichov",    "Německo",    11200,  11.67,  24.3,  FALSE, TRUE,
  "Amsterdam",  "Nizozemsko",  8650,  14.77,  28.7,  TRUE,  TRUE, # cena: všechny byty (nové i starší), transakční
  "Dublin",     "Irsko",       6315,  14.60,  30.8,  TRUE,  TRUE,
  "Kodaň",      "Dánsko",      7001,   9.49,  25.5,  TRUE,  TRUE,
  "Atény",      "Řecko",       4364,  16.02,  13.5,  TRUE,  TRUE,
  "Turín",      "Itálie",      2262,   4.73,   9.4,  FALSE, TRUE,
  # další hlavní města EU, která mají v indexu cenu, počet mezd i nájemné (jen do průměru hlavních měst EU)
  "Řím",        "Itálie",      3872,   7.92,  19.0,  TRUE,  FALSE,
  "Záhřeb",     "Chorvatsko",  3172,   7.53,  15.0,  TRUE,  FALSE,
  "Lucemburk",  "Lucembursko", 10567,  6.36,  45.4,  TRUE,  FALSE  # cena z textu na tištěné straně 25
) |>
  mutate(vydani = 2026, rok = 2025, .before = 1) |>
  write_csv("data/deloitte_property_index.csv")

# Průměrný kurz CZK/EUR v roce údajů (ČNB, průměr denních kurzů), pro přepočet nájemného na Kč
rok_kurzu <- 2025
read_delim(str_glue("https://www.cnb.cz/cs/financni-trhy/devizovy-trh/kurzy-devizoveho-trhu/kurzy-devizoveho-trhu/rok.txt?rok={rok_kurzu}"),
           delim = "|", locale = locale(decimal_mark = ","), col_types = cols(.default = "c")) |>
  transmute(datum = dmy(Datum), eur = parse_number(`1 EUR`, locale = locale(decimal_mark = ","))) |>
  summarise(rok = rok_kurzu, czk_eur = mean(eur), dnu = n()) |>
  write_csv("data/cnb_kurz_eur.csv")
