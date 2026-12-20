# Deloitte Property Index 2026 (15. vydání, říjen 2026; údaje za rok 2025) -> data/deloitte_property_index.csv
# Údaje opsané ručně z PDF (grafy na tištěných stranách 22–25, 33 a 36–37), protože Deloitte data v jiném formátu nezveřejňuje:
# https://www.deloitte.com/content/dam/assets-zone2/at/de/docs/studien/2026/deloitte-property-index-2026.pdf
#   cena:  průměrná nabídková cena nového bytu, €/m² ("Average Bid Price of a New Dwelling in Selected Cities")
#   mzdy:  počet průměrných hrubých ročních mezd na nový byt 70 m² ("Equivalent of Gross Annual Salaries")
#   najem: průměrné měsíční nájemné, €/m² ("Average Monthly Rent per sqm in EUR")
# Všechna města, která mají v indexu všechny tři údaje (Vídeň nemá počet mezd, Londýn nájemné); která jsou v grafu vidět na
# začátku, určuje vychozi_mesta v 09_bydleni.R. eu_hlavni: hlavní města EU (průměr hlavních měst EU).
library(tidyverse)

dir.create("data", showWarnings = FALSE)

tribble(
  ~mesto,                 ~zeme,         ~cena,  ~mzdy, ~najem, ~eu_hlavni,
  "Praha",                 "Česko",        7352,  16.88,  19.2,  TRUE,
  "Brno",                  "Česko",        6238,  15.00,  15.5,  FALSE,
  "Ostrava",               "Česko",        4619,  14.08,   9.5,  FALSE,
  "Bratislava",            "Slovensko",    4582,  13.71,  17.3,  TRUE,
  "Varšava",               "Polsko",       4087,   9.38,  18.4,  TRUE,
  "Budapešť",              "Maďarsko",     4291,  11.70,  14.1,  TRUE,
  "Berlín",                "Německo",      7500,   9.81,  18.9,  TRUE,
  "Mnichov",               "Německo",     11200,  11.67,  24.3,  FALSE,
  "Amsterdam",             "Nizozemsko",   8650,  14.77,  28.7,  TRUE,  # cena: všechny byty (nové i starší), transakční; stejně Rotterdam, Haag a (nabídkové) Tirana, Drač a Vlora
  "Dublin",                "Irsko",        6315,  14.60,  30.8,  TRUE,
  "Kodaň",                 "Dánsko",       7001,   9.49,  25.5,  TRUE,
  "Atény",                 "Řecko",        4364,  16.02,  13.5,  TRUE,
  "Turín",                 "Itálie",       2262,   4.73,   9.4,  FALSE,
  "Řím",                   "Itálie",       3872,   7.92,  19.0,  TRUE,
  "Záhřeb",                "Chorvatsko",   3172,   7.53,  15.0,  TRUE,
  "Lucemburk",             "Lucembursko", 10567,   6.36,  45.4,  TRUE,  # cena z textu na tištěné straně 25
  "Soluň",                 "Řecko",        3089,  12.37,   9.2,  FALSE,
  "Patra",                 "Řecko",        1606,   8.84,   7.6,  FALSE,
  "Rotterdam",             "Nizozemsko",   4700,   9.94,  22.4,  FALSE,
  "Haag",                  "Nizozemsko",   4950,   9.84,  21.5,  FALSE,
  "Cork",                  "Irsko",        5219,  12.07,  21.9,  FALSE,
  "Galway",                "Irsko",        4079,   9.43,  24.4,  FALSE,
  "Vlora",                 "Albánie",      2700,  21.28,   6.0,  FALSE,
  "Drač",                  "Albánie",      1650,  12.83,   6.0,  FALSE,
  "Tirana",                "Albánie",      2100,  12.37,   9.0,  FALSE,
  "Debrecín",              "Maďarsko",     2604,   9.74,  11.1,  FALSE,
  "Ráb",                   "Maďarsko",     2641,   8.32,   9.0,  FALSE,
  "Hamburk",               "Německo",      7700,   9.42,  19.9,  FALSE,
  "Frankfurt nad Mohanem", "Německo",      7700,   8.21,  21.2,  FALSE,
  "Aarhus",                "Dánsko",       3579,   5.61,  16.2,  FALSE,
  "Odense",                "Dánsko",       3258,   4.88,  15.4,  FALSE,
  "Vratislav",             "Polsko",       3632,   9.28,  14.6,  FALSE,
  "Krakov",                "Polsko",       3971,   8.74,  15.6,  FALSE,
  "Gdaňsk",                "Polsko",       3739,   8.73,  15.6,  FALSE,
  "Lodž",                  "Polsko",       2678,   7.90,  11.3,  FALSE,
  "Poznaň",                "Polsko",       3133,   7.83,  13.2,  FALSE,
  "Katovice",              "Polsko",       2953,   7.04,  11.8,  FALSE,
  "Milán",                 "Itálie",       4568,   9.10,  18.7,  FALSE,
  "Oslo",                  "Norsko",       6930,   6.84,  28.9,  FALSE,
  "Bergen",                "Norsko",       4569,   4.85,  22.8,  FALSE,
  "Trondheim",             "Norsko",       4875,   5.24,  22.7,  FALSE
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
