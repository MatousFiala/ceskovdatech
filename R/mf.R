# Ministerstvo financí: cenové mapy nájemného -> data/mf_*.csv
# Čtvrtletní tabulky (Excel) od února 2019; každá stránka má odkazy na všechny dosavadní soubory ("Historická data").
# Mapu do roku 2024 počítalo MMR, data do 2024 jsou zpětně dopočtená stejným modelem.
library(tidyverse)

dir.create("data", showWarnings = FALSE)

mf <- "https://mf.gov.cz"
soubory <- c("/cenova-mapa-najemneho", "/cs/rozpoctova-politika/podpora-projektoveho-rizeni/cenova-mapa") |>
  map(\(p) read_lines(str_c(mf, p)) |> str_c(collapse = "")) |>
  str_extract_all("/assets/attachments/\\d{4}-\\d{2}-\\d{2}_Cenova-mapa[^\"]*\\.xlsx") |>
  unlist() |>
  unique() |>
  sort()

# Vydání z února 2019 obsahuje data do 31. 12. 2018: vydání je o čtvrtletí pozadu za obdobím, které popisuje
nacti <- function(path) {
  xlsx <- tempfile(fileext = ".xlsx")
  download.file(str_c(mf, path), xlsx, mode = "wb", quiet = TRUE)
  vydani <- as.Date(str_extract(path, "\\d{4}-\\d{2}-\\d{2}"))
  d <- readxl::read_excel(xlsx, sheet = 2, .name_repair = "minimal")
  # list obsahuje vedle sebe 4 bloky po 9 sloupcích, jeden pro každou velikostní kategorii bytu (VK)
  bloky <- which(names(d) == "VK")
  najmy <- map(bloky, \(i) tibble(
    kraj = d[[1]], ku_nazev = d[[2]], obec_nazev = d[[3]], kod = as.character(d[[4]]),
    vk = as.integer(d[[i]]),
    najem = as.numeric(d[[i + 1]]),            # nájemné referenčního bytu, Kč/m² za měsíc
    najem_novostavba = as.numeric(d[[i + 4]]), # nájemné referenčního bytu novostavby
    najem_median = as.numeric(d[[i + 7]]),     # medián nabídkového nájemného
    pokrytost = as.integer(d[[i + 8]])         # datová pokrytost 1–5
  )) |> list_rbind()
  # medián výměr nájemních bytů podle kraje a VK (list "Základní informace"), pro přepočet na měsíční nájemné
  info <- readxl::read_excel(xlsx, sheet = 1, col_names = FALSE, .name_repair = "minimal")
  r <- which(info[[1]] == "Kraj")[1]
  vymery <- info[(r + 1):(r + 14), 1:5] |>
    set_names("kraj", "1", "2", "3", "4") |>
    pivot_longer(-kraj, names_to = "vk", values_to = "vymera", names_transform = as.integer, values_transform = as.numeric)
  list(najmy = mutate(najmy, vydani = vydani, .before = 1), vymery = mutate(vymery, vydani = vydani, .before = 1))
}
mapy <- map(soubory, nacti)
najmy <- map(mapy, "najmy") |> list_rbind()
# názvy území jen jednou (z posledního vydání), v tabulce nájemného jen kód
najmy |> arrange(desc(vydani)) |> distinct(kod, .keep_all = TRUE) |> select(kod, kraj, ku_nazev, obec_nazev) |>
  write_csv("data/mf_cenova_mapa_uzemi.csv")
najmy |> select(vydani, kod, vk, najem, najem_novostavba, najem_median, pokrytost) |>
  write_csv("data/mf_cenova_mapa_najemneho.csv")
map(mapy, "vymery") |> list_rbind() |> write_csv("data/mf_cenova_mapa_vymery.csv")

# Čisté výdaje na obsluhu státního dluhu (mld. Kč), 1993–poslední rok: dvě tabulky na stránce MF (od 2008 a 1993–2007),
# řádek "Celkem" = úrokové výdaje a poplatky po odečtení úrokových příjmů
obsluha <- rvest::read_html(str_c(mf, "/cs/rozpoctova-politika/rizeni-statniho-dluhu/statistiky/ciste-vydaje-na-obsluhu-statniho-dluhu")) |>
  rvest::html_table(header = FALSE) |>
  keep(\(t) identical(t[[1]][1], "mld Kč")) |>
  map(\(t) {
    roky <- as.integer(unlist(t[1, -1]))
    celkem <- unlist(t[t[[1]] == "Celkem", -1])
    tibble(rok = roky, mld = parse_number(celkem, locale = locale(decimal_mark = ",")))
  }) |>
  list_rbind() |>
  arrange(rok)
stopifnot("Obsluha dluhu: chybí rok" = all(diff(obsluha$rok) == 1), obsluha$rok[1] == 1993)
write_csv(obsluha, "data/mf_obsluha_dluhu.csv")
