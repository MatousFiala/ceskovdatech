library(tidyverse)
source("./R/utils.R")

# Bydlení: nájemné, ceny bytů, výstavba, bytový fond
# Viditelné texty (title, subtitle, data_note) jsou zatím prázdné; návrhy jsou v komentáři.

src <- function(name, dataset, url) {
  list(
    name = name,
    dataset = dataset,
    url = url,
    retrieved = format(Sys.Date())
  )
}
csu_src <- function(dataset, tabulka) {
  src(
    "ČSÚ",
    str_glue("{dataset} ({tabulka})"),
    str_glue("https://data.csu.gov.cz/datastat/data/VYBER/{tabulka}")
  )
}
mf_src <- src(
  "MF ČR",
  "Cenová mapa nájemného (čtvrtletní tabulky od roku 2019)",
  "https://mf.gov.cz/cenova-mapa-najemneho"
)
obyv_src <- csu_src("Počet obyvatel obcí k 1. 7.", "OBY01B01T01")
sldb21_src <- src(
  "ČSÚ",
  "Sčítání 2021, otevřená data",
  "https://csu.gov.cz/produkty/vysledky-scitani-2021-otevrena-data"
)
sldb11_src <- src(
  "ČSÚ",
  "Sčítání 2011, otevřená data",
  "https://csu.gov.cz/otevrena_data_pro_vysledky_scitani_lidu_domu_a_bytu_2011_sldb_2011"
)
zsj_src <- src(
  "ČSÚ",
  "Číselníky dílů ZSJ, katastrálních území a obcí (iSMS)",
  "https://apl.czso.cz/iSMS/cisdet.jsp?kodcis=53"
)
mzdy_src <- csu_src("Průměrné hrubé měsíční mzdy a mediány mezd", "ZAMG08T1")
mzdy_kraje_src <- src(
  "ČSÚ",
  "Medián mezd podle krajů (WREG0404)",
  "https://data.csu.gov.cz/datastat/data/VYBER/WREG0404"
)
inflace_src <- src(
  "ČSÚ",
  "Míra inflace (CEN0101H)",
  "https://data.csu.gov.cz/datastat/data/VYBER/CEN0101HT01"
)
cuzk_src <- csu_src(
  "Průměrné kupní ceny nemovitostí – zdroj dat ČÚZK",
  "CEN0402T02"
)
deloitte_src <- src(
  "Deloitte",
  "Property Index 2026 (údaje za rok 2025)",
  "https://www.deloitte.com/cz-sk/cs/Industries/real-estate/research/property-index.html"
)
vystavba_src <- csu_src("Dokončené byty v obcích", "STAV799T4")

# Index spotřebitelských cen, ceny roku 2025. Probíhající rok: klouzavý průměr za posledních 12 měsíců.
inflace <- read_csv("./data/czso_CEN0101H.csv") |>
  filter(Ukazatel == "Průměrná roční míra inflace")
ceny <- inflace |>
  filter(!str_detect(CASRMX, "-")) |>
  transmute(year = as.integer(CASRMX), inflace = Hodnota)
posledni <- inflace |>
  filter(str_detect(CASRMX, "-")) |>
  slice_max(CASRMX, n = 1)
if (!(as.integer(str_sub(posledni$CASRMX, 1, 4)) %in% ceny$year)) {
  ceny <- add_row(
    ceny,
    year = as.integer(str_sub(posledni$CASRMX, 1, 4)),
    inflace = posledni$Hodnota
  )
}
ceny <- ceny |>
  arrange(year) |>
  mutate(
    index = cumprod(1 + inflace / 100),
    index = index / index[year == 2025]
  ) |>
  select(year, index)

kraje <- read_csv("./data/czso_CEN0402.csv") |>
  filter(!is.na(Uz023h22.KRAJ), is.na(Uz023h22.OKRES)) |>
  distinct(kraj_kod = Uz023h22.KRAJ, kraj_nazev = `Území-Kraj`)
mzdy <- read_csv("./data/czso_ZAMG08.csv") |>
  filter(
    Ukazatel == "Medián měsíčních mezd (Kč)",
    Vzdělání == "Celkem",
    `Klasifikace zaměstnání (CZISCO)` == "Celkem",
    Pohlaví == "Celkem"
  ) |>
  select(year = Roky, median = Hodnota)
mzdy_kraje <- read_csv("./data/czso_WREG0404.csv") |>
  filter(Ukazatel == "Medián měsíčních mezd (Kč)") |>
  select(kraj_nazev = Kraje, year = Roky, median = Hodnota) |>
  inner_join(kraje, by = "kraj_nazev")

# Počet obyvatel obcí k 1. 7. (od 2016); pro novější roky poslední známý
obyv_obce <- read_csv("./data/czso_OBY01B01.csv") |>
  transmute(obec = as.character(UZ24596C), year = Roky, obyvatele = Hodnota)
obyv_rok <- function(df) {
  # připojí počet obyvatel obce v roce `year` (nebo posledním dostupném)
  df |>
    mutate(rok_obyv = pmin(year, max(obyv_obce$year))) |>
    left_join(obyv_obce, by = c("obec", "rok_obyv" = "year")) |>
    select(-rok_obyv)
}
obec_orp <- read_csv(
  "./data/czso_cis_obec_orp.csv",
  col_types = cols(.default = "c")
)
obec_okres <- read_csv(
  "./data/czso_cis_obec_okres.csv",
  col_types = cols(.default = "c")
)
orp_nazvy <- obec_orp |>
  distinct(orp, orp_nazev) |>
  add_row(orp = "1000", orp_nazev = "Praha") |>
  distinct(orp, .keep_all = TRUE)
na_orp <- \(obec) {
  coalesce(
    obec_orp$orp[match(obec, obec_orp$obec)],
    if_else(obec == "554782", "1000", NA)
  )
} # Praha nemá SO ORP: 1000

# ---------- (A) Nájemné ----------
# Cenová mapa MF: nájemné referenčního bytu (nezařízený, starší 5 let, dobrý stav) v Kč/m² za obce, ve městech
# s ORP a v Praze za katastrální území. Hodnota obce = průměr katastrálních území vážený počtem obyvatel ze Sčítání
# 2021 (součet dílů ZSJ), vyšší celky = průměr obcí vážený počtem obyvatel. Měsíční nájemné = Kč/m² × medián
# výměry nájemních bytů v kraji podle cenové mapy. Vydání je o čtvrtletí pozadu (únor = data za 4. čtvrtletí).
vk_nazvy <- c(
  "1" = "1+kk, 1+1",
  "2" = "2+kk, 2+1",
  "3" = "3+kk, 3+1",
  "4" = "4 a více pokojů"
)
ku_obyv <- read_csv(
  "./data/czso_cis_zsj_dil.csv",
  col_types = cols(.default = "c")
) |>
  left_join(
    read_csv(
      "./data/czso_sldb2021_obyvatele_zsj_dil.csv",
      col_types = cols(zsj_dil = "c")
    ),
    by = "zsj_dil"
  ) |>
  summarise(vaha = sum(obyvatele, na.rm = TRUE), .by = c(ku, obec))
jednotky <- read_csv(
  "./data/mf_cenova_mapa_uzemi.csv",
  col_types = cols(.default = "c")
) |>
  left_join(ku_obyv, by = c("kod" = "ku")) |>
  mutate(obec = coalesce(obec, kod), vaha = coalesce(vaha, 1)) |> # obec bez členění: jedna jednotka
  select(kod, obec, kraj, vaha)
stopifnot(
  "Územní jednotky cenové mapy bez obce" = all(
    jednotky$obec %in% c(obec_orp$obec, "554782")
  )
)
vymery <- read_csv("./data/mf_cenova_mapa_vymery.csv")
najem_obce <- read_csv(
  "./data/mf_cenova_mapa_najemneho.csv",
  col_types = cols(kod = "c")
) |>
  inner_join(jednotky, by = "kod") |>
  summarise(
    najem_m2 = if_else(
      sum(vaha) > 0,
      sum(najem * vaha) / sum(vaha),
      mean(najem)
    ),
    .by = c(vydani, obec, kraj, vk)
  ) |>
  left_join(vymery, by = c("vydani", "kraj", "vk")) |>
  mutate(
    najem = najem_m2 * vymera,
    obdobi = vydani %m-% months(3),
    year = year(obdobi),
    ctvrtleti = quarter(obdobi)
  ) |>
  filter(year >= 2019) |> # vydání z února 2019 je jediné za rok 2018
  obyv_rok()
posledni_ctvrtleti <- najem_obce |> slice_max(obdobi, n = 1, with_ties = FALSE)
neuplny_rok <- if (posledni_ctvrtleti$ctvrtleti < 4) {
  str_glue(
    " Rok {posledni_ctvrtleti$year}: průměr {posledni_ctvrtleti$ctvrtleti} čtvrtletí."
  )
} else {
  ""
}
# roční průměr čtvrtletí, po jednotlivých celcích (`...`)
najem_rok <- function(df = najem_obce, ...) {
  df |>
    summarise(
      najem = weighted.mean(najem, obyvatele, na.rm = TRUE),
      najem_m2 = weighted.mean(najem_m2, obyvatele, na.rm = TRUE),
      .by = c(year, ctvrtleti, vk, ...)
    ) |>
    summarise(
      najem = mean(najem),
      najem_m2 = mean(najem_m2),
      .by = c(year, vk, ...)
    )
}
najem_note <- "Nájemné referenčního bytu z cenové mapy MF ČR: nezařízený byt starší 5 let v dobrém stavu, bez balkonu a parkování, bez služeb a energií. Odhad z inzerovaných nájmů, očištěný o rozdíly ve velikosti, stavu a poloze bytů. Měsíční nájemné = nájemné za m² × medián výměry nájemních bytů dané velikosti v kraji (přibližně 36, 54, 70 a 85 m²)."

orp_subtitle <- "[SO ORP::Správní obvod obce s rozšířenou působností: území, pro které jedno větší město vykonává část státní správy (např. vydává občanské a řidičské průkazy). Česko se dělí na 206 SO ORP včetně Prahy]"
najem_orp_rok <- function(...) {
  najem_rok(najem_obce |> mutate(orp_kod = na_orp(obec)), orp_kod, ...)
}

# (A1) Průměrné měsíční nájemné bytu 2+kk v ČR (MF, od 2019) a dlouhodobý reálný index placeného nájemného
najem_mf <- najem_rok() |> filter(vk == 2) |> select(year, najem)
cpi_najemne_vse <- read_csv("./data/czso_cpi_najemne.csv")
cpi_najemne_src <- list(
  csu_src(
    "Indexy spotřebitelských cen – nájemné z bytu (do roku 2017)",
    "CEN0101BT01"
  ),
  csu_src(
    "Indexy spotřebitelských cen – nájemné z bytu (od roku 2018)",
    "CEN0101AT01"
  )
)
# Index spotřebitelských cen "Nájemné z bytu" od roku 1996 (Česko a Praha): nájemné placené ve všech nájemních
# smlouvách. Reálný index = nominální index / cenová hladina, obojí 2015 = 100.
hladina <- ceny |> # cenová hladina, doplněná o rok 1996 (míra inflace je od roku 1997)
  add_row(
    year = 1996L,
    index = ceny$index[ceny$year == 1997] /
      (1 + inflace$Hodnota[inflace$CASRMX == "1997"] / 100)
  ) |>
  arrange(year)
najem_index <- cpi_najemne_vse |>
  inner_join(hladina |> rename(hladina = index), by = "year") |>
  mutate(
    index_realny = index / hladina,
    index_realny = index_realny / index_realny[year == 2015] * 100,
    .by = uzemi
  ) |>
  select(year, uzemi, index_realny)
# jedna řada na rok a území: nájemné MF ČR je za celé Česko, proto se připojí k řádkům indexu za Česko
najem_cr <- najem_mf |>
  inner_join(ceny, by = "year") |>
  transmute(
    year,
    uzemi = "Česko",
    najem_realne = najem / index,
    najem_nominalni = najem
  ) |>
  full_join(najem_index, by = c("year", "uzemi")) |>
  arrange(desc(uzemi == "Česko"), year)
najem_index_note <- " Dlouhodobý index: index spotřebitelských cen ČSÚ „Nájemné z bytu“, tedy nájemné placené ve všech nájemních smlouvách včetně obecních bytů, regulovaných a starších smluv, vydělený celkovým indexem spotřebitelských cen (2015 = 100). Neukazuje tržní nájemné nových smluv. V letech 2007–2012 se postupně rušila regulace nájemného."

write_chart(
  df = najem_cr,
  id = "bydleni-najem-cr",
  type = "line",
  title = "Měsíční nájemné", # "Nájemné"
  subtitle = "Průměrné měsíční nájemné bytu o velikosti 54\u00a0m² bez služeb a energií: tržní nájemné a dlouhodobý index veškerého (i sníženého) nájemného", # "Průměrné měsíční nájemné bytu 2+kk nebo 2+1 bez služeb a energií"
  tabs = list(
    list(id = "realne", label = "Reálné (ceny roku 2025)"),
    list(id = "nominalni", label = "Nominální"),
    list(id = "index", label = "Dlouhodobý index")
  ),
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(
      type = "y",
      field = "najem_realne",
      label = "Reálné nájemné",
      unit = "Kč",
      tab = "realne"
    ),
    list(
      type = "y",
      field = "najem_nominalni",
      label = "Nominální nájemné",
      unit = "Kč",
      tab = "nominalni"
    ),
    list(
      type = "y",
      field = "index_realny",
      label = "Reálný index (2015 = 100)",
      tab = "index"
    ),
    list(type = "colour", field = "uzemi", label = "Území", tab = "index")
  ),
  source = c(
    list(mf_src, obyv_src, zsj_src),
    cpi_najemne_src,
    list(inflace_src)
  ),
  options = list(
    annotations = list(
      list(
        x = c(1996, 1999),
        label = "Zvýšení regulovaného nájemného",
        tab = "index"
      ),
      list(x = c(2007, 2012), label = "Deregulace nájemného", tab = "index")
    )
  ),
  data_note = str_c(
    najem_note,
    neuplny_rok,
    " Reálné nájemné je přepočtené na ceny roku 2025 indexem spotřebitelských cen.",
    najem_index_note
  )
)

# Tržní nájemné MF napojené před rokem 2019 přes index "Nájemné z bytu" (pro A3). Až od roku 2012: do té doby
# index zachycuje hlavně deregulaci regulovaných nájmů, ne vývoj tržního nájemného.
rok_napojeni <- min(najem_mf$year)
najem_cpi <- cpi_najemne_vse |>
  filter(uzemi == "Česko", year >= 2012, year <= rok_napojeni) |>
  transmute(
    year,
    najem = index /
      index[year == rok_napojeni] *
      najem_mf$najem[najem_mf$year == rok_napojeni]
  )
zdroje_najmu <- c(
  mf = "Cenová mapa nájemného (MF ČR)",
  cpi = "Index spotřebitelských cen – nájemné z bytu (ČSÚ)"
)
najem_spojene <- bind_rows(
  najem_mf |> mutate(zdroj = zdroje_najmu[["mf"]]),
  najem_cpi |> mutate(zdroj = zdroje_najmu[["cpi"]])
) |>
  mutate(zdroj = factor(zdroj, zdroje_najmu)) |>
  arrange(zdroj, year)
najem_cpi_note <- str_glue(
  " V letech 2012–{rok_napojeni - 1} vývoj podle indexu spotřebitelských cen „Nájemné z bytu“ (ČSÚ), navázaný na úroveň roku {rok_napojeni}. Index sleduje nájemné placené ve všech nájemních smlouvách včetně obecních bytů a starších smluv, proto roste pomaleji než tržní nájemné. Dřívější roky graf nezobrazuje: do roku 2012 index zachycuje hlavně deregulaci nájemného."
)

# (A2) Nájemné podle SO ORP, poslední čtvrtletí
najem_orp <- najem_obce |>
  filter(obdobi == max(obdobi)) |>
  mutate(orp_kod = na_orp(obec)) |>
  summarise(
    najem = weighted.mean(najem, obyvatele, na.rm = TRUE),
    .by = c(orp_kod, vk)
  ) |>
  pivot_wider(names_from = vk, values_from = najem, names_prefix = "vk") |>
  left_join(orp_nazvy, by = c("orp_kod" = "orp")) |>
  select(orp_kod, orp_nazev, starts_with("vk"))

write_chart(
  df = najem_orp,
  id = "bydleni-najem-orp",
  type = "map",
  title = "Nájemné podle SO ORP", # "Nájemné podle SO ORP"
  subtitle = str_glue(
    "Průměrné měsíční nájemné bez služeb a energií podle {orp_subtitle} v roce {posledni_ctvrtleti$year}"
  ), # str_glue("Průměrné měsíční nájemné bez služeb a energií v {posledni_ctvrtleti$ctvrtleti}. čtvrtletí {posledni_ctvrtleti$year} podle {orp_subtitle}")
  tabs = map(names(vk_nazvy), \(v) {
    list(id = str_c("vk", v), label = vk_nazvy[[v]])
  }),
  aes = c(
    list(list(
      type = "geometry",
      field = "orp_kod",
      label = "ORP",
      labeller = "orp_nazev"
    )),
    map(names(vk_nazvy), \(v) {
      list(
        type = "fill",
        field = str_c("vk", v),
        label = str_c("Nájemné, ", vk_nazvy[[v]]),
        unit = "Kč",
        tab = str_c("vk", v)
      )
    })
  ),
  source = list(mf_src, obyv_src, zsj_src),
  options = list(geo = "orp.geojson", geo_key = "KOD_ORP"),
  data_note = najem_note # najem_note
)

# (A3) Nájemné bytu 2+kk v poměru k mediánové mzdě
# (před rokem 2019 napojené přes index spotřebitelských cen jako v A1; medián mezd ČSÚ od roku 2011)
najem_mzda <- najem_spojene |>
  inner_join(mzdy, by = "year") |>
  transmute(year, zdroj, podil = najem / median)

write_chart(
  df = najem_mzda,
  id = "bydleni-najem-mzda",
  type = "line",
  title = "Nájemné a mzdy", # "Nájemné a mzdy"
  subtitle = "Průměrné nájemné bytu o velikosti 54\u00a0m² jako podíl mediánové hrubé mzdy", # "Průměrné měsíční nájemné bytu 2+kk nebo 2+1 jako podíl mediánové hrubé měsíční mzdy"
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(
      type = "y",
      field = "podil",
      label = "Podíl mediánové mzdy",
      format = "percent"
    ),
    list(type = "linetype", field = "zdroj", label = "Zdroj")
  ),
  source = c(list(mf_src), cpi_najemne_src, list(mzdy_src, obyv_src, zsj_src)),
  data_note = str_c(
    najem_note,
    najem_cpi_note,
    " Mediánová hrubá mzda zaměstnanců (ČSÚ, ISPV), tedy před zdaněním; čistá mzda je zhruba o pětinu nižší."
  )
)

# (A4) Nájemné bytu 2+kk v poměru k mediánové mzdě podle krajů
rok_k <- max(najem_obce$year[najem_obce$ctvrtleti == 4]) # poslední celý rok
rok_kraje <- min(max(mzdy_kraje$year), rok_k)
najem_kraje <- najem_rok(najem_obce, kraj) |>
  filter(year == rok_kraje, vk == 2) |>
  inner_join(mzdy_kraje, by = c("kraj" = "kraj_nazev", "year")) |>
  transmute(year, kraj_kod, kraj_nazev = kraj, podil = najem / median)

write_chart(
  df = najem_kraje,
  id = "bydleni-najem-mzda-kraje",
  type = "map",
  title = "Nájemné a mzdy v krajích", # "Nájemné a mzdy v krajích"
  subtitle = str_glue(
    "Průměrné nájemné bytu o velikosti 54\u00a0m² jako podíl mediánové hrubé mzdy podle kraje v roce {rok_kraje}"
  ), # str_glue("Průměrné měsíční nájemné bytu 2+kk nebo 2+1 jako podíl mediánové hrubé mzdy v kraji v roce {rok_kraje}")
  aes = list(
    list(
      type = "geometry",
      field = "kraj_kod",
      label = "Kraj",
      labeller = "kraj_nazev"
    ),
    list(
      type = "fill",
      field = "podil",
      label = "Podíl mediánové mzdy",
      format = "percent",
      scheme = "oranges"
    )
  ),
  source = list(mf_src, mzdy_kraje_src, obyv_src, zsj_src),
  data_note = str_c(
    najem_note,
    " Medián hrubých mezd zaměstnanců podle kraje pracoviště (ČSÚ, ISPV); mediány za menší území se nezveřejňují."
  )
)

# (A5) Mezinárodní srovnání nájemného (Deloitte Property Index)
# Deloitte uvádí počet ročních mezd na nový byt 70 m²; z toho se dopočte mzda (cena 70 m² / počet mezd)
# a oba ukazatele se přepočtou na byt 54 m²
plocha <- 54 # m², typický byt 2+kk (medián výměry nájemních bytů této velikosti v cenové mapě MF)
kurz <- read_csv("./data/cnb_kurz_eur.csv")
deloitte_vse <- read_csv("./data/deloitte_property_index.csv") |>
  mutate(
    najem_kc = najem * kurz$czk_eur[match(rok, kurz$rok)], # nájemné za m² v Kč, průměrný kurz ČNB v roce údajů
    mzda_mesic = cena * 70 / mzdy / 12,
    najem_podil = najem * plocha / mzda_mesic
  )
eu_prumer <- deloitte_vse |>
  filter(eu_hlavni) |>
  summarise(across(c(najem_podil, najem_kc), mean), n = n()) |>
  mutate(mesto = "Průměr hlavních měst EU", zeme = "")
deloitte <- deloitte_vse |>
  bind_rows(eu_prumer) |>
  arrange(mesto, .locale = "cs") |>
  mutate(najem_byt = najem_kc * plocha, cesko = zeme %in% "Česko") # měsíční nájemné bytu 54 m² v Kč
# Města vidět na začátku: česká, sousedé, velké metropole a krajní hodnoty (nejdražší nájmy v Dublinu a Amsterdamu,
# nejdostupnější vlastní bydlení v Turíně); ostatní v nabídce Výběr
vychozi_mesta <- c(
  "Praha",
  "Brno",
  "Ostrava",
  "Bratislava",
  "Varšava",
  "Budapešť",
  "Berlín",
  "Mnichov",
  "Amsterdam",
  "Dublin",
  "Kodaň",
  "Atény",
  "Turín",
  "Průměr hlavních měst EU"
)
deloitte_note <- str_glue(
  "Deloitte Property Index z údajů národních kanceláří Deloitte. Průměrné nabídkové nájemné za m², přepočtené z eur na koruny kurzem {format(round(kurz$czk_eur[kurz$rok == max(deloitte_vse$rok)], 2), decimal.mark = ',')} Kč/€ (průměrný kurz ČNB za rok {max(deloitte_vse$rok)}). Průměrné hrubé mzdy dopočteny z uvedených ročních mezd nutných pro koupi 70\u00a0m² bytu v novostavbě v daných městech. Podíl je počítaný z průměrné hrubé mzdy, ne z mediánové jako ostatní grafy v článku; průměrná mzda bývá vyšší."
)

write_chart(
  df = deloitte |> select(mesto, zeme, najem_podil, najem_byt, cesko),
  id = "bydleni-najem-srovnani",
  type = "bar",
  title = "Nájemné v evropských městech", # "Nájemné v evropských městech"
  subtitle = str_glue(
    "Srovnání průměrného [nabízeného::Vystavené na realitních portálech apod. Typicky vyšší než průměrné nájemné – nezahrnuje starší smlouvy, snížené nájemné apod.] měsíčního nájemného v roce {max(deloitte_vse$rok)}"
  ), # str_glue("Nájemné za byt {plocha} m² jako podíl průměrné hrubé měsíční mzdy v roce {max(deloitte_vse$rok)}")
  tabs = list(
    list(id = "podil", label = "Podíl průměrné mzdy"),
    list(id = "kc", label = str_glue("Měsíční nájemné bytu {plocha}\u00a0m²"))
  ),
  aes = list(
    list(type = "x", field = "mesto", label = "Město"),
    list(
      type = "y",
      field = "najem_podil",
      label = "Podíl průměrné mzdy",
      format = "percent",
      tab = "podil"
    ),
    list(
      type = "y",
      field = "najem_byt",
      label = str_glue("Měsíční nájemné bytu {plocha}\u00a0m²"),
      unit = "Kč",
      tab = "kc"
    ),
    list(type = "highlight", field = "cesko")
  ),
  source = deloitte_src,
  options = list(
    sort = "desc",
    horizontal = TRUE,
    select_default = vychozi_mesta
  ),
  data_note = deloitte_note
)

# ---------- (B) Vlastní bydlení ----------
# Průměrná kupní cena bytu za m² z kupních smluv v katastru nemovitostí (ČÚZK, od 2019), dříve index cen
# bytů z daňových přiznání (MF, 2005–2019) navázaný na úroveň roku 2019. Byt 54 m² (typický 2+kk).
cen0402 <- read_csv("./data/czso_CEN0402.csv") |>
  filter(
    `Druh nemovitosti` == "Byty [Kč/m2]",
    `Počet obyvatel obce` == "Celkem",
    str_detect(`Roční a 3-letá období`, "^\\d{4}$")
  ) |>
  transmute(
    year = as.integer(`Roční a 3-letá období`),
    kraj_kod = Uz023h22.KRAJ,
    okres_kod = Uz023h22.OKRES,
    kraj_nazev = `Území-Kraj`,
    okres_nazev = `Území-Okres`,
    cena_m2 = Hodnota
  )
cena_cuzk <- cen0402 |> filter(is.na(kraj_kod)) |> select(year, cena_m2)
mf_index <- read_csv("./data/czso_CEN0403.csv") |>
  filter(Uz02 == "CZ", `Druh nemovitosti` == "Byty") |>
  select(year = Roky, typ = TYPUDAJENEM2, index = Hodnota)
# řetězení: 2005 = 100 do roku 2011, dál 2010 = 100 (oba indexy má rok 2011)
idx2005 <- mf_index |>
  filter(typ == "IZ2005") |>
  select(year, index) |>
  add_row(year = 2005, index = 100)
idx2010 <- mf_index |> filter(typ == "IZ2010") |> select(year, index)
spoj <- idx2005$index[idx2005$year == 2011] /
  idx2010$index[idx2010$year == 2011]
idx <- bind_rows(
  idx2005 |> filter(year <= 2011),
  idx2010 |> filter(year > 2011) |> mutate(index = index * spoj)
) |>
  arrange(year)
cena_mf <- idx |>
  mutate(
    cena_m2 = index /
      index[year == 2019] *
      cena_cuzk$cena_m2[cena_cuzk$year == 2019]
  ) |>
  select(year, cena_m2)
zdroje_cen <- c(
  mf = "Index cen z daňových přiznání (MF ČR)",
  cuzk = "Kupní smlouvy v katastru (ČÚZK)"
)
cena_bytu <- bind_rows(
  cena_mf |> mutate(zdroj = zdroje_cen[["mf"]]),
  cena_cuzk |> mutate(zdroj = zdroje_cen[["cuzk"]])
) |>
  mutate(
    zdroj = factor(zdroj, zdroje_cen[c("cuzk", "mf")]),
    cena = cena_m2 * plocha / 1e6
  ) |>
  inner_join(ceny, by = "year") |>
  transmute(year, zdroj, cena_nominalni = cena, cena_realna = cena / index) |>
  arrange(zdroj, year)
ceny_src <- list(
  cuzk_src,
  csu_src("Indexy cen nemovitostí – data MF ČR (do roku 2019)", "CEN0403T01")
)
ceny_note <- str_glue(
  "Od roku 2019 průměrná kupní cena za m² ze všech kupních smluv na byty v katastru nemovitostí (ČÚZK), nové i starší byty. Do roku 2019 vývoj podle indexu cen bytů z daňových přiznání k dani z nabytí nemovitostí (MF ČR), navázaný na úroveň roku 2019."
)

# (B1) Cena bytu 54 m²
write_chart(
  df = cena_bytu,
  id = "bydleni-cena-cr",
  type = "line",
  title = "Cena bytů", # "Cena bytu"
  subtitle = "Průměrná kupní cena bytu o velikosti 54\u00a0m²", # str_glue("Průměrná kupní cena bytu o velikosti {plocha} m² (typický 2+kk)")
  tabs = list(
    list(id = "realna", label = "Reálná (ceny roku 2025)"),
    list(id = "nominalni", label = "Nominální")
  ),
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(
      type = "y",
      field = "cena_realna",
      label = str_glue("Reálná průměrná cena"),
      unit = "mil. Kč",
      tab = "realna"
    ),
    list(
      type = "y",
      field = "cena_nominalni",
      label = str_glue("Nominální průměrná cena"),
      unit = "mil. Kč",
      tab = "nominalni"
    ),
    list(type = "linetype", field = "zdroj", label = "Zdroj")
  ),
  source = c(ceny_src, list(inflace_src)),
  data_note = ceny_note # str_c(ceny_note, " Reálná cena je přepočtená na ceny roku 2025 indexem spotřebitelských cen.")
)

# (B2) Cena bytu 54 m² podle okresů (Praha je v datech ČSÚ jen jako kraj)
rok_okresy <- max(cen0402$year)
okresy <- read_csv(
  "./data/czso_cis_obec_okres.csv",
  col_types = cols(.default = "c")
) |>
  distinct(okres_lau, okres_nazev)
cena_okresy <- cen0402 |>
  filter(year == rok_okresy, !is.na(okres_kod) | kraj_kod %in% "CZ010") |>
  mutate(
    okres_kod = coalesce(okres_kod, "CZ0100"),
    okres_nazev = coalesce(okres_nazev, "Praha")
  ) |>
  transmute(year, okres_kod, okres_nazev, cena = cena_m2 * plocha / 1e6)
stopifnot(
  "Okres bez ceny" = all(
    okresy$okres_lau %in% c(cena_okresy$okres_kod, "CZZZZZ")
  )
)

write_chart(
  df = cena_okresy,
  id = "bydleni-cena-okresy",
  type = "map",
  title = "Cena bytů podle okresu", # "Cena bytu podle okresů"
  subtitle = str_glue(
    "Průměrná kupní cena bytu o velikosti 54\u00a0m² v roce {rok_okresy}"
  ), # str_glue("Průměrná kupní cena bytu o velikosti {plocha} m² (typický 2+kk) v roce {rok_okresy}")
  aes = list(
    list(
      type = "geometry",
      field = "okres_kod",
      label = "Okres",
      labeller = "okres_nazev"
    ),
    list(
      type = "fill",
      field = "cena",
      label = "Průměrná cena",
      unit = "mil. Kč"
    )
  ),
  source = list(cuzk_src),
  options = list(geo = "okresy.geojson", geo_key = "KOD_LAU1"),
  data_note = "Vypočteno podle všech kupních smluv v katastru nemovitostí." # str_glue("Průměrná kupní cena za m² ze všech kupních smluv na byty v katastru nemovitostí (ČÚZK), nové i starší byty, × {plocha} m². Okres Praha = hlavní město Praha.")
)

# (B3) Počet mediánových mezd na byt 54 m²
cena_mzdy <- cena_bytu |>
  inner_join(mzdy, by = "year") |>
  transmute(year, zdroj, rocnich_mezd = cena_nominalni * 1e6 / (median * 12)) |>
  arrange(zdroj, year)

write_chart(
  df = cena_mzdy,
  id = "bydleni-cena-mzdy",
  type = "line",
  title = "Dostupnost vlastního bydlení", # "Dostupnost vlastního bydlení"
  subtitle = "Počet mediánových hrubých ročních mezd potřebných na koupi průměrného bytu o velikosti 54\u00a0m²", # str_glue("Počet mediánových hrubých ročních mezd potřebných na koupi bytu {plocha} m² (typický 2+kk)")
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(type = "y", field = "rocnich_mezd", label = "Ročních mezd"),
    list(type = "linetype", field = "zdroj", label = "Zdroj ceny")
  ),
  source = c(ceny_src, list(mzdy_src)),
  data_note = str_c(ceny_note, " Mediánová hrubá mzda zaměstnanců.") # str_c(ceny_note, " Mediánová hrubá mzda zaměstnanců (ČSÚ, ISPV), údaje od roku 2011.")
)

# (B3b) Splátka hypotéky na byt 54 m² jako podíl mediánové mzdy: průměrná cena bytu, 20 % vlastních zdrojů (úvěr 80 % ceny,
# horní hranice LTV podle ČNB pro většinu žadatelů), splatnost 30 let, roční průměr sazby nových úvěrů na bydlení s fixací
# 1–5 let (nejčastější fixace), anuitní splátka
podil_uveru <- 0.8
splatnost <- 30 # let
sazba_src <- src(
  "ČNB (přes ECB Data Portal)",
  "Úrokové sazby nových úvěrů domácnostem na bydlení, fixace 1–5 let (MIR.M.CZ.B.A2C.I.R.A.2250.CZK.N)",
  "https://data.ecb.europa.eu/data/datasets/MIR/MIR.M.CZ.B.A2C.I.R.A.2250.CZK.N"
)
sazba <- read_csv(
  "./data/ecb_sazba_hypoteky.csv",
  col_types = cols(mesic = "c")
) |>
  mutate(year = as.integer(str_sub(mesic, 1, 4))) |>
  summarise(sazba = mean(sazba), mesicu = n(), .by = year) |>
  filter(mesicu >= 6) # probíhající rok jen s alespoň půl rokem dat
anuita <- function(uver, sazba_pa, let) {
  r <- sazba_pa / 100 / 12
  uver * r / (1 - (1 + r)^(-let * 12))
}
hypoteka <- cena_bytu |>
  inner_join(sazba, by = "year") |>
  inner_join(mzdy, by = "year") |>
  transmute(
    year,
    zdroj,
    sazba = round(sazba / 100, 4),
    splatka = round(anuita(
      cena_nominalni * 1e6 * podil_uveru,
      sazba * 100,
      splatnost
    )),
    podil = round(splatka / median, 4)
  ) |>
  arrange(zdroj, year)

write_chart(
  df = hypoteka,
  id = "bydleni-hypoteka-mzda",
  type = "line",
  title = "Splátka hypotéky jako podíl mzdy", # "Splátka hypotéky a mzdy"
  subtitle = "Měsíční splátka hypotéky (splatnost 30 let s 20\u00a0% vlastních prostředků, typické sazby s fixací na 1–5 let) na průměrný byt o velikosti 54\u00a0m² jako podíl mediánové hrubé mzdy", # str_glue("Měsíční splátka hypotéky na průměrný byt o velikosti {plocha} m² jako podíl mediánové hrubé mzdy")
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(
      type = "y",
      field = "podil",
      label = "Podíl mediánové mzdy",
      format = "percent"
    ),
    list(type = "linetype", field = "zdroj", label = "Zdroj ceny")
  ),
  source = c(ceny_src, list(sazba_src, mzdy_src)),
  options = list(
    table = list(
      list(field = "splatka", label = "Měsíční splátka", unit = "Kč"),
      list(field = "sazba", label = "Úroková sazba", format = "percent")
    )
  ),
  data_note = str_c(ceny_note, str_glue(" Hypotéka na {podil_uveru * 100}\u00a0% ceny bytu ({100 - podil_uveru * 100}\u00a0% z vlastních zdrojů), splatnost {splatnost} let, průměrná roční sazba nových úvěrů na bydlení s fixací 1–5 let (ČNB). Mediánová hrubá mzda zaměstnanců."))
)

# (B4) Počet mediánových mezd na byt 54 m² podle krajů
rok_bk <- min(max(mzdy_kraje$year), max(cen0402$year))
cena_kraje <- cen0402 |>
  filter(year == rok_bk, !is.na(kraj_kod), is.na(okres_kod)) |>
  inner_join(
    mzdy_kraje |> select(kraj_kod, year, median),
    by = c("kraj_kod", "year")
  ) |>
  transmute(
    year,
    kraj_kod,
    kraj_nazev,
    rocnich_mezd = cena_m2 * plocha / (median * 12),
    cena = cena_m2 * plocha / 1e6
  )

write_chart(
  df = cena_kraje,
  id = "bydleni-cena-mzdy-kraje",
  type = "map",
  title = "Dostupnost vlastního bydlení v krajích", # "Dostupnost vlastního bydlení v krajích"
  subtitle = str_glue(
    "Počet mediánových hrubých ročních mezd potřebných pro koupi průměrného bytu o velikosti 54\u00a0m² podle kraje v roce {rok_bk}"
  ), # str_glue("Počet mediánových hrubých ročních mezd v kraji potřebných na koupi bytu {plocha} m² (typický 2+kk) v roce {rok_bk}")
  aes = list(
    list(
      type = "geometry",
      field = "kraj_kod",
      label = "Kraj",
      labeller = "kraj_nazev"
    ),
    list(
      type = "fill",
      field = "rocnich_mezd",
      label = "Ročních mezd",
      scheme = "oranges"
    )
  ),
  source = list(cuzk_src, mzdy_kraje_src),
  data_note = str_glue(
    "Průměrná kupní cena za m² ze všech kupních smluv na byty v katastru nemovitostí (ČÚZK) × {plocha}\u00a0m², děleno ročním mediánem hrubých mezd zaměstnanců podle kraje pracoviště (ČSÚ, ISPV)."
  )
)

# ---------- (C) Výstavba ----------
# (C1) Dokončené byty: do roku 1989 retrospektivní tabulka ČSÚ, od roku 1990 STA09A
dokoncene <- bind_rows(
  read_csv("./data/czso_byty_dokoncene_1948.csv") |>
    filter(rok < 1990) |>
    transmute(year = rok, byty = dokoncene),
  read_csv("./data/czso_STA09A.csv") |>
    filter(Ukazatel == "Dokončené byty", str_detect(CASMKQR, "-12K$")) |>
    transmute(year = as.integer(str_sub(CASMKQR, 1, 4)), byty = Hodnota)
) |>
  select(year, byty)

write_chart(
  df = dokoncene,
  id = "bydleni-dokoncene-byty",
  type = "line",
  title = "Dokončené byty", # "Dokončené byty"
  subtitle = "Počet bytů dokončených za rok", # "Počet bytů dokončených za rok"
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(type = "y", field = "byty", label = "Dokončené byty")
  ),
  source = list(
    src(
      "ČSÚ",
      "Dlouhodobý vývoj bytové výstavby v České republice – 1948 až 2012",
      "https://csu.gov.cz/produkty/dlouhodoby-vyvoj-bytove-vystavby-v-ceske-republice-n-pbpadno8io"
    ),
    csu_src("Zahájené a dokončené byty v ČR", "STA09AT1")
  ),
  data_note = "Dokončené byty včetně nástaveb, přístaveb a jiných stavebních úprav." # "Dokončené byty včetně nástaveb, přístaveb a stavebních úprav. Do roku 1989 retrospektivní tabulka ČSÚ, od roku 1990 bytová statistika ČSÚ (STA09A)."
)

# (C1b) Byty dokončené za posledních 10 let na 1 000 obyvatel podle SO ORP
stav799 <- read_csv("./data/czso_STAV799.csv") |>
  filter(str_detect(UZ24596C, "^\\d{6}$")) |>
  transmute(obec = UZ24596C, year = Roky, byty = Hodnota)
rok_v <- max(stav799$year)
rok_obyv <- min(rok_v, max(obyv_obce$year))
dokoncene_orp <- stav799 |>
  filter(year > rok_v - 10) |>
  summarise(byty = sum(byty, na.rm = TRUE), .by = obec) |>
  full_join(
    obyv_obce |> filter(year == rok_obyv) |> select(obec, obyvatele),
    by = "obec"
  ) |>
  mutate(orp_kod = na_orp(obec)) |>
  summarise(
    byty = sum(byty, na.rm = TRUE),
    byty_1000 = byty / sum(obyvatele, na.rm = TRUE) * 1000,
    .by = orp_kod
  ) |>
  filter(!is.na(orp_kod)) |>
  left_join(orp_nazvy, by = c("orp_kod" = "orp")) |>
  select(orp_kod, orp_nazev, byty_1000, byty)

write_chart(
  df = dokoncene_orp,
  id = "bydleni-dokoncene-orp",
  type = "map",
  title = "Dokončené byty podle SO ORP", # "Kde se staví"
  subtitle = str_glue(
    "Počet bytů dokončených v letech {rok_v - 9}–{rok_v} podle {orp_subtitle}"
  ), # str_glue("Byty dokončené v letech {rok_v - 9}–{rok_v} na 1 000 obyvatel podle {orp_subtitle}")
  tabs = list(
    list(id = "pocet", label = "Počet bytů"),
    list(id = "na1000", label = "Počet bytů na 1 000 obyvatel")
  ),
  aes = list(
    list(
      type = "geometry",
      field = "orp_kod",
      label = "ORP",
      labeller = "orp_nazev"
    ),
    list(
      type = "fill",
      field = "byty_1000",
      label = "Počet bytů na 1 000 obyvatel",
      scheme = "greens",
      tab = "na1000"
    ),
    list(
      type = "fill",
      field = "byty",
      label = "Počet bytů",
      scheme = "greens",
      tab = "pocet",
      fill_log = TRUE
    ) # logaritmická škála: Praha (přes 50 000) by jinak zbytek mapy slila do jedné barvy
  ),
  source = list(vystavba_src, obyv_src),
  options = list(geo = "orp.geojson", geo_key = "KOD_ORP"),
  data_note = str_glue(
    "Součet bytů dokončených v obcích SO ORP v letech {rok_v - 9}–{rok_v} (ČSÚ, podle místa stavby); na 1 000 obyvatel k 1. 7. {rok_obyv}."
  )
)

# ---------- (D) Bytový fond ----------
# (D1) Právní důvod užívání obydlených bytů, Sčítání 1980–2021
tenure <- read_csv("./data/czso_SLD054.csv") |>
  filter(is.na(UzCrKr_H.KRAJ)) |>
  select(ukazatel = Ukazatel, year = `Rok sčítání`, byty = Hodnota) |>
  pivot_wider(names_from = ukazatel, values_from = byty) |>
  transmute(
    year,
    `Vlastní dům` = `Obydlené byty ve vlastním domě`,
    `Vlastní byt` = `Obydlené byty v osobním vlastnictví`,
    `Družstevní` = `Obydlené družstevní byty`,
    `Nájemní` = `Obydlené nájemní byty`,
    `Jiný nebo nezjištěný` = `Obydlené byty celkem` -
      `Vlastní dům` -
      `Vlastní byt` -
      `Nájemní` -
      `Družstevní`,
    celkem = `Obydlené byty celkem`
  ) |>
  pivot_longer(-c(year, celkem), names_to = "duvod", values_to = "byty") |>
  mutate(
    podil = byty / celkem,
    duvod = fct_inorder(duvod),
    year = as.integer(year)
  ) |>
  select(year, duvod, podil, byty) |>
  arrange(year, duvod)

write_chart(
  df = tenure,
  id = "bydleni-vlastnictvi",
  type = "bar",
  title = "Vlastnictví bytů", # "Vlastnictví bytů"
  subtitle = "[Obydlené::Trvale obydlené, např. rekreační chalupy se nezahrnují] byty podle právního důvodu užívání (výsledky Sčítání)", # "Obydlené byty podle právního důvodu užívání (výsledky Sčítání)"
  aes = list(
    list(type = "x", field = "year", label = "Rok sčítání", format = "year"),
    list(
      type = "y",
      field = "podil",
      label = "Podíl obydlených bytů",
      format = "percent"
    ),
    list(type = "fill", field = "duvod", label = "Právní důvod užívání")
  ),
  source = list(csu_src("Obydlené byty (Sčítání 1980–2021)", "SLD054T02")),
  options = list(facet = TRUE, timeline = FALSE),
  data_note = "Vlastní dům: byt v domě, který vlastní někdo z domácnosti (většinou rodinné domy). Vlastní byt: byt v osobním vlastnictví, tj. jednotka v katastru. Jiný nebo nezjištěný: např. byty příbuzných, služební byty a byty, u nichž důvod užívání nebyl zjištěn. Sčítání 2021 vycházelo hlavně z úředních registrů, proto bylo nezjištěných bytů výrazně víc než dříve."
)

# (D2) Stáří bytového fondu
obdobi_nazvy <- c(
  "1919 a dříve" = "do 1919",
  "1920-1945" = "1920–45",
  "1946-1970" = "1946–70",
  "1971-1980" = "1971–80",
  "1981-1990" = "1981–90",
  "1991-2000" = "1991–2000",
  "2001-2010" = "2001–10",
  "2011-2015" = "2011–21",
  "2016 a později" = "2011–21"
)
obdobi <- read_csv(
  "./data/czso_sldb2021_obybyty_obdobi_druhdomu.csv",
  col_types = cols(.default = "c")
) |>
  filter(!is.na(druhdomu_txt), obdobi_txt %in% names(obdobi_nazvy)) |> # bez nezjištěného období
  transmute(
    obdobi = factor(obdobi_nazvy[obdobi_txt], unique(obdobi_nazvy)),
    druh = factor(
      recode(
        druhdomu_txt,
        "Ostatní budovy (bez rodinných a bytových domů)" = "Ostatní budovy"
      ),
      c("Rodinné domy", "Bytové domy", "Ostatní budovy")
    ),
    byty = as.numeric(hodnota)
  ) |>
  summarise(byty = sum(byty), .by = c(obdobi, druh)) |>
  mutate(podil = byty / sum(byty)) |> # podíl na všech obydlených bytech se zjištěným obdobím
  arrange(obdobi, druh)

write_chart(
  df = obdobi,
  id = "bydleni-stari",
  type = "bar",
  title = "Stáří bytového fondu", # "Stáří bytů"
  subtitle = "[Obydlené::Trvale obydlené, např. rekreační chalupy se nezahrnují] byty podle období výstavby nebo rekonstrukce v roce 2021", # "Obydlené byty podle období výstavby nebo rekonstrukce domu, Sčítání 2021"
  tabs = list(
    list(id = "pocet", label = "Počet bytů"),
    list(id = "podil", label = "Podíl bytů")
  ),
  aes = list(
    list(type = "x", field = "obdobi", label = "Období výstavby"),
    list(type = "y", field = "byty", label = "Počet bytů", tab = "pocet"),
    list(
      type = "y",
      field = "podil",
      label = "Podíl bytů",
      format = "percent",
      tab = "podil"
    ),
    list(type = "fill", field = "druh", label = "Druh domu")
  ),
  source = list(sldb21_src),
  options = list(horizontal = FALSE, facet = TRUE),
  data_note = "Období výstavby domu, nebo jeho rekonstrukce, pokud dům prošel rozsáhlou rekonstrukcí. Bez bytů s nezjištěným obdobím. Pozor: období mají různou délku (1946–1970 je 25 let, 2001–2010 deset let, poslední období 2011 až březen 2021), výška sloupců proto neukazuje tempo výstavby."
)
