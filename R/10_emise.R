library(tidyverse)
source("./R/utils.R")

# Emise skleníkových plynů (articles/emise.md)
# Viditelné texty (title, subtitle, data_note) píše autor; prázdná data_note mají návrh v komentáři.

eurostat_source <- function(id, dataset) {
  list(
    name = "Eurostat",
    dataset = str_glue("{dataset} ({id})"),
    url = str_glue(
      "https://ec.europa.eu/eurostat/databrowser/view/{id}/default/table"
    ),
    retrieved = format(Sys.Date())
  )
}
other_source <- function(name, dataset, url) {
  list(
    name = name,
    dataset = dataset,
    url = url,
    retrieved = format(Sys.Date())
  )
}
inventura_source <- eurostat_source(
  "env_air_gge",
  "Greenhouse gas emissions by source sector"
)
stopa_source <- eurostat_source(
  "cli_gge_foot",
  "Greenhouse gas emission footprints"
)
hdp_source <- other_source(
  "ČSÚ",
  "Hrubý domácí produkt – mil. Kč, srovnatelné ceny roku 2020 (WNUC03C)",
  "https://data.csu.gov.cz/datastat/data/VYBER/WNUC03CT01?vSet=1&vSel=1"
)
edgar_source <- other_source(
  "Evropská komise (JRC)",
  "EDGAR – GHG emissions of all world countries",
  "https://edgar.jrc.ec.europa.eu/"
)
gcb_source <- other_source(
  "Global Carbon Project",
  "Global Carbon Budget (přes Our World in Data)",
  "https://globalcarbonbudget.org/"
)
obyvatele_source <- other_source(
  "Světová banka",
  "Population, total (SP.POP.TOTL)",
  "https://data.worldbank.org/indicator/SP.POP.TOTL"
)

sektory <- c(
  "Elektřina a teplo",
  "Průmysl",
  "Doprava",
  "Budovy",
  "Zemědělství",
  "Odpady",
  "Ostatní"
) # pořadí = barvy ve všech grafech

# ---------- Národní inventura podle sektorů ----------
# Sektory jako na faktaoklimatu.cz (tam bez kategorie Ostatní): k dopravě patří i mezinárodní lety z českých letišť (1D1A),
# k průmyslu zpracování a úniky paliv, k zemědělství i paliva v zemědělství a lesnictví (1A4C). Bez LULUCF.
kategorie <- tribble(
  ~crf         , ~sektor             , ~podsektor                           ,
  "CRF1A1A"    , "Elektřina a teplo" , "Výroba elektřiny a tepla"           ,
  "CRF1A2A"    , "Průmysl"           , "Výroba železa a oceli"              ,
  "CRF2C1"     , "Průmysl"           , "Výroba železa a oceli"              ,
  "CRF1A2C"    , "Průmysl"           , "Chemický průmysl"                   ,
  "CRF2B"      , "Průmysl"           , "Chemický průmysl"                   ,
  "CRF1A2F"    , "Průmysl"           , "Výroba cementu, vápna a skla"       ,
  "CRF2A"      , "Průmysl"           , "Výroba cementu, vápna a skla"       ,
  "CRF2F"      , "Průmysl"           , "Úniky z chlazení a klimatizací"     ,
  "CRF1A2E"    , "Průmysl"           , "Potravinářský průmysl"              ,
  "CRF1A1B"    , "Průmysl"           , "Rafinerie a zpracování uhlí"        ,
  "CRF1A1C"    , "Průmysl"           , "Rafinerie a zpracování uhlí"        ,
  "CRF1B"      , "Průmysl"           , "Úniky z těžby a rozvodu paliv"      ,
  "CRF1A2B"    , "Průmysl"           , "Výroba neželezných kovů"            ,
  "CRF2C2"     , "Průmysl"           , "Výroba neželezných kovů"            ,
  "CRF2C5"     , "Průmysl"           , "Výroba neželezných kovů"            ,
  "CRF2C6"     , "Průmysl"           , "Výroba neželezných kovů"            ,
  "CRF1A2D"    , "Průmysl"           , "Papírenský průmysl"                 ,
  "CRF1A2G"    , "Průmysl"           , "Ostatní průmysl"                    ,
  "CRF2D"      , "Průmysl"           , "Ostatní průmysl"                    ,
  "CRF2E"      , "Průmysl"           , "Ostatní průmysl"                    ,
  "CRF2G"      , "Průmysl"           , "Ostatní průmysl"                    ,
  "CRF2H"      , "Průmysl"           , "Ostatní průmysl"                    ,
  "CRF1A3B1"   , "Doprava"           , "Osobní auta"                        ,
  "CRF1A3B2"   , "Doprava"           , "Dodávky"                            ,
  "CRF1A3B3"   , "Doprava"           , "Nákladní auta a autobusy"           ,
  "CRF1A3B4"   , "Doprava"           , "Motocykly"                          ,
  "CRF1A3A"    , "Doprava"           , "Letecká doprava"                    ,
  "CRF1D1A"    , "Doprava"           , "Letecká doprava"                    ,
  "CRF1A3C"    , "Doprava"           , "Železniční doprava"                 ,
  "CRF1A3D"    , "Doprava"           , "Lodní doprava"                      ,
  "CRF1A3E"    , "Doprava"           , "Ostatní doprava"                    ,
  "CRF1A4A"    , "Budovy"            , "Vytápění kanceláří, škol a obchodů" ,
  "CRF1A4B"    , "Budovy"            , "Vytápění domácností"                ,
  "CRF3A"      , "Zemědělství"       , "Chov hospodářských zvířat"          ,
  "CRF3B"      , "Zemědělství"       , "Chov hospodářských zvířat"          ,
  "CRF3D"      , "Zemědělství"       , "Hnojení a obdělávání půdy"          ,
  "CRF3G"      , "Zemědělství"       , "Hnojení a obdělávání půdy"          ,
  "CRF3H"      , "Zemědělství"       , "Hnojení a obdělávání půdy"          ,
  "CRF1A4C"    , "Zemědělství"       , "Paliva v zemědělství a lesnictví"   ,
  "CRF5A"      , "Odpady"            , "Skládky odpadu"                     ,
  "CRF5B"      , "Odpady"            , "Kompostárny a bioplynové stanice"   ,
  "CRF5C"      , "Odpady"            , "Spalování odpadu"                   ,
  "CRF5D"      , "Odpady"            , "Čištění odpadních vod"              ,
  "CRF1A5"     , "Ostatní"           , "Ostatní"                            ,
  "CRF_INDCO2" , "Ostatní"           , "Ostatní"
)
inventury <- read_csv("./data/eurostat_env_air_gge.csv") |>
  select(geo, crf = src_crf, year = time, mt = values) # všechny země
inventura <- filter(inventury, geo == "CZ") |> select(-geo)
emise <- inventura |>
  inner_join(kategorie, by = "crf") |>
  mutate(sektor = factor(sektor, sektory))
# kontrola: sektory dávají oficiální součet bez LULUCF plus mezinárodní lety
emise_kontrola <- inventura |>
  filter(crf %in% c("TOTX4_MEMO", "CRF1D1A")) |>
  summarise(celkem = sum(mt), .by = year) |>
  left_join(summarise(emise, soucet = sum(mt), .by = year), by = "year")
stopifnot(
  "Sektory nedávají součet inventury" = all(
    abs(emise_kontrola$celkem - emise_kontrola$soucet) < 0.01
  ),
  !anyDuplicated(kategorie$crf)
)

# ---------- (1) Emise výroby a spotřeby ----------
# Výroba: národní inventura od 1990. Spotřeba: inventura + čistý dovoz emisí, tj. rozdíl uhlíkové stopy a emisí výroby podle účtů
# emisí (obojí Eurostat, od 2010). Samotnou stopu nelze s inventurou srovnávat: účty mají jiné vymezení (emise českých subjektů,
# ne území) a vycházejí níž (2024: účty 91, inventura 98 mil. t), takže by stopa 95 mil. t vypadala nižší než výroba, i když je vyšší
cisty_dovoz <- read_csv("./data/eurostat_cli_gge_foot.csv") |>
  pivot_wider(id_cols = time, names_from = indic_env, values_from = values) |>
  transmute(year = time, dovoz = (AEMIS_CONS_FP - AEMIS_PRD) / 1e3)
hdp <- read_csv("./data/czso_WNUC03C.csv") |>
  filter(Ukazatel == "Hrubý domácí produkt") |>
  transmute(year = Roky, hdp_mld = Hodnota / 1e3)
vyvoj <- emise_kontrola |>
  left_join(cisty_dovoz, by = "year") |>
  transmute(year, Výroba = celkem, Spotřeba = celkem + dovoz) |>
  pivot_longer(-year, names_to = "ucet", values_to = "mt") |>
  filter(!is.na(mt)) |> # spotřeba je až od roku 2010
  left_join(hdp, by = "year") |>
  # mil. t / mld. Kč = t na tis. Kč; × 1000 = kg na 1 000 Kč
  transmute(
    year,
    ucet = factor(ucet, c("Výroba", "Spotřeba")),
    mt = round(mt, 2),
    na_hdp = round(mt / hdp_mld * 1e3, 2)
  ) |>
  arrange(ucet, year)
stopifnot(
  !anyNA(vyvoj),
  setequal(cisty_dovoz$year, filter(vyvoj, ucet == "Spotřeba")$year)
)
barvy_ucet <- list("Výroba" = "#2F6DB5", "Spotřeba" = "#eb6834")
# Cíl EU pro rok 2030: −55 % oproti roku 1990 (vztaženo k výrobě v roce 1990)
cil_2030 <- round(
  0.45 * vyvoj$mt[vyvoj$ucet == "Výroba" & vyvoj$year == 1990],
  1
)

write_chart(
  df = select(vyvoj, year, ucet, mt),
  id = "emise-vyvoj",
  type = "line",
  title = "Emise skleníkových plynů", # "Emise skleníkových plynů"
  subtitle = "Emise vzniklé na území Česka (výroba) a emise spojené se spotřebou českých obyvatel (spotřeba) přepočtené na [ekvivalent CO₂::Existuje množství skleníkových plynů, pro přehlednost se jejich emise přepočítávají na množství CO₂, které by mělo obdobný dopad]", # "Emise vzniklé na území Česka (výroba) a emise spojené s českou spotřebou včetně dovozu (spotřeba)"
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(type = "y", field = "mt", label = "Emise", unit = "Mt CO₂e"),
    list(
      type = "colour",
      field = "ucet",
      label = "Emise podle",
      colours = barvy_ucet
    )
  ),
  source = list(inventura_source, stopa_source),
  options = list(
    annotations = list(
      list(y = cil_2030, label = "Celoevropský cíl: −55 % oproti roku 1990")
    )
  ),
  data_note = "" # "Všechny skleníkové plyny přepočtené na CO₂ podle oteplovacího účinku za 100 let, bez využití půdy a lesů (LULUCF). Výroba: národní inventura včetně mezinárodních letů z českých letišť. Spotřeba: výroba plus emise dovozu minus emise vývozu (modelový odhad Eurostatu od roku 2010). Uhlíková stopa, kterou zveřejňuje Eurostat, je o několik procent nižší, protože výrobu vymezuje jinak."
)

# ---------- (2) Emisní náročnost HDP ----------
write_chart(
  df = select(vyvoj, year, ucet, na_hdp),
  id = "emise-hdp",
  type = "line",
  title = "Emisní intenzita HDP", # "Emisní náročnost HDP"
  subtitle = "Emise vyprodukované na tvorbu 1 000 Kč reálného HDP", # "Emise skleníkových plynů na 1 000 Kč reálného HDP (ceny roku 2020)"
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(
      type = "y",
      field = "na_hdp",
      label = "Emise",
      unit = "kg CO₂e na 1 000 Kč HDP"
    ),
    list(
      type = "colour",
      field = "ucet",
      label = "Emise podle",
      colours = barvy_ucet
    )
  ),
  source = list(inventura_source, stopa_source, hdp_source),
  data_note = "" # "Emise jako v grafu Emise skleníkových plynů, dělené reálným HDP v cenách roku 2020 (ČSÚ)."
)

# ---------- (3) Emise podle sektorů ----------
emise_sektory <- emise |>
  summarise(mt = sum(mt), .by = c(year, sektor)) |>
  mutate(podil = round(mt / sum(mt), 4), mt = round(mt, 2), .by = year) |>
  arrange(year, sektor)

write_chart(
  df = emise_sektory,
  id = "emise-sektory",
  type = "bar",
  title = "Emise podle sektorů", # "Emise podle sektorů"
  subtitle = "Emise skleníkových plynů podle sektoru, který je vyprodukuje", # "Emise skleníkových plynů podle sektoru, ve kterém vznikají"
  tabs = list(
    list(id = "mt", label = "Emise"),
    list(id = "podil", label = "% emisí")
  ),
  aes = list(
    list(type = "x", field = "year", label = "Rok", format = "year"),
    list(
      type = "y",
      field = "mt",
      label = "Emise",
      unit = "Mt CO₂e",
      tab = "mt"
    ),
    list(
      type = "y",
      field = "podil",
      label = "% emisí",
      format = "percent",
      tab = "podil"
    ),
    list(type = "fill", field = "sektor", label = "Sektor")
  ),
  source = inventura_source,
  options = list(facet = TRUE),
  data_note = "Emise z elektřiny a tepla se nezapočítávají v sektorech, které je spotřebují (dálkové vytápění je tedy v sektoru Elektřina a teplo, plynový kotel v sektoru Budovy). Do dopravy se počítají mezinárodní lety z českých letišť." # "Národní inventura, bez využití půdy a lesů (LULUCF). Elektřina a teplo: veřejné elektrárny a teplárny; emise elektřiny se nepřičítají sektorům, které ji spotřebují. Průmysl: spalování, výrobní procesy, zpracování a úniky paliv, fluorované plyny. Doprava zahrnuje i mezinárodní lety z českých letišť. Budovy: domácnosti, služby a instituce. Zemědělství zahrnuje i paliva. Ostatní: nepřímé emise CO₂ a nezařazené spalování."
)

# (4) Podrobné sektory v posledním roce, barva podle sektoru z (3)
emise_detail <- emise |>
  filter(year == max(year)) |>
  summarise(mt = sum(mt), .by = c(year, sektor, podsektor)) |>
  mutate(podil = mt / sum(mt))
# podsektory pod 0,5 % emisí jako jeden sloupec "Ostatní" (vždy dole), rozdělený barvou podle sektoru
ostatni_emise <- emise_detail |>
  filter(podil < 0.005, podsektor != "Ostatní") |>
  arrange(desc(mt)) |>
  pull(podsektor)
emise_detail <- emise_detail |>
  mutate(
    podsektor = if_else(podsektor %in% ostatni_emise, "Ostatní", podsektor)
  ) |>
  summarise(
    mt = round(sum(mt), 2),
    podil = round(sum(podil), 4),
    .by = c(year, podsektor, sektor)
  ) |>
  arrange(sektor, desc(mt)) # pořadí sektorů = pořadí barev v (3); sloupce řadí options$sort

write_chart(
  df = emise_detail,
  id = "emise-sektory-detail",
  type = "bar",
  title = "Podrobné emise podle sektorů", # "Podrobné emise podle sektorů"
  subtitle = str_glue(
    "Emise skleníkových plynů podle zdroje v roce {max(emise_detail$year)}"
  ),
  tabs = list(
    list(id = "mt", label = "Emise"),
    list(id = "podil", label = "% emisí")
  ),
  aes = list(
    list(type = "x", field = "podsektor", label = "Zdroj emisí"),
    list(
      type = "y",
      field = "mt",
      label = "Emise",
      unit = "Mt CO₂e",
      tab = "mt"
    ),
    list(
      type = "y",
      field = "podil",
      label = "% emisí",
      format = "percent",
      tab = "podil"
    ),
    list(type = "fill", field = "sektor", label = "Sektor")
  ),
  source = inventura_source,
  options = list(
    horizontal = TRUE,
    sort = "desc",
    sort_last = "Ostatní",
    facet = TRUE,
    facet_columns = 2
  ),
  data_note = "" # str_glue("Průmyslová odvětví zahrnují spalování paliv i výrobní procesy, cement, vápno a sklo i ostatní nerostné materiály (např. keramiku). Úniky z chlazení a klimatizací: hlavně fluorované plyny. Vytápění zahrnuje i ohřev vody a vaření, ne však elektřinu a dálkové teplo. Letecká doprava: vnitrostátní a mezinárodní lety z českých letišť. Ostatní: nepřímé emise CO₂, nezařazené spalování a zdroje, které mají každý méně než 0,5 % emisí ({str_flatten_comma(str_to_lower(ostatni_emise))}).")
)

# ---------- Srovnání zemí: EDGAR ----------
# EDGAR některé země spojuje; obyvatelé se proto sčítají. Monako, Andorra, San Marino a Lichtenštejnsko jsou zanedbatelné.
zeme_edgar <- c(nazvy_iso3, EU27 = "EU", `GLOBAL TOTAL` = "Svět")
zeme_edgar[c("ISR", "SDN", "SCG")] <- c(
  "Izrael a Palestina",
  "Súdán a Jižní Súdán",
  "Srbsko, Černá Hora a Kosovo"
)
spojene <- c(
  ISR = "ISR",
  PSE = "ISR",
  SDN = "SDN",
  SSD = "SDN",
  SRB = "SCG",
  MNE = "SCG",
  XKX = "SCG",
  EUU = "EU27",
  WLD = "GLOBAL TOTAL"
)
edgar <- read_csv("./data/edgar_ghg.csv") |> filter(kod %in% names(zeme_edgar))
gcb <- read_csv("./data/owid_kumulativni_co2.csv")
# Světová banka; Tchaj-wan nevede, ten z GCB
obyvatele <- read_csv("./data/wdi_obyvatele.csv") |>
  transmute(kod = iso3c, rok = year, obyvatele) |>
  bind_rows(filter(gcb, kod == "TWN") |> select(kod, rok, obyvatele)) |>
  filter(!is.na(obyvatele))
obyvatele_edgar <- obyvatele |>
  mutate(kod = coalesce(unname(spojene[kod]), kod)) |>
  summarise(obyvatele = sum(obyvatele), .by = c(kod, rok))
# Na začátku jsou vidět stejné země jako u daní a výdajů, navíc Čína, Indie a svět
vychozi_zeme <- c(
  "Česko",
  "Německo",
  "Rakousko",
  "Slovensko",
  "Polsko",
  "Francie",
  "Spojené království",
  "Švédsko",
  "Dánsko",
  "Finsko",
  "Norsko",
  "USA",
  "Čína",
  "Indie",
  "EU",
  "Svět"
)

# ---------- (5) Emise na obyvatele ve srovnání zemí ----------
# Současné: všechny skleníkové plyny (EDGAR). Kumulativní: CO2 z fosilních paliv a průmyslu od začátku řady (nejdříve 1750, Česko 1860)
# vztažené k dnešnímu počtu obyvatel; jen CO2, protože ostatní plyny se v atmosféře rozkládají a sčítat je přes staletí nedává smysl
rok_zemi <- min(max(edgar$rok), max(gcb$rok), max(obyvatele$rok))
soucasne <- edgar |>
  filter(rok == rok_zemi) |>
  summarise(mt = sum(hodnota), .by = c(kod, rok)) |>
  inner_join(obyvatele_edgar, by = c("kod", "rok")) |>
  transmute(
    zeme = unname(zeme_edgar[kod]),
    soucasne = round(mt * 1e6 / obyvatele, 2)
  )
kody_gcb <- c(nazvy_iso3, XKX = "Kosovo", EUU = "EU", WLD = "Svět")
kumulativni <- gcb |>
  filter(rok == rok_zemi) |>
  mutate(
    kod = case_when(
      zeme == "European Union (27)" ~ "EUU",
      zeme == "World" ~ "WLD",
      zeme == "Kosovo" ~ "XKX",
      .default = kod
    )
  ) |>
  select(-obyvatele, -zeme) |>
  filter(kod %in% names(kody_gcb), !is.na(kumulativni_co2)) |>
  inner_join(obyvatele, by = c("kod", "rok")) |>
  transmute(
    zeme = unname(kody_gcb[kod]),
    kumulativni = round(kumulativni_co2 * 1e6 / obyvatele, 1)
  )
na_obyvatele <- full_join(soucasne, kumulativni, by = "zeme") |>
  mutate(year = rok_zemi, cesko = zeme == "Česko") |>
  relocate(year) |>
  arrange(zeme, .locale = "cs")
stopifnot(
  !anyDuplicated(na_obyvatele$zeme),
  !anyNA(filter(na_obyvatele, zeme %in% vychozi_zeme)),
  all(vychozi_zeme %in% na_obyvatele$zeme)
)

write_chart(
  df = na_obyvatele,
  id = "emise-srovnani",
  type = "bar",
  title = "Srovnání emisí na obyvatele s vybranými zeměmi", # "Emise na obyvatele ve srovnání s vybranými zeměmi"
  subtitle = str_glue(
    "Roční a [kumulativní::Jako odhad, kolik země přispěla k celkovému světovému objemu emisí] emise skleníkových plynů na obyvatele v roce {rok_zemi}"
  ),
  tabs = list(
    list(id = "soucasne", label = "Roční emise"),
    list(id = "kumulativni", label = "Kumulativní emise CO₂")
  ),
  aes = list(
    list(type = "x", field = "zeme", label = "Země"),
    list(
      type = "y",
      field = "soucasne",
      label = "Roční emise",
      unit = "t CO₂e na obyvatele",
      tab = "soucasne"
    ),
    list(
      type = "y",
      field = "kumulativni",
      label = "Kumulativní emise CO₂",
      unit = "t CO₂ na obyvatele",
      tab = "kumulativni"
    ),
    list(type = "highlight", field = "cesko")
  ),
  source = list(edgar_source, gcb_source, obyvatele_source),
  options = list(
    horizontal = TRUE,
    sort = "desc",
    select_default = vychozi_zeme
  ),
  data_note = str_glue(
    "Emise vzniklé na území země (výroba), bez využití půdy a lesů. Roční emise: všechny skleníkové plyny v roce {rok_zemi}. Kumulativní emise: jen CO₂ z fosilních paliv a průmyslu, součet od počátku dat (Česko od roku 1860) do roku {rok_zemi}, dělený dnešním počtem obyvatel. Historické emise dnešních států jsou spíše odhad. Mezinárodní letecká a lodní doprava je jen v součtu za svět."
  )
)

# ---------- (6) Skladba emisí podle sektorů ve srovnání zemí ----------
sektory_edgar <- c(
  `Power Industry` = "Elektřina a teplo",
  `Industrial Combustion` = "Průmysl",
  Processes = "Průmysl",
  `Fuel Production` = "Průmysl",
  Transport = "Doprava",
  Buildings = "Budovy",
  Agriculture = "Zemědělství",
  Waste = "Odpady"
)
stopifnot("Nový sektor EDGAR" = all(edgar$sektor %in% names(sektory_edgar)))
skladba <- edgar |>
  filter(rok == rok_zemi) |>
  summarise(mt = sum(hodnota), .by = c(kod, rok, sektor)) |>
  mutate(sektor = factor(sektory_edgar[sektor], setdiff(sektory, "Ostatní"))) |>
  summarise(mt = sum(mt), .by = c(kod, rok, sektor)) |>
  complete(nesting(kod, rok), sektor, fill = list(mt = 0)) |>
  inner_join(obyvatele_edgar, by = c("kod", "rok")) |>
  mutate(podil = mt / sum(mt), .by = kod) |>
  transmute(
    year = rok,
    zeme = unname(zeme_edgar[kod]),
    sektor,
    podil = round(podil, 4),
    na_obyvatele = round(mt * 1e6 / obyvatele, 2),
    cesko = kod == "CZE"
  ) |>
  # země seřazené podle podílu elektřiny a tepla, nejvyšší nahoře
  mutate(
    zeme = fct_reorder(
      zeme,
      if_else(sektor == "Elektřina a teplo", -podil, NA),
      .fun = \(v) min(v, na.rm = TRUE)
    )
  ) |>
  arrange(zeme, sektor)
stopifnot(all(vychozi_zeme %in% skladba$zeme), !anyNA(skladba))

write_chart(
  df = skladba,
  id = "emise-sektory-srovnani",
  type = "bar",
  title = "Skladba emisí ve srovnání s vybranými zeměmi", # "Skladba emisí ve srovnání s vybranými zeměmi"
  subtitle = str_glue(
    "Emise skleníkových plynů podle sektoru v roce {rok_zemi}"
  ),
  tabs = list(
    list(id = "podil", label = "% emisí"),
    list(id = "na_obyvatele", label = "Emise na obyvatele")
  ),
  aes = list(
    list(type = "x", field = "zeme", label = "Země"),
    list(
      type = "y",
      field = "podil",
      label = "% emisí",
      format = "percent",
      tab = "podil"
    ),
    # tady řazené podle celkových emisí na obyvatele, v záložce % emisí podle podílu elektřiny a tepla
    list(
      type = "y",
      field = "na_obyvatele",
      label = "Emise na obyvatele",
      unit = "t CO₂e na obyvatele",
      tab = "na_obyvatele",
      sort = "desc"
    ),
    list(type = "fill", field = "sektor", label = "Sektor"),
    list(type = "highlight", field = "cesko")
  ),
  source = list(edgar_source, obyvatele_source),
  options = list(
    horizontal = TRUE,
    facet = TRUE,
    select_default = vychozi_zeme
  ),
  data_note = "Data EDGAR, sektory se mírně liší od české inventury: elektřina a teplo zahrnují i podnikové elektrárny a teplárny, budovy i paliva v zemědělství a doprava nezahrnuje mezinárodní lety (jen v součtu za svět, i s lodní dopravou). Bez využití půdy a lesů."
)

# ---------- (7) Mapa Evropy: emise na obyvatele, celkem a podle sektorů ----------
# Národní inventury (Eurostat: EU, Norsko, Island, Švýcarsko, Turecko), ostatní země EDGAR za stejný rok. Oproti (3) bez mezinárodních
# letů: ty by zkreslily malé země s velkými letišti a EDGAR je zemím nepřiděluje. Sektory jinak jako v (3)
sektory_crf <- c(
  CRF1A1A = "elektrina",
  CRF1A1B = "prumysl",
  CRF1A1C = "prumysl",
  CRF1A2 = "prumysl",
  CRF1B = "prumysl",
  CRF1C = "prumysl",
  CRF2 = "prumysl",
  CRF1A3 = "doprava",
  CRF1A4A = "budovy",
  CRF1A4B = "budovy",
  CRF1A4C = "zemedelstvi",
  CRF3 = "zemedelstvi",
  CRF5 = "odpady",
  TOTX4_MEMO = "celkem"
)
sektory_mapa <- c(
  celkem = "Celkem",
  elektrina = "Elektřina a teplo",
  prumysl = "Průmysl",
  doprava = "Doprava",
  budovy = "Budovy",
  zemedelstvi = "Zemědělství",
  odpady = "Odpady"
)
iso2_iso3 <- c(deframe(select(zeme_cs, iso2, iso3)), EL = "GRC")
rok_mapa <- max(inventury$year)
mapa_eurostat <- inventury |>
  filter(year == rok_mapa, crf %in% names(sektory_crf), geo != "EU27_2020") |>
  summarise(mt = sum(mt), .by = c(geo, crf)) |>
  transmute(
    kod = unname(iso2_iso3[geo]),
    sektor = unname(sektory_crf[crf]),
    mt
  ) |>
  summarise(mt = sum(mt), .by = c(kod, sektor))
kody_mapy <- map_chr(
  fromJSON("./geo/evropa.geojson", simplifyVector = FALSE)$features,
  \(f) f$properties$kod
)
mapa_edgar <- edgar |>
  filter(
    rok == rok_mapa,
    kod %in% c(kody_mapy, "SCG"),
    !kod %in% mapa_eurostat$kod
  ) |>
  mutate(
    sektor = names(sektory_mapa)[match(sektory_edgar[sektor], sektory_mapa)]
  ) |>
  summarise(mt = sum(hodnota), .by = c(kod, sektor))
mapa_edgar <- bind_rows(
  mapa_edgar,
  summarise(mapa_edgar, mt = sum(mt), .by = kod) |> mutate(sektor = "celkem")
)
mapa <- bind_rows(mapa_eurostat, mapa_edgar) |>
  inner_join(filter(obyvatele_edgar, rok == rok_mapa), by = "kod") |>
  mutate(na_obyvatele = round(mt * 1e6 / obyvatele, 2)) |>
  pivot_wider(id_cols = kod, names_from = sektor, values_from = na_obyvatele) |>
  mutate(zeme = unname(zeme_edgar[kod]))
# EDGAR má Srbsko, Černou Horu a Kosovo dohromady: na mapě mají všechny tři společnou hodnotu
mapa <- bind_rows(
  filter(mapa, kod != "SCG"),
  cross_join(
    tibble(kod = c("SRB", "MNE", "XKX")),
    select(filter(mapa, kod == "SCG"), -kod)
  )
) |>
  transmute(
    year = rok_mapa,
    kod,
    zeme,
    pick(all_of(names(sektory_mapa))),
    cesko = kod == "CZE"
  ) |>
  arrange(zeme, .locale = "cs")
stopifnot(!anyDuplicated(mapa$kod), !anyNA(mapa), all(mapa$kod %in% kody_mapy))
cat("Mapa bez dat:", setdiff(kody_mapy, mapa$kod), "\n") # ministáty, které EDGAR přičítá k sousedům

write_chart(
  df = mapa,
  id = "emise-mapa",
  type = "map",
  title = "Srovnání emisí v Evropě", # "Emise na obyvatele v Evropě"
  subtitle = str_glue(
    "Emise skleníkových plynů na obyvatele podle sektoru v roce {rok_mapa}"
  ),
  tabs = unname(imap(sektory_mapa, \(nazev, id) list(id = id, label = nazev))),
  aes = c(
    list(list(
      type = "geometry",
      field = "kod",
      labeller = "zeme",
      label = "Země"
    )),
    unname(imap(sektory_mapa, \(nazev, id) {
      c(
        list(
          type = "fill",
          field = id,
          label = nazev,
          unit = "t CO₂e na obyvatele",
          tab = id
        ),
        # Lucembursko (5,8 t: palivo prodané cizím řidičům) by jinak zakrylo rozdíly mezi ostatními
        if (id == "doprava") list(fill_domain = c(0, 3))
      )
    })),
    list(list(type = "highlight", field = "cesko"))
  ),
  source = list(inventura_source, edgar_source, obyvatele_source),
  geo_sources = list(
    "evropa.geojson" = list(
      name = "Eurostat GISCO",
      dataset = "Hranice států (2024) © EuroGeographics",
      url = "https://ec.europa.eu/eurostat/web/gisco/geodata/administrative-units/countries"
    )
  ),
  options = list(geo = "evropa.geojson", geo_key = "kod"),
  data_note = "Emise vzniklé na území země, bez využití půdy a lesů a bez mezinárodních letů a lodní dopravy. EU, Norsko, Island, Švýcarsko a Turecko: národní inventury (Eurostat), ostatní země odhady EDGAR. Srbsko, Černá Hora a Kosovo mají společný údaj."
)
