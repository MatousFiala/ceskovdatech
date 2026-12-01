library(tidyverse)
source("./R/utils.R")

# Energetika: primární a konečná spotřeba, energetická bilance (Sankey), sektory, náročnost HDP, domácnosti a vytápění,
# elektřina, ceny. Pracovní verze: grafy k výběru, texty jsou provizorní.

src <- function(name, dataset, url) list(name = name, dataset = dataset, url = url, retrieved = format(Sys.Date()))
es_src <- function(dataset, code) src("Eurostat", str_glue("{dataset} ({code})"), str_glue("https://ec.europa.eu/eurostat/databrowser/view/{code}/default/table"))
bal_src <- es_src("Complete energy balances", "nrg_bal_c")
owid_src <- src("Our World in Data", "Energy dataset (Energy Institute – Statistical Review of World Energy, Ember, EIA)", "https://github.com/owid/energy-data")
pfu_src <- src("University of Leeds", "Country-Level Primary-Final-Useful energy and exergy database v1.2", "https://doi.org/10.5518/1199")
wdi_src <- src("Světová banka", "GDP per capita, PPP (constant 2021 international $)", "https://data.worldbank.org/indicator/NY.GDP.PCAP.PP.KD")
ec_src <- src("Energy-Charts", "Public net electricity generation, Czech Republic (Fraunhofer ISE, data ENTSO-E)", "https://www.energy-charts.info/?l=en&c=CZ")
sldb_src <- src("ČSÚ", "Sčítání 2021, otevřená data (obydlené byty podle vytápění a energie)", "https://csu.gov.cz/produkty/vysledky-scitani-2021-otevrena-data")
energo_src <- src("ČSÚ", "Spotřeba paliv a energií v domácnostech – ENERGO 2021, tab. 2-1", "https://csu.gov.cz/produkty/spotreba-paliv-a-energii-v-domacnostech-energo-2021")
substituce_note <- "Primární energie podle Energy Institute a Our World in Data, tzv. substituční metodou: elektřina z jádra, vody, větru a slunce se přepočítává na množství fosilních paliv, které by bylo potřeba na její výrobu v tepelné elektrárně (účinnost asi 40 %)."
tj_twh <- 1 / 3600 # TJ -> TWh
tj_pj <- 1 / 1000

zeme_owid <- c("Czechia" = "Česko", "Slovakia" = "Slovensko", "Poland" = "Polsko", "Germany" = "Německo", "Austria" = "Rakousko",
               "France" = "Francie", "Sweden" = "Švédsko", "United Kingdom" = "Spojené království", "European Union (27)" = "EU",
               "United States" = "USA", "China" = "Čína", "India" = "Indie", "World" = "Svět")
zeme_eu <- c(AT = "Rakousko", BE = "Belgie", BG = "Bulharsko", CY = "Kypr", CZ = "Česko", DE = "Německo", DK = "Dánsko",
             EE = "Estonsko", EL = "Řecko", ES = "Španělsko", FI = "Finsko", FR = "Francie", HR = "Chorvatsko", HU = "Maďarsko",
             IE = "Irsko", IT = "Itálie", LT = "Litva", LU = "Lucembursko", LV = "Lotyšsko", MT = "Malta", NL = "Nizozemsko",
             PL = "Polsko", PT = "Portugalsko", RO = "Rumunsko", SE = "Švédsko", SI = "Slovinsko", SK = "Slovensko", EU27_2020 = "EU")
zeme_mimo_eu <- c(NO = "Norsko", IS = "Island", UK = "Spojené království", UA = "Ukrajina", RS = "Srbsko", TR = "Turecko",
                  AL = "Albánie", BA = "Bosna a Hercegovina", ME = "Černá Hora", MK = "Severní Makedonie", MD = "Moldavsko",
                  GE = "Gruzie", XK = "Kosovo")
# Barvy zdrojů, stejné ve všech grafech
barvy <- list("Uhlí" = "#5b4a3f", "Hnědé uhlí" = "#5b4a3f", "Černé uhlí" = "#2b2b2b", "Ropa" = "#8c6d9e", "Ropné produkty" = "#8c6d9e",
              "Zemní plyn" = "#e08a2c", "Jádro" = "#c43d5c", "Voda" = "#2f6db5", "Vítr" = "#4fb3bf", "Slunce" = "#f2c12e",
              "Biomasa a biopaliva" = "#3f8f4a", "Obnovitelné zdroje" = "#3f8f4a", "Ostatní obnovitelné" = "#8cc084",
              "Elektřina" = "#2f6db5", "Teplo (dálkové)" = "#d6453d", "Odpady a ostatní" = "#a8a29a", "Ostatní" = "#a8a29a")

owid <- read_csv("./data/owid_energy.csv", guess_max = 1e5, show_col_types = FALSE)
bal <- read_csv("./data/eurostat_nrg_bal_c_cz.csv", show_col_types = FALSE) |> select(nrg_bal, siec, year = time, tj = values)
b <- function(nb, s = "TOTAL") bal |> filter(nrg_bal %in% nb, siec %in% s)
posledni_rok <- max(bal$year)

# ---------- (1) Primární energie ČR od 1965 ----------
prim <- owid |>
    filter(country == "Czechia", !is.na(primary_energy_consumption)) |>
    transmute(year, zdroj = "Energy Institute (substituční metoda)", twh = primary_energy_consumption, na_osobu = energy_per_capita / 1000) |>
    bind_rows(b("GIC") |> transmute(year, zdroj = "Eurostat (hrubá domácí spotřeba)", twh = tj * tj_twh))
write_chart(
    df = prim,
    id = "energetika-primarni",
    type = "line",
    title = "Spotřeba primární energie",
    subtitle = "Spotřeba primární energie v Česku",
    tabs = list(list(id = "celkem", label = "Celkem (TWh)"), list(id = "osoba", label = "Na obyvatele (MWh)")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "twh", label = "Primární energie", unit = "TWh", tab = "celkem"),
        list(type = "y", field = "na_osobu", label = "Primární energie na obyvatele", unit = "MWh", tab = "osoba"),
        list(type = "colour", field = "zdroj", label = "Zdroj")
    ),
    source = list(owid_src, bal_src),
    data_note = str_c(substituce_note, " Eurostat počítá jádro podle tepla z reaktoru (účinnost 33 %) a vodu, vítr a slunce podle vyrobené elektřiny, proto vychází jinak.")
)

# ---------- (3) Primární energie na obyvatele, srovnání zemí ----------
rok_owid <- owid |> filter(country == "Czechia", !is.na(energy_per_capita)) |> pull(year) |> max()
zeme_eu_owid <- c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany",
                  "Greece", "Hungary", "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg", "Netherlands", "Poland", "Portugal",
                  "Romania", "Slovakia", "Slovenia", "Spain", "Sweden")
nazvy_owid <- c(zeme_owid, "Belgium" = "Belgie", "Bulgaria" = "Bulharsko", "Croatia" = "Chorvatsko", "Cyprus" = "Kypr",
                "Denmark" = "Dánsko", "Estonia" = "Estonsko", "Finland" = "Finsko", "Greece" = "Řecko", "Hungary" = "Maďarsko",
                "Ireland" = "Irsko", "Italy" = "Itálie", "Latvia" = "Lotyšsko", "Lithuania" = "Litva", "Luxembourg" = "Lucembursko",
                "Netherlands" = "Nizozemsko", "Portugal" = "Portugalsko", "Romania" = "Rumunsko", "Slovenia" = "Slovinsko",
                "Spain" = "Španělsko", "Norway" = "Norsko", "Japan" = "Japonsko", "South Korea" = "Jižní Korea", "Russia" = "Rusko",
                "Canada" = "Kanada", "Australia" = "Austrálie", "Brazil" = "Brazílie")
osoba_srov <- owid |>
    filter(year == rok_owid, country %in% c(zeme_eu_owid, names(zeme_owid), "Norway", "Japan", "South Korea", "Russia", "Canada", "Australia", "Brazil")) |>
    transmute(zeme = nazvy_owid[country], mwh = energy_per_capita / 1000, cesko = zeme == "Česko") |>
    filter(!is.na(mwh))
write_chart(
    df = osoba_srov,
    id = "energetika-primarni-osoba-srovnani",
    type = "bar",
    title = "Primární energie na obyvatele ve světě",
    subtitle = str_glue("Spotřeba primární energie na obyvatele, {rok_owid}"),
    aes = list(
        list(type = "x", field = "zeme", label = "Země"),
        list(type = "y", field = "mwh", label = "Primární energie na obyvatele", unit = "MWh"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(owid_src),
    options = list(sort = "desc", horizontal = TRUE, height = 640),
    data_note = substituce_note
)

# ---------- (4, 5) Primární energie podle zdrojů ----------
zdroje_owid <- c(coal = "Uhlí", oil = "Ropa", gas = "Zemní plyn", nuclear = "Jádro", hydro = "Voda", wind = "Vítr", solar = "Slunce",
                 biofuel = "Biomasa a biopaliva", other_renewable = "Ostatní obnovitelné")
mix <- owid |>
    select(country, year, all_of(str_c(names(zdroje_owid), "_consumption"))) |>
    pivot_longer(-c(country, year), names_to = "zdroj", values_to = "twh") |>
    mutate(zdroj = factor(zdroje_owid[str_remove(zdroj, "_consumption")], levels = zdroje_owid)) |>
    filter(!is.na(twh)) |>
    mutate(podil = twh / sum(twh), .by = c(country, year)) |>
    arrange(country, year, zdroj)
write_chart(
    df = mix |> filter(country == "Czechia") |> select(-country),
    id = "energetika-primarni-zdroje",
    type = "bar",
    title = "Zdroje primární energie",
    subtitle = "Spotřeba primární energie v Česku podle zdroje",
    tabs = list(list(id = "twh", label = "TWh"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "twh", label = "Primární energie", unit = "TWh", tab = "twh"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "zdroj", label = "Zdroj", colours = barvy)
    ),
    source = list(owid_src),
    data_note = str_c(substituce_note, " Ostatní obnovitelné: geotermální energie, biomasa a odpady v elektrárnách a další.")
)
mix_srov <- mix |>
    filter(year == rok_owid, country %in% c("Czechia", "Slovakia", "Poland", "Germany", "Austria", "France", "Sweden",
                                            "United Kingdom", "European Union (27)", "United States", "China", "India", "World")) |>
    mutate(zeme = factor(zeme_owid[country], levels = zeme_owid), cesko = zeme == "Česko") |>
    arrange(zeme, zdroj) |>
    select(zeme, zdroj, twh, podil, cesko)
write_chart(
    df = mix_srov,
    id = "energetika-primarni-zdroje-srovnani",
    type = "bar",
    title = "Zdroje primární energie ve srovnání zemí",
    subtitle = str_glue("Podíl zdrojů na spotřebě primární energie, {rok_owid}"),
    aes = list(
        list(type = "x", field = "zeme", label = "Země"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent"),
        list(type = "fill", field = "zdroj", label = "Zdroj", colours = barvy),
        list(type = "highlight", field = "cesko")
    ),
    source = list(owid_src),
    options = list(horizontal = TRUE),
    data_note = substituce_note
)

# ---------- (10) Energetická bilance jako Sankeyův diagram ----------
# Toky v PJ z úplné energetické bilance Eurostatu (metoda fyzikálního obsahu). Primární zdroj = hrubá domácí spotřeba
# (GIC) skupiny paliv. Z ní jde: vstup do elektráren a tepláren (TI_EHG_E), přímá konečná spotřeba (FC_E),
# neenergetické využití (FC_NE) a zbytek (rafinerie, koksovny, vlastní spotřeba energetiky, ztráty, statistický rozdíl).
# Elektřina a teplo z elektráren (TO_EHG) jdou do konečné spotřeby, rozdíl = vlastní spotřeba, ztráty a saldo vývozu.
skupiny <- list(
    "Uhlí" = c("C0000X0350-0370", "C0350-0370", "P1000", "S2000"),
    "Ropa" = "O4000XBIO",
    "Zemní plyn" = "G3000",
    "Jádro" = "N900H",
    "Obnovitelné zdroje" = "RA000",
    "Odpady a ostatní" = "W6100_6220"
)
konecne_nazvy <- c("Uhlí" = "Uhlí a koks", "Ropa" = "Ropné produkty", "Zemní plyn" = "Zemní plyn ", "Obnovitelné zdroje" = "Biomasa a ost. OZE",
                   "Odpady a ostatní" = "Odpady")
sektory <- c(FC_IND_E = "Průmysl", FC_TRA_E = "Doprava", FC_OTH_HH_E = "Domácnosti", FC_OTH_CP_E = "Služby", ZBYTEK = "Zemědělství a ostatní")
ztrata_barva <- "#c9c5bc"
val <- function(rok, nb, s) sum(bal$tj[bal$year == rok & bal$nrg_bal %in% nb & bal$siec %in% s]) * tj_pj
sektory_toky <- function(rok, s) { # konečná spotřeba nositele s podle sektorů
    v <- map_dbl(names(sektory)[1:4], \(nb) val(rok, nb, s))
    c(v, val(rok, "FC_E", s) - sum(v)) |> set_names(sektory)
}
sankey_toky <- function(rok, detail = 2) {
    links <- tibble(source = character(), target = character(), value = numeric())
    add <- function(s, t, v) links <<- add_row(links, source = s, target = t, value = v)
    vstup_ehg <- 0
    for (z in names(skupiny)) {
        s <- skupiny[[z]]
        gic <- val(rok, "GIC", s); ehg <- val(rok, "TI_EHG_E", s); fc <- val(rok, "FC_E", s); ne <- val(rok, "FC_NE", s)
        if (detail == 1) {
            add(z, "Hrubá domácí spotřeba", gic)
        } else {
            add(z, "Elektrárny a teplárny", ehg); vstup_ehg <- vstup_ehg + ehg
            if (z != "Jádro") add(z, konecne_nazvy[[z]], fc)
            add(z, "Neenergetické využití", ne)
            add(z, "Rafinerie, vlastní spotřeba a ztráty", gic - ehg - fc - ne)
        }
    }
    el_vyroba <- val(rok, "TO_EHG", "E7000"); el_fc <- val(rok, "FC_E", "E7000"); saldo <- -val(rok, "GIC", "E7000")
    tep_vyroba <- val(rok, "TO_EHG", "H8000"); tep_fc <- val(rok, "FC_E", "H8000")
    fc_total <- val(rok, "FC_E", "TOTAL")
    if (detail == 1) {
        if (saldo < 0) add("Dovoz elektřiny", "Hrubá domácí spotřeba", -saldo)
        add("Hrubá domácí spotřeba", "Konečná spotřeba", fc_total)
        add("Hrubá domácí spotřeba", "Neenergetické využití", val(rok, "FC_NE", "TOTAL"))
        if (saldo > 0) add("Hrubá domácí spotřeba", "Vývoz elektřiny (saldo)", saldo)
        add("Hrubá domácí spotřeba", "Ztráty přeměny a vlastní spotřeba energetiky",
            val(rok, "GIC", "TOTAL") + max(-saldo, 0) - fc_total - val(rok, "FC_NE", "TOTAL") - max(saldo, 0))
        for (nb in names(sektory)[1:4]) add("Konečná spotřeba", sektory[[nb]], val(rok, nb, "TOTAL"))
        add("Konečná spotřeba", sektory[["ZBYTEK"]], fc_total - sum(map_dbl(names(sektory)[1:4], \(nb) val(rok, nb, "TOTAL"))))
    } else {
        add("Elektrárny a teplárny", "Elektřina", el_vyroba)
        add("Elektrárny a teplárny", "Teplo (dálkové)", tep_vyroba)
        add("Elektrárny a teplárny", "Ztráty přeměny v elektrárnách", vstup_ehg - el_vyroba - tep_vyroba)
        if (saldo < 0) add("Dovoz elektřiny (saldo)", "Elektřina", -saldo)
        if (saldo > 0) add("Elektřina", "Vývoz elektřiny (saldo)", saldo)
        add("Elektřina", "Vlastní spotřeba a ztráty v sítích", el_vyroba - max(saldo, 0) + max(-saldo, 0) - el_fc)
        add("Teplo (dálkové)", "Vlastní spotřeba a ztráty v sítích", tep_vyroba - tep_fc)
        nositele <- c(list("Elektřina" = "E7000", "Teplo (dálkové)" = "H8000"),
                      set_names(skupiny[names(konecne_nazvy)], konecne_nazvy))
        for (n in names(nositele)) {
            st <- sektory_toky(rok, nositele[[n]])
            if (detail == 3) for (k in names(st)) add(n, k, st[[k]]) else for (k in names(st)) add(n, k, st[[k]])
        }
        if (detail == 3) {
            # domácnosti podle účelu (nrg_d_hhq), doprava podle druhu, průmysl podle odvětví
            hh <- read_csv("./data/eurostat_nrg_d_hhq.csv", show_col_types = FALSE) |> filter(geo == "CZ", time == min(rok, max(time)), siec == "TOTAL")
            ucely <- c(FC_OTH_HH_E_SH = "Vytápění", FC_OTH_HH_E_WH = "Ohřev vody", FC_OTH_HH_E_CK = "Vaření",
                       FC_OTH_HH_E_LE = "Osvětlení a spotřebiče", FC_OTH_HH_E_SC = "Ostatní (domácnosti)", FC_OTH_HH_E_OE = "Ostatní (domácnosti)")
            hh_tot <- sum(hh$values[hh$nrg_bal == "FC_OTH_HH_E"]); hh_bal <- val(rok, "FC_OTH_HH_E", "TOTAL")
            hh |> filter(nrg_bal %in% names(ucely)) |> summarise(v = sum(values) / hh_tot * hh_bal, .by = nrg_bal) |>
                mutate(u = ucely[nrg_bal]) |> summarise(v = sum(v), .by = u) |> pwalk(\(u, v) add("Domácnosti", u, v))
            doprava <- c(FC_TRA_ROAD_E = "Silniční doprava", FC_TRA_RAIL_E = "Železnice", FC_TRA_DAVI_E = "Ostatní doprava",
                         FC_TRA_DNAVI_E = "Ostatní doprava", FC_TRA_PIPE_E = "Ostatní doprava", FC_TRA_NSP_E = "Ostatní doprava")
            tibble(nb = names(doprava), u = doprava) |> mutate(v = map_dbl(nb, \(x) val(rok, x, "TOTAL"))) |>
                summarise(v = sum(v), .by = u) |> pwalk(\(u, v) add("Doprava", u, v))
            prumysl <- c(FC_IND_IS_E = "Železo a ocel", FC_IND_CPC_E = "Chemie", FC_IND_NMM_E = "Cement, sklo, keramika",
                         FC_IND_FBT_E = "Potraviny", FC_IND_MAC_E = "Strojírenství", FC_IND_TE_E = "Strojírenství",
                         FC_IND_PPP_E = "Papír a tisk")
            pr <- tibble(nb = names(prumysl), u = prumysl) |> mutate(v = map_dbl(nb, \(x) val(rok, x, "TOTAL"))) |> summarise(v = sum(v), .by = u)
            pwalk(pr, \(u, v) add("Průmysl", u, v))
            add("Průmysl", "Ostatní průmysl", val(rok, "FC_IND_E", "TOTAL") - sum(pr$v))
        }
    }
    links |> filter(value > 0.5) |> summarise(value = sum(value), .by = c(source, target))
}
write_sankey <- function(links, id, title, subtitle, columns, note) {
    nodes <- tibble(id = unique(c(links$source, links$target))) |>
        mutate(col = map_int(id, \(n) { for (i in seq_along(columns)) if (n %in% columns[[i]]) return(i - 1L); NA_integer_ }),
               order = map_int(id, \(n) match(n, unlist(columns))),
               colour = map_chr(id, \(n) barvy[[n]] %||% if (str_detect(n, "ztrát|Ztrát|Vývoz|Neenerget|Rafinerie")) ztrata_barva else "#6b7a8f"),
               loss = str_detect(id, "ztrát|Ztrát|Vývoz|Neenerget|Rafinerie"))
    stopifnot("Uzly bez sloupce" = !anyNA(nodes$col))
    nodes <- arrange(nodes, order) |> select(-order)
    write_json(list(id = id, type = "sankey", title = title, subtitle = subtitle, unit = "PJ",
                    nodes = nodes, links = links |> mutate(value = round(value, 1)),
                    source = list(bal_src, es_src("Households energy consumption by end use", "nrg_d_hhq")), data_note = note),
               str_glue("chart_data/{id}.json"), auto_unbox = TRUE, pretty = TRUE)
    write_csv(links, str_glue("chart_data/{id}.csv"))
}
sankey_note <- "Energetická bilance Eurostatu (metoda fyzikálního obsahu): jádro se počítá jako teplo z reaktoru, voda, vítr a slunce jako vyrobená elektřina. Elektrárny a teplárny zahrnují i závodní a výtopny. Rafinerie, vlastní spotřeba a ztráty: zbytek bilance paliva po odečtení vstupu do elektráren, konečné a neenergetické spotřeby (zpracování ropy a uhlí, vlastní spotřeba těžby a rafinerií, ztráty v rozvodech, změna zásob a statistický rozdíl)."
zdroje_sloupec <- c(names(skupiny), "Dovoz elektřiny", "Dovoz elektřiny (saldo)")
sektory_sloupec <- unname(sektory)
ztraty2 <- c("Ztráty přeměny v elektrárnách", "Rafinerie, vlastní spotřeba a ztráty", "Neenergetické využití")
nositele_sloupec <- c("Elektřina", "Teplo (dálkové)", unname(konecne_nazvy), "Ztráty přeměny v elektrárnách")
write_sankey(sankey_toky(posledni_rok, 1), "energetika-sankey-1",
             "Od primární ke konečné energii", str_glue("Energetická bilance Česka, {posledni_rok} (PJ): zjednodušená"),
             list(zdroje_sloupec, "Hrubá domácí spotřeba",
                  c("Konečná spotřeba", "Ztráty přeměny a vlastní spotřeba energetiky", "Neenergetické využití", "Vývoz elektřiny (saldo)"),
                  sektory_sloupec), sankey_note)
sloupce2 <- list(zdroje_sloupec, c("Elektrárny a teplárny", "Rafinerie, vlastní spotřeba a ztráty", "Neenergetické využití"),
                 nositele_sloupec, c(sektory_sloupec, "Vývoz elektřiny (saldo)", "Vlastní spotřeba a ztráty v sítích"))
for (rok in c(1990, posledni_rok)) {
    write_sankey(sankey_toky(rok, 2), str_glue("energetika-sankey-2-{rok}"),
                 "Od primární ke konečné energii", str_glue("Energetická bilance Česka, {rok} (PJ): zdroje, přeměna, nositelé, sektory"),
                 sloupce2, sankey_note)
}
write_sankey(sankey_toky(posledni_rok, 3), "energetika-sankey-3",
             "Od primární ke konečné energii", str_glue("Energetická bilance Česka, {posledni_rok} (PJ): podrobně, včetně účelu spotřeby"),
             c(sloupce2, list(c("Vytápění", "Ohřev vody", "Vaření", "Osvětlení a spotřebiče", "Ostatní (domácnosti)",
                                "Silniční doprava", "Železnice", "Ostatní doprava",
                                "Železo a ocel", "Chemie", "Cement, sklo, keramika", "Potraviny", "Strojírenství", "Papír a tisk", "Ostatní průmysl"))),
             str_c(sankey_note, " Domácnosti podle účelu: podíly z datové sady nrg_d_hhq."))

# ---------- (11) Primární a konečná spotřeba ----------
pk <- b(c("GIC", "FC_E", "FC_NE")) |>
    mutate(pj = tj * tj_pj, ukazatel = recode(nrg_bal, GIC = "Hrubá domácí spotřeba (primární)", FC_E = "Konečná spotřeba (energetická)",
                                              FC_NE = "Neenergetické využití")) |>
    mutate(podil = pj / pj[nrg_bal == "GIC"], .by = year) |>
    mutate(podil = if_else(nrg_bal == "GIC", NA, podil)) |>
    select(year, ukazatel, pj, podil)
write_chart(
    df = pk,
    id = "energetika-primarni-konecna",
    type = "line",
    title = "Primární a konečná energie",
    subtitle = "Hrubá domácí spotřeba a konečná spotřeba energie v Česku (PJ)",
    tabs = list(list(id = "pj", label = "PJ"), list(id = "podil", label = "Podíl na primární")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Energie", unit = "PJ", tab = "pj"),
        list(type = "y", field = "podil", label = "Podíl na hrubé domácí spotřebě", format = "percent", tab = "podil"),
        list(type = "colour", field = "ukazatel", label = "Ukazatel", colours = list("Hrubá domácí spotřeba (primární)" = "#5b4a3f"))
    ),
    source = list(bal_src),
    data_note = "Rozdíl mezi primární a konečnou spotřebou tvoří hlavně ztráty při výrobě elektřiny a tepla, vlastní spotřeba energetiky, ztráty v sítích a neenergetické využití (např. ropa a plyn jako surovina pro chemii)."
)

# ---------- (13) Primární, konečná a užitečná exergie ----------
pfu <- read_csv("./data/clpfu_agg_eta_pfu.csv", show_col_types = FALSE)
pfu_zeme <- c(CZE = "Česko", SVK = "Slovensko", POL = "Polsko", DEU = "Německo", AUT = "Rakousko", FRA = "Francie",
              GBR = "Spojené království", USA = "USA", CHN = "Čína", IND = "Indie")
pfu_cz <- pfu |>
    filter(Country == "CZE") |>
    transmute(year = Year, `Primární` = EX.p, `Konečná` = EX.f, `Užitečná` = EX.u) |>
    pivot_longer(-year, names_to = "stupen", values_to = "pj") |>
    mutate(pj = pj / 1000)
pfu_eta <- pfu |>
    filter(Country %in% names(pfu_zeme)) |>
    transmute(year = Year, zeme = factor(pfu_zeme[Country], levels = pfu_zeme), eta_pu, eta_fu, cesko = zeme == "Česko") |>
    arrange(zeme, year)
write_chart(
    df = bind_rows(pfu_cz, pfu_eta),
    id = "energetika-uzitecna",
    type = "line",
    title = "Kolik energie se opravdu využije",
    subtitle = "Primární, konečná a [užitečná::Energie, která skutečně vykoná práci: teplo v místnosti, pohyb auta, světlo. Měřeno jako exergie, tedy schopnost konat práci] exergie v Česku a účinnost přeměny",
    tabs = list(list(id = "pj", label = "Česko (PJ)"), list(id = "eta_pu", label = "Účinnost primární → užitečná"),
                list(id = "eta_fu", label = "Účinnost konečná → užitečná")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Exergie", unit = "PJ", tab = "pj"),
        list(type = "colour", field = "stupen", label = "Stupeň", tab = "pj"),
        list(type = "y", field = "eta_pu", label = "Účinnost primární → užitečná", format = "percent", tab = "eta_pu"),
        list(type = "y", field = "eta_fu", label = "Účinnost konečná → užitečná", format = "percent", tab = "eta_fu"),
        list(type = "colour", field = "zeme", label = "Země", tab = "eta_pu"),
        list(type = "colour", field = "zeme", label = "Země", tab = "eta_fu"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(pfu_src),
    data_note = "Exergie je část energie, která může konat práci; u paliv a elektřiny se téměř rovná energii, u nízkoteplotního tepla (vytápění) je mnohem menší. Proto je užitečná exergie jen asi desetina primární. Databáze vychází z energetických bilancí IEA, metoda fyzikálního obsahu."
)

# ---------- (17, 19) Konečná spotřeba podle sektorů a podle nositelů ----------
sektory_ts <- map(names(sektory)[1:4], \(nb) b(nb) |> mutate(sektor = sektory[[nb]])) |> list_rbind() |>
    bind_rows(b("FC_E") |> mutate(sektor = "FC_E")) |>
    select(year, sektor, tj) |>
    pivot_wider(names_from = sektor, values_from = tj) |>
    mutate(`Zemědělství a ostatní` = FC_E - Průmysl - Doprava - Domácnosti - Služby) |>
    select(-FC_E) |>
    pivot_longer(-year, names_to = "sektor", values_to = "tj") |>
    mutate(sektor = factor(sektor, levels = sektory), pj = tj * tj_pj, podil = tj / sum(tj), .by = year) |>
    arrange(year, sektor) |> select(-tj)
write_chart(
    df = sektory_ts,
    id = "energetika-konecna-sektory",
    type = "bar",
    title = "Kdo spotřebovává energii",
    subtitle = "Konečná spotřeba energie v Česku podle sektorů",
    tabs = list(list(id = "pj", label = "PJ"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Konečná spotřeba", unit = "PJ", tab = "pj"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "sektor", label = "Sektor")
    ),
    source = list(bal_src),
    data_note = "Konečná spotřeba pro energetické účely (bez neenergetického využití). Doprava bez mezinárodní letecké dopravy."
)
nositele <- c(list("Elektřina" = "E7000", "Teplo (dálkové)" = "H8000", "Zemní plyn" = "G3000", "Ropné produkty" = "O4000XBIO",
                   "Uhlí" = skupiny[["Uhlí"]], "Obnovitelné zdroje" = "RA000", "Odpady a ostatní" = "W6100_6220"))
nositele_ts <- imap(nositele, \(s, n) b("FC_E", s) |> summarise(tj = sum(tj), .by = year) |> mutate(nositel = n)) |>
    list_rbind() |>
    mutate(nositel = factor(nositel, levels = names(nositele)), pj = tj * tj_pj, podil = tj / sum(tj), .by = year) |>
    arrange(year, nositel) |> select(-tj)
write_chart(
    df = nositele_ts,
    id = "energetika-konecna-nositele",
    type = "bar",
    title = "V jaké podobě energii spotřebováváme",
    subtitle = "Konečná spotřeba energie v Česku podle paliva a druhu energie",
    tabs = list(list(id = "pj", label = "PJ"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Konečná spotřeba", unit = "PJ", tab = "pj"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "nositel", label = "Nositel energie", colours = barvy)
    ),
    source = list(bal_src),
    data_note = "Obnovitelné zdroje v konečné spotřebě: hlavně dřevo a jiná biomasa, biopaliva v dopravě, teplo z okolí pro tepelná čerpadla a solární teplo. Uhlí včetně koksu a koksárenského plynu."
)

# ---------- (21) Sektory ve srovnání zemí ----------
sekt_srov <- read_csv("./data/eurostat_nrg_bal_c_sektory.csv", show_col_types = FALSE) |>
    filter(time == max(time), geo %in% c(names(zeme_eu), names(zeme_mimo_eu))) |>
    select(geo, nrg_bal, values) |>
    pivot_wider(names_from = nrg_bal, values_from = values) |>
    transmute(geo, `Průmysl` = FC_IND_E, Doprava = FC_TRA_E, `Domácnosti` = FC_OTH_HH_E, `Služby` = FC_OTH_CP_E,
              `Zemědělství a ostatní` = FC_OTH_E - FC_OTH_HH_E - FC_OTH_CP_E, celkem = FC_E) |>
    filter(!is.na(celkem)) |>
    mutate(zeme = c(zeme_eu, zeme_mimo_eu)[geo], cesko = geo == "CZ", prumysl_podil = `Průmysl` / celkem) |>
    arrange(desc(prumysl_podil)) |>
    pivot_longer(c(`Průmysl`, Doprava, `Domácnosti`, `Služby`, `Zemědělství a ostatní`), names_to = "sektor", values_to = "tj") |>
    mutate(podil = tj / celkem, sektor = factor(sektor, levels = sektory)) |>
    select(zeme, sektor, podil, cesko)
write_chart(
    df = sekt_srov,
    id = "energetika-sektory-srovnani",
    type = "bar",
    title = "Spotřeba podle sektorů v Evropě",
    subtitle = str_glue("Podíl sektorů na konečné spotřebě energie, {max(bal$year)}; seřazeno podle podílu průmyslu"),
    aes = list(
        list(type = "x", field = "zeme", label = "Země"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent"),
        list(type = "fill", field = "sektor", label = "Sektor"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(bal_src),
    options = list(horizontal = TRUE, height = 760),
    data_note = "Konečná spotřeba pro energetické účely. Doprava bez mezinárodní letecké dopravy."
)

# ---------- (22) Průmysl podle odvětví ----------
odvetvi <- c(FC_IND_IS_E = "Železo a ocel", FC_IND_CPC_E = "Chemie a petrochemie", FC_IND_NMM_E = "Cement, sklo, keramika",
             FC_IND_MAC_E = "Strojírenství a auta", FC_IND_TE_E = "Strojírenství a auta", FC_IND_FBT_E = "Potraviny a nápoje",
             FC_IND_PPP_E = "Papír a tisk", FC_IND_WP_E = "Dřevo", FC_IND_NFM_E = "Ostatní průmysl", FC_IND_MQ_E = "Ostatní průmysl",
             FC_IND_CON_E = "Ostatní průmysl", FC_IND_TL_E = "Ostatní průmysl", FC_IND_NSP_E = "Ostatní průmysl")
prumysl_ts <- b(names(odvetvi)) |>
    mutate(odvetvi = factor(odvetvi[nrg_bal], levels = unique(odvetvi))) |>
    summarise(pj = sum(tj) * tj_pj, .by = c(year, odvetvi)) |>
    arrange(year, odvetvi)
write_chart(
    df = prumysl_ts,
    id = "energetika-prumysl-odvetvi",
    type = "bar",
    title = "Energie v průmyslu",
    subtitle = "Konečná spotřeba energie v průmyslu podle odvětví (PJ)",
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Konečná spotřeba", unit = "PJ"),
        list(type = "fill", field = "odvetvi", label = "Odvětví")
    ),
    source = list(bal_src),
    data_note = "Bez paliv použitých jako surovina (neenergetické využití) a bez koksu spotřebovaného ve vysokých pecích, který bilance vede jako přeměnu."
)

# ---------- (24) Doprava podle paliv ----------
paliva_doprava <- c(O4671XR5220B = "Nafta", O4652XR5210B = "Benzín", R5220B = "Biopaliva", R5210B = "Biopaliva", R5220P = "Biopaliva",
                    R5210P = "Biopaliva", R5230B = "Biopaliva", R5290 = "Biopaliva", O4630 = "LPG", G3000 = "Zemní plyn (CNG, LNG)",
                    E7000 = "Elektřina", O4661XR5230B = "Letecký petrolej", O4699 = "Ostatní")
doprava_ts <- b("FC_TRA_E", names(paliva_doprava)) |>
    mutate(palivo = factor(paliva_doprava[siec], levels = unique(paliva_doprava))) |>
    summarise(pj = sum(tj) * tj_pj, .by = c(year, palivo)) |>
    mutate(podil = pj / sum(pj), .by = year) |>
    arrange(year, palivo)
write_chart(
    df = doprava_ts,
    id = "energetika-doprava-paliva",
    type = "bar",
    title = "Čím jezdíme",
    subtitle = "Konečná spotřeba energie v dopravě podle paliva",
    tabs = list(list(id = "pj", label = "PJ"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Spotřeba", unit = "PJ", tab = "pj"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "palivo", label = "Palivo",
             colours = list("Nafta" = "#2b2b2b", "Benzín" = "#8c6d9e", "Biopaliva" = "#3f8f4a", "Elektřina" = "#2f6db5", "Zemní plyn (CNG, LNG)" = "#e08a2c"))
    ),
    source = list(bal_src),
    data_note = "Nafta a benzín bez přimíchaných biopaliv, ta jsou zvlášť. Letecký petrolej jen vnitrostátní lety; mezinárodní letectví bilance do dopravy nepočítá."
)

# ---------- (25, 26) Energetická náročnost HDP ----------
wdi <- read_csv("./data/wdi_gdp_pc_ppp.csv", show_col_types = FALSE)
naroc_zeme <- c(CZE = "Česko", SVK = "Slovensko", POL = "Polsko", DEU = "Německo", AUT = "Rakousko", FRA = "Francie",
                SWE = "Švédsko", GBR = "Spojené království", USA = "USA", CHN = "Čína", IND = "Indie", WLD = "Svět")
naroc <- owid |>
    filter(iso_code %in% names(naroc_zeme) | country == "World") |>
    mutate(iso_code = if_else(country == "World", "WLD", iso_code)) |>
    select(iso_code, year, energy_per_capita) |>
    inner_join(wdi |> select(iso_code = iso3c, year, gdp_pc_ppp), by = c("iso_code", "year")) |>
    filter(!is.na(energy_per_capita), !is.na(gdp_pc_ppp)) |>
    transmute(year, zeme = factor(naroc_zeme[iso_code], levels = naroc_zeme), kwh_usd = energy_per_capita / gdp_pc_ppp, cesko = zeme == "Česko") |>
    arrange(zeme, year)
write_chart(
    df = naroc,
    id = "energetika-narocnost",
    type = "line",
    title = "Energetická náročnost ekonomiky",
    subtitle = "Primární energie na 1 dolar HDP ([v paritě kupní síly::Přepočet podle cenových hladin], stálé ceny 2021)",
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "kwh_usd", label = "Primární energie na dolar HDP", unit = "kWh"),
        list(type = "colour", field = "zeme", label = "Země"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(owid_src, wdi_src),
    options = list(facet = TRUE, facet_scale = "shared", y_zero = TRUE),
    data_note = substituce_note
)
ei <- read_csv("./data/eurostat_nrg_ind_ei.csv", show_col_types = FALSE)
rok_ei <- ei |> filter(geo == "CZ", nrg_bal == "EI_GDP_PPS") |> pull(time) |> max()
ei_srov <- ei |>
    filter(nrg_bal == "EI_GDP_PPS", time == rok_ei, geo %in% names(zeme_eu)) |>
    transmute(zeme = zeme_eu[geo], kgoe = values, cesko = geo == "CZ")
ei_ts <- ei |>
    filter(nrg_bal == "EI_GDP_CLV15", geo %in% c("CZ", "SK", "PL", "DE", "AT", "HU", "EU27_2020")) |>
    transmute(year = time, zeme = zeme_eu[geo], kgoe_clv = values, cesko = geo == "CZ")
ei_note <- "PPS (standard kupní síly) srovnává země bez vlivu rozdílných cenových hladin. Ve stálých cenách v eurech vycházejí chudší země hůře, protože jejich HDP v eurech je nízký."
write_chart(
    df = ei_srov,
    id = "energetika-narocnost-eu",
    type = "bar",
    title = "Energetická náročnost v EU",
    subtitle = str_glue("Hrubá domácí spotřeba energie na 1 000 eur HDP v [PPS::Standard kupní síly: přepočet podle cenových hladin], {rok_ei} (kg ropného ekvivalentu)"),
    aes = list(
        list(type = "x", field = "zeme", label = "Země"),
        list(type = "y", field = "kgoe", label = "Na 1 000 eur HDP v PPS", unit = "kgoe"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(es_src("Energy intensity", "nrg_ind_ei")),
    options = list(sort = "desc", horizontal = TRUE, height = 640),
    data_note = ei_note
)
write_chart(
    df = ei_ts,
    id = "energetika-narocnost-eu-vyvoj",
    type = "line",
    title = "Energetická náročnost v EU",
    subtitle = "Hrubá domácí spotřeba energie na 1 000 eur HDP ve stálých cenách 2015 (kg ropného ekvivalentu)",
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "kgoe_clv", label = "Na 1 000 eur HDP (stálé ceny 2015)", unit = "kgoe"),
        list(type = "colour", field = "zeme", label = "Země"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(es_src("Energy intensity", "nrg_ind_ei")),
    data_note = ei_note
)

# ---------- (28) Oddělení růstu HDP od spotřeby energie a emisí ----------
hdp <- read_csv("./data/eurostat_nama_10_gdp_cz.csv", show_col_types = FALSE) |> transmute(year = time, `HDP (stálé ceny)` = values)
ghg <- read_csv("./data/eurostat_env_air_gge_cz.csv", show_col_types = FALSE) |> transmute(year = time, `Emise skleníkových plynů` = values)
oddeleni <- b(c("GIC", "FC_E")) |>
    select(year, nrg_bal, tj) |>
    pivot_wider(names_from = nrg_bal, values_from = tj) |>
    rename(`Primární energie` = GIC, `Konečná spotřeba energie` = FC_E) |>
    inner_join(hdp, by = "year") |>
    left_join(ghg, by = "year") |>
    pivot_longer(-year, names_to = "ukazatel", values_to = "v") |>
    filter(!is.na(v)) |>
    mutate(index = v / v[year == min(year)] * 100, .by = ukazatel) |>
    mutate(ukazatel = factor(ukazatel, levels = c("HDP (stálé ceny)", "Primární energie", "Konečná spotřeba energie", "Emise skleníkových plynů"))) |>
    arrange(ukazatel, year) |>
    select(year, ukazatel, index)
write_chart(
    df = oddeleni,
    id = "energetika-oddeleni",
    type = "line",
    title = "Ekonomika roste, spotřeba energie ne",
    subtitle = str_glue("HDP, spotřeba energie a emise skleníkových plynů v Česku ({min(oddeleni$year)} = 100)"),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "index", label = str_glue("Index ({min(oddeleni$year)} = 100)")),
        list(type = "colour", field = "ukazatel", label = "Ukazatel")
    ),
    source = list(bal_src, es_src("GDP and main components", "nama_10_gdp"), es_src("Greenhouse gas emissions by source sector", "env_air_gge")),
    data_note = "Emise bez sektoru využívání půdy a lesnictví (LULUCF)."
)

# ---------- (30, 31) Domácnosti: účel a paliva na vytápění ----------
hhq <- read_csv("./data/eurostat_nrg_d_hhq.csv", show_col_types = FALSE) |> filter(geo == "CZ")
ucely <- c(FC_OTH_HH_E_SH = "Vytápění", FC_OTH_HH_E_WH = "Ohřev vody", FC_OTH_HH_E_CK = "Vaření",
           FC_OTH_HH_E_LE = "Osvětlení a spotřebiče", FC_OTH_HH_E_SC = "Ostatní", FC_OTH_HH_E_OE = "Ostatní")
hh_ucel <- hhq |>
    filter(siec == "TOTAL", nrg_bal %in% names(ucely), values > 0) |>
    mutate(ucel = factor(ucely[nrg_bal], levels = unique(ucely))) |>
    summarise(pj = sum(values) * tj_pj, .by = c(time, ucel)) |>
    mutate(podil = pj / sum(pj), .by = time) |>
    arrange(time, ucel) |> rename(year = time)
write_chart(
    df = hh_ucel,
    id = "energetika-domacnosti-ucel",
    type = "bar",
    title = "Na co domácnosti spotřebují energii",
    subtitle = "Konečná spotřeba energie v domácnostech podle účelu",
    tabs = list(list(id = "pj", label = "PJ"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Spotřeba", unit = "PJ", tab = "pj"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "ucel", label = "Účel", colours = list("Vytápění" = "#d6453d", "Ohřev vody" = "#e08a2c", "Vaření" = "#f2c12e", "Osvětlení a spotřebiče" = "#2f6db5", "Ostatní" = "#a8a29a"))
    ),
    source = list(es_src("Disaggregated final energy consumption in households", "nrg_d_hhq")),
    data_note = "Ostatní: chlazení a jiné účely. Spotřeba na vytápění kolísá s teplotou zimy."
)
paliva_hh <- c(G3000 = "Zemní plyn", H8000 = "Teplo (dálkové)", E7000 = "Elektřina", `R5110-5150_W6000RI` = "Dřevo a jiná biomasa",
               SFF_P1000_S2000 = "Uhlí", RA600 = "Tepelná čerpadla (teplo z okolí)", RA410 = "Ostatní", R5300 = "Ostatní", O4000 = "Ostatní")
hh_vyt <- hhq |>
    filter(nrg_bal == "FC_OTH_HH_E_SH", siec %in% names(paliva_hh), values > 0) |>
    mutate(palivo = factor(paliva_hh[siec], levels = unique(paliva_hh))) |>
    summarise(pj = sum(values) * tj_pj, .by = c(time, palivo)) |>
    mutate(podil = pj / sum(pj), .by = time) |>
    arrange(time, palivo) |> rename(year = time)
write_chart(
    df = hh_vyt,
    id = "energetika-domacnosti-vytapeni",
    type = "bar",
    title = "Čím topíme",
    subtitle = "Spotřeba energie na vytápění domácností podle paliva",
    tabs = list(list(id = "pj", label = "PJ"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Spotřeba", unit = "PJ", tab = "pj"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "palivo", label = "Palivo",
             colours = list("Zemní plyn" = "#e08a2c", "Teplo (dálkové)" = "#d6453d", "Elektřina" = "#2f6db5", "Dřevo a jiná biomasa" = "#3f8f4a",
                            "Uhlí" = "#5b4a3f", "Tepelná čerpadla (teplo z okolí)" = "#4fb3bf", "Ostatní" = "#a8a29a"))
    ),
    source = list(es_src("Disaggregated final energy consumption in households", "nrg_d_hhq")),
    data_note = "Tepelná čerpadla: jen teplo odebrané z okolí (vzduch, země); elektřina, kterou spotřebují, je v Elektřině. Ostatní: solární teplo, bioplyn, LPG a topné oleje."
)

# Sčítání 2021: obydlené byty podle hlavní energie k vytápění a podle způsobu vytápění (ČR)
energie_nazvy <- c("Z kotelny mimo dům" = "Dálkové teplo (z kotelny mimo dům)", "Zemní plyn" = "Zemní plyn", "Elektřina" = "Elektřina",
                   "Dřevo, dřevěné brikety" = "Dřevo", "Dřevěné pelety" = "Pelety", "Uhlí, koks, uhelné brikety" = "Uhlí",
                   "Tepelné čerpadlo" = "Tepelné čerpadlo", "Jiné druhy plynu (LPG, CNG, bioplyn aj.)" = "Ostatní",
                   "Topné oleje, nafta" = "Ostatní", "Solární kolektory" = "Ostatní", "Jiný" = "Ostatní")
sldb_e <- read_csv("./data/czso_sldb2021_byty_energie.csv", show_col_types = FALSE, col_types = cols(.default = "c")) |>
    mutate(hodnota = as.numeric(hodnota))
sldb_v <- read_csv("./data/czso_sldb2021_byty_vytapeni.csv", show_col_types = FALSE, col_types = cols(.default = "c")) |>
    mutate(hodnota = as.numeric(hodnota))
byty_e <- sldb_e |>
    filter(uzemi_cis == "97", !is.na(energie_txt), energie_txt != "Nezjištěno") |>
    mutate(energie = energie_nazvy[energie_txt]) |>
    summarise(byty = sum(hodnota), .by = energie) |>
    mutate(podil_e = byty / sum(byty))
byty_v <- sldb_v |>
    filter(uzemi_cis == "97", !is.na(vytapeni_txt), vytapeni_txt != "Nezjištěno") |>
    transmute(zpusob = vytapeni_txt, byty = hodnota) |>
    mutate(podil_v = byty / sum(byty))
write_chart(
    df = bind_rows(byty_e, byty_v),
    id = "energetika-byty-vytapeni",
    type = "bar",
    title = "Jak se topí v bytech a domech",
    subtitle = "Obydlené byty podle hlavní energie a způsobu vytápění, Sčítání 2021",
    tabs = list(list(id = "energie", label = "Energie k vytápění"), list(id = "zpusob", label = "Způsob vytápění")),
    aes = list(
        list(type = "x", field = "energie", label = "Energie", tab = "energie"),
        list(type = "x", field = "zpusob", label = "Způsob vytápění", tab = "zpusob"),
        list(type = "y", field = "podil_e", label = "Podíl bytů", format = "percent", tab = "energie"),
        list(type = "y", field = "podil_v", label = "Podíl bytů", format = "percent", tab = "zpusob")
    ),
    source = list(sldb_src),
    options = list(sort = "desc", sort_last = "Ostatní", horizontal = TRUE),
    data_note = "Podíl z bytů se zjištěnou energií, resp. způsobem vytápění. Hlavní energie k vytápění; mnoho domácností přitápí ještě dalším zdrojem (typicky dřevem)."
)

# ---------- (34) Vytápění podle SO ORP ----------
orp_e <- sldb_e |>
    filter(uzemi_cis == "65" | uzemi_kod == "554782", !is.na(energie_txt), energie_txt != "Nezjištěno") |>
    mutate(orp_kod = if_else(uzemi_kod == "554782", "1000", uzemi_kod), orp_nazev = if_else(uzemi_kod == "554782", "Praha", uzemi_txt),
           energie = energie_nazvy[energie_txt]) |>
    summarise(byty = sum(hodnota), .by = c(orp_kod, orp_nazev, energie)) |>
    mutate(podil = byty / sum(byty), .by = orp_kod) |>
    select(-byty) |>
    pivot_wider(names_from = energie, values_from = podil, values_fill = 0)
orp_taby <- c(uhli = "Uhlí", drevo = "Dřevo", plyn = "Zemní plyn", dalkove = "Dálkové teplo (z kotelny mimo dům)", elektrina = "Elektřina",
              cerpadlo = "Tepelné čerpadlo")
orp_schemata <- c(uhli = "greys", drevo = "greens", plyn = "oranges", dalkove = "reds", elektrina = "blues", cerpadlo = "purples")
write_chart(
    df = orp_e |> rename(any_of(set_names(orp_taby, names(orp_taby)))),
    id = "energetika-vytapeni-orp",
    type = "map",
    title = "Čím se topí v regionech",
    subtitle = str_c("Podíl obydlených bytů podle hlavní energie k vytápění v ", orp_subtitle <- "[SO ORP::Správní obvod obce s rozšířenou působností: území, pro které jedno větší město vykonává část státní správy. Česko se dělí na 206 SO ORP včetně Prahy]", ", Sčítání 2021"),
    tabs = imap(orp_taby, \(l, id) list(id = id, label = l)) |> unname(),
    aes = c(list(list(type = "geometry", field = "orp_kod", labeller = "orp_nazev", label = "SO ORP")),
            imap(orp_taby, \(l, id) list(type = "fill", field = id, label = l, format = "percent", tab = id, scheme = orp_schemata[[id]])) |> unname()),
    source = list(sldb_src),
    options = list(geo = "orp.geojson", geo_key = "KOD_ORP"),
    data_note = "Podíl z obydlených bytů se zjištěnou hlavní energií k vytápění. Dálkové teplo: byty vytápěné z kotelny mimo dům."
)

# ---------- (35) Spotřeba energie na byt (ENERGO) ----------
energo <- read_csv("./data/czso_energo_srovnani.csv", show_col_types = FALSE) |>
    filter(ukazatel %in% c("průměrná roční energetická náročnost bytu", "průměrná roční energetická náročnost bytu na vytápění")) |>
    transmute(ukazatel = if_else(str_detect(ukazatel, "vytápění"), "Z toho vytápění", "Celkem"),
              setreni = str_remove_all(zdroj, "ODYSSEE | 2019"), gj = hodnota,
              tab = if_else(str_detect(zdroj, "ODYSSEE"), "srov", "cz"))
energo <- energo |>
    bind_rows(energo |> filter(setreni == "Energo 2021") |> mutate(setreni = "Česko (Energo 2021)", tab = "srov")) |>
    mutate(x_cz = if_else(tab == "cz", setreni, NA), x_srov = if_else(tab == "srov", setreni, NA),
           gj_cz = if_else(tab == "cz", gj, NA), gj_srov = if_else(tab == "srov", gj, NA), cesko = setreni == "Česko (Energo 2021)") |>
    select(x_cz, x_srov, ukazatel, gj_cz, gj_srov, cesko)
write_chart(
    df = energo,
    id = "energetika-energo",
    type = "bar",
    title = "Spotřeba energie na byt",
    subtitle = "Průměrná roční spotřeba energie na jeden byt (GJ)",
    tabs = list(list(id = "cz", label = "Česko 1997–2021"), list(id = "srov", label = "Srovnání (ODYSSEE 2019)")),
    aes = list(
        list(type = "x", field = "x_cz", label = "Šetření", tab = "cz"),
        list(type = "x", field = "x_srov", label = "Země", tab = "srov"),
        list(type = "y", field = "gj_cz", label = "Spotřeba na byt", unit = "GJ", tab = "cz"),
        list(type = "y", field = "gj_srov", label = "Spotřeba na byt", unit = "GJ", tab = "srov"),
        list(type = "fill", field = "ukazatel", label = "Ukazatel"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(energo_src, src("ODYSSEE-MURE", "Energy efficiency database (převzato v publikaci ČSÚ)", "https://www.odyssee-mure.eu/")),
    options = list(stack = FALSE, horizontal = FALSE),
    data_note = "Šetření ČSÚ ENERGO 1997, 2004, 2015 a 2021. Data za Slovensko bez rozdělení na vytápění."
)

# ---------- (39, 41) Elektřina: výroba podle zdrojů, spotřeba na obyvatele ----------
zdroje_el <- c(coal = "Uhlí", gas = "Zemní plyn", oil = "Ropa", nuclear = "Jádro", hydro = "Voda", wind = "Vítr", solar = "Slunce",
               biofuel = "Biomasa a biopaliva", other_renewable_exc_biofuel = "Ostatní obnovitelné")
el_cz <- owid |>
    filter(country == "Czechia") |>
    select(year, all_of(str_c(names(zdroje_el), "_electricity")), net_elec_imports) |>
    pivot_longer(-c(year, net_elec_imports), names_to = "zdroj", values_to = "twh") |>
    filter(!is.na(twh), year >= 1990) |>
    mutate(zdroj = factor(zdroje_el[str_remove(zdroj, "_electricity")], levels = zdroje_el), podil = twh / sum(twh), .by = year) |>
    arrange(year, zdroj) |>
    select(-net_elec_imports)
write_chart(
    df = el_cz,
    id = "energetika-elektrina-zdroje",
    type = "bar",
    title = "Z čeho vyrábíme elektřinu",
    subtitle = "Výroba elektřiny v Česku podle zdroje",
    tabs = list(list(id = "twh", label = "TWh"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "twh", label = "Výroba", unit = "TWh", tab = "twh"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "zdroj", label = "Zdroj", colours = barvy)
    ),
    source = list(owid_src),
    data_note = "Hrubá výroba elektřiny podle Ember a Energy Institute. Ostatní obnovitelné: geotermální a další; biomasa a bioplyn jsou v Biomase."
)
el_osoba <- owid |>
    filter(country %in% names(zeme_owid), year >= 1990) |>
    transmute(year, zeme = factor(zeme_owid[country], levels = zeme_owid), spotreba = electricity_demand_per_capita / 1000,
              vyroba = per_capita_electricity / 1000, cesko = zeme == "Česko") |>
    filter(!is.na(spotreba) | !is.na(vyroba)) |>
    arrange(zeme, year)
write_chart(
    df = el_osoba,
    id = "energetika-elektrina-osoba",
    type = "line",
    title = "Elektřina na obyvatele",
    subtitle = "Spotřeba a výroba elektřiny na obyvatele (MWh za rok)",
    tabs = list(list(id = "spotreba", label = "Spotřeba"), list(id = "vyroba", label = "Výroba")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "spotreba", label = "Spotřeba elektřiny na obyvatele", unit = "MWh", tab = "spotreba"),
        list(type = "y", field = "vyroba", label = "Výroba elektřiny na obyvatele", unit = "MWh", tab = "vyroba"),
        list(type = "colour", field = "zeme", label = "Země"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(owid_src),
    options = list(facet = TRUE, facet_scale = "shared"),
    data_note = "Spotřeba = výroba + dovoz − vývoz (podle Ember), včetně vlastní spotřeby elektráren a ztrát v sítích."
)

# ---------- (43) Spotřeba elektřiny podle sektorů ----------
el_sekt <- map(names(sektory)[1:4], \(nb) b(nb, "E7000") |> mutate(sektor = sektory[[nb]])) |> list_rbind() |>
    bind_rows(b("FC_E", "E7000") |> mutate(sektor = "FC_E")) |>
    select(year, sektor, tj) |>
    pivot_wider(names_from = sektor, values_from = tj, values_fill = 0) |>
    mutate(`Zemědělství a ostatní` = FC_E - Průmysl - Doprava - Domácnosti - Služby) |>
    select(-FC_E) |>
    pivot_longer(-year, names_to = "sektor", values_to = "tj") |>
    mutate(sektor = factor(sektor, levels = sektory), twh = tj * tj_twh, podil = tj / sum(tj), .by = year) |>
    arrange(year, sektor) |> select(-tj)
write_chart(
    df = el_sekt,
    id = "energetika-elektrina-sektory",
    type = "bar",
    title = "Kdo spotřebovává elektřinu",
    subtitle = "Konečná spotřeba elektřiny v Česku podle sektorů",
    tabs = list(list(id = "twh", label = "TWh"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "twh", label = "Spotřeba elektřiny", unit = "TWh", tab = "twh"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "sektor", label = "Sektor")
    ),
    source = list(bal_src),
    data_note = "Konečná spotřeba, bez vlastní spotřeby elektráren, ztrát v sítích a přečerpávacích elektráren."
)

# ---------- (45) Průběh výroby a spotřeby během dne ----------
ec_zdroje <- c("Nuclear" = "Jádro", "Fossil brown coal / lignite" = "Hnědé uhlí", "Fossil hard coal" = "Černé uhlí", "Fossil gas" = "Zemní plyn",
               "Hydro Run-of-River" = "Voda", "Hydro water reservoir" = "Voda", "Hydro pumped storage" = "Voda", "Solar" = "Slunce",
               "Wind onshore" = "Vítr", "Biomass" = "Biomasa a biopaliva", "Other renewables" = "Ostatní", "Waste" = "Ostatní",
               "Others" = "Ostatní", "Fossil oil" = "Ostatní", "Fossil coal-derived gas" = "Ostatní", "Load" = "Spotřeba (zatížení)",
               "Cross border electricity trading" = "Saldo zahraničního obchodu")
den <- read_csv("./data/energycharts_public_power_cz.csv", show_col_types = FALSE) |>
    filter(zdroj %in% names(ec_zdroje)) |>
    mutate(cas = with_tz(cas, "Europe/Prague"), mesic = month(cas), hodina = hour(cas) + minute(cas) / 60, zdroj = ec_zdroje[zdroj]) |>
    summarise(mw = sum(mw), .by = c(cas, mesic, hodina, zdroj)) |>
    summarise(gw = mean(mw, na.rm = TRUE) / 1000, .by = c(mesic, hodina, zdroj)) |>
    mutate(zdroj = factor(zdroj, levels = unique(c("Spotřeba (zatížení)", unname(ec_zdroje))))) |>
    arrange(mesic, zdroj, hodina) |>
    pivot_wider(names_from = mesic, values_from = gw, names_prefix = "m")
rok_ec <- year(min(read_csv("./data/energycharts_public_power_cz.csv", show_col_types = FALSE, n_max = 1)$cas))
write_chart(
    df = den,
    id = "energetika-elektrina-den",
    type = "line",
    title = "Výroba a spotřeba elektřiny během dne",
    subtitle = str_glue("Průměrný den v lednu a červnu {rok_ec}: výroba podle zdrojů a spotřeba (GW)"),
    tabs = list(list(id = "leden", label = "Leden"), list(id = "cerven", label = "Červen")),
    aes = list(
        list(type = "x", field = "hodina", label = "Hodina"),
        list(type = "y", field = "m1", label = "Výkon", unit = "GW", tab = "leden"),
        list(type = "y", field = "m6", label = "Výkon", unit = "GW", tab = "cerven"),
        list(type = "colour", field = "zdroj", label = "Zdroj", colours = c(barvy, list("Spotřeba (zatížení)" = "#111111", "Saldo zahraničního obchodu" = "#a8a29a")))
    ),
    source = list(ec_src),
    options = list(y_zero = FALSE),
    data_note = "Čtvrthodinová data, průměr přes všechny dny měsíce, místní čas. Saldo zahraničního obchodu: záporné = vývoz. Výroba netto."
)

# ---------- (46) Ceny elektřiny a plynu pro domácnosti ----------
ceny_zeme <- c(CZ = "Česko", SK = "Slovensko", PL = "Polsko", DE = "Německo", AT = "Rakousko", HU = "Maďarsko", FR = "Francie", EU27_2020 = "EU")
ceny <- bind_rows(read_csv("./data/eurostat_nrg_pc_204.csv", show_col_types = FALSE) |> mutate(nosic = "elektrina"),
                  read_csv("./data/eurostat_nrg_pc_202.csv", show_col_types = FALSE) |> mutate(nosic = "plyn")) |>
    filter(geo %in% names(ceny_zeme)) |>
    mutate(year = as.integer(str_sub(time, 1, 4))) |>
    summarise(v = mean(values), .by = c(nosic, currency, geo, year)) |>
    mutate(sloupec = str_c(nosic, "_", str_to_lower(currency))) |>
    select(-nosic, -currency) |>
    pivot_wider(names_from = sloupec, values_from = v) |>
    mutate(zeme = factor(ceny_zeme[geo], levels = ceny_zeme), cesko = geo == "CZ",
           across(c(elektrina_eur, elektrina_pps, plyn_eur, plyn_pps), \(x) x * 100)) |>
    arrange(zeme, year) |> select(-geo)
write_chart(
    df = ceny,
    id = "energetika-ceny",
    type = "line",
    title = "Ceny energií pro domácnosti",
    subtitle = "Cena elektřiny a zemního plynu pro domácnosti včetně daní a poplatků (eurocenty za kWh)",
    tabs = list(list(id = "el_pps", label = "Elektřina (PPS)"), list(id = "el_eur", label = "Elektřina (EUR)"),
                list(id = "plyn_pps", label = "Plyn (PPS)"), list(id = "plyn_eur", label = "Plyn (EUR)")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "elektrina_pps", label = "Cena elektřiny", unit = "c PPS/kWh", tab = "el_pps"),
        list(type = "y", field = "elektrina_eur", label = "Cena elektřiny", unit = "c €/kWh", tab = "el_eur"),
        list(type = "y", field = "plyn_pps", label = "Cena plynu", unit = "c PPS/kWh", tab = "plyn_pps"),
        list(type = "y", field = "plyn_eur", label = "Cena plynu", unit = "c €/kWh", tab = "plyn_eur"),
        list(type = "colour", field = "zeme", label = "Země"),
        list(type = "highlight", field = "cesko")
    ),
    source = list(es_src("Electricity prices for household consumers", "nrg_pc_204"), es_src("Gas prices for household consumers", "nrg_pc_202")),
    data_note = "Průměr dvou pololetí. Typická domácnost: elektřina 2 500–5 000 kWh ročně, plyn 20–200 GJ ročně. Ceny nezahrnují státní kompenzace (např. úsporný tarif v roce 2022). PPS = standard kupní síly, očištěno o rozdíly v cenových hladinách."
)

# ---------- (52) Obnovitelné zdroje podle druhu ----------
oze <- c(`R5110-5150_W6000RI` = "Pevná biomasa (dřevo)", R5300 = "Bioplyn", R5210P = "Biopaliva", R5210B = "Biopaliva",
         R5220P = "Biopaliva", R5220B = "Biopaliva", W6210 = "Obnovitelný odpad", RA100 = "Voda", RA300 = "Vítr", RA420 = "Fotovoltaika",
         RA410 = "Solární teplo", RA600 = "Tepelná čerpadla")
oze_ts <- b("GIC", names(oze)) |>
    mutate(druh = factor(oze[siec], levels = unique(oze))) |>
    summarise(pj = sum(tj) * tj_pj, .by = c(year, druh)) |>
    mutate(podil = pj / sum(pj), .by = year) |>
    arrange(year, druh)
write_chart(
    df = oze_ts,
    id = "energetika-obnovitelne",
    type = "bar",
    title = "Obnovitelné zdroje: hlavně dřevo",
    subtitle = "Hrubá domácí spotřeba obnovitelné energie v Česku podle druhu",
    tabs = list(list(id = "pj", label = "PJ"), list(id = "podil", label = "Podíl")),
    aes = list(
        list(type = "x", field = "year", label = "Rok", format = "year"),
        list(type = "y", field = "pj", label = "Obnovitelná energie", unit = "PJ", tab = "pj"),
        list(type = "y", field = "podil", label = "Podíl", format = "percent", tab = "podil"),
        list(type = "fill", field = "druh", label = "Druh",
             colours = list("Pevná biomasa (dřevo)" = "#3f8f4a", "Bioplyn" = "#8cc084", "Biopaliva" = "#b5a33a", "Obnovitelný odpad" = "#a8a29a",
                            "Voda" = "#2f6db5", "Vítr" = "#4fb3bf", "Fotovoltaika" = "#f2c12e", "Solární teplo" = "#e08a2c", "Tepelná čerpadla" = "#8c6d9e"))
    ),
    source = list(bal_src),
    data_note = "Metoda fyzikálního obsahu: voda, vítr a fotovoltaika se počítají jako vyrobená elektřina, biomasa jako energie v palivu. Proto biomasa v primární energii převažuje víc, než by odpovídalo užitku."
)
