# Eurostat -> data/eurostat_*.csv
library(tidyverse)
library(eurostat)

dir.create("data", showWarnings = FALSE)

tables <- c(
  "nama_10_lp_ulc", # produktivita práce na osobu a na hodinu
  "une_rt_a",       # míra nezaměstnanosti, roční
  "lfsi_emp_a"      # míra zaměstnanosti, roční
)

walk(tables, \(id) {
  get_eurostat(id, time_format = "num", cache = FALSE) |>
    write_csv(str_glue("data/eurostat_{id}.csv"))
})

# Pracovní síla podle věku (váhy pro slučování věkových skupin nezaměstnanosti).
# Only Czechia: the whole table is far larger than the ones above.
get_eurostat("lfsa_agan", filters = list(geo = "CZ", sex = "T", citizen = "TOTAL"),
             time_format = "num", cache = FALSE) |>
  write_csv("data/eurostat_lfsa_agan.csv")

# Obyvatelé ČR podle pohlaví a jednotek věku k 1. 1., od 1960 (prodloužení řady ČSÚ, která začíná rokem 2000)
get_eurostat("demo_pjan", filters = list(geo = "CZ", sex = c("T", "M", "F")), time_format = "num", cache = FALSE) |>
  write_csv("data/eurostat_demo_pjan.csv")

# Porodnost ČR od 1960: úhrnná plodnost, průměrný věk matky při prvním porodu (od 1995) a podíl narozených
# mimo manželství (demo_find), živě narození podle jednotek věku matky (demo_fagec)
walk(c("demo_find", "demo_fagec"), \(id) {
  get_eurostat(id, filters = list(geo = "CZ"), time_format = "num", cache = FALSE) |>
    write_csv(str_glue("data/eurostat_{id}.csv"))
})

# Subjektivně vnímané zdraví podle příjmového kvintilu (EU-SILC), od 2005
get_eurostat("hlth_silc_10", filters = list(geo = "CZ"), time_format = "num", cache = FALSE) |>
  write_csv("data/eurostat_hlth_silc_10.csv")

# Chudoba a nerovnost (EU-SILC), Česko a EU27: míra ohrožení chudobou (relativní a s hranicí z roku 2008),
# materiální a sociální deprivace, náklady na bydlení nad 40 % příjmu,
# neschopnost čelit nečekanému výdaji, vytápět byt a dovolit si maso ob den, Giniho koeficient
walk(c("ilc_li02", "ilc_li22b", "ilc_mdsd11", "ilc_lvho07a", "ilc_mdes04", "ilc_mdes01", "ilc_mdes03", "ilc_di12"), \(id) {
  get_eurostat(id, filters = list(geo = c("CZ", "EU27_2020")), time_format = "num", cache = FALSE) |>
    write_csv(str_glue("data/eurostat_{id}.csv"))
})

# Veřejné finance, sektor vládních institucí (S13), všechny země: celkové výdaje a příjmy (% HDP),
# hrubý dluh (% HDP a mil. národní měny)
get_eurostat("gov_10a_main", filters = list(sector = "S13", na_item = c("TE", "TR"), unit = "PC_GDP"),
             time_format = "num", cache = FALSE) |>
  write_csv("data/eurostat_gov_10a_main.csv")
get_eurostat("gov_10dd_edpt1", filters = list(sector = "S13", na_item = "GD", unit = c("PC_GDP", "MIO_NAC")),
             time_format = "num", cache = FALSE) |>
  write_csv("data/eurostat_gov_10dd_edpt1.csv")
# Česko: nominální HDP (B1GQ, mil. Kč), jmenovatel pro schodek státního rozpočtu
get_eurostat("gov_10dd_edpt1", filters = list(geo = "CZ", sector = "S1", na_item = "B1GQ", unit = "MIO_NAC"),
             time_format = "num", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_gov_10dd_edpt1_cz.csv")

# Energetika
# Úplná energetická bilance Česka (TJ, všechny položky a paliva), od 1990
get_eurostat("nrg_bal_c", filters = list(geo = "CZ", unit = "TJ"), time_format = "num", cache = FALSE) |>
  filter(!is.na(values), values != 0) |>
  write_csv("data/eurostat_nrg_bal_c_cz.csv")
# Všechny země: hrubá domácí spotřeba a konečná spotřeba podle sektorů (všechna paliva celkem, TJ)
get_eurostat("nrg_bal_c", filters = list(siec = "TOTAL", unit = "TJ",
                                         nrg_bal = c("GIC", "FC_E", "FC_IND_E", "FC_TRA_E", "FC_OTH_E", "FC_OTH_HH_E", "FC_OTH_CP_E")),
             time_format = "num", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_nrg_bal_c_sektory.csv")
# Spotřeba domácností podle účelu užití (TJ), Česko a EU27
get_eurostat("nrg_d_hhq", filters = list(geo = c("CZ", "EU27_2020"), unit = "TJ"), time_format = "num", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_nrg_d_hhq.csv")
# Energetická náročnost HDP (všechny země): kgoe na 1 000 EUR v PPS a v řetězených objemech
get_eurostat("nrg_ind_ei", filters = list(nrg_bal = c("EI_GDP_PPS", "EI_GDP_CLV15")), time_format = "num", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_nrg_ind_ei.csv")
# Ceny elektřiny a plynu pro domácnosti (pololetní, od 2007), typické pásmo spotřeby, všechny daně a poplatky
get_eurostat("nrg_pc_204", filters = list(nrg_cons = "KWH2500-4999", tax = "I_TAX", currency = c("EUR", "PPS")),
             time_format = "raw", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_nrg_pc_204.csv")
get_eurostat("nrg_pc_202", filters = list(nrg_cons = "GJ20-199", tax = "I_TAX", currency = c("EUR", "PPS"), unit = "KWH"),
             time_format = "raw", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_nrg_pc_202.csv")
# HDP Česka ve stálých cenách (řetězené objemy 2020) a emise skleníkových plynů (bez LULUCF), pro oddělení růstu
get_eurostat("nama_10_gdp", filters = list(geo = "CZ", na_item = "B1GQ", unit = "CLV20_MEUR"), time_format = "num", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_nama_10_gdp_cz.csv")
get_eurostat("env_air_gge", filters = list(geo = "CZ", airpol = "GHG", src_crf = "TOTX4_MEMO", unit = "MIO_T"),
             time_format = "num", cache = FALSE) |>
  filter(!is.na(values)) |>
  write_csv("data/eurostat_env_air_gge_cz.csv")
