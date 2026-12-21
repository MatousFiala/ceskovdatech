# World Bank + Maddison Project + WHO -> data/wdi_*.csv, data/maddison_*.csv, data/who_*.csv
library(tidyverse)
library(WDI)

dir.create("data", showWarnings = FALSE)

# HDP na osobu, PPP, stálé mezinárodní dolary (World Bank API is slow, be patient)
WDI(indicator = c(gdp_pc_ppp = "NY.GDP.PCAP.PP.KD"), start = 1990) |>
  write_csv("data/wdi_gdp_pc_ppp.csv")

# Inflace v ČR (spotřebitelské ceny, roční průměr, %), od 1992: prodloužení řady ČSÚ (CEN0101H začíná rokem 1997)
WDI(country = "CZ", indicator = c(inflace = "FP.CPI.TOTL.ZG"), start = 1991) |>
  write_csv("data/wdi_inflace_cz.csv")

# HDP na osobu od roku 1820 (Maddison Project Database, as published by Our World in Data)
read_csv("https://ourworldindata.org/grapher/gdp-per-capita-maddison-project-database.csv?csvType=full",
         guess_max = 1e5, show_col_types = FALSE) |>
  write_csv("data/maddison_gdp_pc.csv")

# WHO Global Health Observatory, Česko: mateřská úmrtnost (odhady UN MMEIG, od 1985),
# nadváha a obezita dospělých (BMI 25+ a 30+, NCD-RisC, od 1980) a kouření tabáku (od 2000, od 2025 projekce);
# nadváha, obezita a kouření jsou standardizované podle věku
who <- c(materska_umrtnost = "MDG_0000000026", nadvaha = "NCD_BMI_25A", obezita = "NCD_BMI_30A", koureni = "M_Est_smk_curr_std")
imap(who, \(code, name) {
  jsonlite::fromJSON(str_glue("https://ghoapi.azureedge.net/api/{code}?$filter=SpatialDim%20eq%20%27CZE%27"))$value |>
    as_tibble() |>
    transmute(ukazatel = name, rok = TimeDim, pohlavi = Dim1, hodnota = NumericValue, dolni = Low, horni = High)
}) |>
  list_rbind() |>
  write_csv("data/who_gho.csv")

# Sebevraždy: věkově standardizovaná úmrtnost (WHO Mortality Database, jak ji publikuje Our World in Data), od 1986
read_csv("https://ourworldindata.org/grapher/suicide-rate-who-mdb.csv?csvType=full",
         show_col_types = FALSE) |>
  write_csv("data/owid_suicide_who_mdb.csv")

# Znečištění ovzduší: průměrná koncentrace PM2.5 vážená počtem obyvatel, µg/m³ (SatPM, Washington University
# in St. Louis, satelitní odhady, jak je publikuje Our World in Data), od 1998
read_csv("https://ourworldindata.org/grapher/pm25-air-pollution.csv?csvType=full",
         show_col_types = FALSE) |>
  write_csv("data/owid_pm25_air_pollution.csv")

# MMF (DataMapper API), všechny země: výdaje vládního sektoru (% HDP, Fiscal Monitor), hrubý dluh vládního
# sektoru (% HDP, World Economic Outlook, i agregáty jako svět) a HDP v USD (váhy pro světový průměr výdajů).
# Roky po posledním skutečném jsou odhady a projekce MMF.
c("G_X_G01_GDP_PT", "GGXWDG_NGDP", "NGDPD") |>
  map(\(ind) {
    jsonlite::fromJSON(str_glue("https://www.imf.org/external/datamapper/api/v1/{ind}"))$values[[ind]] |>
      imap(\(roky, kod) tibble(ukazatel = ind, kod = kod, rok = as.integer(names(roky)), hodnota = unlist(roky))) |>
      list_rbind()
  }) |>
  list_rbind() |>
  write_csv("data/imf_datamapper.csv")

# MMF World Economic Outlook (SDMX API), Česko: hrubý dluh vládního sektoru v Kč a % HDP a inflace (spotřebitelské
# ceny, roční průměr, %; pro reálný dluh v letech projekce), včetně projekce
weo_csv <- tempfile(fileext = ".csv")
download.file("https://api.imf.org/external/sdmx/3.0/data/dataflow/IMF.RES/WEO/+/CZE.GGXWDG+GGXWDG_NGDP+PCPIPCH.A", weo_csv,
              headers = c(Accept = "application/vnd.sdmx.data+csv;version=1.0.0"), quiet = TRUE)
read_csv(weo_csv, show_col_types = FALSE) |>
  transmute(kod = COUNTRY, ukazatel = INDICATOR, rok = as.integer(TIME_PERIOD), hodnota = OBS_VALUE) |>
  write_csv("data/imf_weo_cze.csv")
unlink(weo_csv)

# Členské země OECD (kódy pro dotazy na SDMX API)
zeme_oecd <- str_c(c("AUS", "AUT", "BEL", "CAN", "CHL", "COL", "CRI", "CZE", "DNK", "EST", "FIN", "FRA", "DEU", "GRC", "HUN", "ISL",
                     "IRL", "ISR", "ITA", "JPN", "KOR", "LVA", "LTU", "LUX", "MEX", "NLD", "NZL", "NOR", "POL", "PRT", "SVK", "SVN",
                     "ESP", "SWE", "CHE", "TUR", "GBR", "USA"), collapse = "+")

# OECD Global Revenue Statistics (SDMX API): daňové příjmy vládního sektoru podle druhu daně (DPFO 1100, DPPO 1200,
# majetkové 4000, DPH a jiné všeobecné daně ze zboží a služeb 5110, spotřební 5121, pojistné 2000, celkem _T) v národní měně (mld.), % HDP a % všech daní;
# všechny členské země OECD a průměr OECD
oecd_url <- str_c("https://sdmx.oecd.org/public/rest/data/OECD.CTP.TPS,DSD_REV_COMP_GLOBAL@DF_RSGLOBAL,/",
                  zeme_oecd, "+OECD_REP.TAX_REV.S13.",
                  "T_1100+T_1200+T_4000+T_5110+T_5121+T_2000+_T._T.XDC+PT_B1GQ+PT_OTR_SECTOR.A?format=csvfile")
read_csv(oecd_url, show_col_types = FALSE) |>
  transmute(kod = REF_AREA, dan = STANDARD_REVENUE, jednotka = UNIT_MEASURE, rok = TIME_PERIOD, hodnota = OBS_VALUE) |>
  filter(!is.na(hodnota)) |>
  write_csv("data/oecd_revenue_statistics.csv")

# OECD Taxing Wages (SDMX API), daňový klín a jeho složky (daň z příjmů IT_CG, pojistné zaměstnance EESSC a zaměstnavatele ERSSC,
# peněžní dávky CB, celkem AV_TW; hrubá mzda GWE) podle výše mzdy (% průměrné mzdy) u svobodného bez dětí, poslední rok;
# všechny členské země OECD a průměr OECD
read_csv(str_c("https://sdmx.oecd.org/public/rest/data/OECD.CTP.TPS,DSD_TAX_WAGES_DECOMP@DF_TW_DECOMP,/",
               zeme_oecd, "+OECD_REP.AV_TW+IT_CG+EESSC+ERSSC+CB+GWE.PT_COS_LB+XDC.",
               "S_C0.AW50+AW67+AW100+AW133+AW167+AW200+AW250....?format=csvfile"), show_col_types = FALSE) |>
  transmute(kod = REF_AREA, ukazatel = MEASURE, jednotka = UNIT_MEASURE, domacnost = HOUSEHOLD_TYPE,
            mzda = INCOME_PRINCIPAL, rok = TIME_PERIOD, hodnota = OBS_VALUE) |>
  filter(!is.na(hodnota)) |>
  write_csv("data/oecd_taxing_wages.csv")
# Česko od roku 2000: daňový klín a jeho složky u svobodného bez dětí s 67, 100, 133 a 167 % průměrné mzdy (% nákladů práce)
read_csv("https://sdmx.oecd.org/public/rest/data/OECD.CTP.TPS,DSD_TAX_PIT@DF_PIT_AV,/all?format=csvfile", show_col_types = FALSE) |>
  filter(REF_AREA == "CZE", SECTOR == "S13", UNIT_MEASURE == "PT_COS_LB") |>
  transmute(ukazatel = MEASURE, mzda = INCOME_PRINCIPAL, rok = TIME_PERIOD, hodnota = OBS_VALUE) |>
  filter(!is.na(hodnota)) |>
  write_csv("data/oecd_taxing_wages_cz.csv")

# OECD National Accounts (SDMX API): výdaje vládního sektoru (S13, celkové výdaje OTE) podle funkcí COFOG, oddíly GF01–GF10
# a celkem, mil. národní měny; a nominální HDP (B1GQ, mil. národní měny) jako jmenovatel. Všechny členské země OECD (pro průměr OECD) a EU27
read_csv(str_c("https://sdmx.oecd.org/public/rest/data/OECD.SDD.NAD,DSD_NASEC10@DF_TABLE11,/A.", zeme_oecd, "+EU27_2020",
               ".S13..D.OTE.._T+GF01+GF02+GF03+GF04+GF05+GF06+GF07+GF08+GF09+GF10.XDC....?format=csvfile"), show_col_types = FALSE) |>
  transmute(kod = REF_AREA, funkce = EXPENDITURE, rok = TIME_PERIOD, hodnota = OBS_VALUE) |>
  filter(!is.na(hodnota)) |>
  write_csv("data/oecd_cofog.csv")
read_csv(str_c("https://sdmx.oecd.org/public/rest/data/OECD.SDD.NAD,DSD_NAMAIN10@DF_TABLE1_EXPENDITURE,/A.", zeme_oecd, "+EU27_2020",
               ".S1..B1GQ._Z...XDC.V..?format=csvfile"), show_col_types = FALSE) |>
  transmute(kod = REF_AREA, rok = TIME_PERIOD, hdp = OBS_VALUE) |>
  filter(!is.na(hdp)) |>
  write_csv("data/oecd_hdp.csv")

# Podíl nejbohatšího 1 % na příjmech (před zdaněním) a na majetku (World Inequality Database, jak ji publikuje
# Our World in Data), všechny země a regiony
walk(c("income-share-top-1-before-tax-wid", "wealth-share-richest-1-percent"), \(slug) {
  read_csv(str_glue("https://ourworldindata.org/grapher/{slug}.csv?csvType=full"), show_col_types = FALSE) |>
    write_csv(str_glue("data/owid_{slug}.csv"))
})

# Giniho koeficient disponibilních příjmů (po zdanění a transferech, World Inequality Database, proměnná gdiinc992j) pro
# všechny země, Evropu a svět (QE-PPP, WO-PPP: jeden celek, příjmy podle parity kupní síly; souhrn za EU WID od konce roku
# 2026 nezveřejňuje), z hromadného stažení WID (zip 1 GB, uloží se jen tyto řádky).
options(timeout = 3600)
wid_zip <- tempfile(fileext = ".zip")
download.file("https://wid.world/bulk_download/wid_all_data.zip", wid_zip, mode = "wb", quiet = TRUE)
# Archiv má i světové regiony a části států; jen země z R/zeme.csv. Soubory jsou velké, proto řádky vybírá už grep
c(read_csv("R/zeme.csv", na = "", show_col_types = FALSE)$iso2, "QE-PPP", "WO-PPP") |>
  keep(\(kod) str_glue("WID_data_{kod}.csv") %in% unzip(wid_zip, list = TRUE)$Name) |>
  map(\(kod) read_delim(pipe(str_glue("unzip -p {wid_zip} WID_data_{kod}.csv | grep -E '^country;|;gdiinc992j;'")), delim = ";",
                        na = "", col_types = cols(.default = "c"))) |> # na = "": "NA" je Namibie
  list_rbind() |>
  filter(percentile == "p0p100") |>
  write_csv("data/wid_gini.csv")
unlink(wid_zip)

# EDGAR (Společné výzkumné středisko Evropské komise, JRC): emise skleníkových plynů podle zemí a sektorů, od 1970, všechny
# země (mil. t CO2e, GWP-100 podle AR5, bez LULUCF), součet přes plyny. Nové vydání vychází každý podzim, rok je v adrese
edgar_rok <- 2026
edgar_xlsx <- tempfile(fileext = ".xlsx")
download.file(str_glue("https://edgar.jrc.ec.europa.eu/booklet/EDGAR_{edgar_rok}_GHG_booklet_{edgar_rok}.xlsx"), edgar_xlsx,
              mode = "wb", quiet = TRUE)
readxl::read_excel(edgar_xlsx, "GHG_by_sector_and_country") |>
  rename(kod = `EDGAR Country Code`, zeme = Country, sektor = Sector, plyn = Substance) |>
  filter(!is.na(sektor)) |> # bez řádků s celkovými součty
  pivot_longer(matches("^\\d{4}$"), names_to = "rok", values_to = "hodnota", names_transform = as.integer) |>
  summarise(hodnota = sum(hodnota, na.rm = TRUE), .by = c(kod, zeme, sektor, rok)) |>
  write_csv("data/edgar_ghg.csv")
unlink(edgar_xlsx)

# Kumulativní emise CO2 z fosilních paliv a průmyslu (Global Carbon Budget, jak ho publikuje Our World in Data; mil. t) a počet
# obyvatel ze stejného souboru (jen pro území, která Světová banka nemá, např. Tchaj-wan)
read_csv("https://raw.githubusercontent.com/owid/co2-data/master/owid-co2-data.csv", guess_max = 1e5, show_col_types = FALSE) |>
  filter(year >= 1990) |>
  select(zeme = country, kod = iso_code, rok = year, kumulativni_co2 = cumulative_co2, obyvatele = population) |>
  write_csv("data/owid_kumulativni_co2.csv")

# Počet obyvatel, všechny země a souhrny (přepočet emisí na obyvatele)
WDI(indicator = c(obyvatele = "SP.POP.TOTL"), start = 1990) |>
  write_csv("data/wdi_obyvatele.csv")

# Úroková sazba nových úvěrů na bydlení s počáteční fixací 1–5 let (ČNB, harmonizovaná statistika, přes ECB Data
# Portal), měsíčně od 2006, % p. a. Celková sazba (všechny fixace) je v datech až od srpna 2017; fixace 1–5 let je
# nejčastější a od roku 2017 se od celkové sazby liší o méně než 0,2 p. b.
read_csv("https://data-api.ecb.europa.eu/service/data/MIR/M.CZ.B.A2C.I.R.A.2250.CZK.N?format=csvdata", show_col_types = FALSE) |>
  transmute(mesic = TIME_PERIOD, sazba = OBS_VALUE) |>
  filter(!is.na(sazba)) |>
  write_csv("data/ecb_sazba_hypoteky.csv")
