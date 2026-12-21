# Map boundaries -> geo/kraje.geojson (Eurostat GISCO) and geo/orp.geojson (ČÚZK via RCzechia; needs sf)
library(charta)
write_geo("geo")

# Evropa -> geo/evropa.geojson (státy, Eurostat GISCO 1 : 20 mil.; kod = ISO 3166-1 alpha-3, Kosovo XKX), jen evropské státy
# bez Ruska (zabralo by čtvrtinu mapy) a Turecko, oříznuté na výřez kolem EU. Charta kreslí mapy v Mercatorově zobrazení, které by severské země zvětšilo. Souřadnice se
# proto převedou do plochojevného zobrazení (EPSG:3035) a uloží tak, aby je Mercator vykreslil beze změny tvaru: NEJSOU to
# skutečné zeměpisné souřadnice, soubor je jen pro tyto mapy.
library(sf)
evropa_iso <- c("ALB", "AND", "AUT", "BEL", "BGR", "BIH", "BLR", "CHE", "CYP", "CZE", "DEU", "DNK", "ESP", "EST", "FIN", "FRA", "GBR", "GRC",
                "HRV", "HUN", "IRL", "ISL", "ITA", "LIE", "LTU", "LUX", "LVA", "MDA", "MKD", "MLT", "MNE", "NLD", "NOR", "POL", "PRT",
                "ROU", "SRB", "SVK", "SVN", "SWE", "TUR", "UKR", "XKX")
evropa <- st_read("https://gisco-services.ec.europa.eu/distribution/v2/countries/geojson/CNTR_RG_20M_2024_4326.geojson", quiet = TRUE)
evropa$kod <- evropa$ISO3_CODE
evropa <- evropa[evropa$kod %in% evropa_iso, "kod"]
sf_use_s2(FALSE) # ořez v rovině
# Kosovo je ve státech GISCO součástí Srbska, samostatně ho má jen vrstva NUTS 2024: vyříznout a přidat
kosovo <- st_read("https://gisco-services.ec.europa.eu/distribution/v2/nuts/geojson/NUTS_RG_20M_2024_4326_LEVL_0.geojson", quiet = TRUE)
kosovo <- st_make_valid(kosovo[kosovo$NUTS_ID == "XK", ])
stopifnot("Kosovo chybí ve vrstvě NUTS" = nrow(kosovo) == 1)
srbsko <- evropa$kod == "SRB"
st_geometry(evropa)[srbsko] <- suppressMessages(st_difference(st_make_valid(st_geometry(evropa)[srbsko]), st_geometry(kosovo)))
kosovo$kod <- "XKX"
evropa <- rbind(evropa, kosovo["kod"])
evropa <- suppressMessages(suppressWarnings(st_crop(st_make_valid(evropa), xmin = -30, ymin = 30, xmax = 60, ymax = 75))) # bez zámoří a Sibiře
evropa <- st_make_valid(st_transform(evropa, 3035))
evropa <- suppressWarnings(st_crop(evropa, xmin = 2.55e6, ymin = 1.35e6, xmax = 6.75e6, ymax = 5.45e6))
evropa <- st_collection_extract(evropa, "POLYGON") |> dplyr::group_by(kod) |> dplyr::summarise() # jeden (multi)polygon na stát
st_geometry(evropa) <- st_geometry(evropa) - c(4.65e6, 3.4e6) # střed výřezu do počátku
evropa <- st_transform(st_set_crs(evropa, 3857), 4326)
st_write(evropa, "geo/evropa.geojson", delete_dsn = TRUE, quiet = TRUE, layer_options = "COORDINATE_PRECISION=4")
